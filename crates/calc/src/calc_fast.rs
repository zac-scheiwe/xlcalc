use crate::eval::ops;
use crate::functions::textfmt::FormatCache;
use std::cmp::Ordering;
use xlcalc_core::address::{CellAddr, MAX_COLS, MAX_ROWS};
use xlcalc_core::{Value, XlError};
use xlcalc_formula::formula::{CRef, NameFast, Node, SheetRef};
use xlcalc_formula::meta::FuncId;
use xlcalc_model::workbook::{Entry, FormulaId};
use xlcalc_parser::ast::{BinOp, UnaryOp};

struct Ids {
    if_: FuncId,
    abs: FuncId,
    round: FuncId,
    min: FuncId,
    max: FuncId,
    sum: FuncId,
    n: FuncId,
    rand: FuncId,
    text: FuncId,
    and: FuncId,
    or: FuncId,
    not: FuncId,
    modulo: FuncId,
    sqrt: FuncId,
    ln: FuncId,
    choose: FuncId,
    iferror: FuncId,
    ifna: FuncId,
    isnumber: FuncId,
    match_: FuncId,
    index: FuncId,
    sumproduct: FuncId,
    ifs: FuncId,
    switch: FuncId,
    tru: FuncId,
    today: FuncId,
    now: FuncId,
    offset: FuncId,
}

impl Ids {
    fn is_select(&self, id: FuncId) -> bool {
        id == self.if_ || id == self.choose || id == self.ifs || id == self.switch
    }

    fn is_logical(&self, id: FuncId) -> bool {
        id == self.and || id == self.or || id == self.not || id == self.isnumber
    }
}

fn ids() -> &'static Ids {
    static IDS: std::sync::OnceLock<Ids> = std::sync::OnceLock::new();
    IDS.get_or_init(|| {
        let id = |n: &str| xlcalc_formula::meta::lookup(n).unwrap_or(FuncId::MAX);
        Ids {
            if_: id("IF"),
            abs: id("ABS"),
            round: id("ROUND"),
            min: id("MIN"),
            max: id("MAX"),
            sum: id("SUM"),
            n: id("N"),
            rand: id("RAND"),
            text: id("TEXT"),
            and: id("AND"),
            or: id("OR"),
            not: id("NOT"),
            modulo: id("MOD"),
            sqrt: id("SQRT"),
            ln: id("LN"),
            choose: id("CHOOSE"),
            iferror: id("IFERROR"),
            ifna: id("IFNA"),
            isnumber: id("ISNUMBER"),
            match_: id("MATCH"),
            index: id("INDEX"),
            sumproduct: id("SUMPRODUCT"),
            ifs: id("IFS"),
            switch: id("SWITCH"),
            tru: id("TRUE"),
            today: id("TODAY"),
            now: id("NOW"),
            offset: id("OFFSET"),
        }
    })
}

struct Eval<'a> {
    wb: crate::host::BookRef<'a>,
    top: FormulaId,
    host: CellAddr,
    refs: bool,

    clock: bool,

    branchy: bool,

    locals: [f64; LOCALS],
    bound: u32,

    formats: Option<&'a mut FormatCache>,

    ahead: Option<Ahead>,
}

#[derive(Clone, Copy)]
struct Ahead {
    draw: Option<(u64, u32)>,
}

const LOCALS: usize = 16;

enum Opd<'x> {
    Num(f64),
    Text(&'x str),
}

pub(crate) enum Cv<'x> {
    Blank,
    Num(f64),
    Text(&'x str),

    Err(XlError),
}

pub(crate) type Num = Result<f64, XlError>;

pub(crate) fn numr(v: Value) -> Option<Num> {
    match v {
        Value::Number(n) => Some(Ok(n)),
        Value::Error(e) if e != XlError::CIRC => Some(Err(e)),
        _ => None,
    }
}

pub(crate) fn num_value(x: Num) -> Value {
    match x {
        Ok(n) => Value::Number(n),
        Err(e) => Value::Error(e),
    }
}

fn both(x: Num, y: Num) -> Result<(f64, f64), XlError> {
    Ok((x?, y?))
}

pub(crate) fn arith(op: BinOp, x: Num, y: Num, snap: bool) -> Value {
    match (x, y) {
        (Ok(x), Ok(y)) => ops::num_binary(op, x, y, snap),
        (Err(e), _) | (_, Err(e)) => Value::Error(e),
    }
}

pub fn try_eval(wb: crate::host::BookRef<'_>, top: FormulaId) -> Option<Value> {
    try_eval_branchy(wb, top).map(|(v, _)| v)
}

pub fn try_eval_worker(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: &mut FormatCache,
) -> Option<Value> {
    try_eval_with(wb, top, Some(formats)).map(|(v, _)| v)
}

pub fn try_eval_worker_branchy(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: &mut FormatCache,
) -> Option<(Value, bool)> {
    try_eval_with(wb, top, Some(formats))
}

pub fn try_eval_branchy(wb: crate::host::BookRef<'_>, top: FormulaId) -> Option<(Value, bool)> {
    try_eval_with(wb, top, None)
}

pub fn try_eval_ahead(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: &mut FormatCache,
    draw: Option<u64>,
) -> Option<(Value, u32)> {
    let ahead = Ahead {
        draw: draw.map(|b| (b, 0)),
    };
    let (v, _, ahead) = try_eval_in(wb, top, Some(formats), Some(ahead))?;
    Some((v, ahead.and_then(|a| a.draw).map_or(0, |d| d.1)))
}

pub fn try_eval_seq_volatile(wb: crate::host::BookRef<'_>, top: FormulaId) -> Option<Value> {
    use std::sync::atomic::Ordering::Relaxed;
    if wb.calc.options.no_fast_scalar || wb.calc.options.no_seq_volatile {
        return None;
    }
    let f = wb.model.formula(top);
    if !f.formula.volatile || f.array.is_some() {
        return None;
    }
    let base = wb.calc.state.rng.load(Relaxed);
    let mut e = Eval {
        wb,
        top,
        host: f.addr,
        refs: false,
        clock: false,
        branchy: false,
        locals: [0.0; LOCALS],
        bound: 0,

        formats: None,
        ahead: Some(Ahead {
            draw: Some((base, 0)),
        }),
    };
    let (v, _) = e.plain(&f.formula.root)?;
    let used = e.ahead.and_then(|a| a.draw).map_or(0, |d| d.1);
    if used > 0 {
        wb.calc.state.rng.store(
            base.wrapping_add(crate::volpre::GAMMA.wrapping_mul(used as u64)),
            Relaxed,
        );
    }
    Some(v)
}

fn try_eval_with(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: Option<&mut FormatCache>,
) -> Option<(Value, bool)> {
    try_eval_in(wb, top, formats, None).map(|(v, b, _)| (v, b))
}

fn try_eval_in(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: Option<&mut FormatCache>,
    ahead: Option<Ahead>,
) -> Option<(Value, bool, Option<Ahead>)> {
    if wb.calc.options.no_fast_scalar {
        return None;
    }
    let f = wb.model.formula(top);
    if f.array.is_some() {
        return None;
    }
    let mut e = Eval {
        wb,
        top,
        host: f.addr,
        refs: false,
        clock: false,
        branchy: false,
        locals: [0.0; LOCALS],
        bound: 0,
        formats,
        ahead,
    };
    match e.plain(&f.formula.root) {
        Some((v, branchy)) => Some((v, branchy, e.ahead)),
        None => scalar_program(wb, top, e.formats.take()).map(|(v, b)| (v, b, e.ahead)),
    }
}

impl Eval<'_> {
    fn plain(&mut self, root: &Node) -> Option<(Value, bool)> {
        let v = match root.unwrap_ws() {
            Node::Binary(op @ (BinOp::Add | BinOp::Sub), a, b) => {
                let (x, y) = (self.num(a)?, self.num(b)?);
                arith(*op, x, y, true)
            }
            r => self.val(r)?,
        };
        if !self.refs && !self.clock {
            return None;
        }
        self.wb
            .model
            .sheet(self.host.sheet)
            .filter(|s| !s.kind.is_macro())?;
        Some((v, self.branchy))
    }
}

static SCALAR_LANE: std::sync::LazyLock<Vec<bool>> = std::sync::LazyLock::new(|| {
    (0..xlcalc_formula::meta::count())
        .map(|i| {
            let d = crate::functions::def(i as FuncId);
            matches!(
                d.imp,
                crate::functions::Imp::Scalar(_) | crate::functions::Imp::HScalar(_)
            ) && d.flags() == 0
                && !d.volatile()
                && !d.volatile_record()
                && !xlcalc_formula::meta::returns_array(d.name)
                && (0..usize::from(d.max_args).min(LANE_ARGS))
                    .all(|j| d.slot(j).class == xlcalc_formula::meta::ParamClass::Value)
        })
        .collect()
});

const LANE_ARGS: usize = 4;

pub fn scalar_lane_fn(id: FuncId) -> bool {
    SCALAR_LANE.get(id as usize).copied().unwrap_or(false)
}

static ARGS_LANE: std::sync::LazyLock<Vec<bool>> = std::sync::LazyLock::new(|| {
    use xlcalc_formula::meta::{fl, ParamClass};
    (0..xlcalc_formula::meta::count())
        .map(|i| {
            let d = crate::functions::def(i as FuncId);
            matches!(
                d.imp,
                crate::functions::Imp::Args(_) | crate::functions::Imp::HArgs(_)
            ) && d.flags() & (fl::IS_FN | fl::TYPE | fl::N | fl::GHOST) == 0
                && !d.volatile()
                && !d.volatile_record()
                && !xlcalc_formula::meta::returns_ref(d.name)
                && (!xlcalc_formula::meta::returns_array(d.name)
                    || ARRAY_FOR_ARRAY_OPERAND.contains(&d.name))
                && !crate::functions::xlm::DEFS.iter().any(|x| x.name == d.name)
                && (0..usize::from(d.max_args).min(PROG_ARGS))
                    .all(|j| matches!(d.slot(j).class, ParamClass::Value | ParamClass::Raw))
        })
        .collect()
});

pub const ARRAY_FOR_ARRAY_OPERAND: [&str; 2] = ["VLOOKUP", "HLOOKUP"];

pub fn args_lane_fn(id: FuncId) -> bool {
    ARGS_LANE.get(id as usize).copied().unwrap_or(false)
}

const PROG_ARGS: usize = 8;

const PROG_DEPTH: u32 = 64;

fn prog_ref(sheet: &SheetRef, cref: &CRef) -> bool {
    matches!(cref, CRef::Cell { .. }) && prog_sheet(sheet)
}

fn prog_sheet(sheet: &SheetRef) -> bool {
    match sheet {
        SheetRef::Current | SheetRef::Own => true,
        SheetRef::Sheet(id) => id.0 < xlcalc_formula::formula::EXT_BASE,
        _ => false,
    }
}

fn area_slot(def: &crate::functions::FnDef, j: usize, argc: usize) -> bool {
    def.slot(j).class != xlcalc_formula::meta::ParamClass::Value
        && matches!(
            xlcalc_formula::legacy_classes::class_of_n(def.name, j, argc),
            Some(b'R' | b'Q' | b'A')
        )
}

fn value_node(n: &Node) -> bool {
    match strip(n) {
        Node::Lit(v) => !matches!(v, Value::Array(_) | Value::Lambda(_)),
        Node::Unary(UnaryOp::Neg, _) | Node::Percent(_) => true,
        Node::Binary(op, _, _) => !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union),
        Node::Func { id, .. } => scalar_lane_fn(*id) || args_lane_fn(*id),
        _ => false,
    }
}

fn program_shape(n: &Node, depth: u32, refs: &mut bool) -> bool {
    if depth > PROG_DEPTH {
        return false;
    }
    let d = depth + 1;
    match n {
        Node::Ws { node, .. } | Node::Paren(node) => program_shape(node, d, refs),
        Node::Lit(v) => !matches!(v, Value::Array(_) | Value::Lambda(_)),
        Node::Ref(sheet, cref) if prog_ref(sheet, cref) => {
            *refs = true;
            true
        }
        Node::Unary(UnaryOp::Neg | UnaryOp::Plus, x) | Node::Percent(x) => {
            program_shape(x, d, refs)
        }
        Node::Binary(op, a, b) => {
            !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                && program_shape(a, d, refs)
                && program_shape(b, d, refs)
        }
        Node::Func { id, args } => {
            let k = ids();
            let picker = if *id == k.if_ {
                Some((2..=3).contains(&args.len()))
            } else if *id == k.iferror || *id == k.ifna {
                Some(args.len() == 2)
            } else if *id == k.choose {
                Some(args.len() >= 2)
            } else {
                None
            };
            if let Some(ok) = picker {
                return ok && args.iter().all(|a| program_shape(a, d, refs));
            }
            let def = crate::functions::def(*id);
            let operands = args_lane_fn(*id);
            (scalar_lane_fn(*id) || operands)
                && args.len() <= PROG_ARGS
                && args.iter().enumerate().all(|(j, a)| {
                    if matches!(a, Node::Missing) {
                        return true;
                    }
                    if operands && matches!(strip(a), Node::Ref(_, CRef::Area { .. })) {
                        return area_slot(def, j, args.len())
                            && match strip(a) {
                                Node::Ref(sheet, _) => prog_sheet(sheet),
                                _ => false,
                            }
                            && {
                                *refs = true;
                                true
                            };
                    }
                    let ok = if operands {
                        matches!(strip(a), Node::Ref(..)) || value_node(a)
                    } else {
                        def.slot(j).class == xlcalc_formula::meta::ParamClass::Value
                    };
                    ok && program_shape(a, d, refs)
                })
        }
        _ => false,
    }
}

pub fn scalar_call(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: Option<&mut FormatCache>,
) -> Option<Value> {
    scalar_program(wb, top, formats).map(|(v, _)| v)
}

pub fn scalar_program(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    formats: Option<&mut FormatCache>,
) -> Option<(Value, bool)> {
    let f = wb.model.formula(top);
    let root = &f.formula.root;
    if !f.formula.dynamic.tree_bit(|| {
        let mut refs = false;
        program_shape(root, 0, &mut refs) && refs
    }) {
        return None;
    }
    let host = f.addr;
    wb.model.sheet(host.sheet).filter(|s| !s.kind.is_macro())?;
    let mut ctx = crate::eval::EvalCtx::for_formula(wb, host, top);
    ctx.parallel = formats.is_some();
    let mut formats = formats;
    if let Some(c) = formats.as_deref_mut() {
        ctx.formats = Some(std::mem::take(c));
    }
    let mut p = Prog {
        wb,
        top,
        host,
        ctx: &mut ctx,
        refs: false,
        branchy: false,
    };

    let out = match root.unwrap_ws() {
        Node::Binary(op @ (BinOp::Add | BinOp::Sub), a, b) => p.ev(a, 0).and_then(|l| {
            let r = p.ev(b, 0)?;
            Some(ops::binary_snapped(p.ctx, *op, l, r))
        }),
        r => p.ev(r, 0),
    };
    let (refs, branchy) = (p.refs, p.branchy);
    if let (Some(c), Some(k)) = (formats, ctx.formats.take()) {
        *c = k;
    }
    let out = out?;
    let o = &ctx.observed;
    if !refs
        || ctx.interrupted()
        || ctx.has_placeholders()
        || ctx.lambda_name_abort
        || !ctx.circ_sources.is_empty()
        || o.read_dirty
        || o.read_own
        || o.abandoned
        || o.partial
        || o.active_cse.is_some()
        || o.read_spill
        || o.spill_masked
        || o.host_volatile.is_some()
        || o.needs_serial
        || matches!(out, Value::Array(_) | Value::Lambda(_))
        || out.contains_circ()
    {
        return None;
    }
    Some((crate::eval::finalize(out), branchy))
}

struct Prog<'a, 'c> {
    wb: crate::host::BookRef<'a>,
    top: FormulaId,
    host: CellAddr,
    ctx: &'c mut crate::eval::EvalCtx<'a>,

    refs: bool,

    branchy: bool,
}

impl Prog<'_, '_> {
    fn ev(&mut self, n: &Node, depth: u32) -> Option<Value> {
        if depth > PROG_DEPTH {
            return None;
        }
        let d = depth + 1;
        Some(match n {
            Node::Ws { node, .. } | Node::Paren(node) => self.ev(node, d)?,
            Node::Lit(v) if !matches!(v, Value::Array(_) | Value::Lambda(_)) => self.ctx.lit(v),
            Node::Ref(sheet, cref) => self.read(sheet, cref)?,
            Node::Unary(op @ (UnaryOp::Neg | UnaryOp::Plus), x) => {
                let v = self.ev(x, d)?;
                ops::unary(self.ctx, *op, v)
            }
            Node::Percent(x) => {
                let v = self.ev(x, d)?;
                ops::percent(self.ctx, v)
            }
            Node::Binary(BinOp::Concat, a, b) if !self.wb.calc.options.no_concat_chain => {
                self.concat(a, b, d)?
            }
            Node::Binary(op, a, b)
                if !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union) =>
            {
                let l = self.ev(a, d)?;
                let r = self.ev(b, d)?;
                ops::binary(self.ctx, *op, l, r)
            }
            Node::Func { id, args } => self.call(*id, args, d)?,
            _ => return None,
        })
    }

    fn concat(&mut self, a: &Node, b: &Node, d: u32) -> Option<Value> {
        let mut spine: smallvec::SmallVec<[(&Node, u32); 8]> = smallvec::SmallVec::new();
        spine.push((b, d));
        let (mut n, mut nd) = (a, d);
        loop {
            if nd > PROG_DEPTH {
                return None;
            }
            match n {
                Node::Ws { node, .. } | Node::Paren(node) => n = node,
                Node::Binary(BinOp::Concat, x, y) => {
                    spine.push((y, nd + 1));
                    n = x;
                }
                _ => break,
            }
            nd += 1;
        }
        spine.push((n, nd));
        let mut vals = ops::ConcatParts::new();
        for &(n, nd) in spine.iter().rev() {
            vals.push(self.ev(n, nd)?);
        }
        Some(ops::concat_chain(self.ctx, vals))
    }

    #[inline]
    fn read(&mut self, sheet: &SheetRef, cref: &CRef) -> Option<Value> {
        if !prog_ref(sheet, cref) {
            return None;
        }
        self.refs = true;
        read_value(self.wb, self.top, self.host, sheet, cref)
    }

    fn call(&mut self, id: FuncId, args: &[Node], d: u32) -> Option<Value> {
        if !scalar_lane_fn(id) {
            return if args_lane_fn(id) {
                self.call_args(id, args, d)
            } else {
                self.pick(id, args, d)
            };
        }
        if args.len() > PROG_ARGS {
            return None;
        }
        let def = crate::functions::def(id);
        self.ctx.eval_depth += 1;
        let mut vals: smallvec::SmallVec<[Value; LANE_ARGS]> = smallvec::SmallVec::new();
        for (i, a) in args.iter().enumerate() {
            let slot = def.slot(i);

            if i >= LANE_ARGS && slot.class != xlcalc_formula::meta::ParamClass::Value {
                return None;
            }

            let v = match a {
                Node::Ref(sheet, cref) => self.read(sheet, cref)?,
                Node::Lit(v) => self.ctx.lit(v),

                Node::Missing => {
                    vals.push(Value::Blank);
                    continue;
                }
                a => self.ev(a, d)?,
            };
            let v = match v {
                Value::Blank if slot.letter_b => Value::Number(0.0),
                Value::Text(t) if t.len() > 255 => return None,
                Value::Array(_) | Value::Lambda(_) => return None,
                v => v,
            };
            vals.push(v);
        }
        let out = match def.imp {
            crate::functions::Imp::Scalar(body) => body(self.ctx, &vals),
            crate::functions::Imp::HScalar(body) => body(self.ctx, &vals),
            _ => return None,
        };
        self.ctx.eval_depth -= 1;
        Some(out)
    }

    fn call_args(&mut self, id: FuncId, args: &[Node], d: u32) -> Option<Value> {
        use xlcalc_fnlib::types::Operand;
        if args.len() > PROG_ARGS {
            return None;
        }
        let def = crate::functions::def(id);
        self.ctx.eval_depth += 1;
        let mut ops = crate::eval::call::Ops::new();
        for a in args {
            let op = match strip(a) {
                Node::Missing => Operand::Missing,

                Node::Ref(sheet, cref @ CRef::Area { .. }) => self.area(sheet, cref)?,
                Node::Ref(sheet, cref) => {
                    match self.read(sheet, cref)? {
                        Value::Text(t) if t.len() > 255 => return None,
                        _ => {}
                    }
                    crate::eval::refs::resolve(self.ctx, sheet, cref)
                }
                n if value_node(n) => match self.ev(n, d)? {
                    Value::Blank | Value::Array(_) | Value::Lambda(_) => return None,
                    Value::Text(t) if t.len() > 255 => return None,
                    v => Operand::Val(v),
                },
                _ => return None,
            };
            ops.push(op);
        }
        let out = crate::eval::call::args_tail(self.ctx, def, ops);
        self.ctx.eval_depth -= 1;
        match out {
            Operand::Val(v) if !matches!(v, Value::Array(_) | Value::Lambda(_)) => Some(v),
            _ => None,
        }
    }

    fn area(&mut self, sheet: &SheetRef, cref: &CRef) -> Option<xlcalc_fnlib::types::Operand> {
        let host = self.host;
        let sid = match sheet {
            SheetRef::Current | SheetRef::Own => host.sheet,
            SheetRef::Sheet(id) if id.0 < xlcalc_formula::formula::EXT_BASE => *id,
            _ => return None,
        };
        let sh = self.wb.model.sheet(sid).filter(|s| !s.kind.is_macro())?;
        let rect = crate::eval::refs::resolve_rect(cref, host, false)?;
        if sid == host.sheet && rect.contains(host.row, host.col) {
            return None;
        }
        let mut clean = true;
        sh.dirty.in_rect_while(&rect, |_, _| {
            clean = false;
            false
        });
        if !clean || !sh.spills.is_empty() && !sh.spills.intersecting(&rect).is_empty() {
            return None;
        }
        self.refs = true;

        if self.ctx.wrap {
            return Some(crate::eval::refs::resolve(self.ctx, sheet, cref));
        }
        Some(xlcalc_fnlib::types::Operand::Ref(
            xlcalc_fnlib::types::Reference::Area(xlcalc_fnlib::types::Area { sheet: sid, rect }),
        ))
    }

    fn pick(&mut self, id: FuncId, args: &[Node], d: u32) -> Option<Value> {
        let k = ids();
        if args.iter().any(|a| matches!(a, Node::Missing)) {
            return None;
        }
        if id == k.if_ {
            if !(2..=3).contains(&args.len()) {
                return None;
            }
            let c = self.ev(&args[0], d)?;
            let pick = match xlcalc_fnlib::coerce::to_bool(&c) {
                Ok(true) => 1,
                Ok(false) => 2,
                Err(e) => {
                    self.skip(&args[1..]);
                    return Some(Value::Error(e));
                }
            };
            for (j, a) in args.iter().enumerate().skip(1) {
                if j != pick {
                    self.skip(std::slice::from_ref(a));
                }
            }
            return match args.get(pick) {
                Some(a) => self.ev(a, d),
                None => Some(Value::Bool(false)),
            };
        }
        if id == k.iferror || id == k.ifna {
            let [x, alt] = args else { return None };
            let v = self.ev(x, d)?;

            let caught = matches!(v, Value::Error(e)
                if e != XlError::CIRC && (id == k.iferror || e == XlError::NA));
            if caught {
                return self.ev(alt, d);
            }
            self.skip(std::slice::from_ref(alt));
            return Some(v);
        }
        if id == k.choose {
            let [i, rest @ ..] = args else { return None };
            if rest.is_empty() {
                return None;
            }
            let i = self.ev(i, d)?;
            return match crate::functions::lookup::choose_pick(self.ctx, &i, rest.len()) {
                Ok(j) => {
                    for (q, a) in rest.iter().enumerate() {
                        if q + 1 != j {
                            self.skip(std::slice::from_ref(a));
                        }
                    }
                    self.ev(&rest[j - 1], d)
                }
                Err(e) => {
                    self.skip(rest);
                    Some(Value::Error(e))
                }
            };
        }
        None
    }

    fn skip(&mut self, ns: &[Node]) {
        if !self.branchy && !ns.iter().all(|n| self.settled(n)) {
            self.branchy = true;
        }
    }

    fn settled(&self, n: &Node) -> bool {
        match n {
            Node::Ws { node, .. }
            | Node::Paren(node)
            | Node::Unary(_, node)
            | Node::Percent(node) => self.settled(node),
            Node::Lit(_) => true,
            Node::Ref(sheet, cref) => ref_settled(self.wb, self.top, self.host, sheet, cref),
            Node::Binary(_, a, b) => self.settled(a) && self.settled(b),
            Node::Func { args, .. } => args.iter().all(|a| self.settled(a)),
            _ => false,
        }
    }
}

fn read_value(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    host: CellAddr,
    sheet: &SheetRef,
    cref: &CRef,
) -> Option<Value> {
    let CRef::Cell { row, col } = cref else {
        return None;
    };
    let r = row.resolve(host.row, MAX_ROWS, false)?;
    let c = col.resolve(host.col, MAX_COLS, false)?;
    let sh = match sheet {
        SheetRef::Current | SheetRef::Own => wb.model.sheet(host.sheet)?,
        SheetRef::Sheet(id) if id.0 < xlcalc_formula::formula::EXT_BASE => {
            wb.model.sheet(*id).filter(|s| !s.kind.is_macro())?
        }
        _ => return None,
    };
    let v = match sh.cells.get(r, c) {
        Some(Entry::Const(v)) => v,
        Some(Entry::Formula(fid)) => {
            let p = wb.model.formula(*fid);
            let ph = wb.model.hot(*fid);
            if *fid == top
                || ph.dirty
                || ph.spill_src
                || p.spill.is_some()
                || p.array.is_some()
                || p.addr.row != r
                || p.addr.col != c
            {
                return None;
            }
            &p.value
        }
        None => {
            return sh.spills.owner_of(r, c).is_none().then_some(Value::Blank);
        }
    };
    match v {
        Value::Array(_) | Value::Lambda(_) => None,
        v if v.contains_circ() => None,
        v => Some(v.clone()),
    }
}

pub fn try_rand(wb: crate::host::BookRef<'_>, top: FormulaId) -> Option<Value> {
    if wb.calc.options.no_fast_scalar {
        return None;
    }
    let f = wb.model.formula(top);
    if f.array.is_some() {
        return None;
    }
    match f.formula.root.unwrap_ws() {
        Node::Func { id, args } if args.is_empty() && *id == ids().rand => {}
        _ => return None,
    }
    wb.model
        .sheet(f.addr.sheet)
        .filter(|s| !s.kind.is_macro())?;
    Some(Value::Number(wb.random()))
}

#[inline(always)]
fn prefetch<T>(p: &T) {
    prefetch_ptr((p as *const T).cast());
}

#[inline(always)]
fn prefetch_ptr(p: *const u8) {
    #[cfg(target_arch = "x86_64")]
    unsafe {
        core::arch::x86_64::_mm_prefetch(p.cast::<i8>(), core::arch::x86_64::_MM_HINT_T0);
    }
    #[cfg(not(target_arch = "x86_64"))]
    let _ = p;
}

#[inline]
pub fn prefetch_cell(wb: crate::host::BookRef<'_>, fid: xlcalc_model::workbook::FormulaId) {
    if let Some(Some(c)) = wb.model.formulas.get(fid as usize) {
        prefetch(c);
    }
}

const SHAPE_DEEP: u8 = 1;

const SHAPE_NAMES: u8 = 2;

pub const SHAPE_FORWARD: u8 = 4;

pub const SHAPE_STATIC: u8 = 8;

pub const SHAPE_NAMEISH: u8 = 16;

#[inline]
pub fn tree_shape(f: &xlcalc_formula::formula::Formula) -> u8 {
    f.dynamic.shape(|| make_shape(f))
}

#[cold]
#[inline(never)]
fn make_shape(f: &xlcalc_formula::formula::Formula) -> u8 {
    let (mut names, mut arith, mut own, mut nameish) = (false, true, false, false);
    xlcalc_formula::formula::walk(&f.root, &mut |n| match n {
        Node::Name { sheet: None, .. } => {
            names = true;
            nameish = true;
            arith = false;
        }
        Node::Name { .. } | Node::NamedCall { .. } => {
            nameish = true;
            arith = false;
        }
        Node::Ref(sheet, cref) => {
            own |= matches!(
                (sheet, cref),
                (SheetRef::Current | SheetRef::Own, CRef::Cell { .. })
            );
        }
        Node::Ws { .. }
        | Node::Paren(_)
        | Node::Lit(Value::Number(_))
        | Node::Unary(UnaryOp::Neg | UnaryOp::Plus, _)
        | Node::Binary(BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Pow, ..) => {}
        _ => arith = false,
    });
    let mut deep = 0;
    prefetch_below(&f.root, 2, &mut |_| deep += 1);
    [
        (deep > 0, SHAPE_DEEP),
        (names, SHAPE_NAMES),
        (arith && own, SHAPE_FORWARD),
        (crate::calc::tree_reads_static(&f.root), SHAPE_STATIC),
        (nameish, SHAPE_NAMEISH),
    ]
    .into_iter()
    .filter(|&(on, _)| on)
    .fold(0, |bits, (_, bit)| bits | bit)
}

#[derive(Default)]
pub struct PrefetchState {
    deep: bool,
}

#[inline]
pub fn prefetch_ahead(
    wb: crate::host::BookRef<'_>,
    todo: &[xlcalc_model::workbook::FormulaId],
    i: usize,
    state: &mut PrefetchState,
) {
    prefetch_ahead_at(wb, |k| todo.get(i + k).copied(), state);
}

#[inline]
pub fn prefetch_ahead_at(
    wb: crate::host::BookRef<'_>,
    at: impl Fn(usize) -> Option<xlcalc_model::workbook::FormulaId>,
    state: &mut PrefetchState,
) {
    let cell = |k: usize| {
        let n = at(k)?;
        wb.model.formulas.get(n as usize)?.as_ref()
    };
    if !state.deep {
        if let Some(c) = cell(0) {
            state.deep = tree_shape(&c.formula) & (SHAPE_DEEP | SHAPE_NAMES) != 0;
        }
    }
    if let Some(c) = cell(8) {
        prefetch(c);
    }
    if let Some(c) = cell(5) {
        let f: &xlcalc_formula::formula::Formula = &c.formula;
        prefetch(&f.root);
        if state.deep {
            let d = (&f.dynamic as *const xlcalc_formula::formula::DynFlag).cast::<u8>();
            prefetch_ptr(d);
            prefetch_ptr(d.wrapping_add(size_of::<xlcalc_formula::formula::DynFlag>() - 1));
        }
    }
    if !state.deep {
        if let Some(c) = cell(2) {
            if let Node::Binary(_, a, b) = &c.formula.root {
                prefetch(&**a);
                prefetch(&**b);
            }
        }
        return;
    }

    let hints = || {
        let mut budget = 8u32;
        move |n: &Node| {
            if budget > 0 {
                budget -= 1;
                prefetch(n);
            }
        }
    };
    if let Some(c) = cell(3) {
        prefetch_below(&c.formula.root, 1, &mut hints());
        if let Some((p, n)) = c.formula.dynamic.name_slots_at() {
            for line in 0..n.min(3) {
                prefetch_ptr(p.wrapping_add(64 * line));
            }
        }
    }
    if let Some(c) = cell(2) {
        prefetch_below(&c.formula.root, 2, &mut hints());
    }
    if let Some(c) = cell(1) {
        prefetch_below(&c.formula.root, 3, &mut hints());
    }
}

#[inline]
pub fn prefetch_ahead_owned(
    wb: crate::host::BookRef<'_>,
    at: impl Fn(usize) -> Option<xlcalc_model::workbook::FormulaId>,
    owned: usize,
    state: &mut PrefetchState,
) {
    prefetch_ahead_at(wb, |k| at(k).filter(|_| k <= owned), state);
    if owned < 8 {
        if let Some(n) = at(8) {
            prefetch_ptr(wb.model.formulas.as_ptr().wrapping_add(n as usize).cast());
        }
    }
}

fn prefetch_below<F: FnMut(&Node)>(n: &Node, level: u32, f: &mut F) {
    let mut one = |c: &Node| {
        if level == 1 {
            f(c);
        } else {
            prefetch_below(c, level - 1, f);
        }
    };
    match n {
        Node::Ws { node, .. } | Node::Paren(node) | Node::Unary(_, node) | Node::Percent(node) => {
            one(node)
        }
        Node::Binary(_, a, b) => {
            one(a);
            one(b);
        }
        Node::Func { args, .. } => args.iter().take(4).for_each(one),
        _ => {}
    }
}

fn strip(n: &Node) -> &Node {
    match n {
        Node::Ws { node, .. } | Node::Paren(node) => strip(node),
        n => n,
    }
}

pub(crate) fn is_cmp(op: BinOp) -> bool {
    matches!(
        op,
        BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge
    )
}

fn number(v: Value) -> Option<f64> {
    match v {
        Value::Number(n) => Some(n),
        _ => None,
    }
}

impl<'a> Eval<'a> {
    fn lit(&mut self, v: &Value) -> Value {
        match self.formats.as_deref_mut() {
            Some(c) => c.lits.value(v),
            None => v.clone(),
        }
    }

    fn val(&mut self, n: &Node) -> Option<Value> {
        match strip(n) {
            Node::Binary(op, ..) if is_cmp(*op) => Some(Value::Bool(self.boolean(n)?)),
            Node::Func { id, .. } if ids().is_logical(*id) => Some(Value::Bool(self.boolean(n)?)),
            Node::Func { id, .. } if ids().is_select(*id) => self.select(n),
            Node::Binary(BinOp::Concat, ..) => self.text(n),
            Node::Func { id, .. } if *id == ids().text => self.text(n),
            Node::Func { id, args } if *id == ids().index => self.index_val(args),
            _ => Some(num_value(self.num(n)?)),
        }
    }

    fn branch_val(&mut self, n: &Node) -> Option<Value> {
        match strip(n) {
            Node::Lit(v @ Value::Text(_)) => Some(self.lit(v)),
            Node::Func { id, .. } if ids().is_select(*id) => self.select(n),
            _ => Some(num_value(self.num(n)?)),
        }
    }

    fn select(&mut self, n: &Node) -> Option<Value> {
        let Node::Func { id, args } = strip(n) else {
            return None;
        };
        let k = ids();
        let unread = |me: &Self, skip: &dyn Fn(usize) -> bool| -> bool {
            args.iter()
                .enumerate()
                .any(|(j, a)| !skip(j) && !me.settled(a))
        };
        if *id == k.if_ {
            let [c, t, f] = args.as_slice() else {
                return None;
            };
            let (pick, j) = if self.boolean(c)? { (t, 1) } else { (f, 2) };
            let v = self.branch_val(pick)?;
            if unread(self, &|i| i == 0 || i == j) {
                self.branchy = true;
            }
            return Some(v);
        }
        if *id == k.choose {
            let [i, rest @ ..] = args.as_slice() else {
                return None;
            };
            if rest.is_empty() {
                return None;
            }
            let i = self.numv(i)?.trunc();
            if i < 1.0 || i > rest.len() as f64 {
                return None;
            }
            let v = self.branch_val(&rest[i as usize - 1])?;
            if unread(self, &|j| j == 0 || j == i as usize) {
                self.branchy = true;
            }
            return Some(v);
        }
        if *id == k.ifs {
            if args.is_empty() || args.len() % 2 != 0 {
                return None;
            }
            for (p, pair) in args.chunks(2).enumerate() {
                if self.boolean(&pair[0])? {
                    let v = self.branch_val(&pair[1])?;

                    if unread(self, &|j| {
                        j < 2 * p && j % 2 == 0 || j == 2 * p || j == 2 * p + 1
                    }) {
                        self.branchy = true;
                    }
                    return Some(v);
                }
            }
            return None;
        }
        if *id == k.switch {
            let [target, rest @ ..] = args.as_slice() else {
                return None;
            };
            if rest.len() < 2 {
                return None;
            }
            let t = self.numv(target)?;
            let pairs = rest.len() / 2;
            let has_default = rest.len() % 2 == 1;

            for p in 0..pairs {
                let hit = match strip(&rest[2 * p]) {
                    Node::Lit(Value::Text(_)) => false,
                    case => {
                        xlcalc_core::number::cmp_numbers(t, self.numv(case)?) == Ordering::Equal
                    }
                };
                if hit {
                    let v = self.branch_val(&rest[2 * p + 1])?;

                    if args[1..].chunks(2).take(p).any(|c| !self.settled(&c[1])) {
                        return None;
                    }
                    if unread(self, &|j| {
                        j == 0
                            || (j % 2 == 1 && j <= 1 + 2 * p)
                            || j == 2 + 2 * p
                            || (j % 2 == 0 && j < 2 + 2 * p)
                    }) {
                        self.branchy = true;
                    }
                    return Some(v);
                }
            }
            if has_default {
                let v = self.branch_val(&rest[rest.len() - 1])?;

                if args[1..]
                    .chunks(2)
                    .take(pairs)
                    .any(|c| !self.settled(&c[1]))
                {
                    return None;
                }
                return Some(v);
            }
            return None;
        }
        None
    }

    fn text(&mut self, n: &Node) -> Option<Value> {
        match strip(n) {
            Node::Lit(v @ Value::Text(_)) => Some(self.lit(v)),
            Node::Binary(BinOp::Concat, a, b) => {
                let (x, y) = (self.text(a)?, self.text(b)?);
                Some(ops::concat_values(&x, &y))
            }
            Node::Func { id, args } if *id == ids().text => {
                let [x, code] = args.as_slice() else {
                    return None;
                };
                let Node::Lit(Value::Text(code)) = strip(code) else {
                    return None;
                };
                let x = self.numv(x)?;
                crate::functions::textfmt::text_of_number(
                    self.wb,
                    self.formats.as_deref_mut(),
                    x,
                    code,
                )
            }
            _ => None,
        }
    }

    fn boolean(&mut self, n: &Node) -> Option<bool> {
        match strip(n) {
            Node::Binary(op, a, b) if is_cmp(*op) => self.compare(*op, a, b),
            Node::Lit(Value::Bool(b)) => Some(*b),
            Node::Func { id, args } => {
                let k = ids();
                if *id == k.tru && args.is_empty() {
                    Some(true)
                } else if *id == k.and || *id == k.or {
                    if args.is_empty() {
                        return None;
                    }
                    let and = *id == k.and;
                    let mut acc = and;
                    for a in args {
                        let b = self.boolean(a)?;
                        acc = if and { acc && b } else { acc || b };
                    }
                    Some(acc)
                } else if *id == k.not {
                    let [x] = args.as_slice() else { return None };
                    Some(!self.boolean(x)?)
                } else if *id == k.isnumber {
                    let [x] = args.as_slice() else { return None };
                    let Node::Func { id, args } = strip(x) else {
                        return None;
                    };
                    if *id != k.match_ {
                        return None;
                    }
                    Some(self.match_pos(args)?.is_some())
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    fn compare(&mut self, op: BinOp, a: &Node, b: &Node) -> Option<bool> {
        let ord = match (self.opd(a)?, self.opd(b)?) {
            (Opd::Num(x), Opd::Num(y)) => xlcalc_core::number::cmp_numbers(x, y),
            (Opd::Text(x), Opd::Text(y)) => {
                if matches!(op, BinOp::Eq | BinOp::Ne) && ascii_alnum(x) && ascii_alnum(y) {
                    if x.eq_ignore_ascii_case(y) {
                        Ordering::Equal
                    } else {
                        Ordering::Less
                    }
                } else {
                    xlcalc_core::text::compare_ci(x, y)
                }
            }
            _ => return None,
        };
        Some(match op {
            BinOp::Eq => ord == Ordering::Equal,
            BinOp::Ne => ord != Ordering::Equal,
            BinOp::Lt => ord == Ordering::Less,
            BinOp::Le => ord != Ordering::Greater,
            BinOp::Gt => ord == Ordering::Greater,
            _ => ord != Ordering::Less,
        })
    }

    fn opd<'x>(&mut self, n: &'x Node) -> Option<Opd<'x>>
    where
        'a: 'x,
    {
        match strip(n) {
            Node::Lit(Value::Text(t)) => Some(Opd::Text(t)),
            r @ Node::Ref(..) => {
                self.refs = true;
                let Node::Ref(sheet, cref) = r else {
                    return None;
                };
                match read_any(self.wb, self.top, self.host, sheet, cref)? {
                    Cv::Blank => Some(Opd::Num(0.0)),
                    Cv::Num(x) => Some(Opd::Num(x)),
                    Cv::Text(t) => Some(Opd::Text(t)),

                    Cv::Err(_) => None,
                }
            }
            nm @ Node::Name { .. } => match self.name(nm)? {
                NameFast::Num(x) => Some(Opd::Num(x)),
                NameFast::Ref(sid, r) if r.is_cell() => {
                    self.refs = true;
                    match read_at(self.wb, self.top, sid, r.r0, r.c0)? {
                        Cv::Blank => Some(Opd::Num(0.0)),
                        Cv::Num(x) => Some(Opd::Num(x)),
                        Cv::Text(t) => Some(Opd::Text(t)),
                        Cv::Err(_) => None,
                    }
                }
                _ => None,
            },
            _ => Some(Opd::Num(self.numv(n)?)),
        }
    }

    fn num(&mut self, n: &Node) -> Option<Num> {
        match n {
            Node::Ws { node, .. } | Node::Paren(node) => self.num(node),
            Node::Ref(sheet, cref) => {
                self.refs = true;
                cv_num(read_any(self.wb, self.top, self.host, sheet, cref)?)
            }
            Node::Lit(Value::Number(x)) => Some(Ok(*x)),
            Node::Lit(Value::Error(e)) if *e != XlError::CIRC => Some(Err(*e)),
            Node::Name { .. } => match self.name(n)? {
                NameFast::Num(x) => Some(Ok(x)),
                NameFast::Ref(sid, r) if r.is_cell() => {
                    self.refs = true;
                    cv_num(read_at(self.wb, self.top, sid, r.r0, r.c0)?)
                }
                _ => None,
            },
            Node::Unary(UnaryOp::Neg, x) => {
                Some(self.num(x)?.map(|v| xlcalc_core::number::normalize(-v)))
            }
            Node::Unary(UnaryOp::Plus, x) => self.num(x),
            Node::Percent(x) => match self.num(x)? {
                Ok(v) => numr(Value::num(xlcalc_core::x87::div(v, 100.0))),
                e => Some(e),
            },
            Node::Binary(
                op @ (BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Pow),
                a,
                b,
            ) => {
                let (x, y) = (self.num(a)?, self.num(b)?);
                numr(arith(*op, x, y, false))
            }
            Node::Func { id, args } => self.func(*id, args),
            Node::Let {
                values, body, base, ..
            } => {
                let b = *base as usize;
                if b + values.len() > LOCALS {
                    return None;
                }
                let saved = self.bound;
                for (i, v) in values.iter().enumerate() {
                    let x = self.numv(v)?;
                    self.locals[b + i] = x;
                    self.bound |= 1 << (b + i);
                }
                let out = self.num(body);
                self.bound = saved;
                out
            }
            Node::Local { slot, .. } => {
                let s = *slot as usize;
                (s < LOCALS && self.bound & (1 << s) != 0).then(|| Ok(self.locals[s]))
            }
            _ => None,
        }
    }

    fn name(&self, n: &Node) -> Option<NameFast> {
        let Node::Name {
            key, sheet: None, ..
        } = n
        else {
            return None;
        };
        let f = &self.wb.model.formula(self.top).formula;
        Some(crate::eval::refs::name_fast(
            self.wb,
            f,
            self.host.sheet,
            key,
        ))
    }

    fn numv(&mut self, n: &Node) -> Option<f64> {
        self.num(n)?.ok()
    }

    fn cell(&mut self, n: &Node) -> Option<Option<f64>> {
        let Node::Ref(sheet, cref) = strip(n) else {
            return None;
        };
        self.refs = true;
        read_cell(self.wb, self.top, self.host, sheet, cref)
    }

    fn offset(&mut self, args: &[Node]) -> Option<Num> {
        let [base, dr, dc] = args else { return None };
        let Node::Ref(sheet, CRef::Cell { row, col }) = strip(base) else {
            return None;
        };
        fn whole(n: &Node) -> Option<i64> {
            match strip(n) {
                Node::Lit(Value::Number(x)) if x.fract() == 0.0 && x.abs() < 1e7 => Some(*x as i64),
                Node::Unary(UnaryOp::Neg, x) => whole(x).map(|v| -v),
                _ => None,
            }
        }
        let (dr, dc) = (whole(dr)?, whole(dc)?);
        let r = row.resolve(self.host.row, MAX_ROWS, false)? as i64 + dr;
        let c = col.resolve(self.host.col, MAX_COLS, false)? as i64 + dc;
        if !(0..MAX_ROWS as i64).contains(&r) || !(0..MAX_COLS as i64).contains(&c) {
            return None;
        }
        let sid = match sheet {
            SheetRef::Current | SheetRef::Own => self.host.sheet,
            SheetRef::Sheet(id) if id.0 < xlcalc_formula::formula::EXT_BASE => *id,
            _ => return None,
        };
        self.refs = true;
        cv_num(read_at(self.wb, self.top, sid, r as u32, c as u32)?)
    }

    fn match_pos(&mut self, args: &[Node]) -> Option<Option<usize>> {
        let [x, table, mode] = args else { return None };
        let Node::Lit(Value::Number(m)) = strip(mode) else {
            return None;
        };
        if *m != 0.0 {
            return None;
        }
        let Node::Lit(Value::Array(a)) = strip(table) else {
            return None;
        };
        if a.rows > 1 && a.cols > 1 {
            return None;
        }
        let t = self.numv(x)?;
        let mut pos = None;
        for (i, v) in a.data.iter().enumerate() {
            let Value::Number(n) = v else { return None };
            if pos.is_none() && t == *n {
                pos = Some(i);
            }
        }
        Some(pos)
    }

    fn index(&mut self, args: &[Node]) -> Option<Num> {
        let (sid, r, c) = self.index_cell(args)?;
        cv_num(read_at(self.wb, self.top, sid, r, c)?)
    }

    fn index_val(&mut self, args: &[Node]) -> Option<Value> {
        let (sid, r, c) = self.index_cell(args)?;
        match read_at(self.wb, self.top, sid, r, c)? {
            Cv::Text(_) => {
                let sh = self.wb.model.sheet(sid)?;
                match sh.cells.get(r, c)? {
                    Entry::Const(v) => Some(v.clone()),
                    Entry::Formula(fid) => Some(self.wb.model.formula(*fid).value.clone()),
                }
            }
            cv => Some(num_value(cv_num(cv)?)),
        }
    }

    fn index_cell(&mut self, args: &[Node]) -> Option<(xlcalc_core::address::SheetId, u32, u32)> {
        let (rng, row, col) = match args {
            [rng, row, col] => (rng, row, Some(col)),
            [rng, row] => (rng, row, None),
            _ => return None,
        };
        let host = self.host;
        let (sid, ra, ca, rb, cb) = match strip(rng) {
            Node::Ref(sheet, CRef::Area { r0, c0, r1, c1 }) => {
                let rect = (
                    r0.resolve(host.row, MAX_ROWS, false)?,
                    c0.resolve(host.col, MAX_COLS, false)?,
                    r1.resolve(host.row, MAX_ROWS, false)?,
                    c1.resolve(host.col, MAX_COLS, false)?,
                );
                let sid = match sheet {
                    SheetRef::Current | SheetRef::Own => host.sheet,
                    SheetRef::Sheet(id) => *id,
                    _ => return None,
                };
                (
                    sid,
                    rect.0.min(rect.2),
                    rect.1.min(rect.3),
                    rect.0.max(rect.2),
                    rect.1.max(rect.3),
                )
            }
            nm @ Node::Name { .. } => match self.name(nm)? {
                NameFast::Ref(sid, r) => (sid, r.r0, r.c0, r.r1, r.c1),
                _ => return None,
            },
            _ => return None,
        };
        let (rows, cols) = (rb - ra + 1, cb - ca + 1);
        let fuzz = xlcalc_fnlib::args::ifuzz;
        let i = fuzz(self.numv(row)?);
        let (row, col) = match col {
            Some(col) => (i, fuzz(self.numv(col)?)),
            None if rows == 1 && cols > 1 => (1.0, i),
            None if cols == 1 => (i, 1.0),
            None => return None,
        };
        if row < 1.0 || col < 1.0 || row > rows as f64 || col > cols as f64 {
            return None;
        }
        let sh = self.wb.model.sheet(sid)?;
        let rect = xlcalc_core::address::Rect::new(ra, ca, rb, cb);
        let mut clean = true;
        sh.dirty.in_rect_while(&rect, |_, _| {
            clean = false;
            false
        });
        if !clean || !sh.spills.is_empty() && !sh.spills.intersecting(&rect).is_empty() {
            return None;
        }
        self.refs = true;
        Some((sid, ra + row as u32 - 1, ca + col as u32 - 1))
    }

    fn sumproduct(&mut self, args: &[Node]) -> Option<f64> {
        if args.is_empty() || args.len() > 4 {
            return None;
        }
        let host = self.host;
        let mut areas = [(host.sheet, 0u32, 0u32); 4];
        let mut dims = (0u32, 0u32);
        for (k, a) in args.iter().enumerate() {
            let Node::Ref(sheet, CRef::Area { r0, c0, r1, c1 }) = strip(a) else {
                return None;
            };
            let (ra, ca, rb, cb) = (
                r0.resolve(host.row, MAX_ROWS, false)?,
                c0.resolve(host.col, MAX_COLS, false)?,
                r1.resolve(host.row, MAX_ROWS, false)?,
                c1.resolve(host.col, MAX_COLS, false)?,
            );
            if rb < ra || cb < ca {
                return None;
            }
            let d = (rb - ra + 1, cb - ca + 1);
            if k == 0 {
                dims = d;
                if d.0 as u64 * d.1 as u64 > 64 || d == (1, 1) {
                    return None;
                }
            } else if d != dims {
                return None;
            }
            let sid = match sheet {
                SheetRef::Current | SheetRef::Own => host.sheet,
                SheetRef::Sheet(id) => *id,
                _ => return None,
            };
            areas[k] = (sid, ra, ca);
        }
        self.refs = true;
        let mut acc = 0.0;
        for r in 0..dims.0 {
            for c in 0..dims.1 {
                let mut p = 1.0;
                for &(sid, ra, ca) in &areas[..args.len()] {
                    match read_at(self.wb, self.top, sid, ra + r, ca + c)? {
                        Cv::Num(x) => p = xlcalc_core::x87::mul(p, x),
                        Cv::Err(_) => return None,
                        Cv::Blank | Cv::Text(_) => p = 0.0,
                    }
                }
                acc = xlcalc_core::x87::add(acc, p);
            }
        }
        number(Value::num(acc))
    }

    fn settled(&self, n: &Node) -> bool {
        match n {
            Node::Ws { node, .. }
            | Node::Paren(node)
            | Node::Unary(_, node)
            | Node::Percent(node) => self.settled(node),
            Node::Lit(Value::Number(_) | Value::Text(_) | Value::Bool(_)) | Node::Local { .. } => {
                true
            }
            Node::Ref(sheet, cref) => ref_settled(self.wb, self.top, self.host, sheet, cref),
            Node::Binary(op, a, b) => {
                !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                    && self.settled(a)
                    && self.settled(b)
            }
            Node::Func { id, args } => {
                let k = ids();
                let known = [
                    k.if_, k.abs, k.round, k.min, k.max, k.sum, k.n, k.text, k.and, k.or, k.not,
                    k.modulo, k.sqrt, k.ln, k.choose, k.ifs, k.switch,
                ]
                .contains(id);
                known && args.iter().all(|a| self.settled(a))
            }
            _ => false,
        }
    }

    fn collect<'b>(&mut self, args: &[Node], buf: &'b mut [f64; 4]) -> Option<&'b [f64]> {
        if args.is_empty() || args.len() > 4 {
            return None;
        }
        let mut n = 0;
        for a in args {
            let x = match strip(a) {
                Node::Lit(Value::Number(x)) => Some(*x),
                r @ Node::Ref(..) => self.cell(r)?,
                _ => return None,
            };
            if let Some(x) = x {
                buf[n] = x;
                n += 1;
            }
        }
        Some(&buf[..n])
    }

    fn func(&mut self, id: FuncId, args: &[Node]) -> Option<Num> {
        let k = ids();
        if self.ahead.is_some() && id == k.offset {
            return self.offset(args);
        }
        if let Some(ahead) = &mut self.ahead {
            if args.is_empty() {
                if id == k.today {
                    self.clock = true;
                    return Some(Ok(self.wb.calc.state.now().floor()));
                }
                if id == k.now {
                    self.clock = true;
                    return Some(Ok(self.wb.calc.state.now()));
                }
                if id == k.rand {
                    let (base, used) = ahead.draw.as_mut()?;
                    *used += 1;
                    self.clock = true;
                    return Some(Ok(crate::workbook::splitmix(
                        base.wrapping_add(crate::volpre::GAMMA.wrapping_mul(*used as u64)),
                    )));
                }
            }
        }
        if id == k.if_ {
            let [c, t, f] = args else { return None };
            let (pick, other) = if self.boolean(c)? { (t, f) } else { (f, t) };
            let x = self.num(pick)?;
            if !self.settled(other) {
                self.branchy = true;
            }
            return Some(x);
        }
        if id == k.choose {
            let [i, rest @ ..] = args else { return None };
            if rest.is_empty() {
                return None;
            }
            let i = self.numv(i)?.trunc();
            if i < 1.0 || i > rest.len() as f64 {
                return None;
            }
            let pick = i as usize - 1;
            let x = self.num(&rest[pick])?;
            for (j, a) in rest.iter().enumerate() {
                if j != pick && !self.settled(a) {
                    self.branchy = true;
                }
            }
            return Some(x);
        }
        if id == k.match_ {
            return Some(Ok(self.match_pos(args)?? as f64 + 1.0));
        }
        if id == k.index {
            return self.index(args);
        }
        if id == k.sumproduct {
            return self.sumproduct(args).map(Ok);
        }
        if id == k.modulo {
            let [n, d] = args else { return None };
            let (n, d) = (self.num(n)?, self.num(d)?);
            return match both(n, d).and_then(|(n, d)| crate::functions::math::mod_core(n, d)) {
                Ok(v) => numr(Value::num(v)),
                Err(e) => Some(Err(e)),
            };
        }
        if id == k.sqrt {
            let [x] = args else { return None };
            let x = self.num(x)?;
            return match x {
                Ok(x) if x < 0.0 => Some(Err(XlError::NUM)),
                Ok(x) => numr(Value::num(xlcalc_core::x87::sqrt(x))),
                e => Some(e),
            };
        }
        if id == k.ln {
            let [x] = args else { return None };
            let x = self.num(x)?;
            return match x {
                Ok(x) if x <= 0.0 => Some(Err(XlError::NUM)),
                Ok(x) => numr(Value::num(xlcalc_core::x87::ln(x))),
                e => Some(e),
            };
        }
        if id == k.abs {
            let [x] = args else { return None };
            return match self.num(x)? {
                Ok(x) => numr(Value::num(x.abs())),
                e => Some(e),
            };
        }
        if id == k.round {
            let [x, d] = args else { return None };
            let (x, d) = (self.num(x)?, self.num(d)?);
            return match both(x, d) {
                Ok((x, d)) => numr(crate::functions::math::round_half_away(x, d)),
                Err(e) => Some(Err(e)),
            };
        }
        if id == k.n {
            let [x] = args else { return None };
            return match strip(x) {
                r @ Node::Ref(..) => Some(Ok(self.cell(r)?.unwrap_or(0.0))),
                _ => None,
            };
        }
        if id == k.sum {
            let mut buf = [0.0; 4];
            let v = self.collect(args, &mut buf)?;
            return number(Value::num(crate::functions::criteria::stats::snapped_sum(
                v,
            )))
            .map(Ok);
        }
        if id == k.min || id == k.max {
            let mut buf = [0.0; 4];
            let v = self.collect(args, &mut buf)?;
            let m = if id == k.min {
                v.iter().copied().reduce(f64::min)
            } else {
                v.iter().copied().reduce(f64::max)
            };
            return number(Value::num(m.unwrap_or(0.0))).map(Ok);
        }
        None
    }
}

fn ascii_alnum(s: &str) -> bool {
    s.bytes().all(|b| b.is_ascii_alphanumeric())
}

#[inline]
pub(crate) fn read_cell(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    host: CellAddr,
    sheet: &SheetRef,
    cref: &CRef,
) -> Option<Option<f64>> {
    match read_any(wb, top, host, sheet, cref)? {
        Cv::Num(n) => Some(Some(n)),
        Cv::Blank => Some(None),
        Cv::Text(_) | Cv::Err(_) => None,
    }
}

pub(crate) fn cv_num(v: Cv<'_>) -> Option<Num> {
    match v {
        Cv::Num(x) => Some(Ok(x)),
        Cv::Blank => Some(Ok(0.0)),
        Cv::Err(e) => Some(Err(e)),
        Cv::Text(_) => None,
    }
}

pub(crate) fn read_any<'x>(
    wb: crate::host::BookRef<'x>,
    top: FormulaId,
    host: CellAddr,
    sheet: &SheetRef,
    cref: &CRef,
) -> Option<Cv<'x>> {
    let CRef::Cell { row, col } = cref else {
        return None;
    };
    let r = row.resolve(host.row, MAX_ROWS, false)?;
    let c = col.resolve(host.col, MAX_COLS, false)?;
    let sid = match sheet {
        SheetRef::Current | SheetRef::Own => host.sheet,
        SheetRef::Sheet(id) => *id,
        _ => return None,
    };
    read_at(wb, top, sid, r, c)
}

pub(crate) fn read_at<'x>(
    wb: crate::host::BookRef<'x>,
    top: FormulaId,
    sid: xlcalc_core::address::SheetId,
    r: u32,
    c: u32,
) -> Option<Cv<'x>> {
    let sh = wb.model.sheet(sid)?;
    let of = |v: &'x Value| match v {
        Value::Number(n) => Some(Cv::Num(*n)),
        Value::Blank => Some(Cv::Blank),
        Value::Text(t) => Some(Cv::Text(t)),

        Value::Error(e) if *e != XlError::CIRC => Some(Cv::Err(*e)),
        _ => None,
    };
    match sh.cells.get(r, c) {
        Some(Entry::Const(v)) => {
            let out = of(v)?;
            if sid.0 >= xlcalc_formula::formula::EXT_BASE && wb.model.ext_const_closed(sid) {
                return None;
            }
            Some(out)
        }
        Some(Entry::Formula(fid)) => {
            let p = wb.model.formula(*fid);
            let ph = wb.model.hot(*fid);
            if *fid == top
                || ph.dirty
                || ph.spill_src
                || p.spill.is_some()
                || p.array.is_some()
                || p.addr.row != r
                || p.addr.col != c
            {
                return None;
            }
            of(&p.value)
        }
        None => sh.spills.owner_of(r, c).is_none().then_some(Cv::Blank),
    }
}

fn ref_settled(
    wb: crate::host::BookRef<'_>,
    top: FormulaId,
    host: CellAddr,
    sheet: &SheetRef,
    cref: &CRef,
) -> bool {
    let CRef::Cell { row, col } = cref else {
        return false;
    };
    let (Some(r), Some(c)) = (
        row.resolve(host.row, MAX_ROWS, false),
        col.resolve(host.col, MAX_COLS, false),
    ) else {
        return false;
    };
    let sid = match sheet {
        SheetRef::Current | SheetRef::Own => host.sheet,
        SheetRef::Sheet(id) => *id,
        _ => return false,
    };
    let Some(sh) = wb.model.sheet(sid) else {
        return false;
    };
    match sh.cells.get(r, c) {
        Some(Entry::Const(_)) => true,
        Some(Entry::Formula(fid)) => {
            let p = wb.model.formula(*fid);
            let ph = wb.model.hot(*fid);
            !(*fid == top || ph.dirty || ph.spill_src || p.spill.is_some() || p.array.is_some())
        }
        None => sh.spills.owner_of(r, c).is_none(),
    }
}
