use super::EvalCtx;
use crate::functions::{self, FnDef, Imp};
use xlcalc_core::{Array, Value, XlError};
use xlcalc_fnlib::types::{Operand, Reference};
use xlcalc_formula::formula::Node;
use xlcalc_formula::meta::{fl, FuncId, ParamClass};
use xlcalc_parser::ast::UnaryOp;

pub fn call_builtin(ctx: &mut EvalCtx, id: FuncId, args: &[Node]) -> Operand {
    let def = functions::def(id);
    let live = ctx.circ_live;
    ctx.eval_depth += 1;

    let chain = ctx.vchain;
    if matches!(def.imp, Imp::Lazy(_)) {
        ctx.vchain = false;
    }

    let lo = args.as_ptr() as usize;
    ctx.frames.push(super::ArgFrame {
        lo,
        hi: lo + std::mem::size_of_val(args),
        ftab: xlcalc_formula::formula::classes::ftab_of(id),
    });
    let out = call_builtin_inner(ctx, def, args);
    ctx.frames.pop();
    ctx.vchain = chain;
    ctx.eval_depth -= 1;
    if ctx.has_placeholders() {
        track_circ(ctx, def, live, &out);
    }
    out
}

fn eval_arg(ctx: &mut EvalCtx, def: &FnDef, i: usize, a: &Node) -> Operand {
    let slot = def.slot(i);
    let flags = def.flags();

    let value = slot.value_arg;
    let saved = ctx.vchain;

    ctx.vchain = saved && (value || flags & fl::N != 0);
    let v = ctx.eval(a);
    ctx.vchain = saved;

    if saved && flags & fl::IS_FN != 0 && ctx.in_array_block() {
        if let Operand::Ref(Reference::Grid(g)) = &v {
            let g = g.clone();
            let (mut rows, mut cols) = (g.rows, g.cols);
            if ctx.eval_depth == 1 {
                if let Some((br, bc)) = ctx
                    .wb
                    .model
                    .formula_at(ctx.host)
                    .and_then(|f| ctx.wb.model.formula(f).array)
                {
                    rows = rows.max(br);
                    cols = cols.max(bc);
                }
            }
            if ctx.shape_too_big(rows, cols) {
                return Operand::err(XlError::NUM);
            }
            let mut data = Vec::with_capacity((rows * cols) as usize);
            for r in 0..rows {
                for c in 0..cols {
                    data.push(match g.broadcast_get(r, c) {
                        Operand::Ref(Reference::Area(a)) if a.rect.is_cell() => {
                            ctx.cell_value(a.sheet, a.rect.r0, a.rect.c0)
                        }
                        Operand::Ref(_) => Value::Error(XlError::VALUE),
                        o => ctx.deref(o),
                    });
                }
            }
            return Operand::Val(Array::new(rows, cols, data).into_value());
        }
    }

    if flags & fl::TYPE != 0 && ctx.xlm_vars.is_some() {
        match &v {
            Operand::Ref(r) if r.single().is_some_and(|x| !x.rect.is_cell()) => {
                return super::refs::implicit_intersection(ctx, v);
            }
            Operand::Val(Value::Array(arr)) if matches!(a.unwrap_ws(), Node::Name { .. }) => {
                return Operand::Val(arr.data.first().cloned().unwrap_or(Value::Blank));
            }
            _ => {}
        }
    }

    if value && ctx.xlm_vars.is_some() {
        if let Operand::Ref(r) = &v {
            if r.single().is_some_and(|x| !x.rect.is_cell()) {
                return super::refs::implicit_intersection(ctx, v);
            }
        }
    }

    if value && slot.mask & 0x40 == 0 {
        ctx.cse_value_grid(v)
    } else {
        v
    }
}

const SELECTING: &[&str] = &[
    "INDEX",
    "ROWS",
    "COLUMNS",
    "TAKE",
    "DROP",
    "TRANSPOSE",
    "EXPAND",
    "SORT",
    "SORTBY",
    "IF",
    "IFS",
    "CHOOSE",
    "SWITCH",
    "LET",
];

fn track_circ(ctx: &mut EvalCtx, def: &FnDef, live: u32, out: &Operand) {
    let kept = match out {
        Operand::Val(v) => v.contains_circ(),
        _ => false,
    };
    let consumed = ctx.circ_live > live || ctx.circ_args;
    let lazy = ctx.circ_lifted
        || SELECTING.contains(&def.name)
        || matches!(def.name, "IFERROR" | "IFNA" | "MATCH" | "BYROW" | "BYCOL");
    ctx.circ_args = false;
    ctx.circ_lifted = false;
    let early_error = matches!(out, Operand::Val(Value::Error(e)) if *e != XlError::CIRC);
    if consumed && !lazy && !early_error {
        ctx.circ_used();
    }
    ctx.circ_live = live + kept as u32;
}

pub fn hands_on(node: &Node) -> bool {
    match node {
        Node::Paren(x) | Node::Unary(UnaryOp::Plus, x) => hands_on(x),
        Node::Ws { node, .. } => hands_on(node),
        Node::Func { id, .. } => matches!(
            functions::def(*id).name,
            "IF" | "CHOOSE" | "IFERROR" | "IFNA"
        ),
        Node::Let { .. } | Node::Local { .. } => true,
        _ => false,
    }
}

pub fn lifted_branch(ctx: &mut EvalCtx, o: Operand) -> Value {
    if span_op(&o) {
        Value::Error(XlError::VALUE)
    } else {
        ctx.deref(o)
    }
}

fn call_builtin_inner(ctx: &mut EvalCtx, def: &'static FnDef, args: &[Node]) -> Operand {
    match def.imp {
        Imp::Lazy(f) => {
            let out = f(ctx, args);

            if span_op(&out)
                && !(ctx.consumed_by_ref && !matches!(def.name, "IFS" | "SWITCH"))
                && ctx.at_call != Some(ctx.eval_depth)
            {
                return Operand::err(XlError::VALUE);
            }
            out
        }
        Imp::Scalar(_) | Imp::HScalar(_) => {
            let mut ops = Ops::new();
            for (i, a) in args.iter().enumerate() {
                let saved_ref =
                    std::mem::replace(&mut ctx.consumed_by_ref, def.slot(i).consumes_span);
                let v = eval_arg(ctx, def, i, a);
                ctx.consumed_by_ref = saved_ref;
                ops.push(v);
            }
            if ctx.interrupted() {
                return Operand::err(XlError::CALC);
            }
            ctx.record_operands(&ops);
            note_circ_args(ctx, &ops);
            if let Some(e) = span_operands(def, &mut ops) {
                return Operand::err(e);
            }
            let direct = !takes_lift_branch(def, &ops);
            if refuses_lift(ctx, def, !direct) {
                return Operand::err(XlError::CALC);
            }
            let out = call_lifted_sv(ctx, def, &mut ops, &mut |ctx, ops| {
                if long_text(ctx, def, ops) {
                    return Operand::err(XlError::VALUE);
                }

                let vals: smallvec::SmallVec<[Value; 4]> = ops
                    .iter_mut()
                    .map(|o| match o {
                        Operand::Val(v) => std::mem::replace(v, Value::Blank),
                        _ => Value::Blank,
                    })
                    .collect();
                Operand::Val(match def.imp {
                    Imp::Scalar(f) => f(ctx, &vals),
                    Imp::HScalar(f) => f(ctx, &vals),
                    _ => unreachable!(),
                })
            });
            reduce_at_return(ctx, direct, out)
        }
        Imp::Args(_) | Imp::HArgs(_) => {
            if def.flags() & fl::GHOST != 0 {
                if let Some(r) = ghost_ref_call(ctx, def.name, args) {
                    return r;
                }
            }
            let mut ops = Ops::new();
            for (i, a) in args.iter().enumerate() {
                let named = ctx.is_name_node(a);
                let saved_ref =
                    std::mem::replace(&mut ctx.consumed_by_ref, def.slot(i).consumes_span);
                let mut v = eval_arg(ctx, def, i, a);
                ctx.consumed_by_ref = saved_ref;
                if let Some(g) = ghost_arg(ctx, def, i, a) {
                    v = g;
                }

                if named
                    && !ctx.array_entry()
                    && !ctx.in_lambda
                    && matches!(def.name, "N" | "AREAS" | "ROW" | "COLUMN")
                    && matches!(&v, Operand::Val(Value::Array(a)) if a.data.len() > 1)
                {
                    v = Operand::err(XlError::VALUE);
                }
                ops.push(v);
            }
            if ctx.interrupted() {
                return Operand::err(XlError::CALC);
            }
            ctx.record_operands(&ops);
            if let Some(r) = lifted_arg(ctx, def, args, &ops) {
                return r;
            }
            let direct = !takes_lift_branch(def, &ops);
            if refuses_lift(ctx, def, !direct) {
                return Operand::err(XlError::CALC);
            }
            let out = args_tail(ctx, def, ops);
            reduce_at_return(ctx, direct, out)
        }
    }
}

fn takes_lift_branch(def: &FnDef, ops: &[Operand]) -> bool {
    lift_shape(def, ops).is_some()
}

fn lift_shape(def: &FnDef, ops: &[Operand]) -> Option<(u32, u32)> {
    if !ops.iter().any(|o| match o {
        Operand::Val(Value::Array(_)) | Operand::Ref(Reference::Grid(_)) => true,
        Operand::Ref(Reference::Area(a)) => !a.rect.is_cell(),
        _ => false,
    }) {
        return None;
    }
    let f = functions::cls_of(def).ftab;
    ops.iter()
        .enumerate()
        .filter_map(|(i, o)| {
            let mask = xlcalc_formula::formula::classes::arg_mask(f, i);
            match o {
                Operand::Val(Value::Array(a)) if mask & 0x40 == 0 => Some((a.rows, a.cols)),

                Operand::Ref(Reference::Grid(g)) if mask & 0x40 == 0 => Some((g.rows, g.cols)),
                Operand::Ref(Reference::Area(a)) if !a.rect.is_cell() && mask & 0x48 == 0 => {
                    Some((a.rect.rows(), a.rect.cols()))
                }
                _ => None,
            }
        })
        .reduce(|a, b| (a.0.max(b.0), a.1.max(b.1)))
}

fn refuses_lift(ctx: &mut EvalCtx, def: &FnDef, lifts: bool) -> bool {
    let refuses = lifts
        && (ctx.node_cls == xlcalc_formula::formula::classes::Class::Ref || def.name == "ISERR")
        && !ctx.in_lambda
        && ctx.host_block().is_some()
        && ctx.block_element().is_none();
    ctx.by_member |= refuses;
    refuses
}

fn reduce_at_return(ctx: &mut EvalCtx, direct: bool, out: Operand) -> Operand {
    let at = ctx.block_element().unwrap_or((0, 0));
    let array = match &out {
        Operand::Val(Value::Array(a)) => !a.data.is_empty(),
        Operand::Ref(Reference::Grid(_)) => ctx.block_element().is_some(),
        _ => false,
    };

    if array
        && direct
        && ctx.node_cls == xlcalc_formula::formula::classes::Class::Val
        && ctx.host_formula().is_some()
    {
        super::element_of(out, at)
    } else {
        out
    }
}

fn lifted_arg(
    ctx: &mut EvalCtx,
    def: &'static FnDef,
    args: &[Node],
    ops: &[Operand],
) -> Option<Operand> {
    if def.flags() & fl::N == 0 || ctx.array_entry() || ctx.in_lambda {
        return None;
    }
    let Some(Node::Func { id, .. }) = args.first() else {
        return None;
    };
    let multi = xlcalc_formula::formula::classes::ftab_of(*id)
        .is_some_and(|f| f.ifunc != 0x261 && f.flags & 0x60648 != 0);
    if !multi {
        return None;
    }
    let one = |v: &Value| match v {
        Value::Number(n) => Value::Number(*n),
        Value::Bool(b) => Value::Number(f64::from(u8::from(*b))),
        Value::Error(e) => Value::Error(*e),
        Value::Lambda(_) => Value::Error(XlError::VALUE),
        _ => Value::Number(0.0),
    };
    let out = match ops.first()? {
        Operand::Val(Value::Array(a)) => {
            Array::new(a.rows, a.cols, a.data.iter().map(one).collect()).into_value()
        }
        _ => return None,
    };
    Some(Operand::Val(out))
}

pub fn args_tail(ctx: &mut EvalCtx, def: &'static FnDef, mut ops: Ops) -> Operand {
    note_circ_args(ctx, &ops);

    let full = ctx.wb.calc.options.full_arg_scans;
    let mut k = op_kinds(&ops, full);
    let tail = def.tail();

    let flags = def.flags();
    if flags & fl::SUBTOTAL != 0 && k & K_ERROR != 0 {
        if let Some(Operand::Val(Value::Error(e))) = ops
            .iter()
            .skip(1)
            .find(|o| matches!(o, Operand::Val(Value::Error(_))))
        {
            let e = *e;
            let one = |ctx: &EvalCtx, v: &Value| match ctx.to_number(v) {
                Ok(_) => Value::Error(e),
                Err(x) => Value::Error(x),
            };
            let f0 = match &ops[0] {
                Operand::Ref(_) => ctx.deref(ops[0].clone()),
                Operand::Val(v) => v.clone(),
                Operand::Missing => Value::Blank,
            };
            return Operand::Val(match &f0 {
                Value::Array(a) => {
                    let data = a.data.iter().map(|v| one(ctx, v)).collect();
                    Array::new(a.rows, a.cols, data).into_value()
                }
                v => one(ctx, v),
            });
        }
    }
    if k & K_SPAN != 0 {
        if let Some(e) = span_operands(def, &mut ops) {
            return Operand::err(e);
        }
        k = op_kinds(&ops, full);
    }
    if k & K_GRID != 0 {
        if let Some(r) = grid_args(ctx, def.name, &mut ops) {
            return r;
        }
        k = op_kinds(&ops, full);
    }

    if tail.array_slot && k & (K_ERROR | K_MISSING | K_BLANK | K_REF) != 0 {
        if let Some(e) = array_slot_scan(ctx, def, &ops) {
            return Operand::err(e);
        }
    }
    if k & K_UNION != 0 {
        if let Some(e) = union_reject(def.name, &ops) {
            return Operand::err(e);
        }
    }
    if k & K_EXT != 0 {
        if let Some(e) = closed_reject(ctx, def.name, &ops) {
            return Operand::err(e);
        }
    }
    if flags & fl::LAMBDA_ARR != 0 {
        if let Some(r) = lambda_array_arg(ctx, def.name, &ops) {
            return r;
        }
    }
    if flags & fl::LAM_BLANK != 0 && lam_blank_reject(def.name, &ops) {
        return Operand::err(XlError::NA);
    }
    if k & K_BLANK != 0 && blank_value_reject(def, &ops) {
        return match lift_shape(def, &ops) {
            Some((r, c)) => {
                Operand::Val(Array::filled(r, c, Value::Error(XlError::VALUE)).into_value())
            }
            None => Operand::err(XlError::VALUE),
        };
    }
    if k & K_BLANK != 0 {
        coerce_nil(def, &mut ops);
    }
    let plain = flags & fl::PLAIN_EMPTY != 0 && k & K_REF != 0;

    let long = k & (K_LONG | K_REF | K_ARRAY) != 0;
    let out = call_lifted_sv(ctx, def, &mut ops, &mut |ctx, ops| {
        if tail.lead || full {
            if let Some(e) = lead_error(ctx, def, ops) {
                return Operand::err(e);
            }
        }
        if long && long_text(ctx, def, ops) {
            return Operand::err(XlError::VALUE);
        }
        match def.imp {
            Imp::Args(f) => f(ctx, ops),
            Imp::HArgs(f) => f(ctx, ops),
            _ => unreachable!(),
        }
    });
    match out {
        Operand::Val(v) if plain => Operand::Val(v.plain_empty()),
        out => out,
    }
}

fn long_text(ctx: &mut EvalCtx, def: &FnDef, ops: &[Operand]) -> bool {
    if !ops.iter().any(|o| match o {
        Operand::Val(Value::Text(t)) => t.len() > 255,
        Operand::Ref(_) => true,
        _ => false,
    }) {
        return false;
    }
    let long = |t: &str| xlcalc_core::text::utf16_len(t) > 255;
    let cached = def.tail().long;
    for (i, op) in ops.iter().enumerate() {
        if matches!(op, Operand::Val(Value::Error(_))) {
            return false;
        }
        if !matches!(op, Operand::Val(Value::Text(_)) | Operand::Ref(_)) {
            continue;
        }
        let bits = match cached {
            Some(c) if i < c.len() => c[i],
            _ => long_slot(def, functions::cls_of(def), i, ops.len()),
        };
        let hit = match op {
            Operand::Val(Value::Text(t)) => bits & LONG_TEXT != 0 && long(t),
            Operand::Ref(_) if bits & LONG_REF == 0 => false,
            Operand::Ref(r) => match r.single() {
                Some(a) if a.rect.is_cell() => matches!(
                    ctx.cell_value(a.sheet, a.rect.r0, a.rect.c0),
                    Value::Text(t) if long(&t)
                ),
                _ => false,
            },
            _ => false,
        };
        if hit {
            return true;
        }
    }
    false
}

const LONG_TEXT: u8 = 1;

const LONG_REF: u8 = 2;

pub(crate) fn long_slot(
    def: &FnDef,
    cls: xlcalc_formula::meta::FnCls,
    i: usize,
    argc: usize,
) -> u8 {
    let Some(mask) = cls
        .flags
        .map(|e| xlcalc_formula::legacy_classes::mask_in(e, i, argc))
    else {
        return 0;
    };
    let body_args = match def.name {
        "VALUE" | "SEARCH" | "SEARCHB" | "ASC" | "DBCS" | "REPT" => 1,
        "TEXT" | "DAYS" => 2,
        _ => 0,
    };
    let text_ok = xlcalc_formula::formula::classes::takes_long_text(cls.ftab);
    let body_checked = i < body_args;
    let rejects = body_checked || (mask & 0x40 == 0 && !(mask & 2 != 0 && text_ok));
    if !rejects {
        0
    } else if mask & 8 != 0 && !body_checked {
        LONG_TEXT
    } else {
        LONG_TEXT | LONG_REF
    }
}

const K_SPAN: u16 = 1;

const K_GRID: u16 = 2;

const K_ARRAY: u16 = 4;

const K_UNION: u16 = 8;

const K_REF: u16 = 0x10;

const K_EXT: u16 = 0x20;

const K_BLANK: u16 = 0x40;

const K_MISSING: u16 = 0x80;

const K_ERROR: u16 = 0x100;

const K_LONG: u16 = 0x200;

fn op_kinds(ops: &[Operand], full: bool) -> u16 {
    if full {
        return u16::MAX;
    }
    let ext = |a: &xlcalc_fnlib::types::Area| a.sheet.0 >= xlcalc_formula::formula::EXT_BASE;
    let mut k = 0;
    for o in ops {
        k |= match o {
            Operand::Val(Value::Array(_)) => K_ARRAY,
            Operand::Val(Value::Blank) => K_BLANK,
            Operand::Val(Value::Error(_)) => K_ERROR,
            Operand::Val(Value::Text(t)) if t.len() > 255 => K_LONG,
            Operand::Val(_) => 0,
            Operand::Missing => K_MISSING,
            Operand::Ref(r) => {
                K_REF
                    | match r {
                        Reference::Area(_) => 0,
                        Reference::Multi(v) if v.len() == 1 => 0,
                        Reference::Multi(_) => K_UNION,
                        Reference::Span(_) => K_SPAN,
                        Reference::Grid(_) => K_GRID,
                    }
                    | if r.areas().iter().any(ext) { K_EXT } else { 0 }
            }
        };
    }
    k
}

fn lambda_array_arg(ctx: &mut EvalCtx, name: &str, ops: &[Operand]) -> Option<Operand> {
    let arr_at = match name {
        "BYROW" | "BYCOL" | "MAP" => 0,
        "REDUCE" | "SCAN" => 1,
        _ => return None,
    };
    if matches!(ops.get(arr_at), Some(Operand::Missing)) {
        return Some(Operand::err(XlError::VALUE));
    }
    if name == "MAP"
        && ops.len() >= 2
        && ops.last().is_some_and(|l| match l {
            Operand::Val(Value::Array(_)) => true,
            Operand::Ref(r) => matches!(r.single(), Some(a) if !a.rect.is_cell()),
            _ => false,
        })
    {
        return Some(Operand::err(XlError::VALUE));
    }
    let last = ops.last()?;
    let multi = match last {
        Operand::Val(Value::Array(_)) => true,
        Operand::Ref(r) => matches!(r.single(), Some(a) if !a.rect.is_cell()),
        _ => false,
    };
    if !multi || ops.len() < 2 {
        return None;
    }
    let Value::Array(a) = ctx.deref(last.clone()) else {
        return None;
    };
    let data = a
        .data
        .iter()
        .map(|v| match v {
            Value::Error(e) => Value::Error(*e),
            _ => Value::Error(XlError::VALUE),
        })
        .collect();
    Some(Operand::Val(Array::new(a.rows, a.cols, data).into_value()))
}

fn ghost_ref_call(ctx: &mut EvalCtx, name: &str, args: &[Node]) -> Option<Operand> {
    let at = if name == "CELL" { 1 } else { 0 };

    if name == "ISREF" && args.first().is_some_and(ghost_ref_node) {
        return Some(Operand::Val(Value::Bool(true)));
    }
    let Some(Node::Ref(xlcalc_formula::formula::SheetRef::Missing(_), cref)) = args.get(at) else {
        return None;
    };
    let rect = super::refs::resolve_rect(cref, ctx.host, ctx.wrap)?;
    let v = match name {
        "ROW" | "COLUMN" => {
            let row = name == "ROW";
            let (lo, n) = if row {
                (rect.r0, rect.rows())
            } else {
                (rect.c0, rect.cols())
            };
            if n == 1 {
                Value::Number(lo as f64 + 1.0)
            } else {
                let data = (0..n)
                    .map(|i| Value::Number((lo + i) as f64 + 1.0))
                    .collect();
                let (r, c) = if row { (n, 1) } else { (1, n) };
                Array::new(r, c, data).into_value()
            }
        }
        "ROWS" => Value::Number(rect.rows() as f64),
        "COLUMNS" => Value::Number(rect.cols() as f64),
        "AREAS" => Value::Number(1.0),
        "OFFSET" => Value::Error(XlError::VALUE),
        "CELL" => Value::Error(XlError::NA),
        _ => return None,
    };
    Some(Operand::Val(v))
}

fn ghost_arg(ctx: &mut EvalCtx, def: &FnDef, i: usize, a: &Node) -> Option<Operand> {
    let Node::Ref(xlcalc_formula::formula::SheetRef::Missing(name), cref) = a.unwrap_ws() else {
        return None;
    };
    if name.starts_with('\u{3}')
        || xlcalc_formula::formula::classes::arg_mask(functions::cls_of(def).ftab, i) & 0x8 == 0
    {
        return None;
    }
    let rect = super::refs::resolve_rect(cref, ctx.host, ctx.wrap)?;
    Some(Operand::Ref(Reference::Area(xlcalc_fnlib::types::Area {
        sheet: super::refs::GHOST_SHEET,
        rect,
    })))
}

fn ghost_ref_node(n: &Node) -> bool {
    match n.unwrap_ws() {
        Node::Ref(xlcalc_formula::formula::SheetRef::Missing(_), _) => true,
        Node::Binary(xlcalc_parser::ast::BinOp::Range, a, b) => {
            ghost_ref_node(a) && ghost_ref_node(b)
        }
        Node::Paren(x) => ghost_ref_node(x),
        Node::Func { id, args } => match crate::functions::def(*id).name {
            "INDEX" => args.first().is_some_and(ghost_ref_node),
            "IF" => args.get(1).is_some_and(ghost_ref_node),
            "CHOOSE" => args.get(1).is_some_and(ghost_ref_node),
            _ => false,
        },
        _ => false,
    }
}

fn span_op(op: &Operand) -> bool {
    matches!(op, Operand::Ref(r) if r.is_span())
}

fn span_operands(def: &FnDef, ops: &mut [Operand]) -> Option<XlError> {
    if !ops.iter().any(span_op) {
        return None;
    }
    let f = functions::cls_of(def).ftab;
    let mut first = None;
    for (i, op) in ops.iter_mut().enumerate() {
        let mask = xlcalc_formula::formula::classes::arg_mask(f, i);
        if span_op(op) {
            if mask & 0x8 == 0 {
                *op = Operand::err(XlError::REF);
            } else if !xlcalc_formula::formula::classes::takes_span(f) {
                *op = Operand::err(XlError::VALUE);
            }
        }
        if mask & 0x10 == 0 {
            if let Operand::Val(Value::Error(e)) = op {
                first.get_or_insert(*e);
            }
        }
    }
    first.filter(|_| !takes_lift_branch(def, ops))
}

fn grid_top_left(ctx: &mut EvalCtx, g: &xlcalc_fnlib::types::RefGrid) -> Value {
    let data = g
        .items
        .iter()
        .map(|i| match i {
            Ok(a) => ctx.cell_value(a.sheet, a.rect.r0, a.rect.c0),
            Err(e) => Value::Error(*e),
        })
        .collect();
    Array::new(g.rows, g.cols, data).into_value()
}

fn grid_args(ctx: &mut EvalCtx, name: &str, ops: &mut [Operand]) -> Option<Operand> {
    let is_grid = |o: &Operand| matches!(o, Operand::Ref(Reference::Grid(_)));
    if !ops.iter().any(is_grid) {
        return None;
    }
    for o in ops.iter_mut() {
        if let Operand::Ref(Reference::Grid(g)) = o {
            if g.all_errors() {
                *o = Operand::Val(Value::Array(g.value_array()));
            }
        }
    }
    let at = |ops: &[Operand], idx: &[usize]| idx.iter().any(|&i| ops.get(i).is_some_and(is_grid));
    let any = ops.iter().any(is_grid);
    let e = match name {
        "AND" | "OR" | "XOR" | "MEDIAN" | "MODE" | "MODE.SNGL" | "MODE.MULT" if any => {
            match ops.iter().find_map(|o| match o {
                Operand::Val(Value::Error(e)) => Some(*e),
                _ => None,
            }) {
                Some(e) => e,
                None => XlError::NA,
            }
        }

        "LARGE" | "SMALL" | "PERCENTILE" | "PERCENTILE.INC" | "PERCENTILE.EXC" | "QUARTILE"
        | "QUARTILE.INC" | "QUARTILE.EXC"
            if at(ops, &[0]) =>
        {
            let k = match ops.get(1) {
                Some(o @ Operand::Ref(_)) => ctx.deref(o.clone()),
                Some(Operand::Val(v)) => v.clone(),
                _ => Value::Blank,
            };
            if let Value::Array(a) = k {
                return Some(Operand::Val(
                    Array::new(
                        a.rows,
                        a.cols,
                        vec![Value::Error(XlError::NA); a.data.len()],
                    )
                    .into_value(),
                ));
            }
            XlError::NA
        }
        "CONCAT" | "MMULT" if any => XlError::VALUE,
        "TEXTJOIN" if ops.iter().skip(2).any(is_grid) => XlError::VALUE,
        "ARRAYTOTEXT" if at(ops, &[0]) => XlError::CALC,
        "CORREL" if any => XlError::NUM,

        "MATCH" | "XMATCH" | "XLOOKUP" | "LOOKUP" | "VLOOKUP" | "HLOOKUP" => {
            for (i, o) in ops.iter_mut().enumerate() {
                if (name, i) == ("XLOOKUP", 2) {
                    continue;
                }
                if let Operand::Ref(Reference::Grid(g)) = o {
                    *o = Operand::Val(Value::Array(g.value_array()));
                }
            }
            return None;
        }
        "FREQUENCY" | "N" | "T" | "MAP" | "SCAN" | "REDUCE" => {
            let idx: Vec<usize> = match name {
                "FREQUENCY" | "N" | "T" => vec![0],
                "SCAN" | "REDUCE" => vec![1],
                _ => (0..ops.len().saturating_sub(1)).collect(),
            };
            for i in idx {
                let Some(Operand::Ref(Reference::Grid(g))) = ops.get(i) else {
                    continue;
                };
                let g = g.clone();
                if !matches!(name, "FREQUENCY" | "N" | "T")
                    && g.items
                        .iter()
                        .any(|a| matches!(a, Ok(a) if !a.rect.is_cell()))
                {
                    return Some(Operand::err(XlError::CALC));
                }
                ops[i] = Operand::Val(grid_top_left(ctx, &g));
            }
            return None;
        }
        _ => return None,
    };
    Some(Operand::err(e))
}

fn index_keeps_refs(ctx: &EvalCtx) -> bool {
    ctx.node_cls == xlcalc_formula::formula::classes::Class::Ref && !ctx.dynamic_host()
}

fn is_union(op: &Operand) -> bool {
    matches!(op, Operand::Ref(r @ Reference::Multi(_)) if r.single().is_none())
}

fn array_slot_scan(ctx: &mut EvalCtx, def: &FnDef, ops: &[Operand]) -> Option<XlError> {
    let ftab = functions::cls_of(def).ftab?;
    if !ftab.masks.iter().any(|m| m & 0x40 != 0) {
        return None;
    }

    let scalar_slot_arg = |i: usize, op: &Operand| {
        let m = xlcalc_formula::formula::classes::arg_mask(Some(ftab), i);

        (m & 0x40 == 0 || m & 0x7 != 0)
            && match op {
                Operand::Val(Value::Array(_) | Value::Text(_)) => true,
                Operand::Ref(r) => !is_union(op) && r.single().is_none_or(|a| !a.rect.is_cell()),
                _ => false,
            }
    };
    if ops.iter().enumerate().any(|(i, op)| scalar_slot_arg(i, op)) {
        return None;
    }
    for (i, op) in ops.iter().enumerate() {
        let mask = xlcalc_formula::formula::classes::arg_mask(Some(ftab), i);

        if mask & 0x10 != 0 {
            continue;
        }
        if let Operand::Val(Value::Error(e)) = op {
            return Some(*e);
        }

        if matches!(op, Operand::Missing) && mask & 0x197 == 0
            || matches!(op, Operand::Val(Value::Blank)) && mask & 0x117 == 0
        {
            return Some(XlError::VALUE);
        }

        if mask & 0x8 != 0 {
            continue;
        }
        match op {
            _ if is_union(op) => return Some(XlError::VALUE),
            Operand::Ref(r) => {
                if let Some(area) = r.single().filter(|a| a.rect.is_cell()) {
                    let area = *area;
                    match ctx.area_array(&area) {
                        Value::Error(e) => return Some(e),
                        Value::Blank if mask & 0x117 == 0 => return Some(XlError::VALUE),

                        Value::Text(t)
                            if mask & 0x3 == 0x1
                                && ctx.to_number(&Value::Text(t.clone())).is_err() =>
                        {
                            return Some(XlError::VALUE);
                        }
                        _ => {}
                    }
                }
            }
            _ => {}
        }
    }
    None
}

fn union_reject(name: &str, ops: &[Operand]) -> Option<XlError> {
    let any = ops.iter().any(is_union);
    if !any {
        return None;
    }
    match name {
        "CONCAT" | "TEXTJOIN" | "GCD" | "LCM" | "MULTINOMIAL" | "SERIESSUM" | "IMSUM"
        | "IMPRODUCT" => Some(XlError::VALUE),

        "CHOOSEROWS" | "CHOOSECOLS"
            if ops[1..]
                .iter()
                .any(|o| is_union(o) || matches!(o, Operand::Val(Value::Text(_)))) =>
        {
            Some(XlError::VALUE)
        }

        "FILTER" if !ops[..2].iter().any(is_union) => None,
        "CHOOSEROWS" | "CHOOSECOLS" | "FILTER" => Some(XlError::REF),

        "TREND" | "GROWTH" => Some(if ops.iter().take(3).any(is_union) {
            XlError::REF
        } else {
            XlError::VALUE
        }),
        "LINEST" | "LOGEST" => Some(if ops.iter().take(2).any(is_union) {
            XlError::REF
        } else {
            XlError::VALUE
        }),
        _ => None,
    }
}

fn coerce_nil(def: &FnDef, ops: &mut [Operand]) {
    let f = functions::cls_of(def).ftab;
    for (i, o) in ops.iter_mut().enumerate() {
        if !matches!(o, Operand::Val(Value::Blank)) {
            continue;
        }
        let mask = xlcalc_formula::formula::classes::arg_mask(f, i);
        if mask & 0x100 != 0 {
            continue;
        }
        if mask & 1 != 0 {
            *o = Operand::Val(Value::Number(0.0));
        } else if mask & 2 != 0 {
            *o = Operand::Val(Value::Text("".into()));
        } else if mask & 4 != 0 {
            *o = Operand::Val(Value::Bool(false));
        }
    }
}

fn blank_value_reject(def: &FnDef, ops: &[Operand]) -> bool {
    let f = functions::cls_of(def).ftab;
    ops.iter().enumerate().any(|(i, o)| {
        matches!(o, Operand::Val(Value::Blank))
            && (xlcalc_formula::formula::classes::arg_mask(f, i) & 0x117 == 0
                || (def.name == "TEXTSPLIT" && i == 0))
    })
}

fn lam_blank_reject(name: &str, ops: &[Operand]) -> bool {
    let flagged = || {
        ops.iter()
            .any(|o| matches!(o, Operand::Val(Value::Array(a)) if a.lam_blank))
    };
    match name {
        "SUM" | "MIN" | "MAX" | "AVERAGE" | "PRODUCT" | "LARGE" | "SMALL" | "MEDIAN" | "STDEV"
        | "STDEV.S" | "STDEV.P" | "STDEVP" | "VAR" | "VAR.S" | "VAR.P" | "VARP" | "SUMSQ"
        | "MODE" | "MODE.SNGL" | "GEOMEAN" | "HARMEAN" | "DEVSQ" | "AVEDEV" | "KURT" | "SKEW"
        | "MINA" | "MAXA" | "AVERAGEA" | "XOR" => flagged(),
        "AND" | "OR" => {
            let want = name == "OR";
            for o in ops {
                let items: &[Value] = match o {
                    Operand::Val(Value::Array(a)) => &a.data,
                    Operand::Val(v) => std::slice::from_ref(v),
                    _ => continue,
                };
                let lam = matches!(o, Operand::Val(Value::Array(a)) if a.lam_blank);
                for v in items {
                    match v {
                        Value::Blank if lam => return true,
                        Value::Number(n) if (*n != 0.0) == want => return false,
                        Value::Bool(b) if *b == want => return false,
                        Value::Error(_) => return false,
                        _ => {}
                    }
                }
            }
            false
        }
        _ => false,
    }
}

fn note_circ_args(ctx: &mut EvalCtx, ops: &[Operand]) {
    if ctx.has_placeholders() {
        ctx.circ_args = ops
            .iter()
            .any(|o| matches!(o, Operand::Val(v) if v.contains_circ()));
    }
}

fn blank_as_zero(v: Value) -> Value {
    match v {
        Value::Blank => Value::Number(0.0),
        Value::Array(a) if a.data.iter().any(|e| matches!(e, Value::Blank)) => {
            let data = a
                .data
                .iter()
                .map(|e| match e {
                    Value::Blank => Value::Number(0.0),
                    e => e.clone(),
                })
                .collect();
            Array::new(a.rows, a.cols, data).into_value()
        }
        v => v,
    }
}

pub fn call_lifted(
    ctx: &mut EvalCtx,
    def: &FnDef,
    ops: Vec<Operand>,
    body: &mut dyn FnMut(&mut EvalCtx, &[Operand]) -> Operand,
) -> Operand {
    call_lifted_sv(ctx, def, &mut Ops::from_vec(ops), &mut |ctx, ops| {
        body(ctx, ops)
    })
}

pub type Ops = smallvec::SmallVec<[Operand; 4]>;

fn call_lifted_sv(
    ctx: &mut EvalCtx,
    def: &FnDef,
    ops: &mut [Operand],
    body: &mut dyn FnMut(&mut EvalCtx, &mut [Operand]) -> Operand,
) -> Operand {
    let mut shape: Option<(u32, u32)> = None;
    let mut lifted: Vec<usize> = Vec::new();
    for (i, slot) in ops.iter_mut().enumerate() {
        let info = def.slot(i);
        let class = info.class;
        if class == ParamClass::Reference {
            if let Operand::Val(Value::Array(a)) = &*slot {
                let (r, c) = shape.unwrap_or((1, 1));
                shape = Some((r.max(a.rows), c.max(a.cols)));
                lifted.push(i);
            }

            if let Operand::Ref(Reference::Grid(g)) = &*slot {
                let (r, c) = shape.unwrap_or((1, 1));
                shape = Some((r.max(g.rows), c.max(g.cols)));
                lifted.push(i);
            }
            continue;
        }
        if class != ParamClass::Value {
            continue;
        }

        match &*slot {
            Operand::Missing => continue,
            Operand::Val(Value::Array(_) | Value::Blank) | Operand::Ref(_) => {}
            Operand::Val(_) => continue,
        }
        let op = std::mem::replace(slot, Operand::Missing);
        let v = ctx.deref(op);
        let v = if info.letter_b { blank_as_zero(v) } else { v };
        if let Value::Array(a) = &v {
            let (r, c) = shape.unwrap_or((1, 1));
            shape = Some((r.max(a.rows), c.max(a.cols)));
            lifted.push(i);
        }
        *slot = Operand::Val(v);
    }
    if ctx.interrupted() {
        return Operand::err(XlError::CALC);
    }
    let Some((rows, cols)) = shape else {
        return body(ctx, ops);
    };

    if matches!(def.name, "RANK" | "RANK.EQ" | "RANK.AVG")
        && lifted == [1]
        && matches!(&ops[1], Operand::Val(Value::Array(a)) if a.scalar_slice)
    {
        return Operand::Val(Array::filled(1, 1, Value::Error(XlError::VALUE)).into_value());
    }

    if def.name == "INDEX" && index_keeps_refs(ctx) && cse_block(ctx).is_none() {
        for &i in &lifted {
            ops[i] = match &ops[i] {
                Operand::Val(Value::Array(a)) => Operand::Val(a.broadcast_get(0, 0)),
                Operand::Ref(Reference::Grid(g)) => g.broadcast_get(0, 0),
                o => o.clone(),
            };
        }
        return body(ctx, ops);
    }
    let circ = ctx.has_placeholders()
        && lifted
            .iter()
            .any(|&i| matches!(&ops[i], Operand::Val(v) if v.contains_circ()));
    ctx.circ_lifted |= circ;
    if ctx.shape_too_big(rows, cols) {
        return Operand::err(XlError::NUM);
    }
    let mut data = Vec::with_capacity(rows as usize * cols as usize);
    let mut picked: Vec<Result<xlcalc_fnlib::types::Area, XlError>> = Vec::new();
    let mut picked_all = true;
    let mut elem = Ops::from(&*ops);
    for r in 0..rows {
        for c in 0..cols {
            for &i in &lifted {
                match &ops[i] {
                    Operand::Val(Value::Array(a)) => elem[i] = Operand::Val(a.broadcast_get(r, c)),
                    Operand::Ref(Reference::Grid(g)) => elem[i] = g.broadcast_get(r, c),
                    _ => {}
                }
            }
            if circ
                && lifted
                    .iter()
                    .any(|&i| matches!(&elem[i], Operand::Val(Value::Error(XlError::CIRC))))
            {
                data.push(Value::Error(XlError::CIRC));
                continue;
            }

            if def.name == "MAKEARRAY" {
                for &i in &lifted {
                    if let Operand::Val(Value::Number(n)) = elem[i] {
                        if n.fract() == 0.0 && (1.0..4294967295.0).contains(&n) {
                            elem[i] = Operand::Val(Value::Number(1.0));
                        }
                    }
                }
            }
            let out = body(ctx, &mut elem.clone());

            if (def.name == "INDEX" && (cse_block(ctx).is_some() || index_keeps_refs(ctx)))
                || (def.name == "OFFSET"
                    && matches!(ops.first(), Some(Operand::Ref(Reference::Grid(_)))))
            {
                match &out {
                    Operand::Ref(Reference::Area(a)) => picked.push(Ok(*a)),
                    Operand::Val(Value::Error(e)) => picked.push(Err(*e)),
                    _ => picked_all = false,
                }
            }

            if def.name == "INDEX"
                && matches!(out, Operand::Ref(_))
                && matches!(ops.first(), Some(Operand::Ref(Reference::Grid(_))))
            {
                data.push(Value::Error(XlError::VALUE));
                continue;
            }
            let mut v = match ctx.deref_marked(out) {
                Value::Array(a) => a.data[0].clone(),
                other => other,
            };

            if matches!(&v, Value::Text(t) if t.is_empty())
                && lifted
                    .iter()
                    .any(|&i| matches!(&elem[i], Operand::Val(e) if e.is_cell_empty()))
            {
                v = Value::Text(xlcalc_core::cell_empty());
            }
            data.push(v);
            if ctx.interrupted() {
                return Operand::err(XlError::CALC);
            }
        }
    }
    if picked_all && picked.len() == data.len() && picked.len() > 1 {
        let mut g = xlcalc_fnlib::types::RefGrid::new(rows, cols, picked);
        g.by_index = true;
        return Operand::Ref(Reference::Grid(std::sync::Arc::new(g)));
    }
    Operand::Val(Array::new(rows, cols, data).into_value())
}

fn cse_block(ctx: &EvalCtx) -> Option<(u32, u32)> {
    ctx.host_formula()
        .and_then(|f| ctx.wb.model.formula(f).array)
}

fn lead_error(ctx: &EvalCtx, def: &FnDef, ops: &[Operand]) -> Option<XlError> {
    if !def.params.bytes().any(|b| matches!(b, b'E' | b'X' | b'M')) {
        return None;
    }
    for (i, op) in ops.iter().enumerate() {
        let letter = def.param_letter(i);
        if !matches!(letter, b'E' | b'X' | b'M') {
            continue;
        }
        match op {
            Operand::Val(Value::Error(e)) => return Some(*e),
            Operand::Missing if letter == b'M' => return Some(XlError::VALUE),
            Operand::Val(v @ Value::Text(_)) if letter == b'X' && ctx.to_number(v).is_err() => {
                return Some(XlError::VALUE)
            }
            _ => {}
        }
    }
    None
}

fn closed_reject(ctx: &EvalCtx, name: &str, ops: &[Operand]) -> Option<XlError> {
    let closed = |o: &Operand| match o {
        Operand::Ref(r) => r.areas().iter().any(|a| ctx.wb.model.ext_closed(a.sheet)),
        _ => false,
    };
    if !ops.iter().any(closed) {
        return None;
    }
    match name {
        "SUMIF" | "COUNTIF" | "SUMIFS" | "COUNTIFS" | "AVERAGEIF" | "AVERAGEIFS" | "MAXIFS"
        | "MINIFS" | "OFFSET" | "DGET" | "DSUM" | "DCOUNT" | "DCOUNTA" | "DAVERAGE" | "DMAX"
        | "DMIN" | "DPRODUCT" | "DSTDEV" | "DSTDEVP" | "DVAR" | "DVARP" => Some(XlError::VALUE),
        "CELL" | "ISFORMULA" | "FORMULATEXT" | "SHEET" => Some(XlError::NA),
        _ => None,
    }
}
