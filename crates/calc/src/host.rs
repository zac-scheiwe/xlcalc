use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_fnlib::types::Area;
use xlcalc_model::evaluated::Evaluated;
use xlcalc_model::workbook::FormulaId;
use xlcalc_model::workbook::HostNames;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ParamKind {
    Value,

    Reference,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Signature {
    pub params: Vec<ParamKind>,

    pub rest: ParamKind,

    pub volatile: bool,
}
impl Signature {
    pub fn kind(&self, index: usize) -> ParamKind {
        self.params.get(index).copied().unwrap_or(self.rest)
    }
}

#[derive(Clone, Debug)]
pub enum Arg {
    Missing,
    Value(Value),

    Ref(Vec<Area>),

    XRef(Vec<Area>),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RuntimeError;

pub trait FunctionHost: HostNames + Send + Sync {
    fn signature(&self, name: &str) -> Option<Signature>;

    fn macro_callable(&self, _name: &str) -> bool {
        true
    }

    fn refused_after_host_call(&self, _name: &str) -> bool {
        true
    }

    fn call(
        &self,
        name: &str,
        args: &[Arg],
        cx: &mut CallContext<'_>,
    ) -> Result<Value, RuntimeError>;
}

#[derive(Default)]
pub struct Unseen {
    on: std::sync::atomic::AtomicBool,
    areas: std::sync::Mutex<Vec<Area>>,

    late: std::sync::Mutex<Late>,

    late_done: std::sync::Mutex<rustc_hash::FxHashMap<FormulaId, u32>>,

    own: std::sync::Mutex<Option<CellAddr>>,
    own_on: std::sync::atomic::AtomicBool,
    read_own: std::sync::atomic::AtomicBool,
}

#[derive(Default)]
struct Late {
    pass: Vec<u32>,
    noted: Vec<FormulaId>,
}
impl Unseen {
    fn begin_own(&self, addr: CellAddr) {
        *self.own.lock().unwrap_or_else(|e| e.into_inner()) = Some(addr);
        self.read_own
            .store(false, std::sync::atomic::Ordering::Relaxed);
        self.own_on
            .store(true, std::sync::atomic::Ordering::Relaxed);
    }

    fn end_own(&self) -> bool {
        self.own_on
            .store(false, std::sync::atomic::Ordering::Relaxed);
        *self.own.lock().unwrap_or_else(|e| e.into_inner()) = None;
        self.read_own
            .swap(false, std::sync::atomic::Ordering::Relaxed)
    }

    pub fn hides_own(&self, addr: CellAddr) -> bool {
        if !self.own_on.load(std::sync::atomic::Ordering::Relaxed) {
            return false;
        }
        let own = *self.own.lock().unwrap_or_else(|e| e.into_inner()) == Some(addr);
        if own {
            self.read_own
                .store(true, std::sync::atomic::Ordering::Relaxed);
        }
        own
    }

    pub fn begin(&self, areas: Vec<Area>) {
        *self.areas.lock().unwrap_or_else(|e| e.into_inner()) = areas;
        self.on.store(true, std::sync::atomic::Ordering::Relaxed);
    }

    pub fn end(&self) {
        self.on.store(false, std::sync::atomic::Ordering::Relaxed);
        self.areas.lock().unwrap_or_else(|e| e.into_inner()).clear();
    }

    pub fn set_late(&self, fid: FormulaId, pass: u32) {
        let mut late = self.late.lock().unwrap_or_else(|e| e.into_inner());
        if late.pass.len() <= fid as usize {
            late.pass.resize(fid as usize + 1, u32::MAX);
        }
        late.pass[fid as usize] = pass;
        late.noted.push(fid);
    }

    pub fn is_late(&self, fid: FormulaId, pass: u32) -> bool {
        self.late
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .pass
            .get(fid as usize)
            == Some(&pass)
    }

    pub fn clear_late(&self) {
        self.late
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .noted
            .clear();
        self.late_done
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .clear();
    }

    pub fn deferred(&self, caller: FormulaId, pass: u32) {
        let mut done = self.late_done.lock().unwrap_or_else(|e| e.into_inner());
        done.insert(caller, pass);
    }

    fn late_in(
        &self,
        wb: crate::host::BookRef<'_>,
        caller: FormulaId,
        areas: &[Area],
        pass: u32,
    ) -> Option<FormulaId> {
        let mut done = self.late_done.lock().unwrap_or_else(|e| e.into_inner());
        if done.get(&caller) == Some(&pass) {
            return None;
        }
        let late = self.late.lock().unwrap_or_else(|e| e.into_inner());
        let g = late
            .noted
            .iter()
            .copied()
            .filter(|&g| late.pass[g as usize] == pass && g != caller)
            .filter(|&g| {
                let a = wb.model.formula(g).addr;
                areas
                    .iter()
                    .any(|r| r.sheet == a.sheet && r.rect.contains(a.row, a.col))
            })
            .min()?;
        done.insert(caller, pass);
        Some(g)
    }

    pub fn hides(&self, addr: CellAddr) -> bool {
        self.on.load(std::sync::atomic::Ordering::Relaxed)
            && self
                .areas
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .iter()
                .any(|a| a.sheet == addr.sheet && a.rect.contains(addr.row, addr.col))
    }
}

#[derive(Clone, Copy)]
pub struct BookRef<'a> {
    pub model: &'a xlcalc_model::workbook::Model,
    pub calc: &'a crate::workbook::Calc,
}

pub struct BookMut<'a> {
    pub model: &'a mut xlcalc_model::workbook::Model,
    pub calc: &'a mut crate::workbook::Calc,
}
impl BookMut<'_> {
    #[inline]
    pub fn book(&self) -> BookRef<'_> {
        BookRef {
            model: self.model,
            calc: self.calc,
        }
    }

    #[inline]
    pub fn reborrow(&mut self) -> BookMut<'_> {
        BookMut {
            model: self.model,
            calc: self.calc,
        }
    }
}
impl<'a> From<&'a BookMut<'_>> for BookRef<'a> {
    fn from(b: &'a BookMut<'_>) -> BookRef<'a> {
        b.book()
    }
}
impl<'a> From<&BookRef<'a>> for BookRef<'a> {
    fn from(b: &BookRef<'a>) -> BookRef<'a> {
        *b
    }
}

#[derive(Clone, Copy)]
pub struct ReadView<'a> {
    book: BookRef<'a>,
    caller: CellAddr,
}
impl<'a> ReadView<'a> {
    pub fn new(book: BookRef<'a>, caller: CellAddr) -> ReadView<'a> {
        ReadView { book, caller }
    }

    pub fn book(&self) -> BookRef<'a> {
        self.book
    }

    pub fn caller(&self) -> CellAddr {
        self.caller
    }

    pub fn value(&self, addr: CellAddr) -> Value {
        self.book.value(addr)
    }

    pub fn formula(&self, addr: CellAddr) -> Option<String> {
        self.book.formula_text(addr)
    }

    pub fn number_format(&self, addr: CellAddr) -> &'a str {
        self.book.model.number_format(addr)
    }
}

pub struct CallContext<'a> {
    view: ReadView<'a>,
    volatile: bool,
    result_ref: Option<Vec<Area>>,
    circular: bool,
    legacy: bool,
}
impl<'a> CallContext<'a> {
    pub fn new(view: ReadView<'a>, volatile: bool) -> CallContext<'a> {
        CallContext {
            view,
            volatile,
            result_ref: None,
            circular: false,
            legacy: false,
        }
    }

    pub fn legacy_form(&self) -> bool {
        self.legacy
    }

    pub fn set_result_ref(&mut self, areas: Vec<Area>) {
        self.result_ref = Some(areas).filter(|a| !a.is_empty());
    }

    pub fn set_circular(&mut self) {
        self.circular = true;
    }

    pub fn view(&self) -> ReadView<'a> {
        self.view
    }

    pub fn set_volatile(&mut self, volatile: bool) {
        self.volatile = volatile;
    }

    pub fn is_volatile(&self) -> bool {
        self.volatile
    }
}

pub trait RtdSource: Send + Sync {
    fn topic(&self, prog_id: &str, server: &str, topics: &[String]) -> Option<Value>;
}
impl<'a> crate::host::BookRef<'a> {
    pub fn function_host(&self) -> Option<&'a std::sync::Arc<dyn FunctionHost>> {
        self.calc.function_host.as_ref()
    }
}

const CALLS_HOST: u8 = 1;

const CALLS_HOST_REF: u8 = 2;

fn host_bits(
    host: &std::sync::Arc<dyn FunctionHost>,
    epoch: u16,
    formula: &xlcalc_formula::formula::Formula,
) -> u8 {
    let addr = std::sync::Arc::as_ptr(host).cast::<u8>() as usize as u64;
    let stamp = ((addr & ((1 << 48) - 1)) | (u64::from(epoch) << 48)) & !7;
    let bits = formula
        .dynamic
        .host_bits(stamp, || host_bits_walk(host.as_ref(), formula));
    debug_assert_eq!(
        bits,
        host_bits_walk(host.as_ref(), formula),
        "stale host-caller bits"
    );
    bits
}

fn host_bits_walk(host: &dyn FunctionHost, formula: &xlcalc_formula::formula::Formula) -> u8 {
    if !formula.has_named_call() {
        return 0;
    }
    let mut bits = 0;
    xlcalc_formula::formula::walk(&formula.root, &mut |n| {
        if let xlcalc_formula::formula::Node::NamedCall { key, .. } = n {
            if let Some(s) = host.signature(key) {
                bits |= CALLS_HOST;
                if s.rest == ParamKind::Reference || s.params.contains(&ParamKind::Reference) {
                    bits |= CALLS_HOST_REF;
                }
            }
        }
    });
    bits
}

pub fn calls_host(
    wb: crate::host::BookRef<'_>,
    formula: &xlcalc_formula::formula::Formula,
) -> bool {
    let Some(host) = wb.calc.function_host.as_ref() else {
        return false;
    };
    host_bits(host, wb.calc.host_epoch, formula) & CALLS_HOST != 0
}

pub fn calls_host_with_reference(
    wb: crate::host::BookRef<'_>,
    formula: &xlcalc_formula::formula::Formula,
) -> bool {
    let Some(host) = wb.calc.function_host.as_ref() else {
        return false;
    };
    host_bits(host, wb.calc.host_epoch, formula) & CALLS_HOST_REF != 0
}

fn covers(a: &Area, at: CellAddr) -> bool {
    a.sheet == at.sheet
        && (a.rect.r0..=a.rect.r1).contains(&at.row)
        && (a.rect.c0..=a.rect.c1).contains(&at.col)
}

fn computed_ref(n: &xlcalc_formula::formula::Node) -> bool {
    use xlcalc_formula::formula::Node;
    use xlcalc_parser::ast::BinOp;
    xlcalc_model::deep(|| match n {
        Node::Ws { node, .. } | Node::Paren(node) => computed_ref(node),
        Node::Binary(BinOp::Intersect, ..) => true,
        Node::Binary(BinOp::Range | BinOp::Union, l, r) => computed_ref(l) || computed_ref(r),
        Node::Func { id, args } => match crate::functions::def(*id).name {
            "INDEX" => true,
            "OFFSET" => args.first().is_some_and(computed_ref),
            "IF" | "CHOOSE" => args.iter().skip(1).any(computed_ref),
            _ => false,
        },
        _ => false,
    })
}

pub fn call(
    ctx: &mut crate::eval::EvalCtx,
    host: &dyn FunctionHost,
    sig: &Signature,
    key: &str,
    args: &[xlcalc_formula::formula::Node],
) -> xlcalc_fnlib::types::Operand {
    use crate::eval::{Interrupt, ReadMode};
    use xlcalc_core::XlError;
    use xlcalc_fnlib::types::{Operand, Reference};
    if ctx.parallel {
        ctx.observed.needs_serial = true;
        return Operand::err(XlError::VALUE);
    }
    let under_at = std::mem::take(&mut ctx.at_named);
    let mut vals = Vec::with_capacity(args.len());

    let mut waits: Option<FormulaId> = None;
    let mut unseen: Vec<Area> = Vec::new();

    let mut holds_own = false;

    let mut fails: Option<FormulaId> = None;
    let caller = ctx.wb.model.formula_at(ctx.host);
    for (i, a) in args.iter().enumerate() {
        let op = ctx.eval(a);
        ctx.record_operands(std::slice::from_ref(&op));
        let arg = match (sig.kind(i), op) {
            (_, Operand::Missing) => Arg::Missing,

            (ParamKind::Reference, Operand::Ref(r))
                if !matches!(r, Reference::Grid(_))
                    && r.areas().iter().any(|a| {
                        ctx.wb
                            .model
                            .ext_sheet_info(a.sheet)
                            .is_some_and(|(l, _)| !l.open)
                    }) =>
            {
                Arg::Value(ctx.deref(Operand::Ref(r)))
            }
            (ParamKind::Reference, Operand::Ref(r)) if !matches!(r, Reference::Grid(_)) => {
                let clear = !ctx.interrupted();

                let me = ctx.host;
                for area in r.areas() {
                    let (r0, c0) = (area.rect.r0, area.rect.c0);
                    let own = (area.sheet == me.sheet).then_some((me.row, me.col));
                    if own.is_some_and(|(row, col)| area.rect.contains(row, col)) {
                        holds_own = true;
                    }
                    ctx.visit_area_where(
                        area,
                        |dr, dc| Some((r0 + dr, c0 + dc)) != own,
                        |_, _, _| true,
                    );
                }
                if let Some(Interrupt::Pending(g)) = ctx.interrupt {
                    if clear && Some(g) != caller && ctx.read_mode() == ReadMode::Calc {
                        ctx.interrupt = None;
                        if waits.is_none() {
                            waits = Some(if ctx.wb.model.settings.multi_threaded {
                                g
                            } else if ctx.walk {
                                let first = crate::walk::first_in_areas(ctx.wb, caller, r.areas());
                                ctx.walk_target = first.or(ctx.walk_target);
                                g
                            } else {
                                crate::calc::first_dirty_in_areas(ctx.wb, caller, g, r.areas())
                            });
                        }

                        if let Some(c) = caller {
                            ctx.wb.calc.state.unseen.deferred(c, ctx.wb.calc.state.pass);
                        }
                        unseen.extend(r.areas().iter().copied());
                    }
                } else if let Some(Interrupt::Cycle(g)) = ctx.interrupt {
                    if clear && ctx.walk && Some(g) != caller && ctx.read_mode() == ReadMode::Calc {
                        ctx.interrupt = None;
                        fails.get_or_insert(g);
                        unseen.extend(r.areas().iter().copied());
                    }
                }
                if !ctx.interrupted() && ctx.read_mode() == ReadMode::Calc && waits.is_none() {
                    let late = caller
                        .filter(|_| ctx.wb.model.settings.multi_threaded)
                        .and_then(|c| {
                            let pass = ctx.wb.calc.state.pass;
                            ctx.wb.calc.state.unseen.late_in(ctx.wb, c, r.areas(), pass)
                        });
                    if let Some(g) = late {
                        waits = Some(g);
                        unseen.extend(r.areas().iter().copied());
                    }
                }
                if computed_ref(a) {
                    Arg::XRef(r.areas().to_vec())
                } else {
                    Arg::Ref(r.areas().to_vec())
                }
            }
            (_, op) => {
                let v = ctx.deref(op);
                if v.contains_circ() {
                    ctx.circ_used();
                }
                Arg::Value(v)
            }
        };
        vals.push(arg);
    }
    if ctx.interrupted() {
        return Operand::err(XlError::CALC);
    }
    let mut cx = CallContext::new(ReadView::new(ctx.wb, ctx.host), sig.volatile);
    cx.legacy = under_at && !ctx.in_array_block();
    if waits.is_some_and(|g| {
        ctx.wb.calc.state.no_empty_call && !ctx.wb.calc.state.moved_now.contains(&g)
    }) {
        ctx.interrupt = waits.map(Interrupt::Pending);
        return Operand::err(XlError::CALC);
    }

    let own = holds_own
        && ctx.walk
        && caller.is_some()
        && ctx.read_mode() == ReadMode::Calc
        && !ctx.in_array_block();
    if own {
        ctx.wb.calc.state.unseen.begin_own(ctx.host);
    }
    let out = if unseen.is_empty() {
        host.call(key, &vals, &mut cx)
    } else {
        ctx.wb.calc.state.unseen.begin(unseen);
        let out = host.call(key, &vals, &mut cx);
        ctx.wb.calc.state.unseen.end();
        out
    };
    if own && ctx.wb.calc.state.unseen.end_own() {
        cx.set_circular();
    }
    if let (Some(g), None) = (fails, waits) {
        ctx.interrupt = Some(Interrupt::Cycle(g));
        return Operand::err(XlError::CALC);
    }
    let volatile = ctx.observed.host_volatile.unwrap_or(false) || cx.is_volatile();
    ctx.observed.host_volatile = Some(volatile);
    if let Some(g) = waits {
        ctx.interrupt = Some(Interrupt::Pending(g));
        return Operand::err(XlError::CALC);
    }
    if cx.circular
        || cx
            .result_ref
            .as_ref()
            .is_some_and(|a| a.iter().any(|a| covers(a, ctx.host)))
    {
        if let (Some(c), None) = (caller, ctx.interrupt) {
            ctx.interrupt = Some(Interrupt::Cycle(c));
        }
        return Operand::err(XlError::CALC);
    }
    match out {
        Ok(_) if cx.result_ref.is_some() => {
            let mut areas = cx.result_ref.take().unwrap_or_default();
            Operand::Ref(if areas.len() == 1 {
                Reference::Area(areas.remove(0))
            } else {
                Reference::Multi(areas.into())
            })
        }
        Ok(v) => Operand::Val(v),
        Err(RuntimeError) => Operand::err(XlError::VALUE),
    }
}
impl crate::host::BookRef<'_> {
    pub fn evaluate_text(&self, text: &str, host: CellAddr) -> Evaluated {
        use crate::eval::EvalCtx;
        use xlcalc_core::XlError;
        use xlcalc_fnlib::types::Reference;
        let bad = || xlcalc_model::evaluated::Evaluated::Value(Value::Error(XlError::VALUE));
        let body = text.strip_prefix('=').unwrap_or(text);
        if body.trim().is_empty() || text.chars().count() > 255 {
            return bad();
        }

        let up = body.trim().to_ascii_uppercase();
        let full_rc = up.split(':').any(|part| {
            part.strip_prefix('R').is_some_and(|r| {
                r.split_once('C').is_some_and(|(a, b)| {
                    !a.is_empty()
                        && !b.is_empty()
                        && a.bytes().all(|c| c.is_ascii_digit())
                        && b.bytes().all(|c| c.is_ascii_digit())
                })
            })
        });
        if full_rc || up.contains("R[") || up.contains("C[") {
            return bad();
        }
        let Ok((mut f, _)) = self
            .model
            .compile_normalized(body, host, self.compile_env())
        else {
            let t = body.trim_start();
            if t.starts_with('[')
                && t.split_once(']')
                    .is_some_and(|(_, r)| r.starts_with(|c: char| c.is_alphabetic() || c == '$'))
            {
                return xlcalc_model::evaluated::Evaluated::Value(Value::Error(XlError::NAME));
            }
            return bad();
        };
        poison_indirect(&mut f.root, true);

        if let Some(h) = self.calc.function_host.as_deref() {
            use xlcalc_formula::formula::Node;
            let mut calls: Vec<(*const Node, &str)> = Vec::new();
            xlcalc_formula::formula::walk(&f.root, &mut |n| {
                if let Node::NamedCall { key, .. } = n {
                    if h.signature(key).is_some() {
                        calls.push((n as *const Node, key));
                    }
                }
            });
            for (k, (node, key)) in calls.iter().enumerate() {
                if !h.refused_after_host_call(key) {
                    continue;
                }
                let enclosing = calls[..k]
                    .iter()
                    .filter(|(outer, _)| {
                        let mut inside = false;

                        if let Node::NamedCall { args, .. } = unsafe { &**outer } {
                            for a in args {
                                xlcalc_formula::formula::walk(a, &mut |m| {
                                    inside |= std::ptr::eq(m, *node);
                                });
                            }
                        }
                        inside
                    })
                    .count();
                if k > enclosing {
                    return xlcalc_model::evaluated::Evaluated::Value(Value::Error(XlError::NAME));
                }
            }
        }
        let mut ctx = EvalCtx::with_mode(*self, host, crate::eval::ReadMode::Stale);
        ctx.outside_formula = true;
        let op = ctx.eval(&f.root);
        if ctx.interrupted() && !matches!(op, xlcalc_fnlib::types::Operand::Ref(_)) {
            return bad();
        }
        match op {
            xlcalc_fnlib::types::Operand::Ref(Reference::Area(a)) => {
                xlcalc_model::evaluated::Evaluated::Ref(vec![a])
            }
            xlcalc_fnlib::types::Operand::Ref(Reference::Multi(m)) => {
                xlcalc_model::evaluated::Evaluated::Ref(m.to_vec())
            }
            op => xlcalc_model::evaluated::Evaluated::Value(ctx.deref(op)),
        }
    }

    pub fn dot_notation_range(&self, text: &str, host: CellAddr) -> Option<Vec<Area>> {
        use crate::eval::EvalCtx;
        use xlcalc_fnlib::types::{Operand, Reference};
        use xlcalc_formula::formula::Node;
        let body = text.strip_prefix('=').unwrap_or(text);
        let (f, _) = self
            .model
            .compile_normalized(body, host, self.compile_env())
            .ok()?;
        let field = xlcalc_formula::meta::lookup(xlcalc_formula::meta::FIELD_FN)?;
        let mut node = &f.root;
        let mut fields = 0;
        while let Node::Func { id, args } = node {
            if *id != field {
                break;
            }
            node = args.first()?;
            fields += 1;
        }
        if fields == 0 || !matches!(node, Node::Ref(..)) {
            return None;
        }
        let mut ctx = EvalCtx::with_mode(*self, host, crate::eval::ReadMode::Stale);
        match ctx.eval(node) {
            Operand::Ref(Reference::Area(a)) => Some(vec![a]),
            Operand::Ref(Reference::Multi(m)) => Some(m.to_vec()),
            _ => None,
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn call_function_in(
        &self,
        at: CellAddr,
        name: &str,
        args: &[Arg],
        locale: &xlcalc_core::locale::Locale,
    ) -> Option<Evaluated> {
        use crate::eval::{EvalCtx, ReadMode};
        use xlcalc_fnlib::types::{Operand, Reference};
        use xlcalc_formula::formula::{CRef, Node, Rc, SheetRef};
        use xlcalc_parser::ast::{BinOp, UnaryOp};
        let id = xlcalc_formula::meta::lookup(&name.to_uppercase())?;
        let def = crate::functions::def(id);
        if args.len() < usize::from(def.min_args) || args.len() > usize::from(def.max_args) {
            return Some(xlcalc_model::evaluated::Evaluated::Value(Value::Error(
                xlcalc_core::XlError::VALUE,
            )));
        }
        let abs = |v: u32| Rc {
            v: v as i32,
            abs: true,
        };
        let area_node = |area: &Area| {
            let r = area.rect;
            let cref = if r.is_cell() {
                CRef::Cell {
                    row: abs(r.r0),
                    col: abs(r.c0),
                }
            } else {
                CRef::Area {
                    r0: abs(r.r0),
                    c0: abs(r.c0),
                    r1: abs(r.r1),
                    c1: abs(r.c1),
                }
            };
            Node::Ref(SheetRef::Sheet(area.sheet), cref)
        };
        let mut nodes: Vec<Node> = args
            .iter()
            .map(|a| match a {
                Arg::Missing => Node::Missing,
                Arg::Value(v) => Node::Lit(v.clone()),
                Arg::Ref(areas) | Arg::XRef(areas) => {
                    let union = areas
                        .iter()
                        .map(area_node)
                        .reduce(|a, b| Node::Binary(BinOp::Union, Box::new(a), Box::new(b)));
                    match union {
                        Some(u) if areas.len() > 1 => Node::Paren(Box::new(u)),
                        Some(one) => one,
                        None => Node::Lit(Value::Error(xlcalc_core::XlError::REF)),
                    }
                }
            })
            .collect();

        let root = match (def.name, nodes.len()) {
            ("SINGLE", 1) => Node::Unary(UnaryOp::Implicit, Box::new(nodes.remove(0))),
            _ => Node::Func { id, args: nodes },
        };
        let mut ctx = EvalCtx::with_mode(self, at, ReadMode::Stale);
        ctx.locale = locale;
        ctx.outside_formula = true;

        let op = ctx.call_from_outside(&root);
        let areas = match &op {
            Operand::Ref(Reference::Area(a)) => Some(vec![*a]),
            Operand::Ref(Reference::Multi(m)) => Some(m.to_vec()),
            _ => None,
        };
        Some(match areas {
            Some(areas) if xlcalc_formula::meta::returns_ref(def.name) => {
                xlcalc_model::evaluated::Evaluated::Ref(areas)
            }
            _ => xlcalc_model::evaluated::Evaluated::Value(crate::eval::finalize_keeping_nil(
                ctx.convert_back(op),
            )),
        })
    }
}
impl crate::host::BookRef<'_> {
    pub fn call_function(&self, at: CellAddr, name: &str, args: &[Arg]) -> Option<Value> {
        use crate::eval::{EvalCtx, ReadMode};
        use xlcalc_fnlib::types::{Operand, Reference};
        Some(
            match self.call_function_in(at, name, args, &self.model.locale)? {
                xlcalc_model::evaluated::Evaluated::Value(v) => v,
                xlcalc_model::evaluated::Evaluated::Ref(areas) => {
                    let mut ctx = EvalCtx::with_mode(self, at, ReadMode::Stale);
                    let r = match areas.as_slice() {
                        [a] => Reference::Area(*a),
                        _ => Reference::Multi(areas.into()),
                    };
                    crate::eval::finalize_keeping_nil(ctx.deref(Operand::Ref(r)))
                }
            },
        )
    }
}

fn poison_indirect(node: &mut xlcalc_formula::formula::Node, keep: bool) {
    use xlcalc_formula::formula::Node;
    use xlcalc_parser::ast::BinOp;
    let fid = |n: &str| xlcalc_formula::meta::lookup(n);
    match node {
        Node::Func { id, args } => {
            let (indirect, if_, choose, index, offset) = (
                fid("INDIRECT"),
                fid("IF"),
                fid("CHOOSE"),
                fid("INDEX"),
                fid("OFFSET"),
            );
            let me = Some(*id);
            if me == indirect {
                if !keep {
                    *node = Node::Lit(Value::Error(xlcalc_core::XlError::REF));
                    return;
                }
                for a in args.iter_mut() {
                    poison_indirect(a, true);
                }
                return;
            }
            for (i, a) in args.iter_mut().enumerate() {
                let pass = keep
                    && ((me == if_ || me == choose) && i > 0
                        || (me == index || me == offset) && i == 0);
                poison_indirect(a, pass);
            }
        }
        Node::NamedCall { args, .. } => args.iter_mut().for_each(|a| poison_indirect(a, false)),
        Node::Call { callee, args } => {
            poison_indirect(callee, false);
            args.iter_mut().for_each(|a| poison_indirect(a, false));
        }
        Node::Unary(_, x) | Node::Percent(x) | Node::Spill(x) => poison_indirect(x, false),
        Node::Paren(x) => poison_indirect(x, keep),
        Node::Ws { node, .. } => poison_indirect(node, keep),
        Node::Binary(op, a, b) => {
            let pass = keep && matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union);
            poison_indirect(a, pass);
            poison_indirect(b, pass);
        }
        Node::Let { values, body, .. } => {
            values.iter_mut().for_each(|v| poison_indirect(v, keep));
            poison_indirect(body, keep);
        }
        _ => {}
    }
}
