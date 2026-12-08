pub mod call;
pub mod fdyn;
pub mod lambda;
pub mod lit;
pub mod ops;
pub mod refs;

use std::sync::Arc;

use smallvec::SmallVec;

use crate::host::BookRef;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::{Array, Value, XlError, MAX_TEXT_LEN};
use xlcalc_fnlib::coerce::{self, ParseEnv};
use xlcalc_fnlib::types::Area;
use xlcalc_fnlib::types::Operand;
use xlcalc_fnlib::types::RefGrid;
use xlcalc_formula::formula::classes;
use xlcalc_formula::formula::Node;
use xlcalc_model::workbook::{Entry, FormulaId};
use xlcalc_parser::ast::{BinOp, UnaryOp};

#[derive(Clone, Copy)]
pub struct ArgFrame {
    pub lo: usize,
    pub hi: usize,
    pub ftab: Option<&'static xlcalc_legacy_tables::legacy_ftab::Ftab>,
}

fn ptgclass_kind(node: &Node) -> classes::Kind {
    match node {
        Node::Func { id, .. } => classes::Kind::Call(classes::ftab_of(*id)),
        Node::Unary(UnaryOp::Implicit, _) => classes::Kind::Call(classes::ftab_of_name("SINGLE")),
        Node::Spill(_) => classes::Kind::Call(classes::ftab_of_name("ANCHORARRAY")),
        Node::NamedCall { .. } | Node::Call { .. } => classes::Kind::Call(classes::ftab_call()),
        Node::Let { .. } => classes::Kind::Call(classes::ftab_of_name("LET")),
        Node::Name { .. }
        | Node::Ref(..)
        | Node::StructRef { .. }
        | Node::DeadRef(_)
        | Node::Unsupported { .. } => classes::Kind::RefToken { array_const: false },
        Node::Lit(Value::Array(_)) => classes::Kind::RefToken { array_const: true },
        _ => classes::Kind::Other,
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Interrupt {
    Pending(FormulaId),

    Cycle(FormulaId),
}

pub const MAX_CALL_DEPTH: u32 = 1024;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReadMode {
    Calc,

    Stale,

    Iterative,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Observed {
    pub read_dirty: bool,

    pub read_own: bool,

    pub abandoned: bool,

    pub partial: bool,

    pub active_cse: Option<FormulaId>,

    pub read_spill: bool,

    pub spill_masked: bool,

    pub host_volatile: Option<bool>,

    pub needs_serial: bool,
}

#[derive(Clone, Copy)]
pub struct CtxSeed<'a> {
    wb: BookRef<'a>,
    locale: &'a xlcalc_core::locale::Locale,
    host: CellAddr,
    own: Option<FormulaId>,
    mode: ReadMode,
}

impl<'a> CtxSeed<'a> {
    pub fn ctx(&self) -> EvalCtx<'a> {
        let mut c = EvalCtx::with_mode_at(self.wb, self.host, self.mode, None);
        c.locale = self.locale;
        c.own = self.own;
        c
    }
}

pub struct EvalCtx<'a> {
    pub wb: BookRef<'a>,

    pub locale: &'a xlcalc_core::locale::Locale,
    pub host: CellAddr,

    mode: ReadMode,

    pub env: Vec<Operand>,
    pub interrupt: Option<Interrupt>,

    pub observed: Observed,

    pub draw: std::cell::Cell<Option<(u64, u32)>>,

    pub wrap: bool,
    pub depth: u32,

    defer_cycles: bool,

    circ_fid: Option<FormulaId>,

    pend_fid: Option<FormulaId>,

    pub circ_live: u32,

    pub circ_args: bool,

    pub lambda_name_abort: bool,

    pub allow_partial: bool,

    pub forced_partial: bool,

    pub in_evaluate: bool,

    pub outside_formula: bool,

    pub xlm_entry: bool,

    pub xlm_vars: Option<std::sync::Arc<crate::xlm::XlmVars>>,

    pub xlm_cells: Option<std::sync::Arc<crate::xlm::XlmCells>>,

    pub circ_sources: Vec<FormulaId>,

    pub circ_lifted: bool,

    pub own: Option<FormulaId>,

    pub name_scope: Option<Option<xlcalc_core::address::SheetId>>,

    pub node_cls: classes::Class,

    pub node_mask: u32,

    pub slot: Option<u32>,

    pub name_tables: Vec<(usize, std::sync::Arc<classes::ClassTable>)>,

    pub frames: smallvec::SmallVec<[ArgFrame; 4]>,

    pub name_key: Option<xlcalc_core::Text>,

    pub in_lambda: bool,

    pub let_names: Vec<(u32, xlcalc_core::Text, Node)>,

    pub frame_root: Option<(usize, classes::Class)>,

    pub consumed_by_ref: bool,

    member: Option<(u32, u32)>,

    pub by_member: bool,

    pub eval_depth: u32,

    pub at_call: Option<u32>,

    pub at_named: bool,

    pub vchain: bool,

    pub parallel: bool,

    pub formats: Option<crate::functions::textfmt::FormatCache>,

    pub walk: bool,

    pub walk_target: Option<crate::walk::Node>,

    pub walk_pend: Option<crate::walk::Node>,

    pub record: Option<crate::walk::Recorded>,

    walk_first_pull: Option<bool>,

    host_info: std::cell::RefCell<HostInfo>,

    base: Option<(CellAddr, FormulaId)>,

    facts: std::cell::OnceCell<HostFacts>,

    facts_table: std::cell::OnceCell<Arc<classes::ClassTable>>,

    pub tally: crate::calc_state::EvalTally,
}

struct HostInfo {
    host: CellAddr,

    fid: Option<Option<FormulaId>>,

    array: Option<Option<(u32, u32)>>,

    dynamic: Option<bool>,

    entry: Option<bool>,

    tables: [Option<Option<Arc<classes::ClassTable>>>; 2],
}

struct HostFacts {
    array: Option<(u32, u32)>,

    dynamic: bool,

    entry: bool,
}

impl HostInfo {
    fn new(host: CellAddr, fid: Option<FormulaId>) -> HostInfo {
        HostInfo {
            host,
            fid: fid.map(Some),
            array: None,
            dynamic: None,
            entry: None,
            tables: [None, None],
        }
    }
}

impl<'a> EvalCtx<'a> {
    pub fn new(wb: impl Into<BookRef<'a>>, host: CellAddr) -> EvalCtx<'a> {
        EvalCtx::with_mode(wb, host, ReadMode::Calc)
    }

    pub fn with_mode(wb: impl Into<BookRef<'a>>, host: CellAddr, mode: ReadMode) -> EvalCtx<'a> {
        EvalCtx::with_mode_at(wb, host, mode, None)
    }

    pub fn random(&self) -> f64 {
        match self.draw.get() {
            Some((base, used)) => {
                self.draw.set(Some((base, used + 1)));
                crate::workbook::splitmix(
                    base.wrapping_add(crate::volpre::GAMMA.wrapping_mul(used as u64 + 1)),
                )
            }
            None => self.wb.random(),
        }
    }

    pub fn for_formula(wb: impl Into<BookRef<'a>>, host: CellAddr, fid: FormulaId) -> EvalCtx<'a> {
        EvalCtx::with_mode_at(wb, host, ReadMode::Calc, Some(fid))
    }

    pub fn seed(&self) -> CtxSeed<'a> {
        CtxSeed {
            wb: self.wb,
            locale: self.locale,
            host: self.host,
            own: self.own,
            mode: self.mode,
        }
    }

    fn with_mode_at(
        wb: impl Into<BookRef<'a>>,
        host: CellAddr,
        mode: ReadMode,
        fid: Option<FormulaId>,
    ) -> EvalCtx<'a> {
        let wb = wb.into();
        EvalCtx {
            wb,
            locale: &wb.model.locale,
            host,
            mode,
            env: Vec::new(),
            interrupt: None,
            observed: Observed::default(),
            draw: std::cell::Cell::new(None),
            wrap: false,
            xlm_vars: None,
            xlm_cells: None,
            depth: 0,
            defer_cycles: false,
            circ_fid: None,
            pend_fid: None,
            circ_live: 0,
            circ_args: false,
            lambda_name_abort: false,
            allow_partial: false,
            forced_partial: false,
            in_evaluate: false,
            outside_formula: false,
            xlm_entry: false,
            circ_sources: Vec::new(),
            circ_lifted: false,
            own: None,
            name_scope: None,
            node_cls: classes::Class::Val,
            node_mask: classes::MASK_OPERATOR,
            slot: None,
            name_tables: Vec::new(),
            frames: smallvec::SmallVec::new(),
            name_key: None,
            in_lambda: false,
            let_names: Vec::new(),
            frame_root: None,
            consumed_by_ref: false,
            eval_depth: 0,
            at_call: None,
            at_named: false,
            vchain: true,
            member: None,
            by_member: false,
            parallel: false,
            formats: None,
            walk: false,
            walk_target: None,
            walk_pend: None,
            record: None,
            walk_first_pull: None,
            host_info: std::cell::RefCell::new(HostInfo::new(host, fid)),
            base: fid.map(|f| (host, f)),
            facts: std::cell::OnceCell::new(),
            facts_table: std::cell::OnceCell::new(),
            tally: Default::default(),
        }
    }

    fn with_host_info<R>(&self, f: impl FnOnce(&mut HostInfo) -> R) -> R {
        let mut h = self.host_info.borrow_mut();
        if h.host != self.host {
            *h = HostInfo::new(self.host, None);
        }
        f(&mut h)
    }

    #[inline]
    fn facts(&self) -> Option<&HostFacts> {
        let (at, fid) = self.base?;
        if at != self.host {
            return None;
        }
        Some(self.facts.get_or_init(|| {
            debug_assert_eq!(self.wb.model.formula_at(at), Some(fid));
            let array = self.wb.model.formula(fid).array;
            let dynamic = fdyn::cached_of(self.wb, fid, at);
            HostFacts {
                array,
                dynamic,
                entry: array.is_some() || dynamic,
            }
        }))
    }

    fn host_fid(&self) -> Option<FormulaId> {
        if let Some((at, fid)) = self.base {
            if at == self.host {
                return Some(fid);
            }
        }
        self.with_host_info(|h| {
            *h.fid
                .get_or_insert_with(|| self.wb.model.formula_at(self.host))
        })
    }

    fn host_classes(&self, array_entry: bool) -> Option<Arc<classes::ClassTable>> {
        let i = usize::from(array_entry);
        if let Some(t) = self.with_host_info(|h| h.tables[i].clone()) {
            return t;
        }
        let t = self
            .host_fid()
            .map(|fid| fdyn::stored_classes(self.wb, fid, array_entry));
        self.with_host_info(|h| h.tables[i] = Some(t.clone()));
        t
    }

    fn host_class_of(&self, key: usize, array_entry: bool) -> Option<classes::Class> {
        if self.facts().is_some_and(|f| f.entry == array_entry) {
            let fid = self.base.map(|(_, fid)| fid)?;
            return self
                .facts_table
                .get_or_init(|| fdyn::stored_classes(self.wb, fid, array_entry))
                .get(&key)
                .copied();
        }
        {
            let h = self.host_info.borrow();
            if h.host == self.host {
                if let Some(t) = &h.tables[usize::from(array_entry)] {
                    return t.as_ref().and_then(|t| t.get(&key).copied());
                }
            }
        }
        self.host_classes(array_entry)
            .and_then(|t| t.get(&key).copied())
    }

    pub fn let_name(&self, slot: u32, name: &str) -> Option<&Node> {
        self.let_names
            .iter()
            .rev()
            .find(|(s, n, _)| *s == slot && n.eq_ignore_ascii_case(name))
            .map(|(_, _, node)| node)
    }

    pub fn is_name_node(&self, node: &Node) -> bool {
        match node {
            Node::Name { .. } => true,
            Node::Local { slot, name } => self.let_name(*slot, name).is_some(),
            _ => false,
        }
    }

    pub fn too_big(&mut self, cells: f64) -> bool {
        if cells > xlcalc_model::workbook::ABANDON_CELLS as f64 {
            self.observed.abandoned = true;
        }
        self.observed.abandoned
    }

    pub fn shape_too_big(&mut self, rows: u32, cols: u32) -> bool {
        if refs::value_block_fails(u64::from(rows) * u64::from(cols)) {
            self.observed.abandoned = true;
        }
        self.observed.abandoned
    }

    #[inline]
    pub fn has_placeholders(&self) -> bool {
        self.circ_fid.is_some() || self.pend_fid.is_some()
    }

    pub fn circ_used(&mut self) {
        if self.interrupt.is_none() {
            self.interrupt = match (self.pend_fid, self.circ_fid) {
                (Some(f), _) => Some(Interrupt::Pending(f)),
                (None, Some(f)) => Some(Interrupt::Cycle(f)),
                (None, None) => None,
            };
        }
    }

    #[inline]
    pub fn defers_cycles(&self) -> bool {
        self.defer_cycles
    }

    #[inline]
    pub fn record_operands(&mut self, ops: &[Operand]) {
        if let Some(rec) = self.record.as_mut() {
            for o in ops {
                if let Operand::Ref(r) = o {
                    rec.add(r.areas());
                }
            }
        }
    }

    pub fn interrupted(&self) -> bool {
        self.interrupt.is_some() || self.by_member
    }

    pub fn read_mode(&self) -> ReadMode {
        self.mode
    }

    pub fn parse_env(&self) -> ParseEnv<'a> {
        ParseEnv {
            locale: self.locale,
            date_system: self.wb.model.settings.date_system,
            current_year: self.wb.calc.state.current_year,
            iso_t: false,
        }
    }

    pub fn to_number_atp(&self, v: &Value) -> Result<f64, XlError> {
        self.to_number(v)
    }

    pub fn atp_text_shift(&self, v: &Value) -> f64 {
        if matches!(v, Value::Text(_))
            && self.wb.model.settings.date_system == xlcalc_core::datetime::DateSystem::D1904
        {
            1462.0
        } else {
            0.0
        }
    }

    #[inline]
    pub fn to_number(&self, v: &Value) -> Result<f64, XlError> {
        match v {
            Value::Number(n) => Ok(*n),
            Value::Blank => Ok(0.0),
            _ => coerce::to_number(v, self.parse_env()),
        }
    }

    pub fn formula_value(&mut self, fid: FormulaId, row: u32, col: u32) -> Value {
        let f = self.wb.model.formula(fid);
        let h = self.wb.model.hot(fid);
        if self.own == Some(fid) {
            self.observed.read_own = true;

            return match f.value_at(row, col) {
                Value::Error(XlError::CIRC) => self.placeholder(fid, false),
                v => v,
            };
        }
        if self.walk {
            let n = crate::walk::node_at(self.wb, fid, row, col);
            if let Some((t, pull)) = crate::walk::read_target(self.wb, n) {
                if self.defer_cycles {
                    self.walk_first_pull.get_or_insert(pull);
                    if pull && self.pend_fid.is_none() {
                        self.walk_pend = Some(t);
                    }
                    return self.placeholder(fid, pull);
                }
                if self.interrupt.is_none() {
                    self.interrupt = Some(if pull {
                        self.walk_target = Some(t);
                        Interrupt::Pending(fid)
                    } else {
                        Interrupt::Cycle(fid)
                    });
                }
                return f.value_at(row, col);
            }
            if h.spill_src {
                self.observed.read_spill = true;
            }
            return f.value_at(row, col);
        }
        if h.dirty && self.mode == ReadMode::Calc && crate::calc::out_of_bound(self.wb, fid) {
            self.observed.read_dirty = true;
            return f.value_at(row, col);
        }
        if h.dirty {
            match self.mode {
                ReadMode::Stale => self.observed.read_dirty = true,

                ReadMode::Iterative => {}
                ReadMode::Calc => {
                    let pass = self.wb.calc.state.pass;
                    if let Some(p) = f.partial.as_deref().filter(|p| p.pass == pass) {
                        let cols = f.array.map_or(1, |a| a.1);
                        let i = ((row - f.addr.row) * cols + (col - f.addr.col)) as usize;
                        if !p.mask.get(i).copied().unwrap_or(true) {
                            return f.value_at(row, col);
                        }
                        if h.circular_pass != pass
                            && (h.active || !crate::calc::partial_retry(self.wb, fid))
                        {
                            if self.defer_cycles {
                                self.circ_sources.push(fid);
                                return self.placeholder(fid, false);
                            }
                            if self.interrupt.is_none() {
                                self.interrupt = Some(Interrupt::Cycle(fid));
                            }
                            return f.value_at(row, col);
                        }
                    }
                    if self.forced_partial && h.on_stack && !h.active {
                        self.circ_sources.push(fid);
                        return self.placeholder(fid, false);
                    }
                    if h.active {
                        if f.array.is_some() && self.allow_partial && !self.forced_partial {
                            self.observed.active_cse.get_or_insert(fid);
                        }
                        if self.defer_cycles {
                            self.circ_sources.push(fid);
                        }
                        if self.defer_cycles {
                            return self.placeholder(fid, false);
                        } else if self.interrupt.is_none() {
                            self.interrupt = Some(Interrupt::Cycle(fid));
                        }
                    } else if h.circular_pass == self.wb.calc.state.pass {
                        if self.defer_cycles {
                            return self.placeholder(fid, false);
                        }
                        if self.interrupt.is_none() {
                            self.interrupt = Some(Interrupt::Cycle(fid));
                        }
                    } else if self.defer_cycles {
                        return self.placeholder(fid, true);
                    } else if self.interrupt.is_none() {
                        self.interrupt = Some(Interrupt::Pending(fid));
                    }
                }
            }
        }
        if h.spill_src {
            self.observed.read_spill = true;
        }
        f.value_at(row, col)
    }

    fn placeholder(&mut self, fid: FormulaId, pending: bool) -> Value {
        if pending {
            self.pend_fid.get_or_insert(fid);
        } else {
            self.circ_fid.get_or_insert(fid);
        }
        self.circ_live += 1;
        Value::Error(XlError::CIRC)
    }

    pub fn cell_value(&mut self, sheet: SheetId, row: u32, col: u32) -> Value {
        let wb = self.wb;
        let Some(sh) = wb.model.sheet(sheet) else {
            return Value::Error(XlError::REF);
        };
        if let Some(v) = self
            .xlm_cells
            .as_ref()
            .and_then(|c| c.get(&(sheet, row, col)))
        {
            return v.clone();
        }
        match sh.cells.get(row, col) {
            Some(Entry::Const(_)) if wb.model.ext_const_closed(sheet) => Value::Error(XlError::REF),
            Some(Entry::Const(v)) => v.clone(),
            Some(Entry::Formula(fid)) => self.formula_value(*fid, row, col),
            None => match sh.spills.owner_of(row, col) {
                Some(fid) => self.spill_value(fid, row, col),
                None => Value::Blank,
            },
        }
    }

    pub fn visit_area(&mut self, area: &Area, mut f: impl FnMut(u32, u32, &Value)) {
        self.visit_area_until(area, |r, c, v| {
            f(r, c, v);
            true
        });
    }

    #[inline]
    pub fn visit_area_until(&mut self, area: &Area, f: impl FnMut(u32, u32, &Value) -> bool) {
        self.visit_area_where(area, |_, _| true, f);
    }

    pub fn visit_area_lazy(
        &mut self,
        area: &Area,
        keep: impl Fn(u32, u32) -> bool,
        f: impl FnMut(u32, u32, &Value) -> bool,
    ) {
        let defer = std::mem::replace(&mut self.defer_cycles, self.mode != ReadMode::Iterative);
        self.visit_area_where(area, keep, f);
        self.defer_cycles = defer;
    }

    #[inline]
    pub fn visit_area_where(
        &mut self,
        area: &Area,
        keep: impl Fn(u32, u32) -> bool,
        mut f: impl FnMut(u32, u32, &Value) -> bool,
    ) {
        self.visit_area_flagged(area, keep, |r, c, v, _| f(r, c, v));
    }

    pub fn visit_area_lazy_flagged(
        &mut self,
        area: &Area,
        keep: impl Fn(u32, u32) -> bool,
        f: impl FnMut(u32, u32, &Value, bool) -> bool,
    ) {
        let defer = std::mem::replace(&mut self.defer_cycles, self.mode != ReadMode::Iterative);
        self.visit_area_flagged(area, keep, f);
        self.defer_cycles = defer;
    }

    #[inline]
    pub fn visit_area_flagged(
        &mut self,
        area: &Area,
        keep: impl Fn(u32, u32) -> bool,
        mut f: impl FnMut(u32, u32, &Value, bool) -> bool,
    ) {
        let wb = self.wb;
        let Some(sh) = wb.model.sheet(area.sheet) else {
            if area.sheet == refs::GHOST_SHEET {
                self.visit_ghost(area, |r, c, v| f(r, c, v, false));
            }
            return;
        };
        let Some(rect) = sh.bounded(&area.rect) else {
            return;
        };

        if sh.spills.is_empty() || sh.spills.intersecting(&rect).is_empty() {
            let (r0, c0) = (area.rect.r0, area.rect.c0);
            let mut go = true;
            sh.cells.for_each_in_until(rect, |r, c, e| {
                if self.interrupt.is_some() {
                    return false;
                }
                if !keep(r - r0, c - c0) {
                    return true;
                }
                match e {
                    Entry::Const(v) => go = f(r - r0, c - c0, v, false),
                    Entry::Formula(fid) => {
                        let v = self.formula_value(*fid, r, c);
                        go = f(r - r0, c - c0, &v, true);
                    }
                }
                go
            });
            return;
        }
        let spills = sh.spills.intersecting(&rect);

        for r in rect.r0..=rect.r1 {
            let mut cols: SmallVec<[(u32, Option<FormulaId>); 16]> = SmallVec::new();
            for (c, _) in sh.cells.iter_row(r, rect.c0, rect.c1) {
                cols.push((c, None));
            }
            for (fid, sr) in &spills {
                if r < sr.r0 || r > sr.r1 {
                    continue;
                }
                for c in sr.c0.max(rect.c0)..=sr.c1.min(rect.c1) {
                    if !(r == sr.r0 && c == sr.c0) && !sh.spills.is_hole(*fid, r, c) {
                        cols.push((c, Some(*fid)));
                    }
                }
            }
            cols.sort_unstable_by_key(|x| x.0);
            for (c, owner) in cols {
                if !keep(r - area.rect.r0, c - area.rect.c0) {
                    continue;
                }
                let v = match owner {
                    Some(fid) => self.spill_value(fid, r, c),
                    None => match sh.cells.get(r, c) {
                        Some(Entry::Const(v)) => v.clone(),
                        Some(Entry::Formula(fid)) => self.formula_value(*fid, r, c),
                        None => continue,
                    },
                };
                if !f(r - area.rect.r0, c - area.rect.c0, &v, true) || self.interrupt.is_some() {
                    return;
                }
            }
        }
    }

    fn visit_area_numbers(
        &mut self,
        area: &Area,
        a_variant: bool,
        propagate_errors: bool,
        f: &mut dyn FnMut(&[f64]),
    ) -> Option<Result<(), XlError>> {
        if self.wb.calc.options.no_area_numbers
            || self.xlm_cells.is_some()
            || self.wb.model.ext_const_closed(area.sheet)
        {
            return None;
        }
        let wb = self.wb;
        let sh = wb.model.sheet(area.sheet)?;
        let Some(rect) = sh.bounded(&area.rect) else {
            return Some(Ok(()));
        };
        if !sh.spills.is_empty() && !sh.spills.intersecting(&rect).is_empty() {
            return None;
        }
        self.tally
            .area_numbers
            .set(self.tally.area_numbers.get() + 1);

        const CHUNK: usize = 64;
        const MASK: u32 = (1 << xlcalc_model::workbook::BLOCK_BITS) - 1;
        let mut buf = [0.0f64; CHUNK];
        let mut n = 0;
        let mut failure = None;

        let mut take = |v: &Value, failure: &mut Option<XlError>| -> bool {
            buf[n] = match v {
                Value::Number(x) => *x,
                Value::Error(e) if propagate_errors => {
                    *failure = Some(*e);
                    return false;
                }
                Value::Text(_) if a_variant => 0.0,
                Value::Bool(b) if a_variant => f64::from(u8::from(*b)),
                _ => return true,
            };
            n += 1;
            if n == CHUNK {
                f(&buf);
                n = 0;
            }
            true
        };
        if rect.r0 == rect.r1 && rect.c0 != rect.c1 {
            let r = rect.r0;
            let (bi, i) = (
                (r >> xlcalc_model::workbook::BLOCK_BITS) as usize,
                (r & MASK) as usize,
            );
            let cols = &sh.cells.cols;
            let hi = (rect.c1 as usize + 1).min(cols.len());
            let lo = (rect.c0 as usize).min(hi);
            for (c, col) in (lo..hi).zip(&cols[lo..hi]) {
                let Some(Some(b)) = col.blocks.get(bi) else {
                    continue;
                };
                let Some(e) = &b.cells[i] else { continue };
                if self.interrupt.is_some() {
                    break;
                }
                let go = match e {
                    Entry::Const(v) => take(v, &mut failure),
                    Entry::Formula(fid) => {
                        let v = self.formula_value(*fid, r, c as u32);
                        take(&v, &mut failure)
                    }
                };
                if !go {
                    break;
                }
            }
        } else if rect.c0 == rect.c1 {
            let c = rect.c0;
            let mut r = rect.r0;
            'blocks: while r <= rect.r1 {
                let end = (r | MASK).min(rect.r1);
                if let Some(b) = sh.cells.block(r, c).filter(|b| b.count > 0) {
                    let cells = &b.cells[(r & MASK) as usize..=(end & MASK) as usize];
                    if b.formulas == 0 {
                        if self.interrupt.is_some() {
                            break;
                        }
                        for e in cells.iter().flatten() {
                            let Entry::Const(v) = e else { unreachable!() };
                            if !take(v, &mut failure) {
                                break 'blocks;
                            }
                        }
                    } else {
                        for (i, slot) in cells.iter().enumerate() {
                            let Some(e) = slot else { continue };
                            if self.interrupt.is_some() {
                                break 'blocks;
                            }
                            let go = match e {
                                Entry::Const(v) => take(v, &mut failure),
                                Entry::Formula(fid) => {
                                    let v = self.formula_value(*fid, r + i as u32, c);
                                    take(&v, &mut failure)
                                }
                            };
                            if !go {
                                break 'blocks;
                            }
                        }
                    }
                }
                r = end + 1;
            }
        } else {
            sh.cells.for_each_in_until(rect, |r, c, e| {
                if self.interrupt.is_some() {
                    return false;
                }
                match e {
                    Entry::Const(v) => take(v, &mut failure),
                    Entry::Formula(fid) => {
                        let v = self.formula_value(*fid, r, c);
                        take(&v, &mut failure)
                    }
                }
            });
        }
        f(&buf[..n]);
        Some(failure.map_or(Ok(()), Err))
    }

    fn small_area_array(&mut self, area: &Area) -> Option<Value> {
        const MAX: u64 = 64;
        let (rows, cols) = (area.rect.rows(), area.rect.cols());
        if self.wb.calc.options.no_small_area_array || rows as u64 * cols as u64 > MAX {
            return None;
        }
        let wb = self.wb;
        let sh = wb.model.sheet(area.sheet)?;
        if !sh.spills.is_empty() && !sh.spills.intersecting(&area.rect).is_empty() {
            return None;
        }
        const MASK: u32 = (1 << xlcalc_model::workbook::BLOCK_BITS) - 1;
        let defer = std::mem::replace(&mut self.defer_cycles, self.mode != ReadMode::Iterative);
        let mut data = Vec::with_capacity((rows * cols) as usize);
        let store = &sh.cells.cols;
        let hi = (area.rect.c1 as usize + 1).min(store.len());
        let lo = (area.rect.c0 as usize).min(hi);
        let mut stopped = false;
        for r in area.rect.r0..=area.rect.r1 {
            let (bi, i) = (
                (r >> xlcalc_model::workbook::BLOCK_BITS) as usize,
                (r & MASK) as usize,
            );

            for (c, col) in (lo..hi).zip(&store[lo..hi]) {
                let e = match col.blocks.get(bi) {
                    Some(Some(b)) if !stopped => b.cells[i].as_ref(),
                    _ => None,
                };
                let Some(e) = e else {
                    data.push(Value::Blank);
                    continue;
                };
                if self.interrupt.is_some() {
                    stopped = true;
                    data.push(Value::Blank);
                    continue;
                }
                data.push(match e {
                    Entry::Const(v) => v.clone(),
                    Entry::Formula(fid) => match self.formula_value(*fid, r, c as u32) {
                        Value::Text(t) if t.is_empty() => Value::Text(xlcalc_core::cell_empty()),
                        v => v,
                    },
                });
            }
            for _ in (hi - lo) as u32..cols {
                data.push(Value::Blank);
            }
        }
        self.defer_cycles = defer;
        Some(Array::new(rows, cols, data).into_value())
    }

    fn spill_value(&mut self, fid: FormulaId, row: u32, col: u32) -> Value {
        let src = self
            .wb
            .model
            .sheet(self.wb.model.formula(fid).addr.sheet)
            .and_then(|sh| sh.spills.source(fid, row, col));
        match src {
            Some(xlcalc_model::workbook::SpillSource::Zero) => Value::Number(0.0),
            Some(xlcalc_model::workbook::SpillSource::Value(v)) => v,
            Some(xlcalc_model::workbook::SpillSource::At(r, c)) => self.formula_value(fid, r, c),
            None => self.formula_value(fid, row, col),
        }
    }

    fn visit_ghost(&mut self, area: &Area, mut f: impl FnMut(u32, u32, &Value) -> bool) {
        let err = Value::Error(XlError::REF);
        let (rows, cols) = (area.rect.rows(), area.rect.cols());
        if rows as u64 * cols as u64 > refs::MATERIALISE_MAX as u64 {
            f(0, 0, &err);
            return;
        }
        for r in 0..rows {
            for c in 0..cols {
                if !f(r, c, &err) {
                    return;
                }
            }
        }
    }

    pub fn begin_deferred_reads(&mut self) -> bool {
        std::mem::replace(&mut self.defer_cycles, self.mode != ReadMode::Iterative)
    }

    pub fn end_deferred_reads(&mut self, saved: bool) {
        self.defer_cycles = saved;
    }

    pub fn area_array(&mut self, area: &Area) -> Value {
        let (rows, cols) = (area.rect.rows(), area.rect.cols());
        if area.sheet == refs::GHOST_SHEET
            && (area.rect.is_cell() || rows as u64 * cols as u64 > refs::MATERIALISE_MAX as u64)
        {
            return Value::Error(XlError::REF);
        }
        if area.rect.is_cell() {
            return self.cell_value(area.sheet, area.rect.r0, area.rect.c0);
        }
        let n = rows as u64 * cols as u64;
        if n > xlcalc_model::workbook::MAX_ARRAY_CELLS {
            self.too_big(n as f64);
            return Value::Error(XlError::NUM);
        }
        if let Some(v) = self.small_area_array(area) {
            return v;
        }
        let mut data = vec![Value::Blank; n as usize];

        let defer = std::mem::replace(&mut self.defer_cycles, self.mode != ReadMode::Iterative);

        let wb = self.wb;
        let sh = wb.model.sheet(area.sheet);
        let (r0, c0) = (area.rect.r0, area.rect.c0);
        self.visit_area(area, |r, c, v| {
            data[(r * cols + c) as usize] = match v {
                Value::Text(t)
                    if t.is_empty()
                        && sh.is_some_and(|sh| {
                            !matches!(sh.cells.get(r0 + r, c0 + c), Some(Entry::Const(_)))
                        }) =>
                {
                    Value::Text(xlcalc_core::cell_empty())
                }
                v => v.clone(),
            }
        });
        self.defer_cycles = defer;
        Array::new(rows, cols, data).into_value()
    }

    pub fn grid_cells(&mut self, g: &RefGrid) -> Value {
        let data = g
            .items
            .iter()
            .map(|i| match i {
                Ok(a) if a.rect.is_cell() => self.cell_value(a.sheet, a.rect.r0, a.rect.c0),
                Ok(_) => Value::Error(XlError::VALUE),
                Err(e) => Value::Error(*e),
            })
            .collect();
        Array::new(g.rows, g.cols, data).into_value()
    }

    pub fn deref_marked(&mut self, op: Operand) -> Value {
        let cell = match &op {
            xlcalc_fnlib::types::Operand::Ref(r) => {
                r.single().filter(|a| a.rect.is_cell()).copied()
            }
            _ => None,
        };
        let v = self.deref(op);
        match (cell, &v) {
            (Some(a), Value::Text(t)) if t.is_empty() => {
                let constant = self.wb.model.sheet(a.sheet).is_some_and(|sh| {
                    matches!(sh.cells.get(a.rect.r0, a.rect.c0), Some(Entry::Const(_)))
                });
                if constant {
                    v
                } else {
                    Value::Text(xlcalc_core::cell_empty())
                }
            }
            _ => v,
        }
    }

    pub fn eval_selector(&mut self, node: &Node) -> Value {
        fn lifts_ref(node: &Node, root: bool) -> bool {
            match node {
                Node::Ref(..) | Node::Name { .. } => !root,
                Node::Unary(_, x) | Node::Percent(x) => lifts_ref(x, false),
                Node::Paren(x) => lifts_ref(x, root),
                Node::Binary(_, a, b) => lifts_ref(a, false) || lifts_ref(b, false),
                Node::Func { id, args } => {
                    let name = crate::functions::def(*id).name;
                    let argc = args.len();
                    args.iter().enumerate().any(|(i, a)| {
                        xlcalc_formula::legacy_classes::class_of_n(name, i, argc) == Some(b'V')
                            && lifts_ref(a, false)
                    })
                }
                _ => false,
            }
        }
        let o = self.eval(node);
        let v = self.deref(o);
        match v {
            Value::Array(a)
                if a.data
                    .iter()
                    .any(|x| matches!(x, Value::Error(XlError::SPILL)))
                    && self.in_array_block()
                    && (!self.wb.model.settings.multi_threaded
                        || self
                            .wb
                            .model
                            .formula_at(self.host)
                            .is_some_and(|f| self.member_calc(f))
                            && lifts_ref(node, true)) =>
            {
                self.observed.spill_masked = true;
                let data = a
                    .data
                    .iter()
                    .map(|x| match x {
                        Value::Error(XlError::SPILL) => Value::Error(XlError::VALUE),
                        x => x.clone(),
                    })
                    .collect();
                Array::new(a.rows, a.cols, data).into_value()
            }
            v => v,
        }
    }

    fn member_calc(&self, fid: FormulaId) -> bool {
        let f = self.wb.model.formula(fid);
        let h = self.wb.model.hot(fid);
        h.spill_kept
            || h.member_retry
            || f.partial
                .as_deref()
                .is_some_and(|p| p.pass == self.wb.calc.state.pass)
    }

    pub fn array_entry(&self) -> bool {
        if self.outside_formula {
            return false;
        }
        if let Some(f) = self.facts() {
            return f.entry;
        }
        if let Some(e) = self.with_host_info(|h| h.entry) {
            return e;
        }
        let e = self.in_array_block() || self.dynamic_host();
        self.with_host_info(|h| h.entry = Some(e));
        e
    }

    pub fn host_formula(&self) -> Option<FormulaId> {
        self.host_fid().filter(|_| !self.outside_formula)
    }

    pub fn dynamic_host(&self) -> bool {
        if let Some(f) = self.facts() {
            return !self.outside_formula && f.dynamic;
        }
        !self.outside_formula
            && self.with_host_info(|h| {
                *h.dynamic.get_or_insert_with(|| match h.fid {
                    Some(Some(fid)) => fdyn::cached_of(self.wb, fid, self.host),
                    _ => fdyn::cached(self.wb, self.host),
                })
            })
    }

    pub fn enter_name_table(&mut self, formula: &std::sync::Arc<xlcalc_formula::formula::Formula>) {
        let id = std::sync::Arc::as_ptr(formula) as usize;
        let at = self.name_tables.iter().position(|(i, _)| *i == id);
        let entry = match at {
            Some(k) => self.name_tables.remove(k),
            None => (
                id,
                std::sync::Arc::new({
                    let mut t = classes::body_classes(&formula.root, classes::MASK_NAME, true);

                    xlcalc_formula::formula::walk(&formula.root, &mut |n| {
                        if matches!(
                            n,
                            Node::Name { .. } | Node::Ref(..) | Node::StructRef { .. }
                        ) {
                            let c = t
                                .entry(n as *const Node as usize)
                                .or_insert(classes::Class::Val);
                            if *c == classes::Class::Val {
                                *c = classes::Class::Ref;
                            }
                        }
                    });

                    if let Some(c) = t.get_mut(&(&formula.root as *const Node as usize)) {
                        if *c == classes::Class::Val {
                            *c = classes::Class::Ref;
                        }
                    }
                    t
                }),
            ),
        };
        self.name_tables.push(entry);
    }

    pub fn in_array_block(&self) -> bool {
        self.host_formula()
            .is_some_and(|_| self.host_array().is_some())
    }

    pub fn host_block(&self) -> Option<(u32, u32)> {
        self.host_formula().and_then(|_| self.host_array())
    }

    fn host_array(&self) -> Option<(u32, u32)> {
        if let Some(f) = self.facts() {
            return f.array;
        }
        self.with_host_info(|h| {
            *h.array.get_or_insert_with(|| {
                h.fid
                    .unwrap_or_else(|| self.wb.model.formula_at(self.host))
                    .and_then(|f| self.wb.model.formula(f).array)
            })
        })
    }

    pub fn block_element(&self) -> Option<(u32, u32)> {
        if self.in_lambda {
            return None;
        }
        match self.host_block()? {
            (1, 1) => Some((0, 0)),
            _ => self.member,
        }
    }

    pub fn cse_value_grid(&mut self, op: Operand) -> Operand {
        match &op {
            xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g))
                if self.in_array_block() =>
            {
                xlcalc_fnlib::types::Operand::Val(Value::Array(g.value_array()))
            }
            _ => op,
        }
    }

    pub fn deref(&mut self, op: Operand) -> Value {
        match op {
            xlcalc_fnlib::types::Operand::Val(v) => v,
            xlcalc_fnlib::types::Operand::Missing => Value::Blank,
            xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g)) => {
                Value::Array(g.value_array())
            }
            xlcalc_fnlib::types::Operand::Ref(r) => match r.single() {
                Some(a) => {
                    let a = *a;
                    self.area_array(&a)
                }

                None if r.areas().iter().any(|a| a.sheet != r.areas()[0].sheet) => {
                    Value::Error(XlError::REF)
                }
                None => Value::Error(XlError::VALUE),
            },
        }
    }

    pub fn call_back(&mut self, call: &Node) -> Value {
        let op = self.call_from_outside(call);
        self.convert_back(op)
    }

    pub fn convert_back(&mut self, op: Operand) -> Value {
        let v = self.deref(op);
        if self.observed.abandoned {
            return Value::Number(0.0);
        }
        v
    }

    pub fn call_from_outside(&mut self, call: &Node) -> Operand {
        self.frame_root = Some((call as *const Node as usize, classes::Class::Ref));
        self.eval(call)
    }

    #[inline]
    pub fn lit(&mut self, v: &Value) -> Value {
        match &mut self.formats {
            Some(c) => c.lits.value(v),
            None => v.clone(),
        }
    }

    pub fn eval(&mut self, node: &Node) -> Operand {
        if self.interrupted() {
            return xlcalc_fnlib::types::Operand::err(XlError::CALC);
        }

        let mask = self.slot_of(node);

        if let Node::Lit(v) = node {
            if !matches!(v, Value::Array(_)) {
                return xlcalc_fnlib::types::Operand::Val(self.lit(v));
            }
        }
        let paren = matches!(node, Node::Paren(_) | Node::Ws { .. });

        let mut host_hit: Option<Option<classes::Class>> = None;
        let cls = if paren {
            self.node_cls
        } else if let Some((_, c)) = self
            .frame_root
            .filter(|(p, _)| *p == node as *const Node as usize)
        {
            c
        } else {
            let kind = ptgclass_kind(node);
            let ae = self.array_entry();
            let key = node as *const Node as usize;
            let hit = self.host_class_of(key, ae);
            if !ae {
                host_hit = Some(hit);
            }
            let stored = hit.or_else(|| {
                self.name_tables
                    .iter()
                    .rev()
                    .find_map(|(_, t)| t.get(&key).copied())
            });
            let cls = stored.unwrap_or_else(|| classes::classify(kind, mask, &[], ae));

            if cls == classes::Class::Val
                && (self.in_lambda
                    || (self.array_entry()
                        && ((self.in_array_block() && self.block_element().is_none())
                            || self.dynamic_host())))
            {
                classes::Class::Arr
            } else {
                cls
            }
        };
        let saved = (self.node_cls, self.node_mask);
        (self.node_cls, self.node_mask) = (cls, mask);
        let out = xlcalc_stack::maybe_grow(64 * 1024, 2 * 1024 * 1024, || self.eval_inner(node));
        (self.node_cls, self.node_mask) = saved;

        let key = node as *const Node as usize;

        let in_body = !self.name_tables.is_empty()
            && self
                .name_tables
                .last()
                .is_some_and(|(_, t)| t.contains_key(&key))
            && self.host_formula().is_some();
        let token = cls == classes::Class::Val
            && matches!(
                node,
                Node::Name { .. }
                    | Node::Ref(..)
                    | Node::StructRef { .. }
                    | Node::Lit(Value::Array(_))
            )
            && matches!(
                out,
                xlcalc_fnlib::types::Operand::Ref(_)
                    | xlcalc_fnlib::types::Operand::Val(Value::Array(_))
            );

        if !token && !in_body {
            return out;
        }
        if let Some(at) = self.block_element().filter(|_| token) {
            if in_body || self.host_class_of(key, true).is_some() {
                return element_of(out, at);
            }
        }
        if token
            && (in_body
                || (!self.array_entry()
                    && host_hit
                        .unwrap_or_else(|| self.host_class_of(key, false))
                        .is_some()))
        {
            return refs::implicit_intersection(self, out);
        }

        if cls == classes::Class::Val
            && in_body
            && matches!(
                node,
                Node::Func { .. }
                    | Node::NamedCall { .. }
                    | Node::Call { .. }
                    | Node::Binary(..)
                    | Node::Unary(..)
                    | Node::Percent(_)
            )
        {
            match &out {
                xlcalc_fnlib::types::Operand::Val(Value::Array(a)) if a.data.len() > 1 => {
                    return xlcalc_fnlib::types::Operand::Val(a.data[0].clone());
                }
                xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g)) => {
                    return match g.items.first() {
                        Some(Ok(a)) => xlcalc_fnlib::types::Operand::Ref(
                            xlcalc_fnlib::types::Reference::Area(*a),
                        ),
                        Some(Err(e)) => xlcalc_fnlib::types::Operand::err(*e),
                        None => xlcalc_fnlib::types::Operand::err(XlError::VALUE),
                    };
                }
                _ => {}
            }
        }
        out
    }

    fn in_call_frame<T>(&mut self, args: &[Node], f: impl FnOnce(&mut Self) -> T) -> T {
        let lo = args.as_ptr() as usize;
        self.frames.push(ArgFrame {
            lo,
            hi: lo + std::mem::size_of_val(args),
            ftab: classes::ftab_call(),
        });
        let out = f(self);
        self.frames.pop();
        out
    }

    fn slot_of(&mut self, node: &Node) -> u32 {
        if let Some(m) = self.slot.take() {
            return m;
        }
        if let Some(f) = self.frames.last() {
            let p = node as *const Node as usize;
            if p >= f.lo && p < f.hi {
                return classes::arg_mask(f.ftab, (p - f.lo) / std::mem::size_of::<Node>());
            }
        }
        classes::MASK_OPERATOR
    }

    fn eval_operand(&mut self, node: &Node) -> Operand {
        if let (
            Node::Name {
                key,
                sheet: Some(_),
                ..
            },
            Some(Some(scope)),
            Some(name),
        ) = (node.unwrap_ws(), self.name_scope, self.name_key.as_ref())
        {
            if self.wb.model.names.is_copy_stale(scope, name, key) {
                self.slot = None;
                return xlcalc_fnlib::types::Operand::err(XlError::VALUE);
            }
        }
        let v = self.eval(node);

        if matches!(node.unwrap_ws(), Node::Local { .. })
            && matches!(&v, xlcalc_fnlib::types::Operand::Ref(r) if r.single().is_some_and(|x| !x.rect.is_cell()))
            && !self.array_entry()
            && !self.in_lambda
            && self.node_cls == classes::Class::Val
        {
            return refs::implicit_intersection(self, v);
        }

        if self.xlm_vars.is_some()
            && matches!(&v, xlcalc_fnlib::types::Operand::Ref(r) if r.single().is_some_and(|x| !x.rect.is_cell()))
        {
            return refs::implicit_intersection(self, v);
        }
        v
    }

    fn eval_inner(&mut self, node: &Node) -> Operand {
        let mask = self.node_mask;
        match node {
            Node::Lit(v) => xlcalc_fnlib::types::Operand::Val(self.lit(v)),
            Node::Ref(sheet, cref) => refs::resolve(self, sheet, cref),
            Node::Name { key, sheet, .. } => {
                let array_frame = match self.node_cls {
                    classes::Class::Arr => true,
                    classes::Class::Ref => mask & 7 == 0,
                    classes::Class::Val => false,
                };
                self.slot = array_frame.then_some(classes::MASK_REF_ARRAY);

                let out = match sheet {
                    None => refs::eval_name_fast(self, key),
                    Some(_) => None,
                }
                .unwrap_or_else(|| refs::eval_name(self, key, sheet.as_ref()));
                self.slot = None;
                out
            }
            Node::Local { slot, name } if self.let_name(*slot, name).is_some() => {
                let n = self.let_name(*slot, name).cloned().unwrap_or(Node::Missing);
                self.slot = Some(mask);
                self.eval(&n)
            }
            Node::Local { slot, .. } => self
                .env
                .get(*slot as usize)
                .cloned()
                .unwrap_or(xlcalc_fnlib::types::Operand::err(XlError::NAME)),
            Node::Unary(UnaryOp::Implicit, x) => {
                let at_call =
                    matches!(x.unwrap_ws(), Node::Func { .. }).then_some(self.eval_depth + 1);
                let saved_at = std::mem::replace(&mut self.at_call, at_call);
                let saved_named = std::mem::replace(
                    &mut self.at_named,
                    matches!(x.unwrap_ws(), Node::NamedCall { .. }),
                );
                self.slot = Some(classes::arg_mask(classes::ftab_of_name("SINGLE"), 0));
                let v = self.eval(x);
                self.at_named = saved_named;
                self.at_call = saved_at;

                let v =
                    match v {
                        xlcalc_fnlib::types::Operand::Ref(
                            xlcalc_fnlib::types::Reference::Grid(g),
                        ) if matches!(**x, Node::Name { .. }) => match g.items.first() {
                            Some(Ok(a)) => xlcalc_fnlib::types::Operand::Ref(
                                xlcalc_fnlib::types::Reference::Area(*a),
                            ),
                            Some(Err(e)) => xlcalc_fnlib::types::Operand::err(*e),
                            None => xlcalc_fnlib::types::Operand::err(XlError::VALUE),
                        },
                        v => v,
                    };

                if let xlcalc_fnlib::types::Operand::Val(Value::Array(a)) = &v {
                    let ghost_node = matches!(
                        x.unwrap_ws(),
                        Node::Ref(xlcalc_formula::formula::SheetRef::Missing(_), _)
                            | Node::Binary(BinOp::Range, _, _)
                    );
                    if ghost_node
                        && a.rows > 1
                        && a.cols > 1
                        && a.data
                            .iter()
                            .all(|e| matches!(e, Value::Error(XlError::REF)))
                    {
                        return xlcalc_fnlib::types::Operand::err(XlError::VALUE);
                    }
                }
                refs::implicit_intersection(self, v)
            }
            Node::Unary(UnaryOp::ArrayZero, x) => {
                let v = self.eval(x);
                match self.deref(v) {
                    Value::Array(a) if a.rows * a.cols > 1 => {
                        xlcalc_fnlib::types::Operand::Val(Value::Number(0.0))
                    }
                    v => xlcalc_fnlib::types::Operand::Val(v),
                }
            }
            Node::Unary(op, x) => {
                self.slot = Some(classes::MASK_OPERATOR);

                let through = *op == UnaryOp::Plus && self.consumed_by_ref && call::hands_on(x);
                let saved_ref = std::mem::replace(&mut self.consumed_by_ref, through);
                let v = self.eval_operand(x);
                self.consumed_by_ref = saved_ref;
                if through && matches!(&v, xlcalc_fnlib::types::Operand::Ref(r) if r.is_span()) {
                    return v;
                }

                if *op == UnaryOp::Plus && self.eval_depth > 0 {
                    if let xlcalc_fnlib::types::Operand::Ref(
                        xlcalc_fnlib::types::Reference::Grid(g),
                    ) = &v
                    {
                        if g.items
                            .iter()
                            .all(|i| i.as_ref().is_ok_and(|a| a.rect.is_cell()))
                        {
                            let g = g.clone();
                            return xlcalc_fnlib::types::Operand::Val(self.grid_cells(&g));
                        }
                        return v;
                    }
                }
                let v = self.cse_value_grid(v);
                let v = self.deref(v);
                xlcalc_fnlib::types::Operand::Val(ops::unary(self, *op, v))
            }
            Node::Percent(x) => {
                self.slot = Some(classes::MASK_OPERATOR);
                let saved_ref = std::mem::replace(&mut self.consumed_by_ref, false);
                let v = self.eval_operand(x);
                self.consumed_by_ref = saved_ref;
                let v = self.deref(v);
                xlcalc_fnlib::types::Operand::Val(ops::percent(self, v))
            }
            Node::Spill(x) => {
                self.slot = Some(classes::arg_mask(classes::ftab_of_name("ANCHORARRAY"), 0));
                let v = self.eval(x);
                refs::spill_ref(self, v)
            }
            Node::Binary(op, a, b) => match op {
                BinOp::Range | BinOp::Intersect | BinOp::Union => {
                    self.slot = Some(classes::MASK_RANGE);
                    let l = self.eval(a);
                    self.slot = Some(classes::MASK_RANGE);
                    let r = self.eval(b);

                    let dead = |n: &Node, o: &Operand| {
                        matches!(
                            n.unwrap_ws(),
                            Node::Ref(xlcalc_formula::formula::SheetRef::Missing(_), _)
                        ) && matches!(
                            o,
                            xlcalc_fnlib::types::Operand::Val(Value::Error(XlError::REF))
                        )
                    };
                    if *op == BinOp::Range
                        && (dead(a, &l) && matches!(r, xlcalc_fnlib::types::Operand::Ref(_))
                            || dead(b, &r) && matches!(l, xlcalc_fnlib::types::Operand::Ref(_)))
                    {
                        return xlcalc_fnlib::types::Operand::err(XlError::VALUE);
                    }
                    refs::ref_op(self, *op, l, r)
                }
                _ => {
                    self.slot = Some(classes::MASK_OPERATOR);
                    let saved_ref = std::mem::replace(&mut self.consumed_by_ref, false);
                    let l = self.eval_operand(a);
                    self.consumed_by_ref = saved_ref;
                    let l = self.cse_value_grid(l);
                    let l = self.deref(l);
                    self.slot = Some(classes::MASK_OPERATOR);
                    let saved_ref = std::mem::replace(&mut self.consumed_by_ref, false);
                    let r = self.eval_operand(b);
                    self.consumed_by_ref = saved_ref;
                    let r = self.cse_value_grid(r);
                    let r = self.deref(r);
                    xlcalc_fnlib::types::Operand::Val(ops::binary(self, *op, l, r))
                }
            },
            Node::Paren(x) => {
                self.slot = Some(mask);
                self.eval(x)
            }

            Node::MemErr(error, _) => xlcalc_fnlib::types::Operand::err(*error),
            Node::Func { id, args } => call::call_builtin(self, *id, args),
            Node::NamedCall { key, args, .. } => {
                self.in_call_frame(args, |c| lambda::call_named(c, key, args))
            }
            Node::Call { callee, args } => {
                self.slot = Some(classes::callee_mask());
                let f = self.eval(callee);
                if matches!(f, xlcalc_fnlib::types::Operand::Ref(_)) {
                    return xlcalc_fnlib::types::Operand::err(XlError::REF);
                }
                let f = self.deref(f);
                self.in_call_frame(args, |c| lambda::call_value(c, f, args))
            }
            Node::Let {
                names,
                values,
                body,
                base,
            } => {
                let let_mask = classes::arg_mask(classes::ftab_of_name("LET"), 1);
                let base = *base as usize;
                self.env.truncate(base);
                let aliases = self.let_names.len();
                for (k, v) in values.iter().enumerate() {
                    self.slot = Some(let_mask);
                    let x = self.eval(v);
                    self.env.push(x);
                    if let (Node::Name { .. }, Some(var)) = (v.unwrap_ws(), names.get(k)) {
                        self.let_names.push((
                            (base + k) as u32,
                            var.clone(),
                            v.unwrap_ws().clone(),
                        ));
                    }
                }
                self.slot = Some(let_mask);
                let out = self.eval(body);
                self.let_names.truncate(aliases);
                self.env.truncate(base);
                out
            }
            Node::Lambda(def) => {
                let captured = self.env[..(def.base as usize).min(self.env.len())].to_vec();

                if captured
                    .iter()
                    .any(|o| matches!(o, xlcalc_fnlib::types::Operand::Ref(_)))
                    && def
                        .params
                        .iter()
                        .any(|p| xlcalc_core::address::parse_a1_cell(p).is_some())
                {
                    self.lambda_name_abort = true;
                    return xlcalc_fnlib::types::Operand::err(XlError::NAME);
                }
                xlcalc_fnlib::types::Operand::Val(Value::Lambda(Arc::new(
                    xlcalc_core::LambdaValue::new(lambda::Closure {
                        def: def.clone(),
                        captured,
                    }),
                )))
            }

            Node::Missing | Node::Unwritten => xlcalc_fnlib::types::Operand::Missing,
            Node::Unsupported { error, .. } => xlcalc_fnlib::types::Operand::err(*error),
            Node::DeadRef(_) => xlcalc_fnlib::types::Operand::err(XlError::REF),
            Node::StructRef { table, spec, .. } => refs::struct_ref(self, table, spec),
            Node::Ws { node, .. } => {
                self.slot = Some(mask);
                self.eval(node)
            }
        }
    }
}

pub fn eval_formula(ctx: &mut EvalCtx, root: &Node) -> Value {
    let v = eval_formula_raw(ctx, root);
    finalize(if std::mem::take(&mut ctx.by_member) {
        eval_by_member(ctx, root)
    } else {
        v
    })
}

fn eval_by_member(ctx: &mut EvalCtx, root: &Node) -> Value {
    let Some((rows, cols)) = ctx.host_block() else {
        return Value::Error(XlError::VALUE);
    };
    let mut data = Vec::with_capacity(rows as usize * cols as usize);
    for r in 0..rows {
        for c in 0..cols {
            ctx.member = Some((r, c));
            let v = eval_formula_raw(ctx, root);
            data.push(
                match element_of(xlcalc_fnlib::types::Operand::Val(v), (r, c)) {
                    xlcalc_fnlib::types::Operand::Val(v) => v,
                    _ => Value::Error(XlError::VALUE),
                },
            );
        }
    }
    ctx.member = None;
    Array::new(rows, cols, data).into_value()
}

pub fn element_of(op: Operand, (row, col): (u32, u32)) -> Operand {
    let at = |rows: u32, cols: u32| {
        let r = if rows == 1 { 0 } else { row };
        let c = if cols == 1 { 0 } else { col };
        (r < rows && c < cols).then_some((r, c))
    };
    match op {
        xlcalc_fnlib::types::Operand::Val(Value::Array(a)) => {
            xlcalc_fnlib::types::Operand::Val(match at(a.rows, a.cols) {
                Some((r, c)) => a.data[(r * a.cols + c) as usize].clone(),
                None => Value::Error(XlError::NA),
            })
        }
        xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g)) => {
            match at(g.rows, g.cols) {
                Some((r, c)) => match &g.items[(r * g.cols + c) as usize] {
                    Ok(a) => {
                        xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Area(*a))
                    }
                    Err(e) => xlcalc_fnlib::types::Operand::err(*e),
                },
                None => xlcalc_fnlib::types::Operand::err(XlError::NA),
            }
        }
        xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Area(a))
            if !a.rect.is_cell() =>
        {
            match at(a.rect.rows(), a.rect.cols()) {
                Some((r, c)) => {
                    xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Area(Area {
                        sheet: a.sheet,
                        rect: xlcalc_core::address::Rect::cell(a.rect.r0 + r, a.rect.c0 + c),
                    }))
                }
                None => xlcalc_fnlib::types::Operand::err(XlError::NA),
            }
        }
        op => op,
    }
}

pub fn finalize_keeping_nil(v: Value) -> Value {
    match v {
        Value::Array(a) if a.data.iter().any(|x| matches!(x, Value::Blank)) => {
            let kept = a.data.iter().map(|x| match x {
                Value::Blank => Value::Blank,
                other => finalize(other.clone()),
            });
            Array::new(a.rows, a.cols, kept.collect()).into_value()
        }
        Value::Blank => Value::Blank,
        v => finalize(v),
    }
}

fn eval_formula_raw(ctx: &mut EvalCtx, root: &Node) -> Value {
    let macro_host = ctx
        .wb
        .model
        .sheet(ctx.host.sheet)
        .is_some_and(|s| s.kind.is_macro());
    let v = match root.unwrap_ws() {
        Node::Binary(op @ (BinOp::Add | BinOp::Sub), a, b) => {
            let l = ctx.eval(a);
            let l = ctx.deref(l);
            let r = ctx.eval(b);
            let r = ctx.deref(r);
            ops::binary_snapped(ctx, *op, l, r)
        }
        _ => {
            let op = ctx.eval(root);

            let op = if !macro_host
                && !ctx.array_entry()
                && matches!(op, xlcalc_fnlib::types::Operand::Val(Value::Array(_)))
            {
                xlcalc_fnlib::types::Operand::err(XlError::VALUE)
            } else {
                op
            };

            let single_root = macro_host
                || (!ctx.array_entry()
                    && ctx.host_fid().is_some_and(|f| {
                        std::ptr::eq(&ctx.wb.model.formula(f).formula.root, root)
                    }));
            let op = if single_root && matches!(op, xlcalc_fnlib::types::Operand::Ref(_)) {
                refs::implicit_intersection(ctx, op)
            } else {
                op
            };

            match &op {
                xlcalc_fnlib::types::Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g))
                    if ctx.in_array_block() =>
                {
                    let one =
                        ctx.host_fid().and_then(|f| ctx.wb.model.formula(f).array) == Some((1, 1));
                    if g.by_index || one {
                        let data = g
                            .items
                            .iter()
                            .map(|i| match i {
                                Ok(a) => ctx.cell_value(a.sheet, a.rect.r0, a.rect.c0),
                                Err(e) => Value::Error(*e),
                            })
                            .collect();
                        let v = Array::new(g.rows, g.cols, data).into_value();
                        match v {
                            Value::Array(a) if one => a.data[0].clone(),
                            v => v,
                        }
                    } else {
                        ctx.deref(op)
                    }
                }
                _ => ctx.deref(op),
            }
        }
    };
    let v = if std::mem::take(&mut ctx.lambda_name_abort) {
        Value::Error(XlError::NAME)
    } else {
        v
    };

    let v = match v {
        Value::Array(a) if macro_host && !a.data.is_empty() && !ctx.in_array_block() => {
            a.data[0].clone()
        }
        v => v,
    };
    if ctx.has_placeholders() && v.contains_circ() {
        let block = ctx.host_fid().and_then(|f| ctx.wb.model.formula(f).array);
        let used = match block {
            Some((r, c)) => crate::cse_eval::lift_to_block(v.clone(), r, c).contains_circ(),
            None => true,
        };
        if used {
            let partial = ctx.allow_partial
                && (ctx.pend_fid.is_none() || ctx.walk)
                && ctx.interrupt.is_none()
                && block.is_some_and(|(r, c)| r * c > 1);
            let anchor = ctx.walk
                && block.is_none()
                && ctx.interrupt.is_none()
                && matches!(&v, Value::Array(a) if a.rows * a.cols > 1);
            if partial {
                ctx.observed.partial = true;
            } else if anchor && ctx.walk_first_pull == Some(true) {
                ctx.circ_used();
            } else if anchor {
                let g = ctx.pend_fid.or(ctx.circ_fid).unwrap_or_default();
                ctx.interrupt = Some(Interrupt::Cycle(g));
            } else {
                ctx.circ_used();
            }
        }
    }
    if ctx.observed.abandoned {
        return Value::Number(0.0);
    }
    v
}

pub fn finalize(v: Value) -> Value {
    match v {
        Value::Blank => Value::Number(0.0),
        Value::Lambda(_) => Value::Error(XlError::CALC),
        Value::Text(ref s) if s.len() > MAX_TEXT_LEN && s.encode_utf16().count() > MAX_TEXT_LEN => {
            Value::Error(XlError::VALUE)
        }
        Value::Array(a) => {
            if a.rows == 1 && a.cols == 1 {
                return finalize(a.data[0].clone());
            }
            if a.data
                .iter()
                .any(|x| matches!(x, Value::Blank | Value::Lambda(_) | Value::Array(_)))
            {
                let data = a
                    .data
                    .iter()
                    .map(|x| match x {
                        Value::Blank => Value::Number(0.0),
                        Value::Lambda(_) | Value::Array(_) => Value::Error(XlError::CALC),
                        other => other.clone(),
                    })
                    .collect();
                Array::new(a.rows, a.cols, data).into_value()
            } else {
                Value::Array(a)
            }
        }
        other => other,
    }
}

impl xlcalc_fnlib::host::Host for EvalCtx<'_> {
    #[inline]
    fn to_number(&self, v: &Value) -> Result<f64, XlError> {
        EvalCtx::to_number(self, v)
    }
    fn to_number_atp(&self, v: &Value) -> Result<f64, XlError> {
        EvalCtx::to_number_atp(self, v)
    }
    fn atp_text_shift(&self, v: &Value) -> f64 {
        EvalCtx::atp_text_shift(self, v)
    }
    fn parse_env(&self) -> ParseEnv<'_> {
        EvalCtx::parse_env(self)
    }
    fn date_system(&self) -> xlcalc_core::datetime::DateSystem {
        self.wb.model.settings.date_system
    }
    fn random(&self) -> f64 {
        EvalCtx::random(self)
    }
    fn now(&self) -> f64 {
        self.wb.calc.state.now()
    }
    #[inline]
    fn interrupted(&self) -> bool {
        EvalCtx::interrupted(self)
    }
    #[inline]
    fn cell_value(&mut self, sheet: SheetId, row: u32, col: u32) -> Value {
        EvalCtx::cell_value(self, sheet, row, col)
    }
    fn area_array(&mut self, area: &Area) -> Value {
        EvalCtx::area_array(self, area)
    }
    fn grid_cells(&mut self, g: &RefGrid) -> Value {
        EvalCtx::grid_cells(self, g)
    }
    fn deref(&mut self, op: Operand) -> Value {
        EvalCtx::deref(self, op)
    }
    #[inline]
    fn visit_area_until(&mut self, area: &Area, f: &mut dyn FnMut(u32, u32, &Value) -> bool) {
        EvalCtx::visit_area_until(self, area, f);
    }
    fn visit_area_numbers(
        &mut self,
        area: &Area,
        a_variant: bool,
        propagate_errors: bool,
        f: &mut dyn FnMut(&[f64]),
    ) -> Option<Result<(), XlError>> {
        EvalCtx::visit_area_numbers(self, area, a_variant, propagate_errors, f)
    }
}
