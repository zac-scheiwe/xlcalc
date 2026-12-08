use crate::workbook::Workbook;
use xlcalc_model::workbook::FormulaId;
impl Workbook {
    pub fn creating_formulas<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        if !self.book_mut().open_creation() {
            return f(self);
        }
        let r = f(self);
        self.book_mut().close_creation();
        r
    }
}

impl Workbook {
    pub fn chain_set_seq(&mut self, fid: FormulaId, seq: i64) {
        self.book_mut().chain_set_seq(fid, seq)
    }

    #[inline]
    pub(crate) fn chain_insert(&mut self, fid: FormulaId) {
        self.book_mut().chain_insert(fid)
    }

    #[inline]
    pub(crate) fn chain_reenter(&mut self, ids: &[FormulaId]) {
        self.book_mut().chain_reenter(ids)
    }

    #[inline]
    pub(crate) fn chain_reset(&mut self, ids: &[FormulaId]) {
        self.book_mut().chain_reset(ids)
    }

    #[inline]
    pub(crate) fn chain_to_top(&mut self, fid: FormulaId) {
        self.book_mut().chain_to_top(fid)
    }

    #[inline]
    pub(crate) fn chain_top(&mut self) -> i64 {
        self.book_mut().chain_top()
    }

    #[inline]
    pub(crate) fn fast_leaves(&mut self, fid: FormulaId) {
        self.book_mut().fast_leaves(fid)
    }

    #[inline]
    pub(crate) fn link_formula(&mut self, fid: FormulaId) {
        self.book_mut().link_formula(fid)
    }

    #[inline]
    pub(crate) fn relink_from_precedents(&mut self, fid: FormulaId) {
        self.book_mut().relink_from_precedents(fid)
    }

    #[inline]
    pub(crate) fn set_dirty(&mut self, fid: FormulaId, dirty: bool) {
        self.book_mut().set_dirty(fid, dirty)
    }

    #[inline]
    pub(crate) fn unlink_formula(&mut self, fid: FormulaId) {
        self.book_mut().unlink_formula(fid)
    }
}
impl Workbook {
    pub fn debug_chain(&self) -> String {
        self.debug_chain_with(false)
    }

    pub fn debug_chain_keys(&self) -> String {
        self.debug_chain_with(true)
    }

    pub fn debug_formula_state(&self) -> String {
        let mut trees: std::collections::HashMap<*const xlcalc_formula::formula::Formula, usize> =
            std::collections::HashMap::new();
        let mut out = format!(
            "pass={} frees={} entered={:?} sbr={:?}
",
            self.calc.state.pass,
            self.calc.state.frees,
            xlcalc_calc::calc::pending_formulas(self.book()),
            self.calc.sbr
        );
        for g in self.model.formula_ids() {
            let f = self.model.formula(g);
            let fh = self.model.hot(g);
            let n = trees.len();
            let tree = *trees.entry(std::sync::Arc::as_ptr(&f.formula)).or_insert(n);
            out.push_str(&format!(
                "{g} {} seq={} stored={} dirty={} stack={} active={} kept={} dyn={:?} tree={tree} {:?}\n",
                f.addr.a1(),
                fh.seq,
                f.stored,
                fh.dirty,
                fh.on_stack,
                fh.active,
                fh.spill_kept,
                f.formula.dynamic.get(),
                f.value
            ));
        }
        out
    }

    fn debug_chain_with(&self, keys: bool) -> String {
        let mut out = Vec::new();
        for (&k, &g) in self.calc.state.chain.iter() {
            if !self.book().chain_holds(k, g) {
                continue;
            }
            let f = self.model.formula(g);
            let a = f.addr;
            if keys {
                out.push(format!("{k}:"));
            }
            match f.array {
                Some((rows, cols)) => {
                    out.push(format!("{}{{}}", a.a1()));
                    if rows * cols > 1 {
                        for r in 0..rows {
                            for c in 0..cols {
                                out.push(
                                    xlcalc_core::address::CellAddr::new(
                                        a.sheet,
                                        a.row + r,
                                        a.col + c,
                                    )
                                    .a1(),
                                );
                            }
                        }
                    }
                }
                None if f.spill.is_some() || matches!(f.value, xlcalc_core::Value::Array(_)) => {
                    out.push(format!("{}{{}}", a.a1()))
                }
                None => out.push(a.a1()),
            }
        }
        out.join(" ")
    }
}
