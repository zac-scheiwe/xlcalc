pub use crate::calc_state::{
    Calc, CalcOptions, CalcState, CalcStats, RetryWhy, ScratchBook, Settle,
};
pub use op::Op;
pub mod api_book;
pub mod chain;
pub mod ext_book;
pub(crate) mod op;
pub mod passes;
pub mod sbr;
pub mod sheetops_book;
pub mod tables_book;

use crate::graph::collect_precedents;
use crate::host::BookMut;
use std::sync::atomic::Ordering as AtomicOrdering;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_formula::formula::{self, Formula};
use xlcalc_model::workbook::CompileEnv;
use xlcalc_model::workbook::EditError;
use xlcalc_model::workbook::FormulaId;
impl crate::host::BookRef<'_> {
    pub fn compile_xlm(
        &self,
        text: &str,
        host: CellAddr,
    ) -> Result<std::sync::Arc<Formula>, EditError> {
        let env = CompileEnv {
            mode: formula::CompileMode {
                force_macro: true,
                no_bang: true,
                ..Default::default()
            },
            ..self.compile_env()
        };
        self.model
            .compile_normalized(text, host, env)
            .map(|(f, _)| std::sync::Arc::new(f))
    }
}
impl BookMut<'_> {
    #[inline]
    pub fn set_dirty(&mut self, fid: FormulaId, dirty: bool) {
        let h = self.model.hot_mut(fid);
        if h.dirty == dirty {
            return;
        }
        h.dirty = dirty;
        let a = h.addr();
        if dirty && self.calc.state.walk.tracking() {
            self.calc.state.walk.dirtied.push(fid);
        } else if dirty && self.calc.state.walk.in_use() {
            self.calc.state.walk.ran_dirty.push(fid);
        }

        let guess = (a.sheet.0 as usize).wrapping_sub(1);
        let at = if self
            .model
            .sheets
            .get(guess)
            .is_some_and(|s| s.id == a.sheet)
        {
            Some(guess)
        } else {
            self.model.sheets.iter().position(|s| s.id == a.sheet)
        };
        if let Some(sh) = at.map(|i| &mut self.model.sheets[i]) {
            if dirty {
                sh.dirty.insert(a.row, a.col);
                sh.cells.note_unclean(a.col);
            } else {
                sh.dirty.remove(a.row, a.col);
            }
        }
    }
}
impl BookMut<'_> {
    pub fn link_formula(&mut self, fid: FormulaId) {
        let f = self.model.formula(fid);
        let precs = collect_precedents(self.book(), &f.formula, f.addr);
        let volatile = f.formula.volatile;
        self.calc.graph.add(fid, &precs);

        self.calc.state.level_cache = None;
        if volatile {
            self.calc.state.volatile.insert(fid);
            self.model.set_volatile(fid, true);
        }
        self.model.formula_mut(fid).precedents = precs;
    }

    pub fn link_formulas(&mut self, ids: &[FormulaId]) {
        let precs: Vec<xlcalc_model::workbook::precs::Precs> = {
            let book = self.book();
            let collect = |&fid: &FormulaId| {
                let f = book.model.formula(fid);
                collect_precedents(book, &f.formula, f.addr)
            };
            if rayon::current_num_threads() > 1 && ids.len() >= 1024 {
                use rayon::prelude::*;
                ids.par_iter().with_min_len(256).map(collect).collect()
            } else {
                ids.iter().map(collect).collect()
            }
        };
        self.calc
            .graph
            .add_many(ids.iter().zip(&precs).map(|(&fid, p)| (fid, &p[..])));

        self.calc.state.level_cache = None;
        for (&fid, precs) in ids.iter().zip(precs) {
            if self.model.formula(fid).formula.volatile {
                self.calc.state.volatile.insert(fid);
                self.model.set_volatile(fid, true);
            }
            self.model.formula_mut(fid).precedents = precs;
        }
    }

    pub fn relink_from_precedents(&mut self, fid: FormulaId) {
        let (precs, volatile) = {
            let mut f = self.model.formula_mut(fid);
            (std::mem::take(&mut f.precedents), f.formula.volatile)
        };
        self.calc.graph.add(fid, &precs);

        self.calc.state.level_cache = None;
        if volatile {
            self.calc.state.volatile.insert(fid);
            self.model.set_volatile(fid, true);
        }
        self.model.formula_mut(fid).precedents = precs;
    }

    pub fn unlink_formula(&mut self, fid: FormulaId) {
        let precs = std::mem::take(&mut self.model.formula_mut(fid).precedents);
        self.calc.graph.remove(fid, &precs);
        self.calc.state.level_cache = None;
        self.calc.state.volatile.remove(&fid);
        self.model.set_volatile(fid, false);
        self.calc.state.host_volatile.remove(&fid);
        self.calc.state.circular.remove(&fid);
    }
}
impl crate::host::BookRef<'_> {
    pub fn value(&self, addr: CellAddr) -> Value {
        let (fid, row, col) = match self.model.read_cell(addr) {
            xlcalc_model::workbook::CellRead::Done(v) => return v,
            xlcalc_model::workbook::CellRead::Formula(fid, row, col) => (fid, row, col),
        };
        if self.calc.state.unseen.hides_own(addr) {
            return Value::Blank;
        }
        let f = self.model.formula(fid);
        let h = self.model.hot(fid);
        let uncalculated =
            h.dirty && !h.active || self.calc.state.unseen.is_late(fid, self.calc.state.pass);
        if uncalculated && self.calc.state.unseen.hides(addr) {
            return Value::Blank;
        }
        f.value_at(row, col)
    }
}
impl crate::host::BookRef<'_> {
    pub fn formula_text(&self, addr: CellAddr) -> Option<String> {
        let (fid, host) = match self.model.formula_at(addr) {
            Some(f) => (f, addr),
            None => {
                let (f, _) = self.model.array_at(addr)?;
                (f, self.model.formula(f).addr)
            }
        };
        let root = &self.model.formula(fid).formula.root;
        if !xlcalc_formula::formula_print::printable(root) {
            return Some(String::new());
        }
        Some(format!("={}", self.print_node(root, host)))
    }
}
impl crate::host::BookRef<'_> {
    pub fn random(&self) -> f64 {
        splitmix(
            self.calc
                .state
                .rng
                .fetch_add(crate::volpre::GAMMA, AtomicOrdering::Relaxed)
                .wrapping_add(crate::volpre::GAMMA),
        )
    }
}

pub(crate) fn splitmix(mut z: u64) -> f64 {
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    z ^= z >> 31;
    (z >> 11) as f64 / (1u64 << 53) as f64
}
impl crate::host::BookRef<'_> {
    pub fn compile_formula(&self, text: &str, host: CellAddr) -> Result<Formula, EditError> {
        self.model
            .compile_normalized(text, host, self.compile_env())
            .map(|(f, _)| f)
    }
}
impl<'a> crate::host::BookRef<'a> {
    pub fn compile_env(&self) -> CompileEnv<'a> {
        CompileEnv {
            function_host: self
                .calc
                .function_host
                .as_deref()
                .map(|h| h as &dyn xlcalc_model::workbook::HostNames),
            eager_text: self.calc.options.eager_text,
            mode: formula::CompileMode::default(),
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn has_apostrophe(&self, addr: CellAddr) -> bool {
        match self.value(addr) {
            Value::Text(t) => self.model.apostrophe.get(&addr).is_some_and(|a| *a == t),
            _ => false,
        }
    }
}
impl<'a> crate::host::BookRef<'a> {
    pub fn input_env(&self) -> xlcalc_fnlib::coerce::ParseEnv<'a> {
        xlcalc_fnlib::coerce::ParseEnv {
            locale: self
                .calc
                .state
                .input_locale
                .as_ref()
                .unwrap_or(&self.model.locale),
            date_system: self.model.settings.date_system,
            current_year: self.calc.state.current_year,
            iso_t: false,
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn name_referred_to(&self, upper: &str) -> bool {
        if self.calc.graph.name_seen(upper) {
            return true;
        }

        self.model.formula_ids().any(|fid| {
            let mut hit = false;
            formula::walk(&self.model.formula(fid).formula.root, &mut |n| {
                hit |=
                    matches!(n, formula::Node::Name { key, .. } if key.eq_ignore_ascii_case(upper));
            });
            hit
        })
    }
}
impl crate::host::BookRef<'_> {
    pub fn save_calculates(&self) -> bool {
        self.calc.state.sheet_calc_pending || !self.calc.state.circular.is_empty()
    }
}
impl crate::host::BookRef<'_> {
    pub fn circular_ref_on(&self, sheet: SheetId) -> Option<CellAddr> {
        if self.calc.state.circ_iterating {
            None
        } else {
            self.calc
                .state
                .circular_ref
                .iter()
                .copied()
                .find(|c| c.sheet == sheet)
        }
    }
}
