use crate::op::cmdstate::CommandState;
use crate::op::cmdstate::TtcBlock;
use crate::op::options::{EditOptions, EditStats};
use std::sync::Arc;
use xlcalc_calc::host::{BookMut, BookRef};
use xlcalc_calc::workbook::Calc;
use xlcalc_formula::formula::Formula;
use xlcalc_model::workbook::FormulaId;
use xlcalc_model::workbook::Model;

pub struct Workbook {
    pub(crate) model: Model,

    pub(crate) calc: Calc,

    pub(crate) cmd: CommandState,

    pub(crate) edit_options: EditOptions,

    pub(crate) edit_stats: EditStats,
}
impl Default for Workbook {
    fn default() -> Self {
        Workbook::new()
    }
}
impl Workbook {
    pub(crate) fn formula_key_of(&self, f: &Arc<Formula>) -> Arc<str> {
        let addr = Arc::as_ptr(f) as usize;
        let mut c = self.model.key_cache.lock().unwrap();
        if let Some((_, k)) = c.get(&addr) {
            return k.clone();
        }
        if c.len() >= 1 << 16 {
            c.retain(|_, (a, _)| Arc::strong_count(a) > 1);
        }
        let k: Arc<str> = Arc::from(format!("{:?}", f.root));
        c.insert(addr, (f.clone(), k.clone()));
        k
    }

    pub(crate) fn formula_key(&self, fid: FormulaId) -> Arc<str> {
        self.formula_key_of(&self.model.formula(fid).formula)
    }

    pub fn set_insert_format_below(&mut self, on: bool) {
        self.cmd.insert_format_below = on;
    }

    pub fn insert_format_below(&self) -> bool {
        self.cmd.insert_format_below
    }

    pub fn set_ttc_block(&mut self, block: Option<TtcBlock>) {
        self.cmd.ttc_block = block;
    }

    #[inline]
    pub fn model(&self) -> &Model {
        &self.model
    }

    #[inline]
    pub fn doc(&self) -> &xlcalc_model::doc::DocData {
        self.model.doc()
    }

    #[inline]
    pub fn doc_mut(&mut self) -> &mut xlcalc_model::doc::DocData {
        self.model.doc_mut()
    }

    pub fn set_options_from_env(&mut self) {
        self.calc
            .set_options(xlcalc_calc::workbook::CalcOptions::from_env());
        self.edit_options = EditOptions::from_env();
    }

    pub fn edit_options_mut(&mut self) -> &mut EditOptions {
        &mut self.edit_options
    }

    pub fn edit_stats(&self) -> &EditStats {
        &self.edit_stats
    }

    pub fn empty() -> Workbook {
        Workbook::with_model(xlcalc_model::workbook::Model::new())
    }

    pub(crate) fn with_model(model: Model) -> Workbook {
        Workbook {
            model,
            calc: Calc::new(),
            cmd: CommandState {
                ttc_block: None,
                insert_format_below: false,
                legacy_entry: false,
                math_error: false,
                share_plan: None,
            },
            edit_options: Default::default(),
            edit_stats: Default::default(),
        }
    }
}
impl<'a> From<&'a Workbook> for BookRef<'a> {
    fn from(wb: &'a Workbook) -> BookRef<'a> {
        wb.book()
    }
}
impl Workbook {
    #[inline]
    pub(crate) fn book_mut(&mut self) -> BookMut<'_> {
        BookMut {
            model: &mut self.model,
            calc: &mut self.calc,
        }
    }

    pub fn book(&self) -> BookRef<'_> {
        BookRef {
            model: &self.model,
            calc: &self.calc,
        }
    }
}
