use crate::workbook::Workbook;
use xlcalc_model::workbook::pivot_data::{PivotLayout, PivotTable};

impl Workbook {
    pub fn pivot_add(&mut self, table: PivotTable, place: PivotLayout) -> usize {
        self.model.pivot_add(table, place)
    }

    pub fn pivot_set_layout(&mut self, ti: usize, place: PivotLayout) {
        self.model.pivot_set_layout(ti, place);
    }

    pub fn pivot_forget(&mut self, ti: usize, orphan: bool) {
        self.model.pivot_forget(ti, orphan);
    }

    pub fn refresh_getpivotdata(&mut self) {
        if self.model.settings.mode != xlcalc_model::workbook::CalcMode::Manual {
            return;
        }
        let fids: Vec<xlcalc_model::workbook::FormulaId> = self
            .calc
            .state
            .volatile
            .iter()
            .copied()
            .filter(|f| {
                let a = self.model.formula(*f).addr;
                self.book()
                    .formula_text(a)
                    .is_some_and(|t| t.to_ascii_uppercase().contains("GETPIVOTDATA"))
            })
            .collect();
        if !fids.is_empty() {
            xlcalc_calc::calc::recalc_pending(&mut self.book_mut(), &fids, false);
        }
    }
}
