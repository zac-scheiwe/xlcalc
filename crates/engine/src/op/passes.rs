use crate::workbook::Workbook;
use xlcalc_core::address::SheetId;
use xlcalc_model::workbook::CalcMode;
use xlcalc_model::workbook::RecalcReport;
impl Workbook {
    pub fn recalc_point(&mut self) -> RecalcReport {
        if self.model.settings.mode == CalcMode::Automatic {
            self.recalc_applied()
        } else {
            RecalcReport::default()
        }
    }

    pub(crate) fn recalc_if_dirtied<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        if self.model.settings.mode != CalcMode::Automatic {
            return f(self);
        }
        let before = self.calc.state.dirty_list.len();
        let outer = std::mem::replace(&mut self.calc.state.defer_entry, true);
        let r = f(self);
        self.calc.state.defer_entry = outer;
        if !outer && self.calc.state.dirty_list.len() > before {
            self.recalc_applied();
        }
        r
    }

    pub(crate) fn notify_cell_change(&mut self, sheet: SheetId) -> Option<RecalcReport> {
        if self.model.settings.mode != CalcMode::Automatic
            || self.calc.passes.notifying
            || !self.model.tables.iter().any(|t| t.sheet == sheet)
        {
            return None;
        }
        self.calc.passes.notifying = true;
        let r = self.recalc_applied();
        self.calc.passes.notifying = false;
        Some(r)
    }

    pub(crate) fn notify_cell_changes(&mut self, sheets: &[SheetId]) {
        for &s in sheets {
            self.notify_cell_change(s);
        }
    }

    pub(crate) fn silently<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        self.calc.passes.silent += 1;
        let r = f(self);
        self.calc.passes.silent -= 1;
        r
    }

    pub fn one_pass<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        if self.calc.passes.merge == 0 {
            self.calc.passes.merged = false;
        }
        self.calc.passes.merge += 1;
        let r = f(self);
        self.calc.passes.merge -= 1;
        r
    }

    pub(crate) fn in_last_pass<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        let merged = self.calc.passes.merged;
        self.calc.passes.merge += 1;
        self.calc.passes.merged = true;
        let r = f(self);
        self.calc.passes.merge -= 1;
        self.calc.passes.merged = merged;
        r
    }

    pub(crate) fn not_a_pass<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        self.calc.passes.internal += 1;
        let r = f(self);
        self.calc.passes.internal -= 1;
        r
    }
}
