use super::FormulaId;

impl crate::workbook::Model {
    pub fn live_formula(&self, fid: FormulaId) -> bool {
        self.formulas.get(fid as usize).is_some_and(|f| f.is_some())
    }
}
