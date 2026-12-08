use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_model::workbook::NameDef;
impl crate::host::BookRef<'_> {
    pub fn name_refers_to(&self, def: &NameDef) -> String {
        let (r, c) = self.model.active_cell();
        let host = CellAddr::new(def.scope.unwrap_or(SheetId(0)), r, c);
        self.print_node(&def.formula.root, host)
    }
}
