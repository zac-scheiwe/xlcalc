use xlcalc_core::address::CellAddr;

use crate::workbook::Entry;
use xlcalc_core::Value;
impl crate::workbook::Model {
    pub fn xlm_store(&mut self, addr: CellAddr, v: Value) {
        if let Some(fid) = self.formula_at(addr) {
            self.formula_mut(fid).value = v;
        }
    }
}
impl crate::workbook::Model {
    pub fn xlm_has_cell(&self, addr: CellAddr) -> bool {
        self.sheet(addr.sheet).is_some_and(|s| {
            matches!(
                s.cells.get(addr.row, addr.col),
                Some(Entry::Const(_) | Entry::Formula(_))
            )
        })
    }
}
