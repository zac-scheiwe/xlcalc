use super::sheetops::DEAD;
use xlcalc_core::address::SheetId;

impl crate::workbook::Model {
    pub fn external_sheet(&self, book: &str, name: &str) -> SheetId {
        self.ext_resolve(book, name).unwrap_or(DEAD)
    }
}
