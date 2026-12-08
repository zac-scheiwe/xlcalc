use xlcalc_core::address::SheetId;

impl crate::workbook::Model {
    pub fn drop_total_break(&mut self, sheet: SheetId, row: u32) {
        self.doc.delete_page_break(sheet, true, row + 1);
    }
}
