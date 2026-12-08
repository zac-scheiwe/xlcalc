impl crate::workbook::Model {
    pub fn sbr_forget_lists(&mut self) {
        for t in &mut self.tables {
            t.sbr_lists = None;
        }
    }
}
