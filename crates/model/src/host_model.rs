impl crate::workbook::Model {
    pub fn note_dot_notation_name(&mut self, text: &str) {
        self.names.note_hidden(text.trim());
    }
}
