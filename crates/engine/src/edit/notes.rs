use crate::workbook::Workbook;
use xlcalc_core::address::CellAddr;

impl Workbook {
    pub fn note_add(
        &mut self,
        at: CellAddr,
        text: &str,
        author: &str,
        visible: bool,
    ) -> Option<u32> {
        let id = self
            .model
            .doc_mut()
            .note_load(at, text, author, visible, 0)?;
        self.model.keep_note_cell(at);
        Some(id)
    }
}
