use crate::Workbook;
use xlcalc_core::address::SheetId;
use xlcalc_model::workbook::slicer_model::SlicerGone;

impl Workbook {
    pub(crate) fn slicers_finish(&mut self, gone: SlicerGone) {
        for name in gone.names {
            let _ = self.delete_name(&name, None);
        }
        for (sheet, shape) in gone.shapes {
            self.delete_shape(sheet, shape);
        }
    }

    pub(crate) fn slicers_drop_shapes(&mut self, sheet: SheetId, gone: &[u32]) {
        if self.model.doc().slicer_caches.is_empty() {
            return;
        }
        let g = self.model.doc_mut().slicers_drop_shapes(sheet, gone);
        self.slicers_finish(g);
    }

    pub(crate) fn slicers_drop_table(&mut self, name: &str) {
        if self.model.doc().slicer_caches.is_empty() {
            return;
        }
        let g = self.model.doc_mut().slicers_drop_table(name);
        self.slicers_finish(g);
    }

    pub(crate) fn slicers_drop_sheet(&mut self, sheet: SheetId) {
        if self.model.doc().slicer_caches.is_empty() {
            return;
        }
        let g = self.model.slicers_drop_sheet(sheet);
        self.slicers_finish(g);
    }
}
