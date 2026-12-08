use crate::workbook::Workbook;
use xlcalc_core::address::SheetId;
use xlcalc_core::Value;
use xlcalc_model::rowheight::*;
impl Workbook {
    pub fn holds_text(&self, sheet: SheetId, rect: xlcalc_core::address::Rect) -> bool {
        self.model.rect_any(sheet, rect, |_, a| {
            matches!(self.book().value(a), Value::Text(_))
        })
    }
}
impl Workbook {
    pub fn set_row_height(&mut self, sheet: SheetId, r0: u32, r1: u32, h: f64) -> Option<()> {
        let h8 = points_to_h8(h)?;
        if h8 == 0 {
            if let Some(v) = self.model.doc_mut().sheet_doc_get_mut(sheet) {
                for r in r0..=r1 {
                    v.row_h.remove(&r);
                }
            }
            self.set_rows_hidden(sheet, r0, r1 - r0 + 1, true).ok()?;
            return Some(());
        }
        if (r0..=r1).any(|r| self.model.row_hidden(sheet, r)) {
            self.set_rows_hidden(sheet, r0, r1 - r0 + 1, false).ok()?;
        }
        self.model.mark_rows(sheet, r0, r1, true);
        let v = self.model.doc_mut().sheet_doc_mut(sheet);
        for r in r0..=r1 {
            v.row_h.insert(
                r,
                RowHt {
                    custom: Some(h8),
                    frozen: None,
                    stale: None,
                },
            );
        }
        Some(())
    }

    pub fn autofit_rows(&mut self, sheet: SheetId, r0: u32, r1: u32) {
        if (r0..=r1).any(|r| self.model.row_hidden(sheet, r)) {
            let _ = self.set_rows_hidden(sheet, r0, r1 - r0 + 1, false);
        }
        if let Some(v) = self.model.doc_mut().sheet_doc_get_mut(sheet) {
            let keys: Vec<u32> = v.row_h.range(r0..=r1).map(|(k, _)| *k).collect();
            for k in keys {
                v.row_h.remove(&k);
            }
        }
    }
}
