use crate::workbook::Workbook;
use xlcalc_core::address::{Rect, SheetId, MAX_ROWS};
impl Workbook {
    pub(crate) fn filter_title_skip(&self, sheet: SheetId, rect: Rect) -> u32 {
        let (r0, c0, c1) = (rect.r0, rect.c0, rect.c1);
        let heads = |r: u32| {
            !self.book().hdr_row_gappy(sheet, r, c0, c1)
                && !self.book().hdr_rows_identical(sheet, r, c0, c1)
        };
        if r0 >= rect.r1 || r0 + 1 >= MAX_ROWS || heads(r0) || (r0 > 0 && heads(r0 - 1)) {
            return r0;
        }
        if r0 + 2 < MAX_ROWS && heads(r0 + 1) {
            r0 + 1
        } else {
            r0
        }
    }

    pub fn subtotal_header(&self, sheet: SheetId, rect: Rect, autosel: bool) -> (u32, u32) {
        let (r0, c0, c1) = (rect.r0, rect.c0, rect.c1);
        let differs = |r: u32| {
            !self.book().hdr_row_gappy(sheet, r, c0, c1)
                && !self.book().hdr_rows_identical(sheet, r, c0, c1)
        };
        if differs(r0) {
            (r0, r0 + 1)
        } else if r0 > 0 && differs(r0 - 1) {
            (r0 - 1, r0)
        } else if autosel && differs(r0 + 1) {
            (r0 + 1, r0 + 2)
        } else {
            (r0, r0 + 1)
        }
    }
}
