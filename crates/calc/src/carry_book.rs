use xlcalc_core::address::SheetId;
use xlcalc_model::carry::*;
use xlcalc_model::drawing::{Anchor, Pos};

impl crate::host::BookRef<'_> {
    pub fn shape_corners(&self, sheet: SheetId, pos: &Pos) -> [Anchor; 2] {
        let (x, y, w, h) = self.model.shape_rect_emu(sheet, pos);
        match pos {
            Pos::Both { from, to } => [*from, *to],
            Pos::One { from, .. } => [*from, self.model.xy_anchor(sheet, x + w, y + h)],
            Pos::Abs { .. } => [
                self.model.xy_anchor(sheet, x, y),
                self.model.xy_anchor(sheet, x + w, y + h),
            ],
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn control_rect(&self, sheet: SheetId, pos: &Pos, rect: [f64; 4]) -> [f64; 4] {
        let now = self.model.shape_rect_emu(sheet, pos);
        if now == rect_emu(rect) {
            return rect;
        }
        let pt = |v: i64| v as f64 / 12700.0;
        [pt(now.0), pt(now.1), pt(now.2), pt(now.3)]
    }
}
