use crate::drawing::{pt_to_emu, Anchor, Emu4, Pos};
use xlcalc_core::address::{SheetId, MAX_COLS, MAX_ROWS};

pub type CellSpan = (u32, u32, u32, u32);

pub fn shifted(a: Anchor, rows: i64, cols: i64) -> Anchor {
    let go = |i: u32, d: i64, max: u32| (i64::from(i) + d).clamp(0, i64::from(max) - 1) as u32;
    Anchor {
        row: go(a.row, rows, MAX_ROWS),
        col: go(a.col, cols, MAX_COLS),
        ..a
    }
}
impl Pos {
    #[must_use]
    pub fn shifted(self, rows: i64, cols: i64) -> Pos {
        match self {
            Pos::Both { from, to } => Pos::Both {
                from: shifted(from, rows, cols),
                to: shifted(to, rows, cols),
            },
            Pos::One { from, w, h } => Pos::One {
                from: shifted(from, rows, cols),
                w,
                h,
            },
            abs @ Pos::Abs { .. } => abs,
        }
    }
}
impl crate::workbook::Model {
    pub fn object_span(&self, sheet: SheetId, pos: &Pos) -> CellSpan {
        let (x, y, w, h) = self.shape_rect_emu(sheet, pos);
        let (from, to) = match pos {
            Pos::Both { from, to } => (*from, *to),
            Pos::One { from, .. } => (*from, self.xy_anchor(sheet, x + w, y + h)),
            Pos::Abs { .. } => (
                self.xy_anchor(sheet, x, y),
                self.xy_anchor(sheet, x + w, y + h),
            ),
        };
        let last = |i: u32, off: i64, first: u32| {
            if off == 0 {
                i.saturating_sub(1).max(first)
            } else {
                i
            }
        };
        (
            from.row,
            from.col,
            last(to.row, to.row_off, from.row),
            last(to.col, to.col_off, from.col),
        )
    }
}
impl crate::doc::DocData {
    pub fn control_anchor_put(&mut self, sheet: SheetId, spid: u32, pos: Pos) {
        self.control_anchors.insert((sheet, spid), pos);
    }

    pub fn control_anchor(&self, sheet: SheetId, spid: u32) -> Option<Pos> {
        self.control_anchors.get(&(sheet, spid)).copied()
    }
}
pub fn rect_emu(r: [f64; 4]) -> Emu4 {
    (
        pt_to_emu(r[0]),
        pt_to_emu(r[1]),
        pt_to_emu(r[2]),
        pt_to_emu(r[3]),
    )
}
