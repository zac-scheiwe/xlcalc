use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::style::{BorderLine, HAlign, Style, VAlign};

pub const SNAP_CELLS: u64 = 10_000;

pub fn breaks_lines(s: &Style) -> bool {
    let a = &s.alignment;
    a.wrap
        || a.rotation != 0
        || matches!(a.horizontal, HAlign::Justify | HAlign::Distributed)
        || matches!(a.vertical, VAlign::Justify | VAlign::Distributed)
}

pub fn xf_ifnt_changed(old: &Style, new: &Style) -> bool {
    old.font != new.font
        || old.alignment.vertical != new.alignment.vertical
        || breaks_lines(old)
        || breaks_lines(new)
}

pub fn border_dy(l: BorderLine) -> u8 {
    match l {
        BorderLine::None
        | BorderLine::Thin
        | BorderLine::Dashed
        | BorderLine::Dotted
        | BorderLine::DashDot
        | BorderLine::DashDotDot => 1,
        BorderLine::Hair => 0,
        BorderLine::Medium
        | BorderLine::MediumDashed
        | BorderLine::MediumDashDot
        | BorderLine::MediumDashDotDot
        | BorderLine::SlantDashDot => 2,
        BorderLine::Thick | BorderLine::Double => 3,
    }
}

pub fn border_gate(old: &Style, new: &Style) -> bool {
    let (ot, ob) = (old.borders.top.line, old.borders.bottom.line);
    let (nt, nb) = (new.borders.top.line, new.borders.bottom.line);
    (ot != nt || ob != nb) && (border_dy(ot) != border_dy(nt) || border_dy(ob) != border_dy(nb))
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum RefitTest {
    Xf { font_put: bool },

    HorizontalBorder,
}

pub struct FormatSnap {
    pub rows: (u32, u32),

    pub cells: Vec<(CellAddr, Style)>,

    pub corner: (CellAddr, Style),
}
impl crate::workbook::Model {
    pub fn format_snapshot(&self, sheet: xlcalc_core::address::SheetId, rect: Rect) -> FormatSnap {
        let corner = CellAddr::new(sheet, rect.r0, rect.c0);
        let clip = self
            .used_range(sheet)
            .and_then(|u| rect.intersection(&u))
            .filter(|c| u64::from(c.r1 - c.r0 + 1) * u64::from(c.c1 - c.c0 + 1) <= SNAP_CELLS);
        let mut cells = Vec::new();
        if let Some(c) = clip {
            for r in c.r0..=c.r1 {
                for col in c.c0..=c.c1 {
                    let a = CellAddr::new(sheet, r, col);
                    cells.push((a, self.cell_style(a).clone()));
                }
            }
        }
        FormatSnap {
            rows: (rect.r0, rect.r1),
            cells,
            corner: (corner, self.cell_style(corner).clone()),
        }
    }
}
