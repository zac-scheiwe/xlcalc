use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;

impl crate::host::BookRef<'_> {
    pub fn guess_list_header(&self, sheet: SheetId, rect: Rect, autosel: bool) -> Option<u32> {
        let (c0, c1) = (rect.c0, rect.c1);
        let differs = |r: u32| {
            r < rect.r1
                && !self.hdr_row_gappy(sheet, r, c0, c1)
                && !self.hdr_rows_identical(sheet, r, c0, c1)
        };
        if differs(rect.r0) {
            Some(rect.r0)
        } else if rect.r0 > 0
            && !self.hdr_row_gappy(sheet, rect.r0 - 1, c0, c1)
            && !self.hdr_rows_identical(sheet, rect.r0 - 1, c0, c1)
        {
            None
        } else if autosel && differs(rect.r0 + 1) {
            Some(rect.r0 + 1)
        } else {
            None
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn guess_header_above(&self, sheet: SheetId, rect: Rect) -> bool {
        let (c0, c1) = (rect.c0, rect.c1);
        let heads = |r: u32| {
            !self.hdr_row_gappy(sheet, r, c0, c1) && !self.hdr_rows_identical(sheet, r, c0, c1)
        };
        let first_heads = rect.r0 < rect.r1 && heads(rect.r0);
        rect.r0 > 0 && !first_heads && heads(rect.r0 - 1)
    }
}
impl crate::host::BookRef<'_> {
    pub fn hdr_row_gappy(&self, sheet: SheetId, r: u32, c0: u32, c1: u32) -> bool {
        let filled: Vec<bool> = (c0..=c1)
            .map(|c| !matches!(self.value(CellAddr::new(sheet, r, c)), Value::Blank))
            .collect();
        match (
            filled.iter().position(|&f| f),
            filled.iter().rposition(|&f| f),
        ) {
            (Some(a), Some(b)) => filled[a..=b].iter().any(|&f| !f),
            _ => true,
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn hdr_rows_identical(&self, sheet: SheetId, r: u32, c0: u32, c1: u32) -> bool {
        fn kind(v: &Value) -> u8 {
            match v {
                Value::Blank => 0,
                Value::Number(_) => 1,
                Value::Text(_) => 2,
                Value::Bool(_) => 3,
                Value::Error(_) => 4,
                _ => 5,
            }
        }
        let cased = |ch: char| ch.is_uppercase() || ch.is_lowercase();
        for c in c0..=c1 {
            let (a, b) = (CellAddr::new(sheet, r, c), CellAddr::new(sheet, r + 1, c));
            let (va, vb) = (self.value(a), self.value(b));
            let (ka, kb) = (kind(&va), kind(&vb));
            if ka == 0 || kb == 0 {
                continue;
            }
            if ka != kb || self.model.number_format(a) != self.model.number_format(b) {
                return false;
            }

            let (sa, sb) = (self.model.cell_style(a), self.model.cell_style(b));
            let fill = |s: &xlcalc_core::style::Style| {
                (
                    s.fill.pattern,
                    s.fill.color,
                    s.fill.pattern_color,
                    s.fill.raw.clone(),
                )
            };
            if sa.font != sb.font || sa.alignment != sb.alignment || fill(sa) != fill(sb) {
                return false;
            }
            if let (Value::Text(ta), Value::Text(tb)) = (&va, &vb) {
                let caps = ta.chars().any(cased)
                    && ta.chars().filter(|&ch| cased(ch)).all(char::is_uppercase);
                if caps && tb.chars().any(|ch| cased(ch) && !ch.is_uppercase()) {
                    return false;
                }
            }
        }
        true
    }
}
