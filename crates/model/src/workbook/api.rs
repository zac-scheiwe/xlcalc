use xlcalc_core::address::{CellAddr, Rect, SheetId};

use crate::workbook::CalcMode;
use xlcalc_core::number::format_general;
use xlcalc_core::Value;
use xlcalc_numfmt::NumberFormat;
impl crate::workbook::Model {
    pub fn display_text(&self, addr: CellAddr) -> String {
        self.shown_text_of(addr, self.value(addr))
    }

    pub fn shown_text_of(&self, addr: CellAddr, v: Value) -> String {
        match &v {
            Value::Blank => return String::new(),
            Value::Error(e) => return e.to_string(),
            _ => {}
        }
        let code = self.number_format(addr);
        if code.eq_ignore_ascii_case("general") {
            return match &v {
                Value::Number(n) => format_general(*n),
                Value::Text(s) => s.to_string(),
                Value::Bool(b) => if *b { "TRUE" } else { "FALSE" }.into(),
                _ => "#VALUE!".into(),
            };
        }
        match NumberFormat::parse(code) {
            Ok(f) => match f.format(&v, &self.locale, self.settings.date_system) {
                Ok(r) => r.text,
                Err(_) => "#####".into(),
            },
            Err(_) => match &v {
                Value::Number(n) => format_general(*n),
                Value::Text(s) => s.to_string(),
                _ => String::new(),
            },
        }
    }
}
impl crate::workbook::Model {
    pub fn used_range(&self, sheet: SheetId) -> Option<Rect> {
        let sh = self.sheet(sheet)?;
        match (sh.cells.bounds(), sh.spills.bounds()) {
            (Some(a), Some(b)) => Some(a.union_bounds(&b)),
            (Some(a), None) | (None, Some(a)) => Some(a),
            (None, None) => None,
        }
    }

    pub fn ever_used(&self, sheet: SheetId) -> Option<Rect> {
        let cells = self.sheet(sheet)?.cells.sticky_bounds();
        match (cells, self.cellfmt.sticky.get(&sheet)) {
            (Some(a), Some(b)) => Some(a.union_bounds(b)),
            (a, b) => a.or(b.copied()),
        }
    }

    pub fn data_beside(&self, sheet: SheetId, rect: Rect, insert: bool) -> (bool, bool) {
        let Some(sh) = self.sheet(sheet) else {
            return (false, false);
        };
        let (mut right, mut below) = (false, false);
        for (r, c, _) in sh.cells.iter() {
            let past_c = if insert { c >= rect.c0 } else { c > rect.c1 };
            let past_r = if insert { r >= rect.r0 } else { r > rect.r1 };
            right |= (rect.r0..=rect.r1).contains(&r) && past_c;
            below |= (rect.c0..=rect.c1).contains(&c) && past_r;
        }
        (right, below)
    }
}
impl crate::workbook::Model {
    pub fn is_semiautomatic(&self) -> bool {
        self.settings.mode == CalcMode::Automatic && self.settings.except_tables
    }
}
