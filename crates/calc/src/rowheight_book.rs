use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;

impl crate::host::BookRef<'_> {
    pub fn holds_wrapped_text(&self, sheet: SheetId, rect: xlcalc_core::address::Rect) -> bool {
        let rect = self
            .model
            .used_range(sheet)
            .and_then(|u| rect.intersection(&u))
            .unwrap_or(rect);
        if u64::from(rect.r1 - rect.r0 + 1) * u64::from(rect.c1 - rect.c0 + 1) > 10_000 {
            return false;
        }
        (rect.r0..=rect.r1).any(|r| {
            (rect.c0..=rect.c1).any(|c| {
                let a = CellAddr::new(sheet, r, c);
                matches!(self.value(a), Value::Text(t) if t.contains('\n') || self.model.cell_style(a).alignment.wrap)
            })
        })
    }
}
