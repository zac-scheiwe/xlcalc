use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::rich::*;
impl<'a> crate::host::BookRef<'a> {
    pub fn rich_text(&self, at: CellAddr) -> Option<&'a RichText> {
        let rich = self
            .model
            .doc()
            .rich
            .get(&at.sheet)?
            .get(&(at.row, at.col))?;
        let live = self.formula_text(at).is_none()
            && matches!(self.value(at), Value::Text(t) if *t == *rich.text);
        live.then_some(rich)
    }
}
impl crate::host::BookRef<'_> {
    pub fn rich_cells(&self, sheet: SheetId, r: Rect) -> Vec<(u32, u32)> {
        let Some(m) = self.model.doc().rich.get(&sheet) else {
            return Vec::new();
        };
        m.range((r.r0, 0)..=(r.r1, u32::MAX))
            .map(|(k, _)| *k)
            .filter(|&(row, col)| {
                r.contains(row, col) && self.rich_text(CellAddr::new(sheet, row, col)).is_some()
            })
            .collect()
    }
}
