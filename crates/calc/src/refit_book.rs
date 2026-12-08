use xlcalc_core::style::Style;
use xlcalc_core::Value;
use xlcalc_model::refit::*;
impl crate::host::BookRef<'_> {
    pub fn refit_rows_after(&self, snap: &FormatSnap, test: RefitTest) -> Vec<u32> {
        let changed = |old: &Style, new: &Style| match test {
            RefitTest::Xf { .. } => xf_ifnt_changed(old, new),
            RefitTest::HorizontalBorder => border_gate(old, new),
        };
        let font_put = test == RefitTest::Xf { font_put: true };
        let mut rows: Vec<u32> = Vec::new();
        for (a, old) in &snap.cells {
            let text = font_put && matches!(self.model.value(*a), Value::Text(_));
            if (text || changed(old, self.model.cell_style(*a))) && !rows.contains(&a.row) {
                rows.push(a.row);
            }
        }
        let (c, old) = &snap.corner;
        if changed(old, self.model.cell_style(*c)) {
            let (r0, r1) = snap.rows;
            let cap = r1.min(r0.saturating_add(10_000));
            let fresh: Vec<u32> = (r0..=cap).filter(|r| !rows.contains(r)).collect();
            rows.extend(fresh);
        }
        rows
    }
}
