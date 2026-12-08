use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_model::workbook::ext::*;
use xlcalc_model::workbook::SheetKind;
impl crate::host::BookRef<'_> {
    pub fn ext_link_order(&self) -> Vec<usize> {
        let used = self.model.ext_used_links();
        let mut st = self.model.ext_lock();
        let mut keyed: Vec<(usize, usize)> = used
            .into_iter()
            .map(|l| {
                let p = st.links[l].path.clone();
                (st.slot(&p), l)
            })
            .collect();
        keyed.sort_unstable();
        keyed.into_iter().map(|(_, l)| l).collect()
    }
}
impl crate::host::BookRef<'_> {
    pub fn values_snapshot(&self) -> Vec<ExtSheetData> {
        self.model
            .sheets
            .iter()
            .filter(|s| s.kind == SheetKind::Worksheet)
            .map(|s| {
                let mut cells = Vec::new();
                if let Some(b) = s.cells.bounds() {
                    for r in b.r0..=b.r1 {
                        for c in b.c0..=b.c1 {
                            match self.value(CellAddr::new(s.id, r, c)) {
                                Value::Blank => {}
                                v => cells.push((r, c, v)),
                            }
                        }
                    }
                }
                ExtSheetData {
                    name: s.name.clone(),
                    cells,
                }
            })
            .collect()
    }
}
