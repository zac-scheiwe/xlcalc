use xlcalc_core::address::SheetId;

impl crate::workbook::Model {
    pub fn by_name(&self, mut sheets: Vec<SheetId>) -> Vec<SheetId> {
        sheets.retain(|&s| self.sheet(s).is_some());
        sheets.sort_by(|&a, &b| match (self.sheet(a), self.sheet(b)) {
            (Some(x), Some(y)) => xlcalc_core::text::compare_ci(&x.name, &y.name),
            _ => std::cmp::Ordering::Equal,
        });
        sheets
    }
}
