use crate::workbook::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::view::filterfile::*;
use xlcalc_model::view::{date_filter_bounds, top_threshold, ColCrit};

impl Workbook {
    pub fn load_range_filter(&mut self, sheet: SheetId, file: &RangeFilterFile) -> bool {
        let taken = self
            .model
            .tables
            .iter()
            .any(|t| t.sheet == sheet && t.rect.intersects(&file.rect))
            || self
                .model
                .views
                .get(&sheet)
                .is_some_and(|v| v.filters.iter().any(|f| f.table.is_none()));
        if self.model.sheet(sheet).is_none() || taken {
            return false;
        }
        let mut f = self.new_range_filter(sheet, file.rect);
        let cols = f.rect.cols();
        install(&mut f, cols, file);
        f.extra.sort = file.sort.clone().map(|s| (f.rect, s));
        let v = self.model.view_mut(sheet);
        v.filter_sorted = f.extra.sort.is_some();
        v.filters.push(f);
        true
    }
}
impl Workbook {
    pub fn load_filter_mode(&mut self, sheet: SheetId) {
        let db = self.filter_db_ref(sheet);
        let v = self.model.view_mut(sheet);
        v.fm = true;
        if !v.filters.iter().any(|f| f.table.is_none()) {
            v.adv = db;
        }
        let mode = self.model.filter_mode_for_subtotal(sheet);
        self.model.view_mut(sheet).fm_last = mode;
    }

    pub(super) fn note_filter_values(&mut self, sheet: SheetId, only: Option<(usize, u32)>) {
        let Some(v) = self.model.views.get(&sheet) else {
            return;
        };
        let mut found: Vec<(usize, ColExtra)> = Vec::new();
        for (i, f) in v.filters.iter().enumerate() {
            let Some(rect) = self.model.filter_rect(sheet, f) else {
                continue;
            };
            let wanted = f
                .crit
                .iter()
                .filter(|(&field, _)| only.is_none_or(|o| o == (i, field)));
            for (&field, cc) in wanted {
                if let Some(value) = self.evaluated_value(sheet, rect, field, cc) {
                    let x = ColExtra {
                        key: key(cc),
                        value: Some(value),
                        loaded: None,
                    };
                    found.push((i, x));
                }
            }
        }
        for (i, x) in found {
            let columns = &mut self.model.view_mut(sheet).filters[i].extra.columns;
            columns.retain(|c| c.key != x.key);
            columns.push(x);
        }
    }

    fn evaluated_value(
        &self,
        sheet: SheetId,
        rect: Rect,
        field: u32,
        cc: &ColCrit,
    ) -> Option<(f64, Option<f64>)> {
        let op = cc.op.as_deref()?;
        let c1: f64 = cc.c1.as_deref()?.trim().parse().ok()?;
        let numbers = || -> Vec<f64> {
            (rect.r0 + 1..=rect.r1)
                .filter_map(
                    |r| match self.book().value(CellAddr::new(sheet, r, rect.c0 + field)) {
                        Value::Number(x) => Some(x),
                        _ => None,
                    },
                )
                .collect()
        };
        match op {
            "top10" | "bottom10" | "top10pct" | "bottom10pct" => {
                top_threshold(numbers(), op, c1).map(|t| (t, None))
            }
            "dynamic" if c1 >= 33.0 => {
                let n = numbers();
                (!n.is_empty()).then(|| (n.iter().sum::<f64>() / n.len() as f64, None))
            }
            "dynamic" => {
                let now = self
                    .calc
                    .state
                    .fixed_now
                    .unwrap_or_else(xlcalc_model::workbook::current_serial);
                let (lo, hi) = date_filter_bounds(
                    self.model.settings.date_system,
                    c1 as u32,
                    now.floor() as i64,
                )?;
                Some((lo as f64, Some(hi as f64)))
            }
            _ => None,
        }
    }
}
