use xlcalc_core::address::CellAddr;
use xlcalc_core::address::Rect;
use xlcalc_core::Value;
use xlcalc_formula::tspec::escape_column;
use xlcalc_formula::tspec::parse_spec;
use xlcalc_formula::tspec::Spec;
use xlcalc_model::workbook::tables::*;
impl crate::host::BookRef<'_> {
    pub fn table_text_area(
        &self,
        body: &str,
        host: CellAddr,
    ) -> Option<Result<xlcalc_fnlib::types::Area, xlcalc_core::XlError>> {
        let (tname, inner) = match body.find('[') {
            Some(i) if body.ends_with(']') => (&body[..i], Some(&body[i + 1..body.len() - 1])),
            _ => (body, None),
        };

        let t = self
            .model
            .tables
            .iter()
            .find(|t| xlcalc_core::text::eq_ordinal_ci(&t.disp, tname.trim()))?;
        let mut spec = match inner {
            None => Spec {
                items: xlcalc_formula::tspec::Items::DATA,
                ..Default::default()
            },
            Some(i) => parse_spec(i).ok()?,
        };
        if let Some((a, b)) = spec.cols.clone() {
            let canon = |c: &str| {
                t.columns
                    .iter()
                    .find(|x| xlcalc_core::text::eq_ordinal_ci(x, c))
                    .cloned()
            };
            spec.cols = Some((canon(&a)?, canon(&b)?));
        }
        let tn = t.name.clone();
        Some(crate::eval::refs::struct_rect(*self, &tn, &spec, host))
    }
}
impl crate::host::BookRef<'_> {
    pub fn list_row_append_free<'a>(&self, key: impl Into<TableKey<'a>>) -> bool {
        let Some(ti) = self.model.table_index(key.into()) else {
            return false;
        };
        let t = &self.model.tables[ti];
        if t.rect.r1 + 1 >= xlcalc_core::address::MAX_ROWS {
            return false;
        }
        let strip = Rect {
            r0: t.rect.r1 + 1,
            r1: t.rect.r1 + 1,
            ..t.rect
        };
        let sheet = t.sheet;
        let nonblank = (strip.c0..=strip.c1)
            .any(|c| !matches!(self.value(CellAddr::new(sheet, strip.r0, c)), Value::Blank));
        let cfv = self.model.doc().cfv_sheet(sheet);
        !(nonblank
            || self
                .model
                .tables
                .iter()
                .enumerate()
                .any(|(i, o)| i != ti && o.sheet == sheet && o.rect.intersects(&strip))
            || self
                .model
                .merges(sheet)
                .iter()
                .any(|m| m.intersects(&strip))
            || self.model.pivot_meeting(sheet, &strip).is_some()
            || cfv.is_some_and(|c| {
                c.dvs
                    .iter()
                    .any(|d| d.applies.iter().any(|r| r.intersects(&strip)))
                    || c.blocks
                        .iter()
                        .any(|b| b.areas.iter().any(|r| r.intersects(&strip)))
            })
            || self.model.views.get(&sheet).is_some_and(|v| {
                v.filters
                    .iter()
                    .any(|f| f.table.is_none() && f.rect.intersects(&strip))
            })
            || self
                .model
                .doc()
                .spark_groups(sheet)
                .iter()
                .any(|g| g.touches(&strip))
            || self.plain_refs_touch(sheet, strip))
    }
}
impl crate::host::BookRef<'_> {
    pub fn table_totals_calc<'a>(&self, key: impl Into<TableKey<'a>>, j: usize) -> i32 {
        let Some(ti) = self.model.table_index(key.into()) else {
            return 0;
        };
        let t = &self.model.tables[ti];
        let Some(name) = t.columns.get(j) else {
            return 0;
        };
        let entry = if t.totals {
            let a = CellAddr::new(t.sheet, t.rect.r1, t.rect.c0 + j as u32);
            self.formula_text(a)
        } else {
            let k = Table::auto_key(name);
            let hidden = t.tot_hidden.as_ref().unwrap_or(&t.tot_put);
            hidden
                .iter()
                .find(|(n, _)| *n == k)
                .and_then(|(_, x)| x.clone())
        };
        let Some(x) = entry else {
            return 0;
        };
        if let Some(code) = x.strip_prefix('\u{1}') {
            let c = code.parse::<u32>().unwrap_or(0);
            return TOTALS_CODES
                .iter()
                .position(|&x| x == c)
                .map_or(9, |n| n as i32 + 1);
        }
        if !x.starts_with('=') {
            return 0;
        }
        let col = escape_column(name);
        for (n, c) in TOTALS_CODES.iter().enumerate() {
            if x.eq_ignore_ascii_case(&format!("=SUBTOTAL({c},[{col}])")) {
                return n as i32 + 1;
            }
        }
        9
    }
}
