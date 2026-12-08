use super::ModelBuilder;
use crate::view::filterfile::RangeFilterFile;
use crate::workbook::tables::Table;
use crate::workbook::{EditError, Entry};
use std::collections::BTreeSet;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;

#[derive(Clone, Debug)]
pub struct TableSpec {
    pub name: String,
    pub sheet: SheetId,

    pub rect: Rect,
    pub headers: bool,
    pub totals: bool,

    pub columns: Vec<String>,

    pub style: Option<(Option<String>, [bool; 4])>,

    pub filter: Option<RangeFilterFile>,
}

impl ModelBuilder {
    pub fn table(&mut self, spec: TableSpec) -> Result<(), EditError> {
        let TableSpec {
            name,
            sheet,
            rect,
            headers,
            totals,
            columns,
            style,
            filter,
        } = spec;
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if name.is_empty() || self.model.table_by_name(&name).is_some() {
            return Err(EditError::BadName(name));
        }
        let min_rows = u32::from(headers) + u32::from(totals) + 1;
        if rect.cols() as usize != columns.len()
            || rect.rows() < min_rows
            || self
                .model
                .tables
                .iter()
                .any(|t| t.sheet == sheet && t.rect.intersects(&rect))
        {
            return Err(EditError::Compile(
                "tables need a header row and a data row, and cannot overlap".into(),
            ));
        }

        if headers {
            for (i, n) in columns.iter().enumerate() {
                let a = CellAddr::new(sheet, rect.r0, rect.c0 + i as u32);
                if !matches!(self.model.value(a), Value::Text(ref t) if **t == **n) {
                    self.model
                        .sheet_mut(sheet)
                        .expect("sheet checked")
                        .cells
                        .set(a.row, a.col, Entry::Const(Value::from(n.as_str())));
                }
            }
            self.grow_cell_table_for_new_table(sheet, rect);
        }

        let mut body = rect;
        if totals {
            body.r1 -= 1;
        }
        self.model.tables_made += 1;
        let disp = self.model.unique_display_name(&name, None);
        let (style, stripes) = match style {
            Some((s, f)) => (s, f),
            None => (
                Some("TableStyleMedium2".to_string()),
                [true, false, false, false],
            ),
        };
        let id = self.model.fresh_table_id();
        let column_ids = (0..columns.len())
            .map(|_| self.model.fresh_column_id())
            .collect();
        self.model.tables.push(Table {
            id,
            name: name.clone(),
            disp,
            sheet,
            rect: body,
            totals: false,
            calc: vec![false; columns.len()],
            calc_key: Vec::new(),
            calc_snap: Vec::new(),
            column_ids,
            flags: vec![0; columns.len()],
            columns,
            headers,
            tot_put: Vec::new(),
            dxf: Vec::new(),
            tot_snap: None,
            tot_hidden: None,
            tot_fmts: None,
            show_filter: true,
            sort_state: false,
            list_sel: false,
            ins_rows: Vec::new(),
            emptied: false,
            fmt_snap: Vec::new(),
            hdr_fmt: None,
            style,
            stripes,
            comment: String::new(),

            sbr_lists: Some(BTreeSet::new()),
        });
        let ti = self.model.tables.len() - 1;
        let (ar, ac) = self.model.active_cell_of(sheet);
        self.model.tables[ti].list_sel =
            sheet == self.model.session.active && body.contains(ar, ac);
        if headers {
            self.widen_for_new_table(sheet, body);
        }
        let d_first = self.model.tables[ti].data_start();
        let snap: Vec<Option<std::sync::Arc<str>>> = (body.c0..=body.c1)
            .map(|c| {
                self.model
                    .counted_row_format(sheet, c, d_first, body.r1 + 1)
            })
            .collect();
        self.model.tables[ti].fmt_snap = snap;
        for c in body.c0..=body.c1 {
            self.model.init_col_dxf(ti, c);
        }
        if totals {
            self.model.restore_table_totals_run(&name, rect);
        }
        self.table_filters.push((name, filter));
        Ok(())
    }

    fn grow_cell_table_for_new_table(&mut self, sheet: SheetId, rect: Rect) {
        let n = rect.cols();
        let base = self.model.cellfmt.base().clone();
        let mut i = 0;
        while i + 1 < n {
            let a = CellAddr::new(sheet, rect.r0, rect.c0 + i);
            let apostrophe = matches!(self.model.value(a), Value::Text(ref t)
                if self.model.apostrophe.get(&a).is_some_and(|x| x == t));
            let default_xf = !apostrophe && *self.model.cell_style(a) == *base;
            let linked = self
                .model
                .doc
                .hyperlinks(sheet)
                .iter()
                .any(|h| h.rect.contains(a.row, a.col));
            if !default_xf && !linked {
                break;
            }
            i += 1;
        }
        if let Some(sh) = self.model.sheet_mut(sheet) {
            sh.cells.extend_sticky(rect);
            sh.cells.extend_sticky(Rect::new(rect.r0, i, rect.r0, i));
        }
    }

    fn widen_for_new_table(&mut self, sheet: SheetId, rect: Rect) {
        use crate::colwidth::{bold_char_px, FILTER_BUTTON_PX};
        use crate::view::ColWidth;
        for c in rect.c0..=rect.c1 {
            let Value::Text(t) = self.model.value(CellAddr::new(sheet, rect.r0, c)) else {
                continue;
            };
            let px = t.chars().map(bold_char_px).sum::<u32>() + FILTER_BUTTON_PX + 6;
            let set = self
                .model
                .doc
                .sheet_doc(sheet)
                .and_then(|v| v.col_px.get(&c))
                .copied();
            if self.model.col_hidden(sheet, c) || set.is_some_and(|s| s.user && !s.best) {
                continue;
            }
            if px > set.map_or(self.model.sheet_std_px(sheet), |s| s.px) {
                let max_px = self.model.max_px();
                self.model
                    .doc
                    .sheet_doc_mut(sheet)
                    .col_px
                    .insert(c, ColWidth::widened(px.min(max_px)));
            }
        }
    }
}
