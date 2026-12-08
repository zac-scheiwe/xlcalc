use std::collections::{BTreeMap, BTreeSet};
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};

use crate::workbook::{EditError, RecalcReport};
pub mod filterfile;

pub const VALUES_SEP: char = '\u{1}';

pub const VALUES_NONE: &str = "\u{2}";

#[derive(Clone, Debug, Default)]
pub struct ColCrit {
    pub c1: Option<String>,

    pub op: Option<String>,
    pub c2: Option<String>,

    pub op_code: i32,

    pub month_first: bool,

    pub rich: bool,
}

#[derive(Clone, Debug)]
pub struct Filter {
    pub rect: Rect,

    pub anchor_r1: u32,
    pub table: Option<String>,

    pub crit: BTreeMap<u32, ColCrit>,

    pub total_row: bool,

    pub extra: filterfile::FilterExtra,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct ColWidth {
    pub px: u32,

    pub user: bool,

    pub best: bool,
}
impl ColWidth {
    pub fn widened(px: u32) -> Self {
        Self {
            px,
            user: true,
            best: true,
        }
    }
}
impl crate::doc::SheetDoc {
    pub fn show_hide_col(&mut self, c: u32, hide: bool, std: u32) {
        if hide {
            let shown = self.hidden_cols.insert(c);
            let w = self.col_px.entry(c).or_default();
            if shown && !w.user {
                w.px = 0;
            }
            w.user = true;
            w.best = false;
        } else if self.hidden_cols.remove(&c) {
            let px = self.col_px.get(&c).map_or(0, |w| w.px);
            let w = ColWidth {
                px: if px == 0 { std } else { px },
                user: true,
                best: false,
            };
            self.col_px.insert(c, w);
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct SheetView {
    pub hidden_rows: BTreeSet<u32>,
    pub filters: Vec<Filter>,

    pub filter_sorted: bool,

    pub fm: bool,

    pub adv: Option<Rect>,

    pub fm_last: bool,

    pub sel_table: Option<String>,
}
impl crate::workbook::Model {
    #[inline]
    pub fn row_hidden(&self, sheet: SheetId, row: u32) -> bool {
        self.views
            .get(&sheet)
            .is_some_and(|v| v.hidden_rows.contains(&row))
    }

    pub fn hidden_rows_in(&self, sheet: SheetId, r0: u32, r1: u32) -> Vec<u32> {
        self.views
            .get(&sheet)
            .map(|v| v.hidden_rows.range(r0..=r1).copied().collect())
            .unwrap_or_default()
    }

    pub fn col_hidden(&self, sheet: SheetId, col: u32) -> bool {
        self.doc.col_hidden(sheet, col)
    }

    pub fn hidden_rows(&self, sheet: SheetId) -> Vec<u32> {
        self.views
            .get(&sheet)
            .map(|v| v.hidden_rows.iter().copied().collect())
            .unwrap_or_default()
    }

    pub fn hidden_cols(&self, sheet: SheetId) -> Vec<u32> {
        self.doc.hidden_cols(sheet)
    }
}
impl crate::doc::DocData {
    pub fn col_hidden(&self, sheet: SheetId, col: u32) -> bool {
        self.sheet_doc(sheet)
            .is_some_and(|v| v.hidden_cols.contains(&col))
    }

    pub fn hidden_cols(&self, sheet: SheetId) -> Vec<u32> {
        self.sheet_doc(sheet)
            .map(|v| v.hidden_cols.iter().copied().collect())
            .unwrap_or_default()
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn row_level(&self, sheet: SheetId, row: u32) -> u32 {
        self.row_outline_level(sheet, row)
    }
}
impl crate::workbook::Model {
    pub fn row_outline_level(&self, sheet: SheetId, row: u32) -> u32 {
        self.doc.row_outline_level(sheet, row)
    }
}
impl crate::doc::DocData {
    pub fn row_outline_level(&self, sheet: SheetId, row: u32) -> u32 {
        self.sheet_doc(sheet)
            .and_then(|v| v.levels.get(&row))
            .map_or(1, |l| u32::from(*l) + 1)
    }
}
impl crate::workbook::Model {
    pub fn filter_mode(&self, sheet: SheetId) -> bool {
        self.views.get(&sheet).is_some_and(|v| v.fm)
    }
}
impl crate::workbook::Model {
    pub fn filter_mode_for_subtotal(&self, sheet: SheetId) -> bool {
        self.views.get(&sheet).is_some_and(|v| {
            v.fm || v.filters.iter().any(|f| {
                !f.crit.is_empty()
                    && f.table
                        .as_ref()
                        .is_none_or(|t| self.table_by_name(t).is_some())
            })
        })
    }
}
impl crate::workbook::Model {
    pub fn range_filter_has_crit(&self, sheet: SheetId) -> bool {
        self.views.get(&sheet).is_some_and(|v| {
            v.filters
                .iter()
                .any(|f| f.table.is_none() && !f.crit.is_empty())
        })
    }

    pub fn table_filter_has_crit(&self, sheet: SheetId, name: &str) -> bool {
        self.views.get(&sheet).is_some_and(|v| {
            v.filters.iter().any(|f| {
                f.table
                    .as_deref()
                    .is_some_and(|t| t.eq_ignore_ascii_case(name))
                    && !f.crit.is_empty()
            })
        })
    }
}
impl crate::workbook::Model {
    pub fn sheet_has_maf(&self, sheet: SheetId) -> bool {
        self.views
            .get(&sheet)
            .is_some_and(|v| !v.filters.is_empty())
            || self
                .tables
                .iter()
                .any(|t| t.sheet == sheet && t.headers && t.show_filter)
    }

    pub fn view_ins_del_ez_filter(&mut self, sheet: SheetId) {
        if self
            .views
            .get(&sheet)
            .is_some_and(|v| v.filters.iter().any(|f| f.table.is_none()))
        {
            let has = self.range_filter_has_crit(sheet);
            self.set_filter_mode(sheet, has);
        }
    }
}
impl crate::workbook::Model {
    pub fn set_filter_mode(&mut self, sheet: SheetId, on: bool) {
        if on || self.views.contains_key(&sheet) {
            self.view_mut(sheet).fm = on;
        }
    }

    pub fn fm_after_apply(&mut self, sheet: SheetId, table: Option<&str>, active_inside: bool) {
        let has = match table {
            Some(t) => self.table_filter_has_crit(sheet, t),
            None => self.range_filter_has_crit(sheet),
        };
        if !has {
            self.set_filter_mode(sheet, false);
        } else if active_inside {
            self.set_filter_mode(sheet, true);
        }
    }
}
impl crate::workbook::Model {
    pub fn autofilter_mode(&self, sheet: SheetId) -> bool {
        self.views
            .get(&sheet)
            .is_some_and(|v| v.filters.iter().any(|f| f.table.is_none()))
    }
}
impl crate::workbook::Model {
    pub fn view_mut(&mut self, sheet: SheetId) -> &mut SheetView {
        self.views.entry(sheet).or_default()
    }

    pub fn view_and_doc_get_mut(
        &mut self,
        sheet: SheetId,
    ) -> (Option<&mut SheetView>, Option<&mut crate::doc::SheetDoc>) {
        (
            self.views.get_mut(&sheet),
            self.doc.sheet_doc_get_mut(sheet),
        )
    }

    pub fn view_and_doc_mut(
        &mut self,
        sheet: SheetId,
    ) -> (&mut SheetView, &mut crate::doc::SheetDoc) {
        (
            self.views.entry(sheet).or_default(),
            self.doc.sheet_doc_mut(sheet),
        )
    }
}
impl crate::doc::DocData {
    pub fn set_subtotal_levels(&mut self, sheet: SheetId, r0: u32, r1: u32, level: Option<u8>) {
        if level.is_none() && !self.sheets.contains_key(&sheet) {
            return;
        }
        let v = self.sheet_doc_mut(sheet);
        for r in r0..=r1 {
            match level {
                Some(l) if l > 0 => {
                    v.levels.insert(r, l);
                }
                _ => {
                    v.levels.remove(&r);
                }
            }
        }
    }

    pub fn view_touch_row(&mut self, sheet: SheetId, row: u32) {
        let row = row.min(MAX_ROWS - 1);
        let v = self.sheet_doc_mut(sheet);
        v.used_r1 = Some(v.used_r1.map_or(row, |r| r.max(row)));
    }
}
impl crate::workbook::Model {
    pub fn view_notify_sel(&mut self, sheet: SheetId, row: u32, col: u32) {
        let t = self
            .table_at(CellAddr::new(sheet, row, col))
            .map(|t| t.name.clone());
        let cur = self.views.get(&sheet).and_then(|v| v.sel_table.clone());
        if t == cur {
            return;
        }

        let flipped = t.clone().or(cur);
        self.view_mut(sheet).sel_table = t.clone();
        if let Some(name) = flipped {
            self.fm_update_list(sheet, &name, t.is_some());
        }
    }
}
impl crate::workbook::Model {
    pub fn fm_update_list(&mut self, sheet: SheetId, name: &str, entered: bool) {
        let trect = self.table_on(sheet, name).map(|t| t.rect);
        let adv = self.views.get(&sheet).and_then(|v| v.adv);
        if let (Some(a), Some(tr)) = (adv, trect) {
            if a.intersects(&tr) {
                return;
            }
        }
        let on = if entered {
            self.table_filter_has_crit(sheet, name)
        } else {
            self.sheet_has_maf(sheet) && (self.range_filter_has_crit(sheet) || adv.is_some())
        };
        self.set_filter_mode(sheet, on);
    }
}
impl crate::workbook::Model {
    pub fn view_leave_tables(&mut self, sheet: SheetId) -> bool {
        let Some(name) = self.views.get_mut(&sheet).and_then(|v| v.sel_table.take()) else {
            return false;
        };
        self.fm_update_list(sheet, &name, false);
        true
    }
}
impl crate::workbook::Model {
    pub fn view_touch_paste(&mut self, sheet: SheetId, src: Rect, dst: Rect) {
        let h = src.rows().max(1);
        let end = if dst.rows() >= h && dst.rows().is_multiple_of(h) {
            dst.r1
        } else {
            dst.r0 + h - 1
        };
        self.doc.view_touch_row(sheet, end);
    }

    pub fn view_used_r1(&self, sheet: SheetId) -> Option<u32> {
        let cells = self
            .sheet(sheet)
            .and_then(|sh| sh.cells.sticky_bounds())
            .map(|b| b.r1);
        let rows = self.doc.sheet_doc(sheet).and_then(|v| v.used_r1);
        match (cells, rows) {
            (Some(a), Some(b)) => Some(a.max(b)),
            (a, b) => a.or(b),
        }
    }
}
impl crate::workbook::Model {
    pub fn set_cols_hidden_run(&mut self, sheet: SheetId, at: u32, count: u32, hide: bool) {
        let last = (at + count).min(xlcalc_core::address::MAX_COLS) - 1;
        let std = self.sheet_std_px(sheet);
        let v = self.doc.sheet_doc_mut(sheet);
        for c in at..=last {
            v.show_hide_col(c, hide, std);
        }
    }
}
impl crate::doc::DocData {
    pub fn view_move_cols(&mut self, sheet: SheetId, moves: &[(u32, u32)]) {
        let v = self.sheet_doc_mut(sheet);
        let old: Vec<(Option<u8>, bool)> = moves
            .iter()
            .map(|&(s, _)| (v.col_levels.get(&s).copied(), v.hidden_cols.contains(&s)))
            .collect();
        for (&(_, d), (l, h)) in moves.iter().zip(old) {
            match l {
                Some(l) => v.col_levels.insert(d, l),
                None => v.col_levels.remove(&d),
            };
            if h {
                v.hidden_cols.insert(d);
            } else {
                v.hidden_cols.remove(&d);
            }
        }
    }
}
impl crate::doc::DocData {
    pub fn group_axis_run(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        group: bool,
    ) -> Result<RecalcReport, EditError> {
        let limit = if rows { MAX_ROWS } else { MAX_COLS };
        let last = (at + count).min(limit) - 1;
        if group && rows {
            let touch = if self.sheet_doc_mut(sheet).summary_above {
                at.saturating_sub(1)
            } else {
                (last + 1).min(MAX_ROWS - 1)
            };
            self.view_touch_row(sheet, touch);
        }
        let v = self.sheet_doc_mut(sheet);
        let levels = if rows {
            &mut v.levels
        } else {
            &mut v.col_levels
        };
        if group && (at..=last).any(|i| levels.get(&i).is_some_and(|&l| l >= 7)) {
            return Err(EditError::Compile("cannot group more levels".into()));
        }

        if !group && !(at..=last).any(|i| levels.contains_key(&i)) {
            return Err(EditError::Compile("Ungroup method failed".into()));
        }
        for i in at..=last {
            let l = levels.get(&i).copied().unwrap_or(0);
            if group {
                levels.insert(i, l + 1);
            } else if l > 1 {
                levels.insert(i, l - 1);
            } else {
                levels.remove(&i);
            }
        }
        Ok(RecalcReport::default())
    }
}
impl crate::doc::DocData {
    pub fn col_outline_level(&self, sheet: SheetId, col: u32) -> u32 {
        self.sheet_doc(sheet)
            .and_then(|v| v.col_levels.get(&col))
            .map_or(1, |l| u32::from(*l) + 1)
    }
}
impl crate::doc::DocData {
    pub fn set_outline_levels(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        level: u32,
    ) {
        let limit = if rows { MAX_ROWS } else { MAX_COLS };
        let last = (at + count).min(limit) - 1;
        if rows {
            self.view_touch_row(sheet, last);
        }
        let v = self.sheet_doc_mut(sheet);
        let levels = if rows {
            &mut v.levels
        } else {
            &mut v.col_levels
        };
        for i in at..=last {
            if level <= 1 {
                levels.remove(&i);
            } else {
                levels.insert(i, (level - 1) as u8);
            }
        }
    }
}
impl crate::doc::DocData {
    pub fn outline_detail(&self, sheet: SheetId, rows: bool, idx: u32) -> Vec<u32> {
        let Some(v) = self.sheet_doc(sheet) else {
            return Vec::new();
        };
        let (levels, back) = if rows {
            (&v.levels, !v.summary_above)
        } else {
            (&v.col_levels, !v.summary_left)
        };
        let lv = |i: u32| levels.get(&i).map_or(1, |l| u32::from(*l) + 1);
        let limit = if rows { MAX_ROWS } else { MAX_COLS };
        let base = lv(idx);
        let mut out = Vec::new();
        let mut i = idx;
        loop {
            i = if back {
                match i.checked_sub(1) {
                    Some(j) => j,
                    None => break,
                }
            } else if i + 1 < limit {
                i + 1
            } else {
                break;
            };
            if lv(i) <= base {
                break;
            }
            out.push(i);
        }
        out
    }

    pub fn outline_settings(&self, sheet: SheetId) -> (bool, bool, bool) {
        self.sheet_doc(sheet).map_or((false, false, false), |v| {
            (v.summary_above, v.summary_left, v.auto_styles)
        })
    }
}
impl crate::workbook::Model {
    pub fn detail_shown(&self, sheet: SheetId, rows: bool, idx: u32) -> bool {
        let detail = self.doc.outline_detail(sheet, rows, idx);
        let (Some(&near), Some(v), Some(d)) = (
            detail.first(),
            self.views.get(&sheet),
            self.doc.sheet_doc(sheet),
        ) else {
            return true;
        };
        !if rows {
            v.hidden_rows.contains(&near)
        } else {
            d.hidden_cols.contains(&near)
        }
    }
}
impl crate::doc::DocData {
    pub fn set_line_origin(&mut self, sheet: SheetId, rows: bool, idx: u32, origin: u32) {
        let v = self.sheet_doc_mut(sheet);
        let tags = if rows {
            &mut v.row_origin
        } else {
            &mut v.col_origin
        };
        tags.insert(idx, origin);
    }

    pub fn line_origins(&self, sheet: SheetId, rows: bool) -> Vec<(u32, u32)> {
        self.sheet_doc(sheet).map_or_else(Vec::new, |v| {
            let tags = if rows { &v.row_origin } else { &v.col_origin };
            tags.iter().map(|(&i, &o)| (i, o)).collect()
        })
    }

    pub fn outlined_lines(&self, sheet: SheetId, rows: bool) -> Vec<(u32, u32)> {
        self.sheet_doc(sheet).map_or_else(Vec::new, |v| {
            let levels = if rows { &v.levels } else { &v.col_levels };
            levels
                .iter()
                .map(|(&i, &l)| (i, u32::from(l) + 1))
                .collect()
        })
    }
}
impl crate::workbook::Model {
    pub fn collapsed_lines(&self, sheet: SheetId, rows: bool) -> Vec<u32> {
        let (Some(h), Some(v)) = (self.views.get(&sheet), self.doc.sheet_doc(sheet)) else {
            return Vec::new();
        };
        let (levels, hidden, before) = if rows {
            (&v.levels, &h.hidden_rows, !v.summary_above)
        } else {
            (&v.col_levels, &v.hidden_cols, !v.summary_left)
        };
        let limit = if rows { MAX_ROWS } else { MAX_COLS };
        let level = |i: u32| levels.get(&i).copied().unwrap_or(0);

        let step = |i: u32| {
            if before {
                i.checked_add(1).filter(|&n| n < limit)
            } else {
                i.checked_sub(1)
            }
        };
        let back = |i: u32| {
            if before {
                i.checked_sub(1)
            } else {
                i.checked_add(1).filter(|&n| n < limit)
            }
        };
        let mut out = BTreeSet::new();
        for &i in levels.keys().filter(|i| hidden.contains(i)) {
            let Some(summary) = step(i).filter(|&n| level(n) < level(i)) else {
                continue;
            };
            let mut at = back(summary);
            let all = std::iter::from_fn(|| {
                let n = at.filter(|&n| level(n) > level(summary))?;
                at = back(n);
                Some(n)
            })
            .all(|n| hidden.contains(&n));
            if all {
                out.insert(summary);
            }
        }
        out.into_iter().collect()
    }
}
impl crate::doc::DocData {
    pub fn set_outline_settings(&mut self, sheet: SheetId, above: bool, left: bool, styles: bool) {
        let v = self.sheet_doc_mut(sheet);
        v.summary_above = above;
        v.summary_left = left;
        v.auto_styles = styles;
    }
}
impl crate::workbook::Model {
    pub fn filter_rect(&self, sheet: SheetId, f: &Filter) -> Option<Rect> {
        match &f.table {
            None => Some(f.rect),
            Some(name) => {
                let t = self.table_on(sheet, name)?;
                if !t.headers {
                    return None;
                }
                let mut r = t.rect;
                if t.totals {
                    r.r1 -= 1;
                }
                Some(r)
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn cell_is_date(&self, addr: CellAddr) -> bool {
        self.cellfmt
            .parse_stored(self.number_format(addr))
            .is_ok_and(|f| f.is_date())
    }
}
impl crate::workbook::Model {
    pub fn cell_table_extent(&self, sheet: SheetId) -> Option<Rect> {
        let mut e = self.ever_used(sheet);
        if let Some(r1) = self.doc.sheet_doc(sheet).and_then(|v| v.used_r1) {
            e = Some(match e {
                Some(x) => Rect {
                    r1: x.r1.max(r1),
                    ..x
                },
                None => Rect::new(r1, 0, r1, 0),
            });
        }
        e
    }
}
impl crate::workbook::Model {
    pub fn lim_ref(&self, sheet: SheetId, sel: Rect) -> Option<Rect> {
        let e = self.cell_table_extent(sheet)?;
        let (r0, c0, r1, c1) = (
            sel.r0.max(e.r0),
            sel.c0.max(e.c0),
            sel.r1.min(e.r1),
            sel.c1.min(e.c1),
        );
        (r0 <= r1 && c0 <= c1).then_some(Rect::new(r0, c0, r1, c1))
    }
}
impl crate::workbook::Model {
    pub fn merge_area_exact(&self, sheet: SheetId, rect: Rect) -> bool {
        self.merge_at(CellAddr::new(sheet, rect.r0, rect.c0))
            .is_some_and(|m| m == rect)
    }
}
impl crate::workbook::Model {
    pub fn list_add_meets_filter(&self, sheet: SheetId, rect: Rect, headed: bool) -> bool {
        let Some(f) = self
            .views
            .get(&sheet)
            .and_then(|v| v.filters.iter().find(|f| f.table.is_none()))
            .map(|f| f.rect)
        else {
            return false;
        };
        f.intersects(&rect)
            && (!headed || f.r0 != rect.r0 || rect.r1 < f.r1 || f.c0 < rect.c0 || rect.c1 < f.c1)
    }
}
impl crate::workbook::Model {
    pub fn view_used_after_shift(
        &mut self,
        sheet: SheetId,
        old: Option<u32>,
        at: u32,
        count: u32,
        insert: bool,
    ) {
        let Some(old) = old else { return };
        let r = if insert && old >= at {
            (old + count).min(MAX_ROWS - 1)
        } else {
            old
        };
        self.doc.sheet_doc_mut(sheet).used_r1 = Some(r);
    }
}
impl crate::workbook::Model {
    pub fn view_rename_table(&mut self, sheet: SheetId, old: &str, new: &str) {
        if let Some(v) = self.views.get_mut(&sheet) {
            for f in &mut v.filters {
                if f.table
                    .as_deref()
                    .is_some_and(|t| t.eq_ignore_ascii_case(old))
                {
                    f.table = Some(new.to_string());
                }
            }

            if v.sel_table
                .as_deref()
                .is_some_and(|t| t.eq_ignore_ascii_case(old))
            {
                v.sel_table = Some(new.to_string());
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn table_filtered(&self, sheet: SheetId, name: &str) -> bool {
        self.views.get(&sheet).is_some_and(|v| {
            v.filters.iter().any(|f| {
                f.table
                    .as_deref()
                    .is_some_and(|t| t.eq_ignore_ascii_case(name))
                    && !f.crit.is_empty()
            })
        })
    }
}
impl crate::workbook::Model {
    pub fn view_visible_runs(&self, sheet: SheetId, rect: Rect) -> Option<Vec<Rect>> {
        if !self.filter_mode(sheet) || rect.rows() > 1 << 16 {
            return None;
        }
        let mut runs: Vec<Rect> = Vec::new();
        for r in rect.r0..=rect.r1 {
            if self.row_hidden(sheet, r) {
                continue;
            }
            match runs.last_mut() {
                Some(l) if l.r1 + 1 == r => l.r1 = r,
                _ => runs.push(Rect::new(r, rect.c0, r, rect.c1)),
            }
        }

        if !runs.is_empty()
            && rect.cols() <= 1 << 14
            && (rect.c0..=rect.c1).any(|c| self.col_hidden(sheet, c))
        {
            let mut cr: Vec<(u32, u32)> = Vec::new();
            for c in rect.c0..=rect.c1 {
                if self.col_hidden(sheet, c) {
                    continue;
                }
                match cr.last_mut() {
                    Some(l) if l.1 + 1 == c => l.1 = c,
                    _ => cr.push((c, c)),
                }
            }
            if !cr.is_empty() {
                runs = runs
                    .iter()
                    .flat_map(|a| {
                        cr.iter()
                            .map(move |&(c0, c1)| Rect::new(a.r0, c0, a.r1, c1))
                    })
                    .collect();
            }
        }
        (!runs.is_empty() && !(runs.len() == 1 && runs[0] == rect)).then_some(runs)
    }
}
impl crate::workbook::Model {
    pub fn copy_filter_op(&self, ss: SheetId, src: Rect) -> bool {
        self.filter_mode(ss)
            && !self
                .tables
                .iter()
                .any(|t| t.sheet == ss && t.rect == src && !t.list_sel)
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct FilterSpec<'a> {
    pub field: u32,

    pub criteria1: Option<&'a str>,

    pub operator: Option<&'a str>,

    pub criteria2: Option<&'a str>,

    pub op_code: i32,

    pub rich: bool,
}

pub fn criterion_readback(s: &str) -> String {
    let (sign, rest) = ["<=", ">=", "<>", "<", ">"]
        .iter()
        .find_map(|p| s.strip_prefix(p).map(|r| (*p, r)))
        .unwrap_or(("=", s));
    let typed = rest.eq_ignore_ascii_case("TRUE")
        || rest.eq_ignore_ascii_case("FALSE")
        || xlcalc_core::XlError::parse(rest).is_some();
    if sign != "=" && typed {
        sign.to_string()
    } else {
        s.to_string()
    }
}

#[derive(Clone, Debug)]
pub struct FilterView {
    pub rect: Rect,

    pub fields: Vec<Option<ColView>>,
}

#[derive(Clone, Debug)]
pub struct ColView {
    pub c1: String,
    pub op: i32,
    pub c2: Option<String>,

    pub values: Vec<String>,
}

pub fn top_threshold(mut nums: Vec<f64>, op: &str, n: f64) -> Option<f64> {
    if op.starts_with("top") {
        nums.sort_by(|a, b| b.total_cmp(a));
    } else {
        nums.sort_by(|a, b| a.total_cmp(b));
    }
    if nums.is_empty() {
        return None;
    }
    let k = if op.ends_with("pct") {
        ((nums.len() as f64 * n / 100.0).floor() as usize).max(1)
    } else {
        n.floor() as usize
    }
    .min(nums.len());
    nums.get(k.checked_sub(1)?).copied()
}

pub fn date_filter_bounds(
    sys: xlcalc_core::datetime::DateSystem,
    code: u32,
    today: i64,
) -> Option<(i64, i64)> {
    use xlcalc_core::datetime::{serial_from_ymd, weekday_from_serial, ymd_from_serial};
    let (y, m, _) = ymd_from_serial(sys, today);
    let first_of = |y: i64, m: i64| {
        let (y, m) = (y + (m - 1).div_euclid(12), (m - 1).rem_euclid(12) + 1);
        serial_from_ymd(sys, y, m, 1)
    };
    let m = i64::from(m);
    Some(match code {
        1 => (today, today + 1),
        2 => (today - 1, today),
        3 => (today + 1, today + 2),
        4..=6 => {
            let first = today - i64::from(weekday_from_serial(sys, today))
                + match code {
                    5 => -7,
                    6 => 7,
                    _ => 0,
                };
            (first, first + 7)
        }
        7..=9 => {
            let at = m + match code {
                8 => -1,
                9 => 1,
                _ => 0,
            };
            (first_of(y, at), first_of(y, at + 1))
        }
        10..=12 => {
            let at = (m - 1) / 3 * 3
                + 1
                + match code {
                    11 => -3,
                    12 => 3,
                    _ => 0,
                };
            (first_of(y, at), first_of(y, at + 3))
        }
        13..=15 => {
            let at = y + match code {
                14 => -1,
                15 => 1,
                _ => 0,
            };
            (first_of(at, 1), first_of(at + 1, 1))
        }
        16 => (first_of(y, 1), today + 1),
        _ => return None,
    })
}
