use crate::workbook::Workbook;
use xlcalc_calc::calc_notes::Command;
use xlcalc_model::view::*;
use xlcalc_model::workbook::EditError;

use std::collections::BTreeMap;
use xlcalc_calc::calc;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::Selection;
use xlcalc_model::workbook::SheetState;
impl Workbook {
    pub fn load_table_selection(&mut self) {
        for v in self.model.views.values_mut() {
            v.sel_table = None;
        }
        let sheet = self.model.active_sheet();
        let (r, c) = self.model.active_cell_of(sheet);
        let before = self.model.filter_mode(sheet);
        let at = self
            .model
            .table_at(CellAddr::new(sheet, r, c))
            .map(|t| t.name.clone());
        let Some(name) = at else { return };
        self.model.view_notify_sel(sheet, r, c);
        if !self.model.table_filter_has_crit(sheet, &name) {
            self.model.set_filter_mode(sheet, before);
        }
    }
}
impl Workbook {
    pub(crate) fn view_table_rows_changed(&mut self, sheet: SheetId, name: &str) {
        let Some(rect) = self.model.table_on(sheet, name).map(|t| t.rect) else {
            return;
        };
        let (r, c) = self.book().sheet_sel(sheet);
        let inside = rect.contains(r, c);
        let flag = self
            .model
            .views
            .get(&sheet)
            .and_then(|v| v.sel_table.as_deref())
            .is_some_and(|t| t.eq_ignore_ascii_case(name));
        if inside == flag {
            return;
        }
        self.model.view_mut(sheet).sel_table = inside.then(|| name.to_string());
        self.model.fm_update_list(sheet, name, inside);
    }

    pub(crate) fn view_clipboard_op(&mut self, dst: SheetId, row: u32, col: u32) {
        self.model.view_notify_sel(dst, row, col);
        if self.model.table_at(CellAddr::new(dst, row, col)).is_some() {
            let (r, c) = self.book().sheet_sel(dst);
            self.model.view_notify_sel(dst, r, c);
        }
    }

    pub fn view_sorted(&mut self, sheet: SheetId, rect: Rect) {
        self.model.view_notify_sel(sheet, rect.r0, rect.c0);
        if sheet == self.model.session.active {
            let (r, c) = self.book().sheet_sel(sheet);
            self.model.view_notify_sel(sheet, r, c);
        }
    }

    pub(crate) fn view_typed(&mut self, addr: CellAddr) {
        let n = self
            .model
            .views
            .get(&addr.sheet)
            .map_or(0, |v| v.filters.len());
        for i in 0..n {
            let f = &self.model.views[&addr.sheet].filters[i];
            if f.table.is_some() || addr.row <= f.rect.r1 {
                continue;
            }
            let r1 = self.filter_area_r1(addr.sheet, f);
            if r1 > f.rect.r1 {
                self.model.view_mut(addr.sheet).filters[i].rect.r1 = r1;
            }
        }
    }
}
impl Workbook {
    pub fn mark_area_dependents(&mut self, sheet: SheetId, area: (u32, u32, u32, u32)) {
        let (r0, c0, r1, c1) = area;
        if r0 > r1 || c0 > c1 {
            return;
        }
        let area = Rect::new(r0, c0, r1, c1);
        let mut deps = Vec::new();
        self.calc.graph.dependents_of_rect(sheet, &area, &mut deps);
        deps.sort_unstable();
        deps.dedup();
        for fid in deps {
            calc::mark_dirty(&mut self.book_mut(), fid);
        }
    }

    pub(crate) fn mark_filter_area(&mut self, sheet: SheetId, filter: Rect) {
        let Some(used) = self.model.ever_used(sheet) else {
            return;
        };
        self.mark_area_dependents(sheet, (filter.r0 + 1, used.c0, filter.r1, used.c1));
    }

    pub fn rows_visibility_changed(&mut self, sheet: SheetId, rows: &[u32]) {
        if rows.is_empty() {
            return;
        }
        let mut deps = Vec::new();

        let is_subtotal = |wb: &Self, fid| {
            !wb.model.formula(fid).formula.summary().inert
                && xlcalc_calc::functions::criteria::subtotal::is_subtotal_formula(wb.book(), fid)
        };

        let (lo, hi) = (rows.iter().min().copied(), rows.iter().max().copied());
        if let (Some(lo), Some(hi)) = (lo, hi) {
            if hi > lo && rows.len() > 1 && !self.edit_options.no_visibility_prefilter {
                self.calc.graph.dependents_of_rect(
                    sheet,
                    &Rect::new(lo, 0, hi, xlcalc_core::address::MAX_COLS - 1),
                    &mut deps,
                );
                if !deps.iter().any(|&fid| is_subtotal(self, fid)) {
                    self.edit_stats.visibility_prefilter_skips += 1;
                    return;
                }
                deps.clear();
            }
        }
        let mut i = 0;
        while i < rows.len() {
            let mut j = i;
            while j + 1 < rows.len() && rows[j + 1] == rows[j] + 1 {
                j += 1;
            }
            self.calc.graph.dependents_of_rect(
                sheet,
                &Rect::new(rows[i], 0, rows[j], xlcalc_core::address::MAX_COLS - 1),
                &mut deps,
            );
            i = j + 1;
        }
        deps.sort_unstable();
        deps.dedup();
        for fid in deps {
            if xlcalc_calc::functions::criteria::subtotal::is_subtotal_formula(self.book(), fid) {
                calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }

    pub fn view_settle(&mut self) -> RecalcReport {
        let sheets: Vec<SheetId> = self.model.views.keys().copied().collect();
        for s in sheets {
            let fm = self.model.filter_mode_for_subtotal(s);
            let v = self.model.view_mut(s);
            if v.fm_last != fm {
                v.fm_last = fm;
                let hidden: Vec<u32> = v.hidden_rows.iter().copied().collect();
                self.rows_visibility_changed(s, &hidden);
            }
        }
        self.after_edit(Vec::new())
    }

    pub fn set_rows_hidden(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
        hide: bool,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| {
            wb.set_rows_hidden_run(sheet, at, count, hide)
        })
    }

    fn set_rows_hidden_run(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
        hide: bool,
    ) -> Result<RecalcReport, EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        let last = (at + count).min(MAX_ROWS) - 1;
        if !hide && self.model.filter_mode(sheet) {
            let v = self.model.view_mut(sheet);
            if (at..=last).any(|r| !v.hidden_rows.contains(&r)) {
                return Ok(self.view_settle());
            }
        }
        if hide {
            self.model.doc_mut().view_touch_row(sheet, last);
            self.model.mark_rows(sheet, at, last, false);
        }
        let mut changed = Vec::new();
        {
            let v = self.model.view_mut(sheet);
            for r in at..=last {
                let was = v.hidden_rows.contains(&r);
                if was != hide {
                    changed.push(r);
                    if hide {
                        v.hidden_rows.insert(r);
                    } else {
                        v.hidden_rows.remove(&r);
                    }
                }
            }
        }

        self.mark_area_dependents(sheet, (at, 0, last, xlcalc_core::address::MAX_COLS - 1));
        self.rows_visibility_changed(sheet, &changed);
        Ok(self.view_settle())
    }

    pub fn show_rows(&mut self, sheet: SheetId, r0: u32, r1: u32) {
        let Some(v) = self.model.views.get_mut(&sheet) else {
            return;
        };
        let shown: Vec<u32> = v.hidden_rows.range(r0..=r1).copied().collect();
        for r in &shown {
            v.hidden_rows.remove(r);
        }
        if !shown.is_empty() {
            self.rows_visibility_changed(sheet, &shown);
        }
    }

    pub fn set_cols_hidden(&mut self, sheet: SheetId, at: u32, count: u32, hide: bool) {
        self.command(Command::View, |wb| {
            wb.model.set_cols_hidden_run(sheet, at, count, hide)
        })
    }
}
impl Workbook {
    pub fn view_move_rows(&mut self, sheet: SheetId, moves: &[(u32, u32)]) {
        let (v, doc) = self.model.view_and_doc_mut(sheet);
        let old: Vec<(Option<u8>, bool)> = moves
            .iter()
            .map(|&(s, _)| (doc.levels.get(&s).copied(), v.hidden_rows.contains(&s)))
            .collect();
        let mut changed = Vec::new();
        for (&(_, d), (l, h)) in moves.iter().zip(old) {
            match l {
                Some(l) => doc.levels.insert(d, l),
                None => doc.levels.remove(&d),
            };
            if v.hidden_rows.contains(&d) != h {
                changed.push(d);
                if h {
                    v.hidden_rows.insert(d);
                } else {
                    v.hidden_rows.remove(&d);
                }
            }
        }
        changed.sort_unstable();
        self.rows_visibility_changed(sheet, &changed);
    }
}
impl Workbook {
    pub fn group_rows(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
        group: bool,
    ) -> Result<RecalcReport, EditError> {
        self.group_axis(sheet, true, at, count, group)
    }

    pub fn group_axis(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        group: bool,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| {
            wb.model
                .doc_mut()
                .group_axis_run(sheet, rows, at, count, group)
        })
    }
}
impl Workbook {
    pub fn clear_outline(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        self.command(Command::View, |wb| {
            {
                let std = wb.model.sheet_std_px(sheet);
                let (v, doc) = wb.model.view_and_doc_mut(sheet);
                let rows: Vec<u32> = doc
                    .levels
                    .range(rect.r0..=rect.r1)
                    .map(|(r, _)| *r)
                    .collect();
                for r in rows {
                    doc.levels.remove(&r);
                    v.hidden_rows.remove(&r);
                }
                let cols: Vec<u32> = doc
                    .col_levels
                    .range(rect.c0..=rect.c1)
                    .map(|(c, _)| *c)
                    .collect();
                for c in cols {
                    doc.col_levels.remove(&c);
                    doc.show_hide_col(c, false, std);
                }
            }
            RecalcReport::default()
        })
    }

    pub fn outline_show(&mut self, sheet: SheetId, level: u32) -> RecalcReport {
        self.outline_show_levels(sheet, level, 0)
    }

    pub fn outline_show_levels(&mut self, sheet: SheetId, rows: u32, cols: u32) -> RecalcReport {
        self.command(Command::View, |wb| wb.outline_show_run(sheet, rows, cols))
    }

    fn outline_show_run(&mut self, sheet: SheetId, level: u32, cols: u32) -> RecalcReport {
        let mut changed = Vec::new();
        {
            let std = self.model.sheet_std_px(sheet);
            let (v, doc) = self.model.view_and_doc_mut(sheet);
            if level > 0 {
                let rows: Vec<(u32, u8)> = doc.levels.iter().map(|(r, l)| (*r, *l)).collect();
                for (r, l) in rows {
                    let hide = 1 + u32::from(l) > level;
                    if v.hidden_rows.contains(&r) != hide {
                        changed.push(r);
                        if hide {
                            v.hidden_rows.insert(r);
                        } else {
                            v.hidden_rows.remove(&r);
                        }
                    }
                }
            }
            if cols > 0 {
                let cs: Vec<(u32, u8)> = doc.col_levels.iter().map(|(c, l)| (*c, *l)).collect();
                for (c, l) in cs {
                    doc.show_hide_col(c, 1 + u32::from(l) > cols, std);
                }
            }
        }

        if level > 0 {
            if let Some(used) = self.model.ever_used(sheet) {
                self.mark_area_dependents(sheet, (0, used.c0, used.r1, used.c1));
            }
        }
        self.rows_visibility_changed(sheet, &changed);
        self.view_settle()
    }
}
impl Workbook {
    pub fn set_detail_shown(
        &mut self,
        sheet: SheetId,
        rows: bool,
        idx: u32,
        show: bool,
    ) -> RecalcReport {
        self.command(Command::View, |wb| {
            let detail = wb.model.doc().outline_detail(sheet, rows, idx);
            let mut changed = Vec::new();
            if let Some(&far) = detail.last() {
                if rows && !show {
                    wb.model.doc_mut().view_touch_row(sheet, far.max(idx));
                }
                let std = wb.model.sheet_std_px(sheet);
                let (v, doc) = wb.model.view_and_doc_mut(sheet);
                let level = |d: &xlcalc_model::doc::SheetDoc, i: u32| {
                    let m = if rows { &d.levels } else { &d.col_levels };
                    m.get(&i).map_or(1, |l| u32::from(*l) + 1)
                };
                let base = level(doc, idx);
                for i in detail {
                    if show && level(doc, i) != base + 1 {
                        continue;
                    }
                    if !rows {
                        if doc.hidden_cols.contains(&i) == show {
                            doc.show_hide_col(i, !show, std);
                        }
                    } else if v.hidden_rows.contains(&i) == show {
                        if show {
                            v.hidden_rows.remove(&i);
                        } else {
                            v.hidden_rows.insert(i);
                        }
                        changed.push(i);
                    }
                }
                changed.sort_unstable();
            }
            wb.rows_visibility_changed(sheet, &changed);
            wb.view_settle()
        })
    }
}
impl Workbook {
    fn current_region_in(
        &self,
        sheet: SheetId,
        rect: Rect,
        lo: u32,
        hi: u32,
        step_merges: bool,
    ) -> Rect {
        self.book()
            .current_region_in(sheet, rect, lo, hi, step_merges)
    }

    #[cfg(test)]
    fn current_region_in_slow(
        &self,
        sheet: SheetId,
        rect: Rect,
        lo: u32,
        hi: u32,
        step_merges: bool,
    ) -> Rect {
        let mut b = rect;
        loop {
            let mut grew = false;
            let (r0, r1, c0, c1) = (
                b.r0.saturating_sub(1),
                (b.r1 + 1).min(MAX_ROWS - 1),
                b.c0.saturating_sub(1).max(lo),
                (b.c1 + 1).min(hi),
            );
            let any = |rr: (u32, u32), cc: (u32, u32)| {
                (rr.0..=rr.1).any(|r| (cc.0..=cc.1).any(|c| self.book().nonblank(sheet, r, c)))
            };
            if b.r0 > 0 && any((b.r0 - 1, b.r0 - 1), (c0, c1)) {
                b.r0 -= 1;
                grew = true;
            }
            if b.r1 + 1 < MAX_ROWS && any((b.r1 + 1, b.r1 + 1), (c0, c1)) {
                b.r1 += 1;
                grew = true;
            }
            if b.c0 > lo && any((r0, r1), (b.c0 - 1, b.c0 - 1)) {
                b.c0 -= 1;
                grew = true;
            }
            if b.c1 < hi && any((r0, r1), (b.c1 + 1, b.c1 + 1)) {
                let border = b.c1 + 1;
                b.c1 = border;
                if step_merges {
                    if let Some(row) = (r0..=r1).find(|&r| self.book().nonblank(sheet, r, border)) {
                        b.c1 = self.book().step_row_right(sheet, row, border, hi);
                    }
                }
                grew = true;
            }
            if !grew {
                return b;
            }
        }
    }
}
impl Workbook {
    #[allow(clippy::result_unit_err)]
    pub fn refilter(
        &mut self,
        sheet: SheetId,
        check_r1: Option<u32>,
        only_hide: Option<(usize, u32)>,
        given: Option<Rect>,
    ) -> Result<(), ()> {
        let Some(v) = self.model.views.get(&sheet) else {
            return Ok(());
        };
        let filters = v.filters.clone();
        let mut set: Vec<(u32, bool)> = Vec::new();

        for (fi, f) in filters
            .iter()
            .enumerate()
            .filter(|(_, f)| !f.crit.is_empty() || check_r1.is_none())
        {
            let Some(rect) = self.model.filter_rect(sheet, f) else {
                continue;
            };
            let mut ok = vec![true; (rect.r1 - rect.r0) as usize];
            for (&field, cc) in &f.crit {
                if only_hide.is_some_and(|(i, fl)| i == fi && fl != field) {
                    continue;
                }
                let p = self
                    .book()
                    .field_pass(sheet, rect, field, cc, check_r1)
                    .ok_or(())?;
                for (o, x) in ok.iter_mut().zip(p) {
                    *o &= x;
                }
            }

            if f.total_row && rect.r1 > rect.r0 {
                ok.pop();
            }
            set.extend(
                ok.iter()
                    .enumerate()
                    .map(|(i, &k)| (rect.r0 + 1 + i as u32, !k)),
            );
        }
        let mut changed = Vec::new();
        let v = self.model.view_mut(sheet);
        for (r, hide) in set {
            if only_hide.is_some() && !hide {
                continue;
            }

            let flipped = if hide {
                v.hidden_rows.insert(r)
            } else {
                v.hidden_rows.remove(&r)
            };
            if flipped {
                changed.push(r);
            }
        }
        changed.sort_unstable();
        changed.dedup();
        if let Some(g) = given {
            changed = (g.r0 + 1..=g.r1).collect();
        }
        self.rows_visibility_changed(sheet, &changed);
        self.note_filter_values(sheet, only_hide);
        Ok(())
    }

    pub fn view_dedup_refilter(
        &mut self,
        sheet: SheetId,
        area: Rect,
        list: Rect,
        lost: Option<(u32, u32)>,
        gave_up: Option<(u32, u32)>,
    ) {
        let Some(v) = self.model.views.get(&sheet) else {
            return;
        };
        let n = v.filters.len();
        let mut any = false;
        for i in 0..n {
            let f = self.model.views[&sheet].filters[i].clone();
            if f.table.is_some() {
                let hit = self
                    .model
                    .filter_rect(sheet, &f)
                    .is_some_and(|r| r.intersects(&area));
                if hit && !f.crit.is_empty() {
                    if let Some((a, b)) = gave_up {
                        self.view_show_rows(sheet, a, b);
                    }
                }
                any |= hit;
                continue;
            }
            if !f.rect.intersects(&area) {
                continue;
            }
            any = true;

            if f.rect != list {
                continue;
            }
            let mut r1 = f.rect.r1;
            while r1 > f.rect.r0
                && !(f.rect.c0..=f.rect.c1).any(|c| self.book().nonblank(sheet, r1, c))
            {
                r1 -= 1;
            }
            let region = self
                .book()
                .current_region(sheet, Rect::new(f.rect.r0, f.rect.c0, f.rect.r0, f.rect.c0));
            r1 = r1.max(region.r1.min(f.rect.r1));
            if r1 < f.rect.r1 {
                self.view_show_rows(sheet, r1 + 1, f.rect.r1);
            }
            self.model.view_mut(sheet).filters[i].rect.r1 = r1;
        }
        if let Some((a, b)) = lost {
            self.view_show_rows(sheet, a, b);
        }
        if any {
            let _ = self.refilter(sheet, None, None, None);
        }
    }

    fn ends_in_subtotal_row(&self, sheet: SheetId, rect: Rect) -> bool {
        rect.r1 > rect.r0
            && (rect.c0..=rect.c1).any(|c| {
                xlcalc_calc::functions::criteria::subtotal::is_bare_subtotal_cell(
                    self.book(),
                    CellAddr::new(sheet, rect.r1, c),
                )
            })
    }

    fn smart_select(&self, sheet: SheetId, row: u32, col: u32, given: Option<Rect>) -> Rect {
        let seed = Rect::new(row, col, row, col);
        let mut b = self.current_region_in(sheet, seed, 0, MAX_COLS - 1, true);
        if b.is_cell() {
            return b;
        }
        while let Some(t) = self
            .model
            .tables
            .iter()
            .find(|t| t.sheet == sheet && t.rect.intersects(&b))
        {
            let t = t.rect;
            let cols_level =
                (t.c0 <= col && col <= t.c1) || given.is_some_and(|g| g.c0 <= t.c1 && t.c0 <= g.c1);
            if (row < t.r0 || t.r1 < row) && cols_level {
                if t.r1 < row {
                    if t.r1 == MAX_ROWS - 1 {
                        b = seed;
                        break;
                    }
                    b.r0 = t.r1 + 1;
                } else {
                    if t.r0 == 0 {
                        b = seed;
                        break;
                    }
                    b.r1 = t.r0 - 1;
                }
            } else if t.c1 < col {
                if t.c1 == MAX_COLS - 1 {
                    b = seed;
                    break;
                }
                b.c0 = t.c1 + 1;
            } else {
                if t.c0 == 0 {
                    b = seed;
                    break;
                }
                b.c1 = t.c0 - 1;
            }
        }
        let book = self.book();
        let nb = book.nonblank_cells(sheet);
        let row_has = |r: u32, b: &Rect| nb.row_any(r, b.c0, b.c1);
        let col_has = |c: u32, b: &Rect| nb.col_any(c, b.r0, b.r1);
        if let Some(r) = (row + 1..=b.r1).find(|&r| !row_has(r, &b)) {
            b.r1 = r - 1;
        }
        if let Some(r) = (b.r0..row).rev().find(|&r| !row_has(r, &b)) {
            b.r0 = r + 1;
        }
        if let Some(c) = (b.c0..col).rev().find(|&c| !col_has(c, &b)) {
            b.c0 = c + 1;
        }
        if let Some(c) = (col + 1..=b.c1).find(|&c| !col_has(c, &b)) {
            b.c1 = c - 1;
        }
        b
    }

    fn filter_area_r1(&self, sheet: SheetId, f: &Filter) -> u32 {
        let stored = Rect {
            r1: f.anchor_r1,
            ..f.rect
        };
        self.smart_select(sheet, f.anchor_r1, f.rect.c0, Some(stored))
            .r1
            .max(f.anchor_r1)
    }
}
impl Workbook {
    fn new_filter_ref(&self, sheet: SheetId, range: Rect) -> Option<Rect> {
        let single = range.is_cell() || self.model.merge_area_exact(sheet, range);
        let sel = if single {
            self.select_for_single_cell(sheet, range)?
        } else {
            range
        };
        let mut lim = self.model.lim_ref(sheet, sel)?;
        if single {
            lim.r0 = self.filter_title_skip(sheet, lim);
        }
        Some(lim)
    }

    pub fn select_for_single_cell(&self, sheet: SheetId, range: Rect) -> Option<Rect> {
        let b = self.smart_select(sheet, range.r0, range.c0, None);
        if b.is_cell() && !self.book().nonblank(sheet, b.r0, b.c0) {
            return None;
        }
        let mut sel = b;
        let (r0, r1, c0, c1) = (b.r0, b.r1, b.c0, b.c1);
        let book = self.book();
        let nb = book.nonblank_cells(sheet);
        let row_has = |r: u32| nb.row_any(r, c0, c1);
        let col_has = |c: u32| nb.col_any(c, r0, r1);
        if !row_has(r1) {
            sel.r1 = sel.r1.saturating_sub(1);
        }
        if !col_has(c0) {
            sel.c0 += 1;
        }
        if !row_has(r0) {
            sel.r0 += 1;
        }
        if !col_has(c1) {
            sel.c1 = sel.c1.saturating_sub(1);
        }
        Some(sel)
    }
}
impl Workbook {
    pub(crate) fn new_range_filter(&self, sheet: SheetId, stored: Rect) -> Filter {
        let mut f = Filter {
            rect: stored,
            anchor_r1: stored.r1,
            table: None,
            crit: BTreeMap::new(),
            total_row: false,
            extra: Default::default(),
        };
        f.rect.r1 = self.filter_area_r1(sheet, &f);
        f.total_row = self.ends_in_subtotal_row(sheet, f.rect);
        f
    }

    pub fn define_filter_name(
        &mut self,
        sheet: SheetId,
        name: &str,
        target: SheetId,
        rect: Rect,
        hidden: bool,
    ) {
        let (Some(_), Some(on)) = (self.model.sheet(sheet), self.model.sheet(target)) else {
            return;
        };
        let key = name.to_uppercase();
        let scope = if hidden
            || self.model.names.get(&key, Some(sheet)).is_some()
            || self.model.names.get(&key, None).is_none()
        {
            Some(sheet)
        } else {
            None
        };
        let corner =
            |r: u32, c: u32| format!("${}${}", xlcalc_core::address::col_to_letters(c), r + 1);
        let area = if rect.is_cell() {
            corner(rect.r0, rect.c0)
        } else {
            format!("{}:{}", corner(rect.r0, rect.c0), corner(rect.r1, rect.c1))
        };
        let text = format!("='{}'!{area}", on.name.replace('\'', "''"));
        let new = self.model.names.get(&key, scope).is_none();
        if self.define_name_quiet(name, &text, scope).is_ok() {
            if hidden && new {
                self.model.names.set_visible(&key, scope, false);
            }
            calc::name_changed(&mut self.book_mut(), &key);
        }
    }

    pub(crate) fn filter_db_ref(&self, sheet: SheetId) -> Option<Rect> {
        let def = self.model.names.get("_FILTERDATABASE", Some(sheet))?;
        let xlcalc_formula::formula::Node::Ref(sr, cref) = &def.formula.root else {
            return None;
        };
        if !matches!(sr, xlcalc_formula::formula::SheetRef::Sheet(s) if *s == sheet) {
            return None;
        }
        let at = |v: i32| u32::try_from(v).ok();
        match *cref {
            xlcalc_formula::formula::CRef::Cell { row, col } => {
                Some(Rect::cell(at(row.v)?, at(col.v)?))
            }
            xlcalc_formula::formula::CRef::Area { r0, c0, r1, c1 } => {
                Some(Rect::new(at(r0.v)?, at(c0.v)?, at(r1.v)?, at(c1.v)?))
            }
            _ => None,
        }
    }
}
impl Workbook {
    pub(crate) fn create_filters_on_list(&mut self, sheet: SheetId, name: &str, rect: Rect) {
        let Some(i) = self
            .model
            .views
            .get(&sheet)
            .and_then(|v| v.filters.iter().position(|f| f.table.is_none()))
        else {
            return;
        };
        let Some(db) = self.filter_db_ref(sheet) else {
            return;
        };
        if db == rect {
            let v = self.model.view_mut(sheet);
            let f = &mut v.filters[i];
            f.table = Some(name.to_string());
            f.rect = rect;
            f.anchor_r1 = rect.r1;
            f.total_row = false;
            v.fm = false;
        } else if db.intersects(&rect) {
            let _ = self.autofilter_off_run(sheet, None);
        }
    }

    pub(crate) fn table_filter_show_all(&mut self, sheet: SheetId, name: &str) {
        let Some(i) = self.model.views.get(&sheet).and_then(|v| {
            v.filters
                .iter()
                .position(|f| f.table.as_deref() == Some(name) && !f.crit.is_empty())
        }) else {
            return;
        };
        let f = self.model.views[&sheet].filters[i].clone();
        let mut changed = Vec::new();
        if let Some(rect) = self.model.filter_rect(sheet, &f) {
            let last = if f.total_row { rect.r1 - 1 } else { rect.r1 };
            let v = self.model.view_mut(sheet);
            changed = (rect.r0 + 1..=last)
                .filter(|r| v.hidden_rows.remove(r))
                .collect();
        }
        self.model.view_mut(sheet).filters[i].crit.clear();
        self.rows_visibility_changed(sheet, &changed);
    }

    pub fn drop_filter_name(&mut self, sheet: SheetId, name: &str) {
        let key = name.to_uppercase();
        if self.model.names.remove(&key, Some(sheet)).is_some() {
            calc::name_changed(&mut self.book_mut(), &key);
        }
    }

    fn drop_advanced_filter(&mut self, sheet: SheetId) {
        if let Some(a) = self.model.views.get_mut(&sheet).and_then(|v| v.adv.take()) {
            let v = self.model.view_mut(sheet);
            v.fm = false;
            let shown: Vec<u32> = (a.r0 + 1..=a.r1)
                .filter(|r| v.hidden_rows.remove(r))
                .collect();
            self.rows_visibility_changed(sheet, &shown);
        }
    }

    pub fn autofilter_toggle(
        &mut self,
        sheet: SheetId,
        range: Rect,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| wb.autofilter_toggle_run(sheet, range))
    }

    fn autofilter_toggle_run(
        &mut self,
        sheet: SheetId,
        range: Rect,
    ) -> Result<RecalcReport, EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if self.model.autofilter_mode(sheet) {
            return self.autofilter_off(sheet, None);
        }
        let had_adv = self
            .model
            .views
            .get(&sheet)
            .is_some_and(|v| v.adv.is_some());
        self.drop_advanced_filter(sheet);
        let stored = self
            .new_filter_ref(sheet, range)
            .ok_or_else(|| EditError::Compile("AutoFilter method of Range class failed".into()))?;
        let f = self.new_range_filter(sheet, stored);
        self.model.view_mut(sheet).filters.push(f);
        self.define_filter_name(sheet, "_FilterDatabase", sheet, stored, true);

        if !had_adv {
            return Ok(RecalcReport::default());
        }
        Ok(self.view_settle())
    }

    pub fn autofilter(
        &mut self,
        sheet: SheetId,
        range: Rect,
        table: Option<&str>,
        spec: FilterSpec<'_>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| {
            let had_adv = wb.model.views.get(&sheet).is_some_and(|v| v.adv.is_some());
            let r = wb.autofilter_run(sheet, range, table, spec);
            if let (true, Some(name)) = (r.is_ok(), table) {
                wb.model.doc_mut().slicer_reload_table(name);
            }

            if r.is_err()
                && had_adv
                && wb.model.views.get(&sheet).is_none_or(|v| v.adv.is_none())
                && wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
            {
                wb.recalc_applied();
            }
            r
        })
    }

    pub fn autofilter_run(
        &mut self,
        sheet: SheetId,
        range: Rect,
        table: Option<&str>,
        spec: FilterSpec<'_>,
    ) -> Result<RecalcReport, EditError> {
        let FilterSpec {
            field,
            criteria1: c1,
            operator: op,
            criteria2: c2,
            op_code,
            rich,
        } = spec;
        let bad = || EditError::Compile("AutoFilter method of Range class failed".into());
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if let Some(op) = op {
            if !matches!(
                op,
                "and"
                    | "or"
                    | "top10"
                    | "bottom10"
                    | "top10pct"
                    | "bottom10pct"
                    | "values"
                    | "dynamic"
                    | "cellcolor"
                    | "fontcolor"
                    | "nofill"
                    | "autofont"
                    | "icon"
            ) {
                return Err(bad());
            }
        }

        if table.is_none()
            && self.model.tables.iter().any(|t| {
                t.sheet == sheet
                    && t.rect.intersects(&range)
                    && !(t.rect.contains(range.r0, range.c0) && t.rect.contains(range.r1, range.c1))
            })
        {
            return Err(bad());
        }

        let in_table: Option<String> = match table {
            Some(_) => None,
            None => self
                .model
                .table_at(CellAddr::new(sheet, range.r0, range.c0))
                .filter(|t| t.headers)
                .map(|t| t.name.clone()),
        };
        let table = table.or(in_table.as_deref());
        self.drop_advanced_filter(sheet);
        let saved = self.model.views.get(&sheet).map(|v| v.filters.clone());
        let existing = self.model.views.get(&sheet).and_then(|v| {
            v.filters.iter().position(|f| match table {
                Some(t) => f.table.as_deref() == Some(t),
                None => f.table.is_none(),
            })
        });
        let mut new_ref = None;
        let rect = match (existing, table) {
            (Some(i), _) => {
                let f = self.model.views[&sheet].filters[i].clone();
                let mut r = self.model.filter_rect(sheet, &f).ok_or_else(bad)?;
                if f.table.is_none() {
                    r.r1 = self.filter_area_r1(sheet, &f);
                    let total_row = self.ends_in_subtotal_row(sheet, r);
                    let g = &mut self.model.view_mut(sheet).filters[i];
                    g.rect = r;
                    g.total_row = total_row;
                }
                r
            }
            (None, Some(t)) => {
                let t = self.model.table_on(sheet, t).ok_or_else(bad)?;
                if !t.headers {
                    return Err(bad());
                }
                let mut r = t.rect;
                if t.totals {
                    r.r1 -= 1;
                }
                r
            }
            (None, None) => {
                let stored = self.new_filter_ref(sheet, range).ok_or_else(bad)?;
                new_ref = Some(stored);
                self.new_range_filter(sheet, stored).rect
            }
        };
        if field == 0 || field > rect.cols() {
            return Err(bad());
        }
        if existing.is_none() {
            let f = match new_ref {
                Some(stored) => self.new_range_filter(sheet, stored),
                None => Filter {
                    rect,
                    anchor_r1: rect.r1,
                    table: table.map(str::to_string),
                    crit: BTreeMap::new(),
                    total_row: false,
                    extra: Default::default(),
                },
            };
            self.model.view_mut(sheet).filters.push(f);
        }
        let i = existing.unwrap_or(self.model.views[&sheet].filters.len() - 1);

        let only_hide = (existing.is_some()
            && c1.is_some()
            && !self.model.views[&sheet].filters[i].crit.is_empty()
            && !self.model.views[&sheet].filters[i]
                .crit
                .contains_key(&(field - 1)))
        .then_some((i, field - 1));
        let mut cleared_last = false;
        let month_first = self
            .calc
            .state
            .input_locale
            .as_ref()
            .is_some_and(|l| l.date_order == xlcalc_core::locale::DateOrder::MDY);
        let stored = |c: Option<&str>| {
            c.map(|c| match op {
                None | Some("and" | "or") => self.stored_criterion(c, month_first),
                _ => c.to_string(),
            })
        };
        let (c1, c2) = (stored(c1), stored(c2));
        let (c1, c2) = (c1.as_deref(), c2.as_deref());
        let v = self.model.view_mut(sheet);
        match c1 {
            Some(c1) => {
                v.filters[i].crit.insert(
                    field - 1,
                    ColCrit {
                        c1: Some(c1.to_string()),
                        op: op.map(str::to_string),
                        c2: c2.map(str::to_string),
                        op_code,
                        month_first,
                        rich,
                    },
                );
            }
            None => {
                cleared_last = v.filters[i].crit.remove(&(field - 1)).is_some()
                    && v.filters[i].crit.is_empty();
            }
        }

        let check_r1 = if table.is_none() && !range.is_cell() {
            range.r1
        } else {
            rect.r1
        };

        let given = (existing.is_none() && table.is_none() && !range.is_cell()).then_some(range);
        if self
            .refilter(sheet, (!cleared_last).then_some(check_r1), only_hide, given)
            .is_err()
        {
            self.model.view_mut(sheet).filters = saved.unwrap_or_default();
            return Err(bad());
        }

        let ftable = self.model.views[&sheet].filters[i].table.clone();
        self.model.fm_after_apply(sheet, ftable.as_deref(), true);
        if given.is_some() {
            let fm = self.model.filter_mode_for_subtotal(sheet);
            self.model.view_mut(sheet).fm_last = fm;
        }
        if let Some(ti) = table.and_then(|t| self.model.table_index_on(sheet, t)) {
            self.model.tables[ti].show_filter = true;
        }

        if table.is_none() {
            let total = existing.is_some_and(|i| self.model.views[&sheet].filters[i].total_row);
            let named = new_ref.unwrap_or(Rect {
                r1: rect.r1 - u32::from(total && rect.r1 > rect.r0),
                ..rect
            });
            self.define_filter_name(sheet, "_FilterDatabase", sheet, named, true);
        }

        let marked = match given {
            Some(g) => Some(g),
            None => self
                .model
                .filter_rect(sheet, &self.model.views[&sheet].filters[i].clone()),
        };
        if let Some(rect) = marked {
            self.mark_filter_area(sheet, rect);
        }
        Ok(self.view_settle())
    }

    fn stored_criterion(&self, c: &str, month_first: bool) -> String {
        let Some((op, rest)) = ["<=", ">=", "<>", "<", ">"]
            .iter()
            .find_map(|p| c.strip_prefix(p).map(|r| (*p, r)))
        else {
            return c.to_string();
        };
        let us = xlcalc_core::locale::Locale::en_us();
        let env = xlcalc_fnlib::coerce::ParseEnv {
            locale: if month_first { &us } else { &self.model.locale },
            date_system: self.model.settings.date_system,
            current_year: self.calc.state.current_year,
            iso_t: false,
        };
        let operand = rest.trim_start_matches(' ');
        let number = xlcalc_fnlib::coerce::parse_number_text_arith(rest, env);
        match &number {
            Some(p)
                if month_first
                    && matches!(
                        p.kind,
                        xlcalc_fnlib::coerce::NumberKind::Date
                            | xlcalc_fnlib::coerce::NumberKind::DateTime
                    ) =>
            {
                format!("{op}{}", xlcalc_core::number::format_general(p.value))
            }
            _ if number.is_some()
                || operand.eq_ignore_ascii_case("TRUE")
                || operand.eq_ignore_ascii_case("FALSE")
                || xlcalc_core::XlError::parse(operand).is_some() =>
            {
                format!("{op}{operand}")
            }
            _ => c.to_string(),
        }
    }

    pub fn show_all_data(&mut self, sheet: SheetId) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| wb.show_all_data_run(sheet))
    }

    fn show_all_data_run(&mut self, sheet: SheetId) -> Result<RecalcReport, EditError> {
        if let Some(rect) = self.model.views.get_mut(&sheet).and_then(|v| v.adv.take()) {
            let v = self.model.view_mut(sheet);
            v.fm = false;
            let changed: Vec<u32> = (rect.r0 + 1..=rect.r1)
                .filter(|r| v.hidden_rows.remove(r))
                .collect();
            self.rows_visibility_changed(sheet, &changed);

            if let Some(used) = self.model.ever_used(sheet) {
                self.mark_area_dependents(sheet, (rect.r0, used.c0, rect.r1, used.c1));
            }
            return Ok(self.view_settle());
        }

        let sorted: Vec<usize> = (0..self.model.tables.len())
            .filter(|&i| self.model.tables[i].sheet == sheet && self.model.tables[i].sort_state)
            .collect();
        for &i in &sorted {
            self.model.tables[i].sort_state = false;
        }

        let target = self.show_all_target(sheet);
        let filters = self
            .model
            .views
            .get(&sheet)
            .map(|v| v.filters.clone())
            .unwrap_or_default();
        let is_target = |f: &Filter| match (&f.table, &target) {
            (Some(a), Some(b)) => xlcalc_core::text::eq_ordinal_ci(a, b),
            (a, b) => a.is_none() && b.is_none(),
        };
        let filter_sorted = target.is_none()
            && self
                .model
                .views
                .get(&sheet)
                .is_some_and(|v| v.filter_sorted);
        if filter_sorted {
            self.model.view_mut(sheet).filter_sorted = false;
        }
        if !filters.iter().any(|f| is_target(f) && !f.crit.is_empty()) {
            if !sorted.is_empty() || filter_sorted {
                return Ok(RecalcReport::default());
            }
            return Err(EditError::Compile("ShowAllData method failed".into()));
        }
        if let Some(name) = &target {
            self.model.doc_mut().slicer_reload_table(name);
        }
        let mut changed = Vec::new();
        for (i, f) in filters.iter().enumerate() {
            if f.crit.is_empty() || !is_target(f) {
                continue;
            }
            if let Some(rect) = self.model.filter_rect(sheet, f) {
                let last = if f.total_row { rect.r1 - 1 } else { rect.r1 };
                let v = self.model.view_mut(sheet);
                for r in rect.r0 + 1..=last {
                    if v.hidden_rows.remove(&r) {
                        changed.push(r);
                    }
                }
            }
            self.model.view_mut(sheet).filters[i].crit.clear();

            if let Some(rect) = self.model.filter_rect(sheet, f) {
                self.mark_filter_area(sheet, rect);
            }
        }

        self.model.view_mut(sheet).fm = false;
        changed.sort_unstable();
        changed.dedup();
        self.rows_visibility_changed(sheet, &changed);
        Ok(self.view_settle())
    }

    fn show_all_target(&self, sheet: SheetId) -> Option<String> {
        let (r, c) = self.model.active_cell();
        self.model
            .table_at(CellAddr::new(sheet, r, c))
            .filter(|t| t.headers && t.show_filter)
            .map(|t| t.name.clone())
    }

    pub fn reapply_filter(&mut self, sheet: SheetId) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| wb.reapply_filter_run(sheet))
    }

    fn reapply_filter_run(&mut self, sheet: SheetId) -> Result<RecalcReport, EditError> {
        let (r, c) = self.book().sheet_sel(sheet);
        let target = self
            .model
            .table_at(CellAddr::new(sheet, r, c))
            .filter(|t| t.headers && t.show_filter)
            .map(|t| t.name.clone());

        let table_af = self
            .model
            .tables
            .iter()
            .any(|t| t.sheet == sheet && t.headers && t.show_filter);
        if !table_af
            && self
                .model
                .views
                .get(&sheet)
                .is_none_or(|v| v.filters.is_empty())
        {
            return Err(EditError::Compile("ApplyFilter method failed".into()));
        }

        let n = self.model.views.get(&sheet).map_or(0, |v| v.filters.len());
        for i in 0..n {
            let f = self.model.views[&sheet].filters[i].clone();
            if f.table.is_some() {
                continue;
            }
            let mut r1 = f.rect.r1;
            while r1 + 1 < MAX_ROWS
                && (f.rect.c0..=f.rect.c1).any(|c| self.book().nonblank(sheet, r1 + 1, c))
            {
                r1 += 1;
            }
            self.model.view_mut(sheet).filters[i].rect.r1 = r1;

            let rect = self.model.views[&sheet].filters[i].rect;
            let total_row = self.ends_in_subtotal_row(sheet, rect);
            self.model.view_mut(sheet).filters[i].total_row = total_row;
        }
        let _ = self.refilter(sheet, None, None, None);
        let inside = target.is_some()
            || self.model.views.get(&sheet).is_some_and(|v| {
                v.filters.iter().any(|f| {
                    f.table.is_none()
                        && self
                            .model
                            .filter_rect(sheet, f)
                            .is_some_and(|x| x.contains(r, c))
                })
            });
        let has_range = self
            .model
            .views
            .get(&sheet)
            .is_some_and(|v| v.filters.iter().any(|f| f.table.is_none()));
        if target.is_some() || has_range {
            self.model.fm_after_apply(sheet, target.as_deref(), inside);
        }

        let rects: Vec<Rect> = self.model.views.get(&sheet).map_or_else(Vec::new, |v| {
            v.filters
                .iter()
                .filter_map(|f| self.model.filter_rect(sheet, f))
                .collect()
        });
        for rect in rects {
            self.mark_filter_area(sheet, rect);
        }
        Ok(self.view_settle())
    }

    pub fn autofilter_off(
        &mut self,
        sheet: SheetId,
        table: Option<&str>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::View, |wb| wb.autofilter_off_run(sheet, table))
    }

    fn autofilter_off_run(
        &mut self,
        sheet: SheetId,
        table: Option<&str>,
    ) -> Result<RecalcReport, EditError> {
        if let Some(ti) = table.and_then(|t| self.model.table_index_on(sheet, t)) {
            self.model.tables[ti].show_filter = false;
            self.model.tables[ti].sort_state = false;
        }
        let Some(i) = self.model.views.get(&sheet).and_then(|v| {
            v.filters.iter().position(|f| match table {
                Some(t) => f.table.as_deref() == Some(t),
                None => f.table.is_none(),
            })
        }) else {
            return Ok(RecalcReport::default());
        };
        let f = self.model.views[&sheet].filters[i].clone();
        if let Some(name) = table {
            self.model.doc_mut().slicer_reload_table(name);
        }
        let mut changed = Vec::new();
        if !f.crit.is_empty() {
            self.model.view_mut(sheet).fm = false;
            if let Some(rect) = self.model.filter_rect(sheet, &f) {
                let last = if f.total_row { rect.r1 - 1 } else { rect.r1 };
                let v = self.model.view_mut(sheet);
                for r in rect.r0 + 1..=last {
                    if v.hidden_rows.remove(&r) {
                        changed.push(r);
                    }
                }
            }
        }

        if !f.crit.is_empty() {
            if let Some(rect) = self.model.filter_rect(sheet, &f) {
                self.mark_filter_area(sheet, rect);
            }
        }
        let had_crit = !f.crit.is_empty();
        self.model.view_mut(sheet).filters.remove(i);
        self.rows_visibility_changed(sheet, &changed);

        if !had_crit {
            return Ok(RecalcReport::default());
        }
        Ok(self.view_settle())
    }
}
impl Workbook {
    pub(crate) fn view_predelete_cols(&mut self, sheet: SheetId, at: u32, count: u32) {
        let Some(v) = self.model.views.get_mut(&sheet) else {
            return;
        };
        let mut saved = Vec::new();
        for (k, f) in v.filters.iter_mut().enumerate() {
            let gone = f.rect.c0 >= at && f.rect.c1 < at + count;
            if f.table.is_some() || gone {
                continue;
            }
            let keep: BTreeMap<u32, ColCrit> = f
                .crit
                .iter()
                .filter(|(&fd, _)| {
                    let col = f.rect.c0 + fd;
                    col < at || col >= at + count
                })
                .map(|(&fd, cc)| (fd, cc.clone()))
                .collect();
            if keep.len() < f.crit.len() {
                saved.push((k, std::mem::replace(&mut f.crit, keep)));
            }
        }
        if saved.is_empty() {
            return;
        }
        let _ = self.refilter(sheet, None, None, None);
        if let Some(v) = self.model.views.get_mut(&sheet) {
            for (k, crit) in saved {
                v.filters[k].crit = crit;
            }
        }
    }

    pub(crate) fn view_shift(
        &mut self,
        sheet: SheetId,
        rows: bool,
        at: u32,
        count: u32,
        insert: bool,
    ) {
        let below = self.cmd.insert_format_below;
        let (view, doc) = self.model.view_and_doc_get_mut(sheet);
        if view.is_none() && doc.is_none() {
            return;
        }

        let from = if below {
            at + count
        } else {
            at.wrapping_sub(1)
        };
        let map = |i: u32| -> Option<u32> {
            if insert {
                Some(if i >= at { i + count } else { i })
            } else if i < at {
                Some(i)
            } else if i < at + count {
                None
            } else {
                Some(i - count)
            }
        };
        if let Some(v) = doc {
            {
                let tags = if rows {
                    &mut v.row_origin
                } else {
                    &mut v.col_origin
                };
                let from_tag = tags.get(&from).copied();
                *tags = tags
                    .iter()
                    .filter_map(|(&i, &o)| map(i).map(|i| (i, o)))
                    .collect();

                let limit = if rows { MAX_ROWS } else { MAX_COLS };
                if let Some(o) = from_tag.filter(|_| insert && (at > 0 || below)) {
                    tags.extend((at..(at + count).min(limit)).map(|i| (i, o)));
                }
            }
            if rows {
                v.hbreaks = v.hbreaks.iter().filter_map(|&r| map(r)).collect();
                v.row_h = v
                    .row_h
                    .iter()
                    .filter_map(|(&r, &h)| map(r).map(|r| (r, h)))
                    .collect();
                v.levels = v
                    .levels
                    .iter()
                    .filter_map(|(&r, &l)| map(r).map(|r| (r, l)))
                    .collect();

                if insert && (at > 0 || below) {
                    if let Some(&h) = v.row_h.get(&from) {
                        for r in at..(at + count).min(MAX_ROWS) {
                            v.row_h.insert(r, h);
                        }
                    }
                    if let Some(&l) = v.levels.get(&from) {
                        for r in at..(at + count).min(MAX_ROWS) {
                            v.levels.insert(r, l);
                        }
                    }
                }
            } else {
                v.vbreaks = v.vbreaks.iter().filter_map(|&c| map(c)).collect();
                v.hidden_cols = v.hidden_cols.iter().filter_map(|&c| map(c)).collect();
                v.col_px = v
                    .col_px
                    .iter()
                    .filter_map(|(&c, &w)| map(c).map(|c| (c, w)))
                    .collect();
                v.col_levels = v
                    .col_levels
                    .iter()
                    .filter_map(|(&c, &l)| map(c).map(|c| (c, l)))
                    .collect();
                if insert && (at > 0 || below) {
                    if let Some(&l) = v.col_levels.get(&from) {
                        for c in at..(at + count).min(MAX_COLS) {
                            v.col_levels.insert(c, l);
                        }
                    }
                }

                if insert && (at > 0 || below) {
                    if let Some(&w) = v.col_px.get(&from) {
                        for c in at..(at + count).min(xlcalc_core::address::MAX_COLS) {
                            v.col_px.insert(c, w);
                        }
                    }
                }
            }
        }
        if let (Some(v), true) = (view, rows) {
            v.hidden_rows = v.hidden_rows.iter().filter_map(|&r| map(r)).collect();
        }
        self.view_shift_tail(sheet, rows, at, count, insert);
    }

    pub(crate) fn view_shift_rows_multi(
        &mut self,
        sheet: SheetId,
        pts: &xlcalc_formula::edit_geom::Pts,
    ) {
        let below = self.cmd.insert_format_below;
        let (view, doc) = self.model.view_and_doc_get_mut(sheet);
        if view.is_none() && doc.is_none() {
            return;
        }
        let at0 = pts.points().to_vec();

        type Src = (
            Option<u32>,
            Option<xlcalc_model::rowheight::RowHt>,
            Option<u8>,
            bool,
        );
        let srcs: Vec<Src> = at0
            .iter()
            .map(|&(at, count)| {
                let Some(v) = doc.as_deref() else {
                    return (None, None, None, false);
                };
                let tag_row = if below {
                    Some(at + count)
                } else {
                    at.checked_sub(1)
                };
                let row = if below { Some(at) } else { at.checked_sub(1) };
                (
                    tag_row.and_then(|r| v.row_origin.get(&r).copied()),
                    row.and_then(|r| v.row_h.get(&r).copied()),
                    row.and_then(|r| v.levels.get(&r).copied()),
                    at > 0 || below,
                )
            })
            .collect();
        let to = |r: u32| r + pts.before(r);
        if let Some(v) = view {
            v.hidden_rows = v.hidden_rows.iter().map(|&r| to(r)).collect();
        }
        if let Some(v) = doc {
            v.row_origin = std::mem::take(&mut v.row_origin)
                .into_iter()
                .map(|(r, o)| (to(r), o))
                .collect();
            v.hbreaks = v.hbreaks.iter().map(|&r| to(r)).collect();
            v.row_h = std::mem::take(&mut v.row_h)
                .into_iter()
                .map(|(r, h)| (to(r), h))
                .collect();
            v.levels = std::mem::take(&mut v.levels)
                .into_iter()
                .map(|(r, l)| (to(r), l))
                .collect();
            for ((run, count), (tag, h, l, copy)) in pts.running().zip(srcs) {
                if !copy {
                    continue;
                }
                let rows = run..(run + count).min(MAX_ROWS);
                if let Some(o) = tag {
                    v.row_origin.extend(rows.clone().map(|i| (i, o)));
                }
                if let Some(h) = h {
                    v.row_h.extend(rows.clone().map(|i| (i, h)));
                }
                if let Some(l) = l {
                    v.levels.extend(rows.map(|i| (i, l)));
                }
            }
        }
        for (run, count) in pts.running() {
            self.view_shift_tail(sheet, true, run, count, true);
        }
    }

    pub(crate) fn view_shift_rows_del_multi(
        &mut self,
        sheet: SheetId,
        dels: &xlcalc_formula::edit_geom::DelRows,
    ) {
        let (view, doc) = self.model.view_and_doc_get_mut(sheet);
        if view.is_none() && doc.is_none() {
            return;
        }
        let to = |r: u32| dels.map_row(r);
        if let Some(v) = view {
            v.hidden_rows = v.hidden_rows.iter().filter_map(|&r| to(r)).collect();
        }
        if let Some(v) = doc {
            v.row_origin = std::mem::take(&mut v.row_origin)
                .into_iter()
                .filter_map(|(r, o)| to(r).map(|r| (r, o)))
                .collect();
            v.hbreaks = v.hbreaks.iter().filter_map(|&r| to(r)).collect();
            v.row_h = std::mem::take(&mut v.row_h)
                .into_iter()
                .filter_map(|(r, h)| to(r).map(|r| (r, h)))
                .collect();
            v.levels = std::mem::take(&mut v.levels)
                .into_iter()
                .filter_map(|(r, l)| to(r).map(|r| (r, l)))
                .collect();
        }

        for &d in dels.rows().iter().rev() {
            self.view_shift_tail(sheet, true, d, 1, false);
        }
    }

    fn view_shift_tail(&mut self, sheet: SheetId, rows: bool, at: u32, count: u32, insert: bool) {
        let subtotal_delete = self.op_on(xlcalc_calc::workbook::Op::SubtotalDelete);
        let map = |i: u32| -> Option<u32> {
            if insert {
                Some(if i >= at { i + count } else { i })
            } else if i < at {
                Some(i)
            } else if i < at + count {
                None
            } else {
                Some(i - count)
            }
        };
        let Some(v) = self.model.views.get_mut(&sheet) else {
            return;
        };
        if rows {
            if let Some(a) = v.adv {
                let (r0, r1) = if insert {
                    (
                        if at <= a.r0 { a.r0 + count } else { a.r0 },
                        if at <= a.r1 { a.r1 + count } else { a.r1 },
                    )
                } else {
                    let e = at + count;
                    let r0 = if at < a.r0 {
                        a.r0.saturating_sub(count.min(a.r0 - at))
                    } else {
                        a.r0
                    };
                    let r1 = if e <= a.r1 {
                        a.r1 - count
                    } else if at <= a.r1 {
                        at.saturating_sub(1)
                    } else {
                        a.r1
                    };
                    (r0, r1)
                };
                v.adv = (r1 > r0).then_some(Rect { r0, r1, ..a });
            }
        }
        let mut drop = Vec::new();
        for (k, f) in v.filters.iter_mut().enumerate() {
            if f.table.is_some() {
                continue;
            }
            let (a, b) = if rows {
                (f.rect.r0, f.rect.r1)
            } else {
                (f.rect.c0, f.rect.c1)
            };
            let (na, nb) = if insert {
                (
                    if at <= a { a + count } else { a },
                    if at <= b { b + count } else { b },
                )
            } else {
                let e = at + count;
                let na = if at < a {
                    a.saturating_sub(count.min(a - at))
                } else {
                    a
                };
                let nb = if e <= b {
                    b - count
                } else if at <= b {
                    at.saturating_sub(1)
                } else {
                    b
                };
                if a >= at && b < e {
                    drop.push(k);
                    continue;
                }
                if rows && a >= at && a < e {
                    if !subtotal_delete {
                        drop.push(k);
                        continue;
                    }
                    (at, nb)
                } else {
                    (na, nb)
                }
            };
            if rows {
                let anchor = f.anchor_r1;
                let shifted = if insert {
                    if at <= anchor {
                        anchor + count
                    } else {
                        anchor
                    }
                } else if at + count <= anchor {
                    anchor - count
                } else if at <= anchor {
                    at.saturating_sub(1)
                } else {
                    anchor
                };
                f.rect.r0 = na;
                f.rect.r1 = nb;
                f.anchor_r1 = shifted.max(na).min(nb.max(na));
            } else {
                f.rect.c0 = na;
                f.rect.c1 = nb;
                if !insert && (at..at + count).any(|c| c >= a && c <= b) {
                    let mut m = BTreeMap::new();
                    for (&fd, cc) in &f.crit {
                        let col = a + fd;
                        if col < at {
                            m.insert(fd, cc.clone());
                        } else if col >= at + count {
                            m.insert(fd - count, cc.clone());
                        }
                    }
                    f.crit = m;
                } else if insert && at > a && at <= b {
                    let mut m = BTreeMap::new();
                    for (&fd, cc) in &f.crit {
                        m.insert(if a + fd >= at { fd + count } else { fd }, cc.clone());
                    }
                    f.crit = m;
                }
            }
        }
        let dropped = !drop.is_empty();

        let range = v
            .filters
            .iter()
            .enumerate()
            .find(|(_, f)| f.table.is_none())
            .map(|(k, f)| (drop.contains(&k), !f.crit.is_empty()));
        match range {
            Some((false, has)) => v.fm = has,
            Some((true, true)) => v.fm = false,
            _ => {}
        }
        for k in drop.into_iter().rev() {
            let f = v.filters.remove(k);

            if rows && !f.crit.is_empty() {
                for r in f.rect.r0..=f.rect.r1 {
                    if let Some(n) = map(r) {
                        v.hidden_rows.remove(&n);
                    }
                }
            }
        }

        if dropped {
            self.drop_filter_name(sheet, "_FilterDatabase");
        }
    }

    pub(crate) fn view_show_rows(&mut self, sheet: SheetId, r0: u32, r1: u32) {
        let Some(v) = self.model.views.get_mut(&sheet) else {
            return;
        };
        let changed: Vec<u32> = (r0..=r1).filter(|r| v.hidden_rows.remove(r)).collect();
        if !changed.is_empty() {
            self.rows_visibility_changed(sheet, &changed);
        }
    }
}
impl Workbook {
    pub(crate) fn view_drop_table(&mut self, sheet: SheetId, name: &str) {
        self.slicers_drop_table(name);
        let Some(i) = self.model.views.get(&sheet).and_then(|v| {
            v.filters.iter().position(|f| {
                f.table
                    .as_deref()
                    .is_some_and(|t| t.eq_ignore_ascii_case(name))
            })
        }) else {
            return;
        };
        let f = self.model.views[&sheet].filters[i].clone();
        let mut changed = Vec::new();
        if !f.crit.is_empty() {
            if let Some(rect) = self.model.filter_rect(sheet, &f) {
                let v = self.model.view_mut(sheet);
                for r in rect.r0 + 1..=rect.r1 {
                    if v.hidden_rows.remove(&r) {
                        changed.push(r);
                    }
                }
            }
        }
        self.model.view_mut(sheet).filters.remove(i);
        self.rows_visibility_changed(sheet, &changed);
    }
}
impl Workbook {
    pub fn mark_copy(&mut self, src: Option<(SheetId, Rect)>) {
        self.model.session.copy_mark = src.map(|(s, r)| (s, r, self.model.copy_filter_op(s, r)));
    }

    #[allow(clippy::type_complexity)]
    pub(crate) fn view_copy_plan(
        &self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dr_in: Rect,
        transpose: bool,
        special: bool,
    ) -> Option<Result<(Vec<(Rect, CellAddr)>, Rect, bool), EditError>> {
        let dr = if transpose {
            Rect::new(
                dr_in.r0,
                dr_in.c0,
                dr_in.r0 + dr_in.cols() - 1,
                dr_in.c0 + dr_in.rows() - 1,
            )
        } else {
            dr_in
        };

        let fm_src = match self.model.session.copy_mark {
            Some((s, r, on)) if special && s == ss && r == src => on,
            _ => self.model.copy_filter_op(ss, src),
        };
        let fm_dst = self.model.filter_mode(ds);
        if !fm_src && !fm_dst {
            return None;
        }
        let mut runs: Vec<(u32, u32)> = Vec::new();
        for r in src.r0..=src.r1 {
            if fm_src && self.model.row_hidden(ss, r) {
                continue;
            }
            match runs.last_mut() {
                Some(l) if l.1 + 1 == r => l.1 = r,
                _ => runs.push((r, r)),
            }
        }

        let mut cruns: Vec<(u32, u32)> = Vec::new();
        for c in src.c0..=src.c1 {
            if fm_src && src.cols() <= 1 << 14 && self.model.col_hidden(ss, c) {
                continue;
            }
            match cruns.last_mut() {
                Some(l) if l.1 + 1 == c => l.1 = c,
                _ => cruns.push((c, c)),
            }
        }
        let h: u32 = runs.iter().map(|x| x.1 - x.0 + 1).sum();
        let wv: u32 = cruns.iter().map(|x| x.1 - x.0 + 1).sum();
        let hidden_in_src = h != src.rows() || wv != src.cols();
        if !hidden_in_src && !fm_dst {
            return None;
        }
        let multi = Err(EditError::Compile(
            "This action won't work on multiple selections.".into(),
        ));

        let all_hidden = runs.is_empty() || cruns.is_empty();
        if all_hidden {
            runs = vec![(src.r0, src.r1)];
            cruns = vec![(src.c0, src.c1)];
        }
        let h: u32 = runs.iter().map(|x| x.1 - x.0 + 1).sum();
        let w: u32 = cruns.iter().map(|x| x.1 - x.0 + 1).sum();
        let several = runs.len() > 1 || cruns.len() > 1;
        let tile = |row: u32, col: u32| -> Vec<(Rect, CellAddr)> {
            let mut out = Vec::new();
            let mut off = 0;
            for &(a, b) in &runs {
                let mut coff = 0;
                for &(c, d) in &cruns {
                    out.push((
                        Rect::new(a, c, b, d),
                        CellAddr::new(ds, row + off, col + coff),
                    ));
                    coff += d - c + 1;
                }
                off += b - a + 1;
            }
            out
        };

        let one_vis = special && !all_hidden && h == 1 && w == 1;
        let mut areas: Vec<Rect> = Vec::new();
        if fm_dst && !transpose && !dr.is_cell() {
            for r in dr.r0..=dr.r1 {
                if !one_vis && self.model.row_hidden(ds, r) {
                    continue;
                }
                match areas.last_mut() {
                    Some(l) if l.r1 + 1 == r => l.r1 = r,
                    _ => areas.push(Rect::new(r, dr.c0, r, dr.c1)),
                }
            }

            if dr.cols() <= 1 << 14 && (dr.c0..=dr.c1).any(|c| self.model.col_hidden(ds, c)) {
                let mut cr: Vec<(u32, u32)> = Vec::new();
                for c in dr.c0..=dr.c1 {
                    if self.model.col_hidden(ds, c) {
                        continue;
                    }
                    match cr.last_mut() {
                        Some(l) if l.1 + 1 == c => l.1 = c,
                        _ => cr.push((c, c)),
                    }
                }
                areas = areas
                    .iter()
                    .flat_map(|a| {
                        cr.iter()
                            .map(move |&(c0, c1)| Rect::new(a.r0, c0, a.r1, c1))
                    })
                    .collect();
            }
        }
        if areas.is_empty() {
            areas.push(dr);
        }
        if areas.len() > 1 && all_hidden {
            return Some(Err(EditError::Compile("No cells were found.".into())));
        }
        if areas.len() > 1 && several {
            return Some(multi);
        }
        let mut steps = Vec::new();
        let mut whole: Option<Rect> = None;
        for a in areas {
            let (nr, nc) = if fm_dst && !(transpose && a.rows() > 1 && a.cols() > 1) {
                (
                    if a.rows() % h == 0 { a.rows() / h } else { 1 },
                    if a.cols() % w == 0 { a.cols() / w } else { 1 },
                )
            } else if a.rows() % h == 0 && a.cols() % w == 0 {
                (a.rows() / h, a.cols() / w)
            } else {
                (1, 1)
            };
            for ti in 0..nr {
                for tj in 0..nc {
                    steps.extend(tile(a.r0 + ti * h, a.c0 + tj * w));
                }
            }
            let cover = Rect::new(a.r0, a.c0, a.r0 + nr * h - 1, a.c0 + nc * w - 1);
            whole = Some(match whole {
                None => cover,
                Some(x) => Rect::new(
                    x.r0.min(cover.r0),
                    x.c0.min(cover.c0),
                    x.r1.max(cover.r1),
                    x.c1.max(cover.c1),
                ),
            });
        }
        let whole = whole.unwrap_or(dr);
        let flip = |r: Rect| {
            Rect::new(
                dr_in.r0 + (r.c0 - dr.c0),
                dr_in.c0 + (r.r0 - dr.r0),
                dr_in.r0 + (r.c1 - dr.c0),
                dr_in.c0 + (r.r1 - dr.r0),
            )
        };
        let (whole, steps) = if transpose {
            let steps = steps
                .into_iter()
                .map(|(run, to)| {
                    let p = flip(Rect::new(to.row, to.col, to.row, to.col));
                    (run, CellAddr::new(ds, p.r0, p.c0))
                })
                .collect();
            (flip(whole), steps)
        } else {
            (whole, steps)
        };

        if several && ss == ds && src.intersects(&whole) {
            return Some(Err(EditError::Compile(
                "This selection isn't valid. Make sure the copy and paste areas don't overlap \
                 unless they are the same size and shape."
                    .into(),
            )));
        }
        Some(Ok((steps, whole, several)))
    }
}

impl Workbook {
    pub fn set_active_sheet(&mut self, sheet: SheetId) -> Result<(), EditError> {
        self.command(Command::ActivateSheet, |wb| wb.set_active_sheet_run(sheet))
    }

    fn set_active_sheet_run(&mut self, sheet: SheetId) -> Result<(), EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        let old = self.model.session.active;
        self.model.session.active = self.model.shown_sheet(sheet);
        if old != self.model.session.active {
            self.model.view_leave_tables(old);

            for t in self.model.tables.iter_mut().filter(|t| t.sheet == old) {
                t.list_sel = false;
            }
            let (r, c) = self.model.active_cell_of(self.model.session.active);
            self.model
                .notify_list_select(self.model.session.active, r, c);

            self.model.view_notify_sel(self.model.session.active, r, c);
        }
        Ok(())
    }

    pub fn set_sheet_state(&mut self, sheet: SheetId, state: SheetState) -> Result<(), EditError> {
        self.command(Command::ActivateSheet, |wb| {
            wb.set_sheet_state_run(sheet, state)
        })
    }

    fn set_sheet_state_run(&mut self, sheet: SheetId, state: SheetState) -> Result<(), EditError> {
        let pos = self
            .model
            .sheet_position(sheet)
            .ok_or(EditError::NoSuchSheet)?;
        if state != xlcalc_model::workbook::SheetState::Visible
            && self.model.sheets[pos].state == xlcalc_model::workbook::SheetState::Visible
            && self
                .model
                .sheets
                .iter()
                .all(|s| s.id == sheet || s.state != xlcalc_model::workbook::SheetState::Visible)
        {
            return Err(EditError::NoVisibleSheet);
        }
        self.model.sheets[pos].state = state;
        self.model.session.active = self.model.shown_sheet(self.model.session.active);
        Ok(())
    }

    pub fn set_selection(&mut self, sheet: SheetId, sel: Selection) -> Result<(), EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        let (r, c) = sel.active;
        let inside = |a: &Rect| {
            a.r1 < xlcalc_core::address::MAX_ROWS && a.c1 < xlcalc_core::address::MAX_COLS
        };
        if sel.areas.is_empty() || !sel.areas.iter().all(inside) || !sel.contains(r, c) {
            return Err(EditError::Compile("selection outside the grid".into()));
        }
        self.model.session.selection.insert(sheet, sel);
        self.model.notify_list_select(sheet, r, c);
        self.model.view_notify_sel(sheet, r, c);
        Ok(())
    }

    pub fn set_active_cell(&mut self, row: u32, col: u32) -> Result<(), EditError> {
        if row >= xlcalc_core::address::MAX_ROWS || col >= xlcalc_core::address::MAX_COLS {
            return Err(EditError::Compile("cell outside the grid".into()));
        }
        let sheet = self.model.session.active;
        self.model
            .session
            .selection
            .insert(sheet, xlcalc_model::workbook::Selection::cell(row, col));
        self.model.notify_list_select(sheet, row, col);
        self.model.view_notify_sel(sheet, row, col);
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use xlcalc_core::address::{CellAddr, Rect};
    use xlcalc_core::datetime::{serial_from_ymd, DateSystem};
    use xlcalc_core::Value;
    use xlcalc_model::view::date_filter_bounds;

    #[test]
    fn dynamic_periods_follow_the_clock() {
        let sys = DateSystem::D1900;
        let d = |y, m, d| serial_from_ymd(sys, y, m, d);
        let today = d(2026, 11, 26);
        let b = |code| date_filter_bounds(sys, code, today).unwrap();
        assert_eq!(b(1), (today, today + 1));
        assert_eq!(b(2), (today - 1, today));
        assert_eq!(b(3), (today + 1, today + 2));

        assert_eq!(b(4), (d(2026, 11, 22), d(2026, 11, 29)));
        assert_eq!(b(5), (d(2026, 11, 15), d(2026, 11, 22)));
        assert_eq!(b(6), (d(2026, 11, 29), d(2026, 12, 6)));
        assert_eq!(b(7), (d(2026, 11, 1), d(2026, 12, 1)));
        assert_eq!(b(8), (d(2026, 10, 1), d(2026, 11, 1)));
        assert_eq!(b(9), (d(2026, 12, 1), d(2027, 1, 1)));
        assert_eq!(b(10), (d(2026, 10, 1), d(2027, 1, 1)));
        assert_eq!(b(11), (d(2026, 7, 1), d(2026, 10, 1)));
        assert_eq!(b(12), (d(2027, 1, 1), d(2027, 4, 1)));
        assert_eq!(b(13), (d(2026, 1, 1), d(2027, 1, 1)));
        assert_eq!(b(14), (d(2025, 1, 1), d(2026, 1, 1)));
        assert_eq!(b(15), (d(2027, 1, 1), d(2028, 1, 1)));
        assert_eq!(b(16), (d(2026, 1, 1), today + 1));
        assert!(date_filter_bounds(sys, 17, today).is_none());

        let jan = d(2026, 1, 15);
        assert_eq!(
            date_filter_bounds(sys, 8, jan),
            Some((d(2025, 12, 1), d(2026, 1, 1)))
        );
        assert_eq!(
            date_filter_bounds(sys, 11, jan),
            Some((d(2025, 10, 1), d(2026, 1, 1)))
        );
        let dec = d(2026, 12, 15);
        assert_eq!(
            date_filter_bounds(sys, 9, dec),
            Some((d(2027, 1, 1), d(2027, 2, 1)))
        );
        assert_eq!(
            date_filter_bounds(sys, 12, dec),
            Some((d(2027, 1, 1), d(2027, 4, 1)))
        );
    }

    use crate::workbook::Workbook;
    use xlcalc_model::view::FilterSpec;

    #[test]
    fn criterion_dates_read_month_first() {
        let run = |c: &str, us: bool| {
            let mut wb = Workbook::new();
            let s = wb.model.sheet_at(0).id;
            wb.set_value(CellAddr::new(s, 0, 0), Value::text("d"));

            for (r, d) in [45663.0, 45809.0, 46357.0].into_iter().enumerate() {
                wb.set_value(CellAddr::new(s, r as u32 + 1, 0), Value::Number(d));
            }
            let spec = FilterSpec {
                field: 1,
                criteria1: Some(c),
                ..FilterSpec::default()
            };
            let r = Rect::new(0, 0, 3, 0);
            if us {
                let loc = xlcalc_core::locale::Locale::en_us();
                wb.with_input_locale(&loc, |wb| wb.autofilter(s, r, None, spec))
                    .unwrap();
            } else {
                wb.autofilter(s, r, None, spec).unwrap();
            }
            wb.model.hidden_rows(s)
        };
        assert_eq!(
            xlcalc_core::locale::Locale::default().date_order,
            xlcalc_core::locale::DateOrder::DMY
        );

        assert_eq!(run(">=6/1/2025", true), vec![1]);
        assert_eq!(run("<6/1/2025", true), vec![2, 3]);
        assert_eq!(run(">=45809", true), vec![1]);

        assert_eq!(run(">=13/1/2025", true), vec![1, 2, 3]);

        assert_eq!(run(">=6/1/2025", false), Vec::<u32>::new());
        assert_eq!(run(">=13/1/2025", false), vec![1]);
    }

    #[test]
    fn operand_spaces_stay_unless_the_operand_is_a_constant() {
        let wb = Workbook::new();
        let kept = |c: &str| wb.stored_criterion(c, false);
        assert_eq!(kept("> 5"), ">5");
        assert_eq!(kept("<> TRUE"), "<>TRUE");
        assert_eq!(kept("<> #N/A"), "<>#N/A");
        assert_eq!(kept("<> x"), "<> x");
        assert_eq!(kept(">  1/1/2024"), ">  1/1/2024");
        assert_eq!(kept("=  5"), "=  5");
    }

    fn grid(cells: &[(u32, u32)]) -> (Workbook, xlcalc_core::address::SheetId) {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        for &(r, c) in cells {
            wb.set_value(CellAddr::new(s, r, c), Value::Number(1.0));
        }
        (wb, s)
    }

    #[test]
    fn current_region_matches_legacy() {
        let mut x: u64 = 0x9e3779b97f4a7c15;
        let mut rnd = move |n: u64| {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            x % n
        };
        for case in 0..400 {
            let (rows, cols) = (1 + rnd(14) as u32, 1 + rnd(7) as u32);
            let dens = 20 + rnd(70);
            let cells: Vec<(u32, u32)> = (0..rows)
                .flat_map(|r| (0..cols).map(move |c| (r, c)))
                .filter(|_| rnd(100) < dens)
                .collect();
            let (wb, s) = grid(&cells);
            for _ in 0..6 {
                let (r, c) = (rnd(rows as u64 + 2) as u32, rnd(cols as u64 + 2) as u32);
                let seed = Rect::new(r, c, r, c);
                for merges in [false, true] {
                    assert_eq!(
                        wb.current_region_in(s, seed, 0, 16383, merges),
                        wb.current_region_in_slow(s, seed, 0, 16383, merges),
                        "case {case} seed {r},{c} merges {merges} cells {cells:?}"
                    );
                }
            }
        }
    }

    #[test]
    fn smart_select_cuts_tables() {
        let cells: Vec<(u32, u32)> = (0..6).flat_map(|r| [(r, 0), (r, 1)]).collect();
        let (mut wb, s) = grid(&cells);
        assert_eq!(wb.smart_select(s, 0, 0, None), Rect::new(0, 0, 5, 1));
        wb.add_table("T", s, Rect::new(3, 0, 5, 1)).unwrap();
        assert_eq!(wb.smart_select(s, 0, 0, None), Rect::new(0, 0, 2, 1));

        let mut cells: Vec<(u32, u32)> = (0..3).flat_map(|r| [(r, 0), (r, 1), (r, 2)]).collect();
        cells.extend((0..3).map(|r| (r, 3)));
        let (mut wb, s) = grid(&cells);
        wb.add_table("U", s, Rect::new(0, 3, 2, 3)).unwrap();
        assert_eq!(wb.smart_select(s, 1, 0, None), Rect::new(0, 0, 2, 2));
    }

    #[test]
    fn new_filter_ref_limits_and_trims() {
        let cells: Vec<(u32, u32)> = (1..5).flat_map(|r| [(r, 1), (r, 2)]).collect();
        let (wb, s) = grid(&cells);
        assert_eq!(
            wb.new_filter_ref(s, Rect::new(1, 0, 20, 5)),
            Some(Rect::new(1, 1, 4, 2))
        );
        assert_eq!(wb.new_filter_ref(s, Rect::new(10, 10, 12, 12)), None);
        assert_eq!(wb.new_filter_ref(s, Rect::new(8, 8, 8, 8)), None);
        assert_eq!(
            wb.new_filter_ref(s, Rect::new(0, 0, 0, 0)),
            Some(Rect::new(1, 1, 4, 2))
        );
    }

    #[test]
    fn filter_area_follows_bottom_left_region() {
        let mut cells: Vec<(u32, u32)> = (0..3).flat_map(|r| [(r, 0), (r, 1), (r, 2)]).collect();
        cells.extend([(3, 2), (4, 2)]);
        let (wb, s) = grid(&cells);
        let f = wb.new_range_filter(s, Rect::new(0, 0, 2, 2));
        assert_eq!(f.rect.r1, 4);
        let f = wb.new_range_filter(s, Rect::new(0, 0, 2, 0));
        assert_eq!(f.rect.r1, 4);
    }
}
