use super::*;
use xlcalc_core::address::MAX_ROWS;

fn pts_prec(
    pts: &Pts,
    sheet: SheetId,
    p: &xlcalc_model::workbook::precs::Prec,
) -> Option<xlcalc_model::workbook::precs::Prec> {
    {
        use xlcalc_model::workbook::precs::Prec;
        Some(match p {
            Prec::Cell(sh, r, c) if *sh == sheet => {
                let to = pts.fast_rect(&Rect::new(*r, *c, *r, *c))?;
                Prec::Cell(*sh, to.r0, to.c0)
            }
            Prec::Range(sh, rect) if *sh == sheet => Prec::Range(*sh, pts.fast_rect(rect)?),
            Prec::Name(_) => return None,
            other => other.clone(),
        })
    }
}

fn dels_prec(
    dels: &DelRows,
    sheet: SheetId,
    p: &xlcalc_model::workbook::precs::Prec,
) -> Option<xlcalc_model::workbook::precs::Prec> {
    {
        use xlcalc_model::workbook::precs::Prec;
        Some(match p {
            Prec::Cell(sh, r, c) if *sh == sheet => {
                let to = dels.fast_rect(&Rect::new(*r, *c, *r, *c))?;
                Prec::Cell(*sh, to.r0, to.c0)
            }
            Prec::Range(sh, rect) if *sh == sheet => Prec::Range(*sh, dels.fast_rect(rect)?),
            Prec::Name(_) => return None,
            other => other.clone(),
        })
    }
}
use xlcalc_calc::calc::DirtyScope;
use xlcalc_formula::edit_geom::{
    map_refs, shift_cref, shift_cref_with, targets_sheet, Axis, DelRows, Pts, Shift,
};

impl Workbook {
    pub fn insert_rows_multi(
        &mut self,
        sheet: SheetId,
        pts: &[(u32, u32)],
    ) -> Result<Vec<CellAddr>, EditError> {
        let mut changed = Vec::new();
        let (mut done, mut added) = (0, 0);
        let one_pass =
            pts.len() >= 2 && !self.edit_options.no_multi && self.multi_insert_ok(sheet, pts);

        const PREFIX: usize = 3;
        while one_pass && done < PREFIX && pts.len() - done >= 2 {
            let rest: Vec<(u32, u32)> = pts[done..].iter().map(|&(a, n)| (a + added, n)).collect();
            let p = Pts::new(&rest, self.edit_options.shift);
            if self.chain_stays_ordered(sheet, &|r| p.group(r), None) {
                self.edit_stats.multi_runs += 1;
                changed.extend(
                    self.insert_rows_one_pass(sheet, &Pts::new(&rest, self.edit_options.shift))?,
                );
                return Ok(changed);
            }
            let (at, n) = pts[done];
            changed.extend(self.insert_rows_raw(sheet, at + added, n)?.changed);
            added += n;
            done += 1;
        }
        for &(at, n) in &pts[done..] {
            changed.extend(self.insert_rows_raw(sheet, at + added, n)?.changed);
            added += n;
        }
        Ok(changed)
    }

    fn multi_insert_ok(&self, sheet: SheetId, pts: &[(u32, u32)]) -> bool {
        let Some(sh) = self.model.sheet(sheet) else {
            return false;
        };
        if pts.iter().any(|p| p.1 == 0)
            || pts.windows(2).any(|w| w[0].0 >= w[1].0)
            || sh.kind.is_macro()
        {
            return false;
        }
        let total: u64 = pts.iter().map(|p| p.1 as u64).sum();
        let last = pts.last().map_or(0, |p| p.0);
        if last as u64 + total >= MAX_ROWS as u64 {
            return false;
        }
        if !self.multi_plain(sheet) {
            return false;
        }
        if sh
            .cells
            .iter()
            .any(|(r, _, _)| r as u64 + total >= MAX_ROWS as u64)
        {
            return false;
        }
        true
    }

    fn multi_plain(&self, sheet: SheetId) -> bool {
        if !self.model.tables.is_empty()
            || !self.model.data_tables.is_empty()
            || self.model.has_merges()
            || self.model.has_arrays()
            || !self.calc.state.volatile.is_empty()
            || !self.calc.state.host_volatile.is_empty()
            || self.calc.state.defer_host
            || self.calc.options.eager_text
            || self.edit_options.text_shadow
            || self
                .model
                .sheets
                .iter()
                .any(|s| !s.spills.active_ids().is_empty())
        {
            return false;
        }
        if self.model.names.iter().any(|d| {
            !(self.model.names.is_settled(d)
                && !d.formula.summary().may_target(d.host().sheet, sheet))
        }) {
            return false;
        }
        self.model.formula_ids().all(|f| {
            let c = self.model.formula(f);
            c.array.is_none()
                && c.spill.is_none()
                && !c.formula.volatile
                && !is_table_formula(&c.formula)
                && !xlcalc_calc::host::calls_host(self.book(), &c.formula)
        })
    }

    fn chain_stays_ordered(
        &self,
        sheet: SheetId,
        group: &dyn Fn(u32) -> u32,
        dirty: Option<&rustc_hash::FxHashSet<FormulaId>>,
    ) -> bool {
        let live = |g: FormulaId| dirty.is_none_or(|d| d.contains(&g));
        let mt = self.model.settings.multi_threaded;
        let key = |g: FormulaId| {
            let c = self.model.formula(g);
            let grp = if mt && c.addr.sheet == sheet {
                group(c.addr.row)
            } else {
                0
            };
            (-(grp as i64), self.model.hot(g).seq)
        };
        let mut budget: u64 = 8_000_000;

        type Members = Vec<(i64, (i64, i64))>;
        let mut members: rustc_hash::FxHashMap<(SheetId, Rect), Members> = Default::default();
        for f in self.model.formula_ids().filter(|&f| live(f)) {
            let (mine, seq) = (key(f), self.model.hot(f).seq);
            for p in &self.model.formula(f).precedents {
                match p {
                    xlcalc_model::workbook::precs::Prec::Cell(sh, r, c) => {
                        if let Some(g) = self.model.formula_at(CellAddr::new(*sh, *r, *c)) {
                            let before = self.model.hot(g).seq < seq;
                            if (!mt && !before) || (mt && before && key(g) >= mine) {
                                return false;
                            }
                        }
                    }
                    xlcalc_model::workbook::precs::Prec::Range(sh, rect) => {
                        let Some(s) = self.model.sheet(*sh) else {
                            continue;
                        };
                        let list = match members.get(&(*sh, *rect)) {
                            Some(l) => l,
                            None => {
                                budget = budget.saturating_sub(rect.cell_count() / 64 + 8);
                                if budget == 0 {
                                    return false;
                                }
                                let mut list: Members = Vec::new();
                                s.cells.for_each_in(*rect, |_, _, e| {
                                    if let Entry::Formula(g) = e {
                                        list.push((self.model.hot(*g).seq, key(*g)));
                                    }
                                });
                                list.sort_unstable();
                                let mut top = (i64::MIN, i64::MIN);
                                for m in list.iter_mut() {
                                    top = top.max(m.1);
                                    m.1 = top;
                                }
                                members.entry((*sh, *rect)).or_insert(list)
                            }
                        };

                        let before = list.partition_point(|m| m.0 < seq);
                        if (!mt && list.len() > before)
                            || (mt && before > 0 && list[before - 1].1 >= mine)
                        {
                            return false;
                        }
                    }
                    xlcalc_model::workbook::precs::Prec::Name(_) => return false,
                }
            }
        }
        true
    }

    fn insert_rows_one_pass(
        &mut self,
        sheet: SheetId,
        pts: &Pts,
    ) -> Result<Vec<CellAddr>, EditError> {
        self.model.session.fill_selected.remove(&sheet);

        let opts = self.edit_options.shift;
        let single = |at: u32, count: u32| Shift {
            sheet,
            axis: Axis::Rows,
            at,
            count,
            insert: true,
            limit: None,
            cells: false,
            opts,
        };
        let first = single(pts.first(), 0);
        let snapshot = self.book().formula_snapshot();

        let mut resplit = Vec::new();
        for (run, n) in pts.running() {
            let s = single(run, n);
            self.cfv_shift_all(&s);
            resplit.extend(self.drawing_shift(&s));
            self.model.object_formulas_shift(&s);
            self.model.doc_mut().spark_shift(&s);
            self.model.doc_mut().hl_shift(&s);
            self.model.doc_mut().notes_shift(&s);
            self.model.apostrophe_shift(&s);
        }

        let old_cells: Vec<(u32, u32, Entry)> = {
            let sh = self.model.sheet(sheet).unwrap();
            sh.cells.iter().map(|(r, c, e)| (r, c, e.clone())).collect()
        };
        let mut moved: Vec<(FormulaId, CellAddr, CellAddr)> = Vec::new();
        self.calc.state.spilling = Default::default();
        let old_sticky = self.model.sheet(sheet).unwrap().cells.sticky_bounds();
        let old_used_r1 = self.model.view_used_r1(sheet);
        {
            let sh = self.model.sheet_mut(sheet).unwrap();
            sh.cells = xlcalc_model::workbook::CellStore::new(sh.cells.stamps.clone());
            sh.spills = Default::default();
            sh.dirty = Default::default();
        }
        for (r, c, e) in old_cells {
            let nr = pts.map_row(r).expect("the rows were checked to fit");
            if let Entry::Formula(fid) = &e {
                moved.push((
                    *fid,
                    CellAddr::new(sheet, r, c),
                    CellAddr::new(sheet, nr, c),
                ));
            }
            self.model
                .sheet_mut(sheet)
                .unwrap()
                .cells
                .set_fresh(nr, c, e);
        }
        self.model.sheet_mut(sheet).unwrap().cells.finish_fresh();

        if let Some(mut b) = old_sticky {
            for (run, n) in pts.running() {
                b = single(run, n).map_sticky(b);
            }
            self.model.sheet_mut(sheet).unwrap().cells.extend_sticky(b);
        }

        let last_at = pts.points().last().map_or(0, |p| p.0);
        self.calc.state.shifted = moved
            .iter()
            .filter(|(_, o, n)| o != n && o.row >= last_at)
            .map(|(f, _, _)| *f)
            .collect();
        self.fmt_shift_rows_multi(sheet, pts);
        self.view_shift_rows_multi(sheet, pts);

        if let Some(old) = old_used_r1 {
            let r = (old + pts.before(old)).min(MAX_ROWS - 1);
            self.model.doc_mut().sheet_doc_mut(sheet).used_r1 = Some(r);
        }
        let mut new_addr: Vec<Option<CellAddr>> = vec![None; self.model.formulas.len()];
        for (f, _, n) in &moved {
            new_addr[*f as usize] = Some(*n);
        }

        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        let total = ids.len();
        let mut keep: rustc_hash::FxHashSet<FormulaId> = Default::default();
        let mut derived = Derived::default();
        let frees_before = self.calc.state.frees;
        let derive = !self.edit_options.force_full() && !self.edit_options.fast_shift_off();
        let fast_loop = derive
            && !self.edit_options.summary_off()
            && !self.calc.options.eager_text
            && !self.edit_options.text_shadow
            && !self.edit_options.no_lazy_text
            && self
                .model
                .sheet(sheet)
                .is_some_and(|sh| !sh.kind.is_macro());
        let mut groups = vec![0u32; self.model.formulas.len()];
        for fid in ids {
            let (old, new) = {
                let old = self.model.formula(fid).addr;
                (old, new_addr[fid as usize].unwrap_or(old))
            };
            if old.sheet == sheet {
                groups[fid as usize] = pts.group(old.row);
            }
            let edit = |sref: &SheetRef, cref: &CRef| -> Option<Option<CRef>> {
                if targets_sheet(sref, old.sheet, sheet) {
                    Some(shift_cref_with(cref, old, new, &|r| pts.rect(sheet, r)).ok())
                } else if old != new {
                    Some(shift_cref(cref, old, new, &first).ok())
                } else {
                    None
                }
            };
            let mut edit = edit;
            if fast_loop && old != new && old.sheet == sheet {
                let f = self.model.formula(fid);
                let sm = f.formula.summary();
                if sm.plain_one_each
                    && sm.pure_text
                    && !is_table_formula(&f.formula)
                    && sm.untouched_pts(old, new, sheet, pts)
                {
                    #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
                    assert!(
                        refs_untouched(&f.formula.root, &mut edit),
                        "the summary calls the references of {old:?} untouched, the tree does not"
                    );
                    let slots = self.model.formulas.len();
                    let mut cell = self.model.formula_mut_quiet(fid);
                    if cell.precedents.iter().all(|p| {
                        matches!(
                            p,
                            xlcalc_model::workbook::precs::Prec::Cell(..)
                                | xlcalc_model::workbook::precs::Prec::Range(..)
                        ) && !p.is_line()
                            && pts_prec(pts, sheet, p).is_some()
                    }) {
                        for p in cell.precedents.iter_mut() {
                            if let Some(n) = pts_prec(pts, sheet, p) {
                                *p = n;
                            }
                        }
                        cell.addr = new;
                        cell.cold().text = xlcalc_model::workbook::FormulaText::Pure;
                        cell.spill = None;
                        derived.mark_cells(fid, slots);
                        continue;
                    }
                }
            }
            let formula = self.model.formula(fid).formula.clone();
            let summarised = !self.edit_options.summary_off()
                && formula.summary().untouched_pts(old, new, sheet, pts);
            #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
            if summarised {
                assert!(
                    refs_untouched(&formula.root, &mut edit),
                    "the summary calls the references of {old:?} untouched, the tree does not"
                );
            }
            let unchanged = summarised || refs_untouched(&formula.root, &mut edit);
            if unchanged
                && old == new
                && !self.edit_options.force_full()
                && link_stable(self, &formula, old, false)
            {
                self.model.formula_mut(fid).spill = None;
                keep.insert(fid);
                continue;
            }
            let compiled = if unchanged {
                formula.clone()
            } else {
                Arc::new(Formula {
                    root: map_refs(&formula.root, &mut edit),
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                })
            };
            let lazy = old.sheet == sheet
                && !self.calc.options.eager_text
                && !self.edit_options.text_shadow
                && !self.edit_options.no_lazy_text
                && compiled.summary().pure_text;
            if derive && link_stable(self, &formula, old, true) {
                let slots = self.model.formulas.len();
                let mut cell = if lazy {
                    self.model.formula_mut_quiet(fid)
                } else {
                    self.model.formula_mut(fid)
                };
                if cell
                    .precedents
                    .iter()
                    .any(|p| matches!(p, xlcalc_model::workbook::precs::Prec::Range(..)))
                {
                    if let Some(p) = cell
                        .precedents
                        .iter()
                        .map(|p| pts_prec(pts, sheet, p))
                        .collect()
                    {
                        let before = std::mem::replace(&mut cell.precedents, p);
                        derived.mark(fid, slots, before);
                    }
                } else if cell
                    .precedents
                    .iter()
                    .all(|p| pts_prec(pts, sheet, p).is_some())
                {
                    for p in cell.precedents.iter_mut() {
                        if let Some(n) = pts_prec(pts, sheet, p) {
                            *p = n;
                        }
                    }
                    derived.mark_cells(fid, slots);
                }
            }
            let text = if lazy {
                None
            } else {
                Some(self.book().print_node(&compiled.root, new))
            };
            if old.sheet != sheet && text.as_deref() != Some(&*self.book().cell_text(fid)) {
                self.calc.state.dt_seed.push(fid);
            }
            let mut f = if lazy {
                self.model.formula_mut_quiet(fid)
            } else {
                self.model.formula_mut(fid)
            };
            f.addr = new;
            f.formula = compiled;
            match text {
                Some(t) => f.set_text(t),
                None => f.cold().text = xlcalc_model::workbook::FormulaText::Pure,
            }
            f.spill = None;
        }
        self.drawing_resplit(&resplit);
        for (run, n) in pts.running() {
            let s = single(run, n);
            self.model.pivots_shift(&s);
            self.model.doc_mut().track_shift(&s);
        }

        self.calc.state.relink_scope = Some(DirtyScope {
            inert: derive && !self.edit_options.inert_off(),
            to_calc: vec![sheet],
            ..DirtyScope::new(sheet, snapshot)
        });
        let retain = (cfg!(any(test, debug_assertions, feature = "shift-xcheck"))
            && total.is_multiple_of(2))
            || (total - keep.len() - derived.cheap) * 16 <= total;
        let retain =
            retain && !self.edit_options.force_full() && self.calc.state.frees == frees_before;
        if retain {
            self.remove_stale_lines(&derived);
        }
        if retain && derive {
            derived.multi = Some((sheet, RowMap::Ins(pts.clone())));
        }
        derived.groups = Some(groups);
        let r = self.relink_and_recalc_keeping(Some(keep), retain, derived);
        Ok(r.changed)
    }
}

#[derive(Clone, Debug)]
pub(crate) enum RowMap {
    Ins(Pts),
    Del(DelRows),
}

impl RowMap {
    pub(crate) fn map(&self, r: u32) -> u32 {
        match self {
            RowMap::Ins(p) => r + p.before(r),
            RowMap::Del(d) => r - d.below(r),
        }
    }
}

impl Workbook {
    pub fn delete_subtotal_rows(
        &mut self,
        sheet: SheetId,
        rows: &[u32],
    ) -> Result<Vec<CellAddr>, EditError> {
        let mut changed = Vec::new();
        let n = rows.len();
        let one_pass = n >= 2 && !self.edit_options.no_multi && self.multi_delete_ok(sheet, rows);

        const PREFIX: usize = 3;
        let mut left = n;
        while one_pass && n - left < PREFIX && left >= 2 {
            let dels = DelRows::new(&rows[..left], self.edit_options.shift);
            let dirty = self.delete_dirties(sheet, &dels);
            if self.chain_stays_ordered(sheet, &|r| dels.below(r), dirty.as_ref()) {
                self.edit_stats.multi_runs += 1;
                let r = self.with_op(xlcalc_calc::workbook::Op::SubtotalDelete, true, |wb| {
                    wb.shifting(|wb| wb.delete_rows_one_pass(sheet, &dels))
                })?;
                changed.extend(r);
                return Ok(changed);
            }
            left -= 1;
            changed.extend(self.delete_subtotal_row(sheet, rows[left])?);
        }
        while left > 0 {
            left -= 1;
            changed.extend(self.delete_subtotal_row(sheet, rows[left])?);
        }
        Ok(changed)
    }

    fn delete_dirties(
        &self,
        sheet: SheetId,
        dels: &DelRows,
    ) -> Option<rustc_hash::FxHashSet<FormulaId>> {
        let mut seen: rustc_hash::FxHashSet<FormulaId> = Default::default();
        let mut queue: Vec<FormulaId> = Vec::new();
        for f in self.model.formula_ids() {
            let c = self.model.formula(f);
            let mut hit = self.model.hot(f).dirty;
            for p in &c.precedents {
                match p {
                    xlcalc_model::workbook::precs::Prec::Cell(sh, r, _) => {
                        hit |= *sh == sheet && dels.map_row(*r).is_none();
                    }
                    xlcalc_model::workbook::precs::Prec::Range(sh, rect) => {
                        hit |= *sh == sheet && dels.below(rect.r0) != dels.upto(rect.r1);
                    }
                    xlcalc_model::workbook::precs::Prec::Name(_) => return None,
                }
            }
            if hit && seen.insert(f) {
                queue.push(f);
            }
        }
        let mut out = Vec::new();
        while let Some(f) = queue.pop() {
            let a = self.model.formula(f).addr;
            out.clear();
            self.calc
                .graph
                .dependents_of_cell(a.sheet, a.row, a.col, &mut out);
            for &g in &out {
                if seen.insert(g) {
                    queue.push(g);
                }
            }
        }
        Some(seen)
    }

    fn delete_subtotal_row(
        &mut self,
        sheet: SheetId,
        row: u32,
    ) -> Result<Vec<CellAddr>, EditError> {
        self.model.drop_total_break(sheet, row);
        self.with_op(xlcalc_calc::workbook::Op::SubtotalDelete, true, |wb| {
            wb.delete_rows(sheet, row, 1)
        })
        .map(|r| r.changed)
    }

    fn multi_delete_ok(&self, sheet: SheetId, rows: &[u32]) -> bool {
        let Some(sh) = self.model.sheet(sheet) else {
            return false;
        };
        if rows.windows(2).any(|w| w[0] >= w[1])
            || rows.last().is_none_or(|&r| r >= MAX_ROWS)
            || sh.kind.is_macro()
            || !self.in_command()
            || !self.multi_plain(sheet)
            || self.model.apostrophe.keys().any(|k| k.sheet == sheet)
            || self
                .model
                .doc()
                .drawings
                .values()
                .any(|d| !d.shapes.is_empty())
        {
            return false;
        }

        !self
            .model
            .views
            .get(&sheet)
            .is_some_and(|v| !v.filters.is_empty() || v.adv.is_some())
    }

    fn delete_rows_one_pass(
        &mut self,
        sheet: SheetId,
        dels: &DelRows,
    ) -> Result<Vec<CellAddr>, EditError> {
        let rows = dels.rows();

        let mut under = 0;
        for (k, &d) in rows.iter().enumerate().rev() {
            if k + 1 == rows.len() || rows[k + 1] != d + 1 {
                under = d + 1;
            }
            self.model.drop_total_break(sheet, under - 1);
        }
        self.model.session.fill_selected.remove(&sheet);
        let opts = self.edit_options.shift;
        let single = |at: u32, count: u32| Shift {
            sheet,
            axis: Axis::Rows,
            at,
            count,
            insert: false,
            limit: None,
            cells: false,
            opts,
        };
        let first = single(dels.first(), 0);
        let snapshot = self.book().formula_snapshot();

        let mut resplit = Vec::new();
        for &d in rows.iter().rev() {
            let s = single(d, 1);
            self.model
                .slicer_reload_cells(sheet, &[notice::rows_rect(d, 1)]);
            self.cfv_shift_all(&s);
            resplit.extend(self.drawing_shift(&s));
            self.model.object_formulas_shift(&s);
            self.model.doc_mut().spark_shift(&s);
            self.model.doc_mut().hl_shift(&s);
            self.model.doc_mut().notes_shift(&s);
        }

        let old_cells: Vec<(u32, u32, Entry)> = {
            let sh = self.model.sheet(sheet).unwrap();
            sh.cells.iter().map(|(r, c, e)| (r, c, e.clone())).collect()
        };
        let mut moved: Vec<(FormulaId, CellAddr, CellAddr)> = Vec::new();
        let mut deleted: Vec<(u32, FormulaId)> = Vec::new();
        self.calc.state.spilling = Default::default();
        let old_sticky = self.model.sheet(sheet).unwrap().cells.sticky_bounds();
        let old_used_r1 = self.model.view_used_r1(sheet);
        {
            let sh = self.model.sheet_mut(sheet).unwrap();
            sh.cells = xlcalc_model::workbook::CellStore::new(sh.cells.stamps.clone());
            sh.spills = Default::default();
            sh.dirty = Default::default();
        }
        for (r, c, e) in old_cells {
            match dels.map_row(r) {
                Some(nr) => {
                    if let Entry::Formula(fid) = &e {
                        moved.push((
                            *fid,
                            CellAddr::new(sheet, r, c),
                            CellAddr::new(sheet, nr, c),
                        ));
                    }
                    self.model
                        .sheet_mut(sheet)
                        .unwrap()
                        .cells
                        .set_fresh(nr, c, e);
                }
                None => {
                    if let Entry::Formula(fid) = e {
                        deleted.push((r, fid));
                    }
                }
            }
        }
        self.model.sheet_mut(sheet).unwrap().cells.finish_fresh();
        if let Some(mut b) = old_sticky {
            for &d in rows.iter().rev() {
                b = single(d, 1).map_sticky(b);
            }
            self.model.sheet_mut(sheet).unwrap().cells.extend_sticky(b);
        }

        self.calc.state.shifted = moved
            .iter()
            .filter(|(_, o, n)| o != n)
            .map(|(f, _, _)| *f)
            .collect();

        deleted.sort_by_key(|&(r, _)| std::cmp::Reverse(r));
        let mut deleted_precs: Vec<(FormulaId, xlcalc_model::workbook::precs::Precs)> = Vec::new();
        for (_, fid) in deleted {
            let precs = std::mem::take(&mut self.model.formula_mut(fid).precedents);
            deleted_precs.push((fid, precs));
            self.free_formula(fid);
        }
        self.model.fmt_shift_rows_del_multi(sheet, dels);
        self.view_shift_rows_del_multi(sheet, dels);

        if let Some(old) = old_used_r1 {
            self.model.doc_mut().sheet_doc_mut(sheet).used_r1 = Some(old);
        }
        let mut new_addr: Vec<Option<CellAddr>> = vec![None; self.model.formulas.len()];
        for (f, _, n) in &moved {
            new_addr[*f as usize] = Some(*n);
        }

        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        let total = ids.len();
        let mut keep: rustc_hash::FxHashSet<FormulaId> = Default::default();
        let mut derived = Derived::default();
        let frees_before = self.calc.state.frees;
        let derive = !self.edit_options.force_full() && !self.edit_options.fast_shift_off();
        let fast_loop = derive
            && !self.edit_options.summary_off()
            && !self.calc.options.eager_text
            && !self.edit_options.text_shadow
            && !self.edit_options.no_lazy_text
            && self
                .model
                .sheet(sheet)
                .is_some_and(|sh| !sh.kind.is_macro());
        let mut groups = vec![0u32; self.model.formulas.len()];
        for fid in ids {
            let (old, new) = {
                let old = self.model.formula(fid).addr;
                (old, new_addr[fid as usize].unwrap_or(old))
            };
            if old.sheet == sheet {
                groups[fid as usize] = dels.below(old.row);
            }
            let edit = |sref: &SheetRef, cref: &CRef| -> Option<Option<CRef>> {
                if targets_sheet(sref, old.sheet, sheet) {
                    Some(shift_cref_with(cref, old, new, &|r| dels.rect(sheet, r)).ok())
                } else if old != new {
                    Some(shift_cref(cref, old, new, &first).ok())
                } else {
                    None
                }
            };
            let mut edit = edit;
            if fast_loop && old != new && old.sheet == sheet {
                let f = self.model.formula(fid);
                let sm = f.formula.summary();
                if sm.plain_one_each
                    && sm.pure_text
                    && !is_table_formula(&f.formula)
                    && sm.untouched_dels(old, new, sheet, dels)
                {
                    #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
                    assert!(
                        refs_untouched(&f.formula.root, &mut edit),
                        "the summary calls the references of {old:?} untouched, the tree does not"
                    );
                    let slots = self.model.formulas.len();
                    let mut cell = self.model.formula_mut_quiet(fid);
                    if cell.precedents.iter().all(|p| {
                        matches!(
                            p,
                            xlcalc_model::workbook::precs::Prec::Cell(..)
                                | xlcalc_model::workbook::precs::Prec::Range(..)
                        ) && !p.is_line()
                            && dels_prec(dels, sheet, p).is_some()
                    }) {
                        for p in cell.precedents.iter_mut() {
                            if let Some(n) = dels_prec(dels, sheet, p) {
                                *p = n;
                            }
                        }
                        cell.addr = new;
                        cell.cold().text = xlcalc_model::workbook::FormulaText::Pure;
                        cell.spill = None;
                        derived.mark_cells(fid, slots);
                        continue;
                    }
                }
            }
            let formula = self.model.formula(fid).formula.clone();
            let summarised = !self.edit_options.summary_off()
                && formula.summary().untouched_dels(old, new, sheet, dels);
            #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
            if summarised {
                assert!(
                    refs_untouched(&formula.root, &mut edit),
                    "the summary calls the references of {old:?} untouched, the tree does not"
                );
            }
            let unchanged = summarised || refs_untouched(&formula.root, &mut edit);
            if unchanged
                && old == new
                && !self.edit_options.force_full()
                && link_stable(self, &formula, old, false)
            {
                self.model.formula_mut(fid).spill = None;
                keep.insert(fid);
                continue;
            }
            let compiled = if unchanged {
                formula.clone()
            } else {
                Arc::new(Formula {
                    root: map_refs(&formula.root, &mut edit),
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                })
            };
            let lazy = old.sheet == sheet
                && !self.calc.options.eager_text
                && !self.edit_options.text_shadow
                && !self.edit_options.no_lazy_text
                && compiled.summary().pure_text;
            if derive && link_stable(self, &formula, old, true) {
                let slots = self.model.formulas.len();
                let mut cell = if lazy {
                    self.model.formula_mut_quiet(fid)
                } else {
                    self.model.formula_mut(fid)
                };
                if cell
                    .precedents
                    .iter()
                    .any(|p| matches!(p, xlcalc_model::workbook::precs::Prec::Range(..)))
                {
                    if let Some(p) = cell
                        .precedents
                        .iter()
                        .map(|p| dels_prec(dels, sheet, p))
                        .collect()
                    {
                        let before = std::mem::replace(&mut cell.precedents, p);
                        derived.mark(fid, slots, before);
                    }
                } else if cell
                    .precedents
                    .iter()
                    .all(|p| dels_prec(dels, sheet, p).is_some())
                {
                    for p in cell.precedents.iter_mut() {
                        if let Some(n) = dels_prec(dels, sheet, p) {
                            *p = n;
                        }
                    }
                    derived.mark_cells(fid, slots);
                }
            }
            let text = if lazy {
                None
            } else {
                Some(self.book().print_node(&compiled.root, new))
            };
            if old.sheet != sheet && text.as_deref() != Some(&*self.book().cell_text(fid)) {
                self.calc.state.dt_seed.push(fid);
            }
            let mut f = if lazy {
                self.model.formula_mut_quiet(fid)
            } else {
                self.model.formula_mut(fid)
            };
            f.addr = new;
            f.formula = compiled;
            match text {
                Some(t) => f.set_text(t),
                None => f.cold().text = xlcalc_model::workbook::FormulaText::Pure,
            }
            f.spill = None;
        }
        self.drawing_resplit(&resplit);
        for &d in rows.iter().rev() {
            let s = single(d, 1);
            self.model.pivots_shift(&s);
            self.model.doc_mut().track_shift(&s);
        }

        self.calc.state.relink_scope = Some(DirtyScope {
            inert: derive && !self.edit_options.inert_off(),
            to_calc: vec![sheet],
            ..DirtyScope::new(sheet, snapshot)
        });
        let retain = (cfg!(any(test, debug_assertions, feature = "shift-xcheck"))
            && total.is_multiple_of(2))
            || (total - keep.len() - derived.cheap) * 16 <= total;
        let retain =
            retain && !self.edit_options.force_full() && self.calc.state.frees == frees_before;
        if retain {
            for (fid, precs) in &deleted_precs {
                self.calc.graph.remove(*fid, precs);
            }
            self.remove_stale_lines(&derived);
            if derive {
                derived.multi = Some((sheet, RowMap::Del(dels.clone())));
            }
        }
        derived.groups = Some(groups);
        let r = self.relink_and_recalc_keeping(Some(keep), retain, derived);
        Ok(r.changed)
    }

    fn remove_stale_lines(&mut self, derived: &Derived) {
        for (fid, precs) in &derived.stale {
            if self.model.formulas[*fid as usize].is_none() {
                self.calc.graph.remove(*fid, precs);
                continue;
            }
            for p in precs.iter().filter(|p| p.is_line()) {
                self.calc.graph.remove(*fid, std::slice::from_ref(p));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn dump(wb: &mut Workbook, sheets: &[SheetId]) -> String {
        wb.state_dump(sheets)
    }
    use xlcalc_model::workbook::CalcMode;
    use xlcalc_model::workbook::RecalcReport;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self, n: u32) -> u32 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            (self.0 % n as u64) as u32
        }
    }

    fn report(
        r: &Result<xlcalc_model::workbook::RecalcReport, EditError>,
        ch: &mut Vec<Vec<CellAddr>>,
    ) -> String {
        match r {
            Ok(r) => {
                let mut c = r.changed.clone();
                c.sort_by_key(|a| (a.sheet, a.row, a.col));
                c.dedup();
                ch.push(c);
                format!("Ok({})", r.evaluations)
            }
            Err(e) => format!("Err({e:?})"),
        }
    }

    fn run_del(seed: u64, multi: bool) -> (Vec<String>, usize, Vec<Vec<CellAddr>>) {
        let mut ch = Vec::new();
        let mut rng = Rng(seed
            .wrapping_mul(2862933555777941757)
            .wrapping_add(88172645463325252));
        let mut wb = Workbook::new();
        wb.edit_options.no_multi = !multi;
        let p = wb.model.sheet_at(0).id;
        let pname = wb.model.sheet_at(0).name.clone();
        let q = wb.add_sheet("Q").unwrap();
        wb.model.set_multi_threaded(rng.next(2) == 0);
        let auto = rng.next(3) == 0;
        wb.set_mode(if auto {
            CalcMode::Automatic
        } else {
            CalcMode::Manual
        });
        let n = 8 + rng.next(40);
        let fwd = rng.next(4) == 0;
        let a = |r: u32, c: u32| CellAddr::new(p, r, c);
        for c in 0..4 {
            wb.set_input(a(0, c), &format!("h{c}")).unwrap();
        }
        for r in 0..4 {
            let (x, y) = (2 + rng.next(n), 2 + rng.next(n));
            let f = match rng.next(6) {
                0 => format!("={pname}!B{x}"),
                1 => format!("=SUM({pname}!B2:B{})", x.max(y)),
                2 => format!("=MAX({pname}!B{}:B{})+1", x.min(y), x.max(y)),
                3 => format!("=SUM({pname}!B:B)"),
                4 => format!("=SUM({pname}!{}:{})", x.min(y), x.max(y)),
                _ => format!("=SUM({pname}!B{x}:C{y})"),
            };
            wb.set_input(CellAddr::new(q, r, 0), &f).unwrap();
        }
        for r in (1..=n).rev() {
            wb.set_input(a(r, 0), &format!("g{}", rng.next(5))).unwrap();
            wb.set_input(a(r, 1), &format!("{}", rng.next(90))).unwrap();
            let (x, y) = (1 + rng.next(n), 1 + rng.next(n));
            let (lo, hi) = if fwd {
                (x.min(y) + 1, x.max(y) + 1)
            } else {
                let lo = 1 + rng.next(r);
                (lo, lo + rng.next(r - lo + 1))
            };
            let up = if fwd { r + 1 } else { r };
            let f = match rng.next(16) {
                0 => format!("=B{}*2", r + 1),
                1 => format!("=B{}+B{}", r.max(2), up + 1),
                2 => format!("=SUM(B2:B{})", up.max(2)),
                3 => format!("=SUM($B$2:B{})", up.max(2)),
                4 => format!("=SUM(B{lo}:B{hi})"),
                5 => "=SUM(B:B)".to_string(),
                6 => format!("=SUM({lo}:{hi})"),
                7 => format!("=$B${lo}+1"),
                8 => format!("=C{r}+1"),
                9 => format!("=IF(B{}>40,1,2)", up + 1),
                10 if fwd => format!("=SUM(Q!A1:A3)+B{}", up + 1),
                10 => format!("=SUM(B{lo}:B{hi})*2"),
                11 => format!("=COUNT(B{}:B{})", r.saturating_sub(2).max(1), up + 1),
                12 => format!("=MAX(B{lo}:B{hi})"),
                13 => format!("=SUM(C{}:C{r})", lo.min(r)),
                14 => format!("=B{lo}-B{hi}"),
                _ => format!("{}", rng.next(9)),
            };
            if rng.next(3) == 0 {
                let f = format!("=SUM(B{lo}:C{hi})");
                wb.set_input(a(r, 3), &f).unwrap();
            } else {
                wb.set_input(a(r, 3), &format!("{}", rng.next(20))).unwrap();
            }
            wb.set_input(a(r, 2), &f).unwrap();
        }
        if rng.next(6) == 0 {
            wb.define_name("nm", &format!("={pname}!$B$2:$B$5"), None)
                .ok();
        }
        if rng.next(8) == 0 {
            let r = 1 + rng.next(n - 3);
            wb.merge_cells(p, Rect::new(r, 3, r + 1, 3), false).ok();
        }
        for _ in 0..rng.next(7) {
            let r = 1 + rng.next(n);
            match rng.next(6) {
                0 => {
                    wb.set_number_format(p, Rect::new(r, 1, r, 1), "0.00");
                }
                1 => {
                    wb.set_row_height(p, r, r, 20.0 + r as f64);
                }
                2 => {
                    wb.set_rows_hidden(p, r, 1, true).ok();
                }
                3 => {
                    wb.group_rows(p, r, 1 + rng.next(3), true).ok();
                }
                _ => wb.model.doc_mut().add_page_break(p, true, r),
            }
        }
        wb.full_recalc();

        if rng.next(4) != 0 {
            wb.insert_rows(p, n + 30, 1).unwrap();
        }
        let sheets = [p, q];
        let mut log = vec![dump(&mut wb, &sheets)];

        let mut rows: Vec<u32> = Vec::new();
        let mut r = 1 + rng.next(4);
        while r <= n {
            rows.push(r);
            r += if rng.next(3) == 0 { 1 } else { 1 + rng.next(6) };
        }
        let mode = wb.model.settings.mode;
        let res = wb.command(xlcalc_calc::calc_notes::Command::Subtotal, |wb| {
            wb.model.settings.mode = CalcMode::Manual;
            let r = wb.delete_subtotal_rows(p, &rows);
            wb.model.settings.mode = mode;
            r.map(|changed| RecalcReport {
                changed,
                ..Default::default()
            })
        });
        log.push(report(&res, &mut ch));
        log.push(dump(&mut wb, &sheets));

        let s = |wb: &mut Workbook, r: u32, c: u32, f: &str| {
            wb.set_input(CellAddr::new(p, r, c), f).unwrap();
        };
        s(&mut wb, n + 2, 2, "=SUM(B2:B5)");
        s(&mut wb, 1, 3, "=B2+1");
        s(&mut wb, n + 3, 1, "7");
        let r = wb.insert_rows(p, 2 + rng.next(4), 1);
        log.push(report(&r, &mut ch));
        wb.full_recalc();
        log.push(dump(&mut wb, &sheets));
        let runs = wb.edit_stats.multi_runs as usize;
        (log, runs, ch)
    }

    #[test]
    fn multi_delete_equals_the_deletes_in_turn() {
        let mut took = 0;
        for seed in 0..600 {
            let (old, _, old_ch) = run_del(seed, false);
            let (new, runs, new_ch) = run_del(seed, true);
            took += (runs > 0) as usize;
            for (o, n) in old_ch.iter().zip(&new_ch) {
                assert!(
                    n.iter().all(|a| o.contains(a)),
                    "seed {seed}: changed {n:?} / {o:?}"
                );
            }
            assert_eq!(old.len(), new.len(), "seed {seed}");
            for (i, (o, n)) in old.iter().zip(&new).enumerate() {
                if o != n {
                    let (ol, nl): (Vec<&str>, Vec<&str>) =
                        (o.lines().collect(), n.lines().collect());
                    let k = ol
                        .iter()
                        .zip(&nl)
                        .position(|(x, y)| x != y)
                        .unwrap_or(ol.len().min(nl.len()));
                    panic!(
                        "seed {seed}, log entry {i}, line {k}:\n old {}\n new {}",
                        ol.get(k).unwrap_or(&""),
                        nl.get(k).unwrap_or(&"")
                    );
                }
            }
        }
        assert!(took > 150, "the one pass ran in {took} of 600 runs");
    }
}
