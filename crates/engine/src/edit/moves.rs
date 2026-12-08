use crate::op::notice;
use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_formula::edit_geom::{
    cref_rect, edit_refs, edit_refs_at, encode_rect, inside, offset, stay_ref, Move, RefEdit,
};
use xlcalc_formula::formula::{CRef, Formula, Node, SheetRef};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{EditError, Entry, FormulaId};

fn misses_host(r: &Rect, host: CellAddr) -> bool {
    let in_rows = (r.r0..=r.r1).contains(&host.row);
    let in_cols = (r.c0..=r.c1).contains(&host.col);
    match (r.rows() == 1, r.cols() == 1) {
        (true, true) => false,
        (false, true) => !in_rows,
        (true, false) => !in_cols,
        (false, false) => !(in_rows && in_cols),
    }
}

struct GrowRefs {
    sheet: SheetId,
    d0: u32,
    d1: u32,
    old: Rect,
    header_too: bool,
    add: i64,
}

fn grow_ref_edit(
    s: &SheetRef,
    cref: &CRef,
    host: CellAddr,
    g: &GrowRefs,
    need_abs: bool,
) -> RefEdit {
    let t = match s {
        SheetRef::Current | SheetRef::Own => host.sheet,
        SheetRef::Sheet(id) => *id,
        _ => return RefEdit::Keep,
    };
    if t != g.sheet || !matches!(cref, CRef::Area { .. }) || (need_abs && !all_abs(cref)) {
        return RefEdit::Keep;
    }
    match cref_rect(cref, host) {
        Some(r)
            if (r.r0 == g.d0 || g.header_too && r.r0 == g.old.r0)
                && r.r1 == g.d1
                && g.old.c0 <= r.c0
                && r.c1 <= g.old.c1 =>
        {
            RefEdit::Set(
                s.clone(),
                encode_rect(
                    cref,
                    Rect::new(r.r0, r.c0, (r.r1 as i64 + g.add) as u32, r.c1),
                    host,
                ),
            )
        }
        _ => RefEdit::Keep,
    }
}

fn holds_name(root: &xlcalc_formula::formula::Node) -> bool {
    let mut found = false;
    xlcalc_formula::formula::walk(root, &mut |n| {
        use xlcalc_formula::formula::Node;
        found |= matches!(n, Node::Name { .. } | Node::NamedCall { .. });
    });
    found
}
fn all_abs(cref: &CRef) -> bool {
    match *cref {
        CRef::Cell { row, col } => row.abs && col.abs,
        CRef::Area { r0, c0, r1, c1 } => r0.abs && c0.abs && r1.abs && c1.abs,
        _ => false,
    }
}

#[derive(Clone, Copy)]
pub(crate) struct PasteInfo {
    pub block: Rect,
    pub carries_fmt: bool,
    pub protect_blanks: bool,
}
impl Workbook {
    fn cut_sheets_to_calc(
        &self,
        src_sheet: SheetId,
        dst_sheet: SheetId,
        cut: Rect,
        dest: Rect,
    ) -> Vec<SheetId> {
        let manual = self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual
            && self.calc.state.cmd_manual;
        let small = |s: SheetId| {
            let mut ext = self.model.cell_table_extent(s);
            for (sheet, r) in [(src_sheet, cut), (dst_sheet, dest)] {
                if sheet == s {
                    ext = Some(ext.map_or(r, |e| e.union_bounds(&r)));
                }
            }
            let area = ext.map_or(0, |e| e.rows() as u64 * e.cols() as u64);
            manual || area < cut.rows() as u64 * cut.cols() as u64 * 4
        };
        let (small_src, small_dst) = (small(src_sheet), small(dst_sheet));

        let dst_whole = small_dst || (dst_sheet != src_sheet && small_src);
        let mut sheets = Vec::new();
        for (s, whole) in [(src_sheet, small_src), (dst_sheet, dst_whole)] {
            if whole && !sheets.contains(&s) {
                sheets.push(s);
            }
        }
        sheets
    }

    pub fn move_range(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Cut, |wb| {
            notice::note_cut(wb, src_sheet, src, dst);
            wb.move_range_run(src_sheet, src, dst, true)
        })
    }

    pub(crate) fn move_range_for_resize(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Cut, |wb| {
            notice::note_cut(wb, sheet, src, dst);
            wb.move_range_run(sheet, src, dst, false)
        })
    }

    fn move_range_run(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
        notify: bool,
    ) -> Result<RecalcReport, EditError> {
        let r = self.move_range_body(src_sheet, src, dst);
        if r.is_ok() {
            self.cfv_cut(src_sheet, src, dst);
            self.model.doc_mut().drawing_cut(src_sheet, src, dst);
            if notify {
                self.model.notify_list_select(dst.sheet, dst.row, dst.col);
                self.view_clipboard_op(dst.sheet, dst.row, dst.col);
            }
            self.model.doc_mut().view_touch_row(src_sheet, src.r1);
            self.model
                .doc_mut()
                .view_touch_row(dst.sheet, dst.row.saturating_add(src.rows() - 1));
        }
        r
    }

    fn move_range_body(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<RecalcReport, EditError> {
        let d = Rect::new(
            dst.row,
            dst.col,
            dst.row.saturating_add(src.rows() - 1),
            dst.col.saturating_add(src.cols() - 1),
        );
        let pending =
            self.model.totals_pending(src_sheet, src) || self.model.totals_pending(dst.sheet, d);

        let ending = self.model.calc_columns_covered(src_sheet, src);
        let r = self.move_range_raw(src_sheet, src, dst);
        self.select_paste(dst.sheet, dst.row, dst.col);
        if r.is_ok() {
            self.model.end_calc_columns(&ending);
        }
        if pending {
            self.restore_totals(src_sheet, src, Some(d));
            self.restore_totals(dst.sheet, d, Some(d));
        }

        if r.is_ok() {
            self.notify_cell_changes(&[src_sheet, dst.sheet]);
        }
        r
    }

    fn move_range_raw(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<RecalcReport, EditError> {
        if self.model.sheet(src_sheet).is_none() || self.model.sheet(dst.sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if dst.row as u64 + src.rows() as u64 > MAX_ROWS as u64
            || dst.col as u64 + src.cols() as u64 > MAX_COLS as u64
        {
            return Err(EditError::Compile(
                "paste area does not fit on the sheet".into(),
            ));
        }
        let mv = Move {
            ss: src_sheet,
            src,
            ds: dst.sheet,
            dr: dst.row as i64 - src.r0 as i64,
            dc: dst.col as i64 - src.c0 as i64,
        };
        if mv.ss == mv.ds && mv.dr == 0 && mv.dc == 0 {
            return Ok(RecalcReport::default());
        }

        let to_calc = self.cut_sheets_to_calc(src_sheet, dst.sheet, src, mv.dest());
        self.names_follow(src_sheet, src, dst.sheet, false);
        self.model.pivots_move(&mv);
        self.model.doc_mut().track_move(&mv);
        let dest = mv.dest();

        let mut dt_moving: Vec<usize> = Vec::new();
        for (i, t) in self.model.data_tables.iter().enumerate() {
            if t.sheet == src_sheet && t.rect.intersects(&src) {
                let corner = src.intersection(&t.rect) == Some(Rect::cell(t.rect.r0, t.rect.c0));
                if corner {
                    continue;
                }
                if !inside(&t.rect, &src) {
                    let doomed: Vec<Rect> = self
                        .model
                        .merges(dst.sheet)
                        .into_iter()
                        .filter(|m| m.intersects(&dest))
                        .collect();
                    for m in doomed {
                        self.remove_merge(dst.sheet, m);
                    }
                    return Err(EditError::Compile(
                        xlcalc_model::datatable::PART_ERROR.into(),
                    ));
                }
                dt_moving.push(i);
            }
        }
        let mut dt_doomed: Vec<usize> = Vec::new();
        for (i, t) in self.model.data_tables.iter().enumerate() {
            let int = t.interior();
            if dt_moving.contains(&i) || t.sheet != dst.sheet || !int.intersects(&dest) {
                continue;
            }
            if !inside(&int, &dest) {
                return Err(EditError::Compile(
                    xlcalc_model::datatable::PART_ERROR.into(),
                ));
            }
            dt_doomed.push(i);
        }
        self.model
            .guard_arrays_move(src_sheet, src, dst.sheet, dest)?;
        self.model.move_merges(src_sheet, src, dst.sheet, dest)?;
        self.calc.state.spilling = self
            .model
            .sheets
            .iter()
            .flat_map(|sh| sh.spills.active_ids())
            .collect();
        self.model
            .move_data_tables(&dt_moving, &dt_doomed, dst.sheet, mv.dr, mv.dc);
        self.model
            .fmt_move_block(src_sheet, src, dst.sheet, (dst.row, dst.col));

        let moved_blocked: Vec<FormulaId> = match self.model.sheet(src_sheet) {
            Some(sh) => sh
                .cells
                .iter_rect(src)
                .filter_map(|(_, _, e)| match e {
                    Entry::Formula(f) if sh.spills.is_blocked(*f) => Some(*f),
                    _ => None,
                })
                .collect(),
            None => Vec::new(),
        };
        let snapshot = self.book().formula_snapshot();

        let spills: Vec<(SheetId, Rect)> = self
            .model
            .formula_ids()
            .filter_map(|f| {
                let c = self.model.formula(f);
                let (s, r, col) = (c.addr.sheet, c.addr.row, c.addr.col);
                c.spill
                    .filter(|_| {
                        (s == src_sheet && src.contains(r, col))
                            || (s == dst.sheet && dest.contains(r, col))
                    })
                    .map(|x| (s, x))
            })
            .collect();

        let circ_dst = self
            .calc
            .state
            .circular
            .iter()
            .any(|&f| self.model.formula(f).addr.sheet == dst.sheet);
        let cut_anchors: Vec<(FormulaId, Rect)> = self
            .model
            .formula_ids()
            .filter_map(|f| {
                let c = self.model.formula(f);
                (c.addr.sheet == src_sheet && src.contains(c.addr.row, c.addr.col))
                    .then_some(c.spill.map(|r| (f, r)))
                    .flatten()
            })
            .collect();
        for (f, old) in cut_anchors {
            if src_sheet == dst.sheet && xlcalc_model::cse_model::inside(&old, &src) {
                continue;
            }
            let anchor = (
                self.model.formula(f).addr.row,
                self.model.formula(f).addr.col,
            );
            if let Some(sh) = self.model.sheet_mut(dst.sheet) {
                if src_sheet == dst.sheet {
                    let to = (
                        (anchor.0 as i64 + (dest.r0 as i64 - src.r0 as i64)) as u32,
                        (anchor.1 as i64 + (dest.c0 as i64 - src.c0 as i64)) as u32,
                    );
                    sh.spills.carry_cut(f, anchor, to);
                }
                let last = sh.cells.sticky_bounds().map_or(0, |b| b.r1).max(dest.r1);
                sh.spills.note_cut_anchor(f, last, circ_dst);
            }
        }

        let moving: Vec<(u32, u32, Entry)> = {
            let sh = self.model.sheet_mut(src_sheet).unwrap();
            let cells: Vec<(u32, u32)> = sh.cells.iter_rect(src).map(|(r, c, _)| (r, c)).collect();
            cells
                .into_iter()
                .filter_map(|(r, c)| sh.cells.remove(r, c).map(|e| (r, c, e)))
                .collect()
        };
        let overwritten: Vec<Entry> = {
            let sh = self.model.sheet_mut(dst.sheet).unwrap();
            let cells: Vec<(u32, u32)> = sh.cells.iter_rect(dest).map(|(r, c, _)| (r, c)).collect();
            cells
                .into_iter()
                .filter_map(|(r, c)| sh.cells.remove(r, c))
                .collect()
        };
        for e in overwritten {
            if let Entry::Formula(fid) = e {
                self.free_formula(fid);
            }
        }
        let mut new_addr: rustc_hash::FxHashMap<FormulaId, CellAddr> = Default::default();
        for (r, c, e) in moving {
            let to = CellAddr::new(
                dst.sheet,
                (r as i64 + mv.dr) as u32,
                (c as i64 + mv.dc) as u32,
            );
            if let Entry::Formula(fid) = &e {
                new_addr.insert(*fid, to);
            }
            self.model
                .sheet_mut(dst.sheet)
                .unwrap()
                .cells
                .set(to.row, to.col, e);
        }

        self.calc
            .state
            .spilling
            .retain(|f| !new_addr.contains_key(f));

        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        for fid in ids {
            let (old, formula) = {
                let f = self.model.formula(fid);
                (f.addr, f.formula.clone())
            };
            let new = new_addr.get(&fid).copied().unwrap_or(old);

            let mut plain = Vec::new();
            edit_refs_at(
                &formula.root,
                &mut |sheet, cref, at| {
                    if !at {
                        plain.push((sheet.clone(), cref_rect(cref, old)));
                    }
                    RefEdit::Keep
                },
                false,
            );
            let root = edit_refs_at(
                &formula.root,
                &mut |sheet, cref, at| {
                    if at
                        && !matches!(cref, CRef::Cell { .. })
                        && cref_rect(cref, old).is_some_and(|r| {
                            misses_host(&r, old) && !plain.contains(&(sheet.clone(), Some(r)))
                        })
                    {
                        return stay_ref(sheet, cref, old, new);
                    }
                    mv.edit(sheet, cref, old, new)
                },
                false,
            );
            let text = self.book().print_node(&root, new);
            let mut f = self.model.formula_mut(fid);
            f.addr = new;
            f.formula = Arc::new(Formula {
                root,
                volatile: formula.volatile,
                dynamic: formula.dynamic.clone(),
                summary: Default::default(),
            });
            f.set_text(text);
            f.spill = None;
        }

        let names: Vec<_> = self.model.names.iter().cloned().collect();
        for mut def in names {
            let host = def.host();
            let mut changed = false;
            let root = edit_refs(&def.formula.root, &mut |sheet, cref| {
                if !all_abs(cref) || matches!(sheet, SheetRef::Current | SheetRef::Own) {
                    return RefEdit::Keep;
                }
                let e = mv.edit(sheet, cref, host, host);
                changed |= !matches!(e, RefEdit::Keep);
                e
            });
            if changed {
                def.refers_to = self.book().print_node(&root, host);
                def.refresh_info();
                def.formula = Arc::new(Formula {
                    root,
                    volatile: def.formula.volatile,
                    dynamic: def.formula.dynamic.clone(),
                    summary: Default::default(),
                });
                self.model.names.insert(def);
            }
        }
        self.model.object_formulas_move(&mv);

        let moving: Vec<String> = self
            .model
            .tables
            .iter()
            .filter(|t| t.sheet == src_sheet && inside(&t.rect, &src))
            .map(|t| t.name.clone())
            .collect();
        for name in &moving {
            self.table_filter_show_all(src_sheet, name);
        }
        let mut headers: Vec<CellAddr> = Vec::new();
        for t in self.model.tables.iter_mut() {
            if t.sheet == src_sheet && inside(&t.rect, &src) {
                t.rect = offset(&t.rect, mv.dr, mv.dc);
                t.sheet = dst.sheet;
                continue;
            }

            if !t.headers {
                continue;
            }
            for c in t.rect.c0..=t.rect.c1 {
                let a = CellAddr::new(t.sheet, t.rect.r0, c);
                if (t.sheet == src_sheet && src.contains(a.row, a.col))
                    || (t.sheet == dst.sheet && dest.contains(a.row, a.col))
                {
                    headers.push(a);
                }
            }
        }

        for t in self.model.tables.iter_mut() {
            if t.sheet != dst.sheet
                || !t.headers
                || !dest.contains(t.rect.r0, dest.c0.max(t.rect.c0))
            {
                continue;
            }
            for c in dest.c0.max(t.rect.c0)..=dest.c1.min(t.rect.c1) {
                if let Some(name) = t.columns.get((c - t.rect.c0) as usize) {
                    let k: String = name.chars().map(xlcalc_core::text::fold_upper).collect();
                    t.dxf.retain(|(n, _)| *n != k);
                }
            }
        }
        self.model.note_pasted_col_formats(dst.sheet, dest);
        let grow = self.model.paste_growth(
            dst.sheet,
            dest,
            Some((src_sheet, src)),
            None,
            None,
            self.model.sheet_count() == 1,
        );
        let mut forced = rustc_hash::FxHashSet::default();
        if mv.ss != mv.ds {
            self.reenter_moved(&mv, &new_addr);
            forced.extend(
                new_addr
                    .keys()
                    .copied()
                    .filter(|&f| holds_name(&self.model.formula(f).formula.root)),
            );

            self.calc.state.whole_blocks.extend(&forced);
        }
        self.calc.state.relink_scope = Some(xlcalc_calc::calc::DirtyScope {
            rects: [(src_sheet, src), (dst.sheet, dest)]
                .into_iter()
                .chain(spills)
                .collect(),
            relocated: new_addr.keys().copied().collect(),
            to_calc,
            dest: (dst.sheet != src_sheet).then_some(dst.sheet),
            forced,
            ..xlcalc_calc::calc::DirtyScope::new(src_sheet, snapshot)
        });
        let mut report = self.relink_and_recalc();
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual {
            for fid in moved_blocked {
                let (addr, spill) = {
                    let f = self.model.formula(fid);
                    (f.addr, f.spill)
                };
                if let Some(rect) = spill {
                    if let Some(sh) = self.model.sheet_mut(addr.sheet) {
                        sh.spills.set_blocked(fid, rect);
                    }
                    let mut f = self.model.formula_mut(fid);
                    f.spill = None;
                    f.value = xlcalc_core::Value::Error(xlcalc_core::XlError::SPILL);
                    drop(f);
                    self.set_dirty(fid, true);
                    self.calc.state.dirty_list.push(fid);
                }
            }
        }
        if !headers.is_empty() {
            headers.sort_by_key(|a| (a.sheet.0, a.row, a.col));
            let mut done = Vec::new();
            for a in headers {
                if let Some(ti) = self.model.tables.iter().position(|t| {
                    t.sheet == a.sheet
                        && t.header_row() == Some(a.row)
                        && (t.rect.c0..=t.rect.c1).contains(&a.col)
                }) {
                    if !done.contains(&ti) {
                        done.push(ti);
                        let d = (self.model.tables[ti].sheet == dst.sheet).then_some(dest);
                        self.resync_headers_after_cut(ti, d);
                    }
                }
            }
            report = self.relink_and_recalc();
        }
        if let Some((ti, rect, added_rows, _)) = grow {
            report = self.grow_table_by_paste(ti, rect, added_rows, None);
        }
        Ok(report)
    }

    fn reenter_moved(&mut self, mv: &Move, new_addr: &rustc_hash::FxHashMap<FormulaId, CellAddr>) {
        let mut cells: Vec<(CellAddr, FormulaId)> =
            new_addr.iter().map(|(f, a)| (*a, *f)).collect();
        cells.sort_by_key(|(a, _)| (a.row, a.col));
        if !(mv.dr < 0 || (mv.dr == 0 && mv.dc < 0)) {
            cells.reverse();
        }
        let ids: Vec<FormulaId> = cells.into_iter().map(|(_, f)| f).collect();
        self.chain_reenter(&ids);
    }
}
impl Workbook {
    pub(crate) fn table_selected(&self, ti: usize) -> bool {
        let t = &self.model.tables[ti];
        let cell = if t.sheet == self.model.session.active {
            Some(
                self.model
                    .session
                    .selection
                    .get(&t.sheet)
                    .map_or((0, 0), |s| s.active),
            )
        } else {
            self.model.session.fill_selected.get(&t.sheet).copied()
        };
        cell.is_some_and(|(r, c)| t.rect.contains(r, c))
    }
}
impl Workbook {
    pub(crate) fn notify_list_insert(&mut self, sheet: SheetId, area: Rect) {
        let (ar, ac) = self.model.active_cell_of(sheet);
        for t in self.model.tables.iter_mut().filter(|t| t.sheet == sheet) {
            t.list_sel = t.rect.intersects(&area) && t.rect.contains(ar, ac);
        }
    }
}
impl Workbook {
    pub(crate) fn select_paste(&mut self, sheet: SheetId, row: u32, col: u32) {
        if sheet != self.model.session.active {
            if let Some(p) = self.model.session.fill_selected.get_mut(&sheet) {
                *p = (row, col);
            }
        }
    }
}
impl Workbook {
    pub fn fill_grow_tables(&mut self, sheet: SheetId, start: u32, range: Rect, written: &[Rect]) {
        let reaches =
            |r: Rect, w: Rect| w.r0 <= r.r1 + 1 && w.r1 > r.r1 && w.c0 <= r.c1 && w.c1 >= r.c0;
        let hits: Vec<usize> = self
            .model
            .tables
            .iter()
            .enumerate()
            .filter(|(_, t)| {
                t.sheet == sheet && !t.totals && start < t.rect.r1 && reaches(t.rect, range)
            })
            .map(|(i, _)| i)
            .collect();
        for ti in hits {
            let old = self.model.tables[ti].rect;
            let active = self.table_selected(ti);
            if active {
                let area = Rect::new(old.r1 + 1, old.c0, range.r1, old.c1);
                if let Some(first) = self.model.first_busy_row(sheet, area) {
                    let add = range.r1 - first + 1;
                    let ins = Rect::new(old.r1 + 1, old.c0, old.r1 + add, old.c1);
                    if self.insert_cells(sheet, ins, true).is_err() {
                        continue;
                    }
                }
            }
            let grow = written
                .iter()
                .filter(|w| reaches(old, **w))
                .map(|w| w.r1 - old.r1)
                .max();
            if let Some(g) = grow {
                if !active {
                    let added = Rect::new(old.r1 + 1, old.c0, old.r1 + g, old.c1);
                    let blocked = self.model.sheet(sheet).is_some_and(|sh| {
                        sh.cells
                            .iter_rect(added)
                            .any(|(_, x, _)| !written.iter().any(|w| w.c0 <= x && x <= w.c1))
                    });
                    if blocked {
                        continue;
                    }
                }
                let grown = Rect::new(old.r0, old.c0, old.r1 + g, old.c1);
                self.grow_table(ti, grown, true, true, None);
            }
        }
    }

    pub(crate) fn grow_exact_refs(
        &mut self,
        ti: usize,
        old: Rect,
        add: u32,
        header_too: bool,
    ) -> bool {
        self.resize_exact_refs(ti, old, add as i64, header_too, None)
    }

    pub(crate) fn grow_exact_refs_typed(
        &mut self,
        ti: usize,
        old: Rect,
        add: u32,
    ) -> (bool, Vec<(u32, FormulaId, Arc<Formula>)>) {
        let mut firsts = Vec::new();
        let any = self.resize_exact_refs(ti, old, add as i64, true, Some(&mut firsts));
        (any, firsts)
    }

    pub fn shrink_exact_refs(&mut self, ti: usize, old: Rect, sub: u32) -> bool {
        self.resize_exact_refs(ti, old, -(sub as i64), true, None)
    }

    fn resize_exact_refs(
        &mut self,
        ti: usize,
        old: Rect,
        add: i64,
        header_too: bool,
        mut calc_firsts: Option<&mut Vec<(u32, FormulaId, Arc<Formula>)>>,
    ) -> bool {
        let mut any = false;

        let sheet = self.model.tables[ti].sheet;
        let (d0, d1) = (self.model.tables[ti].data_start(), old.r1);
        let grow = GrowRefs {
            sheet,
            d0,
            d1,
            old,
            header_too,
            add,
        };
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();

        let prefilter = !self.edit_options.no_retained_relink;
        let mut has_area: rustc_hash::FxHashMap<usize, bool> = Default::default();
        for fid in ids {
            let (host, formula) = {
                let f = self.model.formula(fid);
                (f.addr, f.formula.clone())
            };
            if prefilter
                && !*has_area
                    .entry(Arc::as_ptr(&formula) as usize)
                    .or_insert_with(|| {
                        let mut any = false;
                        xlcalc_formula::formula::walk(&formula.root, &mut |n| {
                            any |= matches!(n, Node::Ref(_, CRef::Area { .. }));
                        });
                        any
                    })
            {
                continue;
            }
            let mut changed = false;
            let root = edit_refs(&formula.root, &mut |s, cref| {
                let own = self.model.tables[ti].name.clone();
                let need_abs = self.model.table_at(host).is_some_and(|t| t.name != own);
                let e = grow_ref_edit(s, cref, host, &grow, need_abs);
                changed |= !matches!(e, RefEdit::Keep);
                e
            });
            if changed {
                let new = Arc::new(Formula {
                    root,
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                });
                if let Some(firsts) = calc_firsts.as_deref_mut() {
                    let t = &self.model.tables[ti];
                    let (td0, td1) = t.data_rows();
                    let in_calc = host.sheet == sheet
                        && (td0..=td1).contains(&host.row)
                        && (t.rect.c0..=t.rect.c1).contains(&host.col)
                        && t.calc
                            .get((host.col - t.rect.c0) as usize)
                            .copied()
                            .unwrap_or(false);
                    if in_calc {
                        if host.row == td0 {
                            firsts.push((host.col, fid, new));
                        }
                        continue;
                    }
                }
                any = true;
                let text = self.book().print_node(&new.root, host);
                let mut f = self.model.formula_mut(fid);
                f.formula = new;
                f.set_text(text);
            }
        }

        let defs: Vec<_> = self.model.names.iter().cloned().collect();
        for mut def in defs {
            let host = def.host();
            let mut changed = false;
            let root = edit_refs(&def.formula.root, &mut |s, cref| {
                let e = grow_ref_edit(s, cref, host, &grow, false);
                changed |= !matches!(e, RefEdit::Keep);
                e
            });
            if changed {
                def.refers_to = self.book().print_node(&root, host);
                def.refresh_info();
                def.formula = Arc::new(Formula {
                    root,
                    volatile: def.formula.volatile,
                    dynamic: def.formula.dynamic.clone(),
                    summary: Default::default(),
                });
                let key = xlcalc_core::text::name_key(&def.name);
                self.model.names.insert(def);
                xlcalc_calc::calc::name_changed(&mut self.book_mut(), &key);
                any = true;
            }
        }
        any
    }

    pub(crate) fn grow_table_by_paste(
        &mut self,
        ti: usize,
        rect: Rect,
        rows: bool,
        pasted: Option<PasteInfo>,
    ) -> RecalcReport {
        if rows {
            let t = &self.model.tables[ti];
            let (sheet, old) = (t.sheet, t.rect);
            let mut grown = old;
            for r in old.r1 + 1..=rect.r1 {
                grown.r1 = r;
                self.model.tables[ti].rect = grown;
                self.model.extend_row_formats(sheet, grown);
            }
            self.model.tables[ti].rect = old;
        }
        self.grow_table(ti, rect, rows, false, pasted)
    }

    pub(crate) fn grow_table(
        &mut self,
        ti: usize,
        rect: Rect,
        rows: bool,
        header_too: bool,
        pasted: Option<PasteInfo>,
    ) -> RecalcReport {
        let old = self.model.tables[ti].rect;
        let sheet = self.model.tables[ti].sheet;
        let name = self.model.tables[ti].name.clone();
        self.model.tables[ti].rect = rect;
        if rows && rect.r1 > old.r1 {
            self.model.tables[ti].list_sel = true;
        }
        if rows {
            let snapshot = self.book().formula_snapshot();

            let stamps = self.tree_stamps();
            let _ = self.grow_exact_refs(ti, old, rect.r1 - old.r1, header_too);

            let mut filled: Vec<CellAddr> = Vec::new();
            let t = self.model.tables[ti].clone();
            let (d0, _) = t.data_rows();
            for (idx, &is_calc) in t.calc.iter().enumerate() {
                if !is_calc {
                    continue;
                }
                let col = t.rect.c0 + idx as u32;
                let order: Vec<u32> = (d0..=old.r1).collect();
                let Some(sr) = self.calc_source_row(&t, idx, &order) else {
                    if let Some(snap) = self.model.calc_snapshot(&t, idx) {
                        for r in old.r1 + 1..=rect.r1 {
                            let to = CellAddr::new(sheet, r, col);
                            if !pasted.is_some_and(|p| p.protect_blanks && p.block.contains(r, col))
                                && self
                                    .model
                                    .sheet(sheet)
                                    .is_some_and(|s| s.cells.get(r, col).is_none())
                            {
                                let text = self.book().print_node(&snap.root, to);
                                self.set_compiled_formula(to, snap.clone(), text);
                                filled.push(to);
                            }
                        }
                    }
                    continue;
                };
                let Some(sf) = self.model.formula_at(CellAddr::new(sheet, sr, col)) else {
                    continue;
                };
                let from = Rect::new(sr, col, sr, col);
                for r in old.r1 + 1..=rect.r1 {
                    let to = CellAddr::new(sheet, r, col);
                    let empty = self
                        .model
                        .sheet(sheet)
                        .is_some_and(|s| s.cells.get(r, col).is_none());

                    if let Some(p) = pasted.filter(|p| p.block.contains(r, col)) {
                        if !empty || p.protect_blanks {
                            if !p.carries_fmt {
                                self.model
                                    .fmt_copy_pairs(&[(CellAddr::new(sheet, sr, col), to)]);
                            }
                            continue;
                        }
                    }
                    if empty && self.model.fill_fits(sf, sheet, col, r..=r) {
                        let _ = self.copy_range(sheet, from, to);
                        filled.push(to);
                    }
                }
            }

            let spared = if self.sbr_in_command(xlcalc_calc::calc_notes::Command::TableResize) {
                let c0 = self.model.tables[ti].rect.c0;
                let mut fresh: Vec<u16> = Vec::new();
                for a in &filled {
                    let k = 5 * (a.col - c0 + 1) as u16;
                    fresh.extend([k, k + 1, 0, 1]);
                }
                self.sbr_grow_spared(ti, &fresh)
            } else {
                Default::default()
            };
            let key = xlcalc_model::workbook::tables::table_dep_key(&name);
            xlcalc_calc::calc::name_changed_sparing(&mut self.book_mut(), &key, &spared);
            xlcalc_calc::calc::name_changed_sparing(
                &mut self.book_mut(),
                &name.to_uppercase(),
                &spared,
            );
            let new_rows = Rect::new(old.r1 + 1, rect.c0, rect.r1, rect.c1);
            let rects: Vec<(SheetId, Rect)> = self
                .model
                .sheet(sheet)
                .map(|sh| {
                    sh.cells
                        .iter_rect(new_rows)
                        .map(|(r, c, _)| (sheet, Rect::new(r, c, r, c)))
                        .collect()
                })
                .unwrap_or_default();
            self.calc.state.relink_scope = Some(xlcalc_calc::calc::DirtyScope {
                rects,
                spared,
                keep_chain: true,
                ..xlcalc_calc::calc::DirtyScope::new(sheet, snapshot)
            });

            let quiet = self.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic;
            self.calc.state.skip_volatile |= quiet;
            self.calc.state.skip_host_volatile |= quiet;
            let mut report = self.relink_and_recalc_unchanged(stamps);
            if quiet {
                self.calc.state.skip_volatile = false;
                self.calc.state.skip_host_volatile = false;
            }

            if self.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic
                && !filled.is_empty()
            {
                let r = xlcalc_calc::calc::recalc_only(&mut self.book_mut(), &filled);
                report.evaluations += r.evaluations;
                report.add_sheets(&r);
                report.changed.extend(r.changed);
            }
            return report;
        }
        for c in old.c1 + 1..=rect.c1 {
            let hdr = CellAddr::new(sheet, rect.r0, c);

            let next = match self.book().value(hdr) {
                xlcalc_core::Value::Blank => {
                    self.model.tables[ti].columns.last().and_then(|prev| {
                        xlcalc_model::workbook::tables::next_header_name(
                            prev,
                            &self.model.tables[ti].columns,
                        )
                    })
                }
                _ => None,
            };
            let cid = self.model.fresh_column_id();
            self.model.tables[ti].columns.push(String::new());
            self.model.tables[ti].column_ids.push(cid);
            self.model.tables[ti].calc.push(false);
            let n = self.model.tables[ti].columns.len() - 1;
            self.model.tables[ti].flags.resize(n, 0);
            self.model.tables[ti].flags.push(0);
            if let Some(n) = next {
                self.set_value(hdr, xlcalc_core::Value::from(n.as_str()));
            }
            self.header_edited(hdr);

            let first = (rect.r0 + 1..=rect.r1).find_map(|r| {
                let a = CellAddr::new(sheet, r, c);
                self.model.formula_at(a).map(|_| a)
            });
            if let Some(a) = first {
                self.table_calc_fill(a);
            }
        }
        self.extend_col_formats(ti);
        self.table_changed(&name)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_formula::edit_geom::{move_area, Adj};

    #[test]
    fn a_cut_forces_external_references() {
        let mut wb = Workbook::new();
        let p = wb.model.sheet_at(0).id;
        let q = wb.add_sheet("Q").unwrap();
        let r = wb.add_sheet("R").unwrap();
        for s in [p, q, r] {
            wb.set_input(CellAddr::new(s, 8, 25), "1").unwrap();
        }
        wb.set_input(CellAddr::new(p, 4, 0), "1").unwrap();
        wb.set_input(CellAddr::new(p, 0, 2), "=Z9").unwrap();
        wb.set_input(CellAddr::new(p, 1, 2), "=Sheet1!Z9").unwrap();
        wb.set_input(CellAddr::new(q, 0, 0), "=Z9").unwrap();
        wb.set_input(CellAddr::new(q, 1, 0), "=Q!Z9").unwrap();
        wb.set_input(CellAddr::new(r, 0, 0), "=R!Z9").unwrap();
        wb.set_input(CellAddr::new(r, 1, 0), "=SUM(Sheet1:Q!Z9)")
            .unwrap();

        let n = wb
            .move_range(p, Rect::new(4, 0, 4, 0), CellAddr::new(p, 4, 4))
            .unwrap()
            .evaluations;
        assert_eq!(n, 1);

        let n = wb
            .move_range(p, Rect::new(4, 4, 4, 4), CellAddr::new(q, 6, 4))
            .unwrap()
            .evaluations;
        assert_eq!(n, 3);
    }

    fn col(a: u32, b: u32) -> Rect {
        Rect::new(a, 23, b, 23)
    }

    #[test]
    fn band_moves() {
        let s = col(6, 7);

        assert_eq!(move_area(&col(0, 7), &s, -6, 0), Adj::To(col(0, 5)));

        assert_eq!(move_area(&col(2, 7), &s, -6, 0), Adj::Keep);

        assert_eq!(move_area(&col(7, 11), &s, 3, 0), Adj::To(col(10, 11)));

        assert_eq!(move_area(&col(5, 6), &s, -1, 0), Adj::To(col(5, 5)));
    }

    #[test]
    fn corner_rule() {
        let a = |x: &str| xlcalc_core::address::parse_a1_rect(x).unwrap();

        assert_eq!(
            move_area(&a("G4:H5"), &a("E5:G6"), -2, 1),
            Adj::To(a("H5:H5"))
        );

        assert_eq!(
            move_area(&a("F3:H5"), &a("E5:G6"), -2, 1),
            Adj::To(a("G3:H5"))
        );

        assert_eq!(
            move_area(&a("D1:E5"), &a("E5:G7"), -4, -2),
            Adj::To(a("C1:D1"))
        );
        assert_eq!(
            move_area(&a("C2:E5"), &a("E5:G7"), -4, -2),
            Adj::To(a("C1:C1"))
        );

        assert_eq!(move_area(&a("E2:F6"), &a("E6:G6"), -2, -2), Adj::Keep);

        assert_eq!(move_area(&a("C3:E5"), &a("E5:G7"), -2, -2), Adj::Dead);
        assert_eq!(
            move_area(&a("C5:E5"), &a("E5:G7"), -2, -2),
            Adj::To(a("C3:C3"))
        );
    }
}

#[cfg(test)]
mod grid {
    use super::*;
    use xlcalc_formula::edit_geom::{move_area, Adj};

    fn parse(f: &str) -> Option<Rect> {
        let body = f.strip_prefix("=SUM(")?.strip_suffix(')')?;
        if body.contains("#REF!") {
            return None;
        }
        Some(xlcalc_core::address::parse_a1_rect(body).unwrap())
    }

    fn engine(r: &Rect, s: &Rect, dr: i64, dc: i64) -> Option<Rect> {
        let single = r.rows() == 1 && r.cols() == 1;
        let d = offset(s, dr, dc);
        let adj = if single {
            if s.contains(r.r0, r.c0) {
                Adj::Moved(offset(r, dr, dc))
            } else if d.contains(r.r0, r.c0) {
                Adj::Dead
            } else {
                Adj::Keep
            }
        } else {
            move_area(r, s, dr, dc)
        };
        match adj {
            Adj::Keep => Some(*r),
            Adj::Dead => None,
            Adj::To(x) | Adj::Moved(x) => Some(x),
        }
    }

    fn show(r: Option<Rect>) -> String {
        match r {
            None => "#REF!".into(),
            Some(r) => format!(
                "{}{}:{}{}",
                xlcalc_core::address::col_to_letters(r.c0),
                r.r0 + 1,
                xlcalc_core::address::col_to_letters(r.c1),
                r.r1 + 1
            ),
        }
    }

    #[test]
    #[ignore]
    fn cut_grid() {
        let Ok(path) = std::env::var("CUTGRID") else {
            return;
        };
        let text = std::fs::read_to_string(path).unwrap();
        let mut lines = text.lines();
        let head: Vec<u32> = lines
            .next()
            .unwrap()
            .split(' ')
            .skip(2)
            .take(4)
            .map(|x| x.parse().unwrap())
            .collect();
        let s = Rect::new(head[0] - 1, head[1] - 1, head[2] - 1, head[3] - 1);
        let (mut ok, mut bad) = (0, 0);
        let mut shown = 0;
        for l in lines {
            let p: Vec<&str> = l.splitn(7, ' ').collect();
            let n: Vec<i64> = p[..6].iter().map(|x| x.parse().unwrap()).collect();
            let r = Rect::new(
                n[2] as u32 - 1,
                n[3] as u32 - 1,
                n[4] as u32 - 1,
                n[5] as u32 - 1,
            );
            let want = parse(p[6]);
            let got = engine(&r, &s, n[0], n[1]);
            if want == got {
                ok += 1;
            } else {
                bad += 1;
                if shown < 100000 {
                    shown += 1;
                    println!(
                        "d=({},{}) S={} R={} want {} got {}",
                        n[0],
                        n[1],
                        show(Some(s)),
                        show(Some(r)),
                        show(want),
                        show(got)
                    );
                }
            }
        }
        println!("ok {ok} bad {bad}");
    }
}
