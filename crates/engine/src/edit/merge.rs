use crate::edit::cse::paste_dest;
use crate::op::notice;
use crate::workbook::Workbook;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_formula::edit_geom::{inside, offset};
use xlcalc_model::merge_edit::*;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError};
impl Workbook {
    pub fn merge_cells(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        across: bool,
    ) -> Result<RecalcReport, EditError> {
        let r = self.command(Command::Merge, |wb| wb.merge_cells_run(sheet, rect, across));

        if r.is_ok() {
            if let Some(sh) = self.model.sheet_mut(sheet) {
                sh.cells.extend_sticky(rect);
            }
        }
        r
    }

    fn merge_cells_run(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        across: bool,
    ) -> Result<RecalcReport, EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }

        let mut rect = rect;
        if across {
            loop {
                let grown = self
                    .model
                    .merges
                    .hitting(sheet, &rect)
                    .into_iter()
                    .fold(rect, |x, m| x.union_bounds(&m));
                if grown == rect {
                    break;
                }
                rect = grown;
            }
        }
        let rows: Vec<Rect> = if across && rect.rows() > 1 {
            (rect.r0..=rect.r1)
                .map(|r| Rect::new(r, rect.c0, r, rect.c1))
                .collect()
        } else {
            vec![rect]
        };

        let mut areas = Vec::new();
        let mut wiped = Vec::new();
        for mut a in rows {
            if !across {
                loop {
                    let grown = self
                        .model
                        .merges
                        .hitting(sheet, &a)
                        .into_iter()
                        .fold(a, |x, m| x.union_bounds(&m));
                    if grown == a {
                        break;
                    }
                    a = grown;
                }
            }
            if !across {
                let ms: Vec<Rect> = self.model.merges.hitting(sheet, &a).into_iter().collect();
                let staggered = ms.iter().any(|l| {
                    l.c0 == a.c0
                        && ms
                            .iter()
                            .any(|r| r.r0 == a.r0 && r.c0 > l.c1 && r.r0 < l.r0 && l.r0 <= r.r1)
                });
                if staggered {
                    wiped.push(a);
                }
            }
            areas.push(a);
        }

        areas.retain(|a| !a.is_cell());
        if areas.is_empty() {
            return Ok(self.recalc_after_block_edit());
        }
        let blocks = self.model.array_blocks(sheet);
        for a in &areas {
            if blocks.iter().any(|(_, b)| b.intersects(a)) {
                return Err(xlcalc_model::cse_model::part_of_array());
            }
            if self
                .model
                .data_tables
                .iter()
                .any(|t| t.sheet == sheet && t.interior().intersects(a))
            {
                return Err(EditError::Compile(
                    xlcalc_model::datatable::PART_ERROR.into(),
                ));
            }
            if self
                .model
                .tables
                .iter()
                .any(|t| t.sheet == sheet && t.rect.intersects(a))
            {
                return Err(EditError::Compile("0x800A03EC".into()));
            }
        }

        for a in &wiped {
            let cells: Vec<(u32, u32)> = self
                .model
                .sheet(sheet)
                .unwrap()
                .cells
                .iter_rect(*a)
                .map(|(r, c, _)| (r, c))
                .collect();
            for (r, c) in cells {
                let x = CellAddr::new(sheet, r, c);
                if self.remove_cell(x) {
                    calc::cell_changed(&mut self.book_mut(), x);
                }
            }
            if a.rows() as u64 * a.cols() as u64 <= (1 << 16) {
                for r in a.r0..=a.r1 {
                    for c in a.c0..=a.c1 {
                        self.model
                            .store_format(CellAddr::new(sheet, r, c), "General");
                    }
                }
            }
        }
        let hull = areas.iter().fold(areas[0], |x, a| x.union_bounds(a));
        self.model.merges.drop_hitting(sheet, &hull);
        let mut stored: Vec<(u32, u32)> = self
            .model
            .sheet(sheet)
            .unwrap()
            .cells
            .iter_rect(hull)
            .map(|(r, c, _)| (r, c))
            .collect();
        stored.sort_unstable();
        for a in areas {
            let lo = stored.partition_point(|&p| p < (a.r0, 0));
            let hi = stored.partition_point(|&p| p <= (a.r1, u32::MAX));
            let inside: Vec<(u32, u32)> = stored[lo..hi]
                .iter()
                .copied()
                .filter(|&(_, c)| c >= a.c0 && c <= a.c1)
                .collect();
            if let Some(&(r, c)) = inside.first() {
                for &(r2, c2) in &inside[1..] {
                    let x = CellAddr::new(sheet, r2, c2);
                    if self.remove_cell(x) {
                        calc::cell_changed(&mut self.book_mut(), x);
                    }
                }
                if (r, c) != (a.r0, a.c0) {
                    let mode = self.model.settings.mode;
                    self.model.settings.mode = CalcMode::Manual;
                    let moved =
                        self.move_range(sheet, Rect::cell(r, c), CellAddr::new(sheet, a.r0, a.c0));
                    self.model.settings.mode = mode;
                    moved?;
                }
            }

            if a.rows() as u64 * a.cols() as u64 <= (1 << 16) {
                let style = self
                    .model
                    .cell_style(CellAddr::new(sheet, a.r0, a.c0))
                    .clone();
                for r in a.r0..=a.r1 {
                    for c in a.c0..=a.c1 {
                        self.model
                            .store_style(CellAddr::new(sheet, r, c), style.clone());
                    }
                }
            }
            self.model.merges.push((sheet, a));
            calc::rect_changed(&mut self.book_mut(), sheet, a);

            if self.model.settings.mode != CalcMode::Automatic
                && a.rows() as u64 * a.cols() as u64 <= 4096
            {
                for r in a.r0..=a.r1 {
                    for c in a.c0..=a.c1 {
                        calc::block_spill_at(&mut self.book_mut(), CellAddr::new(sheet, r, c));
                    }
                }
            }
        }
        Ok(self.recalc_after_block_edit())
    }

    pub fn unmerge_cells(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        self.command(Command::Merge, |wb| wb.unmerge_cells_run(sheet, rect))
    }

    fn unmerge_cells_run(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        let mut rect = rect;
        loop {
            let grown = self
                .model
                .merges
                .hitting(sheet, &rect)
                .into_iter()
                .fold(rect, |x, m| x.union_bounds(&m));
            if grown == rect {
                break;
            }
            rect = grown;
        }

        let freed: Vec<Rect> = self
            .model
            .merges
            .hitting(sheet, &rect)
            .into_iter()
            .collect();
        self.model.merges.drop_hitting(sheet, &rect);

        let mut anchors = Vec::new();
        if let Some(sh) = self.model.sheet(sheet) {
            for m in &freed {
                anchors.extend(sh.spills.anchors_wanting_rect(m));
            }
        }
        for a in anchors {
            calc::mark_dirty(&mut self.book_mut(), a);
        }
        self.recalc_after_block_edit()
    }

    fn recalc_after_block_edit(&mut self) -> RecalcReport {
        if self.model.settings.mode == CalcMode::Automatic {
            self.recalc_applied()
        } else {
            RecalcReport::default()
        }
    }
}
impl Workbook {
    pub(crate) fn paste_blocks_plan(
        &mut self,
        ss: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<PasteBlocks, EditError> {
        let dest = paste_dest(src, dst);
        let ds = dst.sheet;
        self.model.guard_merges_rect(ds, dest)?;
        let arrays = self.paste_array_plan(ss, src, dst)?;
        let (dr, dc) = (
            dst.row as i64 - src.r0 as i64,
            dst.col as i64 - src.c0 as i64,
        );
        let merges: Vec<Rect> = self
            .model
            .merges(ss)
            .into_iter()
            .filter(|m| src.contains(m.r0, m.c0))
            .map(|m| Rect::new(m.r0, m.c0, m.r1.min(src.r1), m.c1.min(src.c1)))
            .filter(|m| !m.is_cell())
            .map(|m| offset(&m, dr, dc))
            .collect();
        self.remove_arrays_in(ds, dest);
        self.model
            .merges
            .retain(|(s, m)| !(*s == ds && m.intersects(&dest)));
        Ok(PasteBlocks {
            arrays,
            dest_sheet: ds,
            dest,
            merges,
        })
    }

    pub fn copy_to_range(
        &mut self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dr: Rect,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Copy, |wb| {
            wb.note_changed(ds, &[notice::paste_area(src, dr)]);
            wb.copy_to_range_run(ss, src, ds, dr)
        })
    }

    fn copy_to_range_run(
        &mut self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dr: Rect,
    ) -> Result<RecalcReport, EditError> {
        let r = self.copy_to_range_body(ss, src, ds, dr);
        if r.is_ok() {
            self.view_clipboard_op(ds, dr.r0, dr.c0);
            self.model.view_touch_paste(ds, src, dr);
        }
        r
    }

    fn copy_to_range_body(
        &mut self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dr: Rect,
    ) -> Result<RecalcReport, EditError> {
        let keep = Rect::new(
            dr.r0,
            dr.c0,
            dr.r1.max(dr.r0 + src.rows() - 1),
            dr.c1.max(dr.c0 + src.cols() - 1),
        );
        let pending = self.model.totals_pending(ds, keep);
        let r = self.with_paste_block((ds, keep), |this| {
            let r = this.copy_to_range_raw(ss, src, ds, dr);
            this.select_paste(ds, dr.r0, dr.c0);
            r
        });
        self.paste_headers_pass(ds, keep);
        if pending {
            self.restore_totals(ds, keep, Some(keep));
        }

        if r.is_ok() && !self.op_on(Op::DeferPasteRecalc) {
            self.notify_cell_change(ds);
        }
        r
    }

    fn copy_to_range_raw(
        &mut self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dr: Rect,
    ) -> Result<RecalcReport, EditError> {
        if let Some(plan) = self.view_copy_plan(ss, src, ds, dr, false, false) {
            let (steps, whole, from_filtered) = plan?;
            self.model.guard_merges_rect(ds, whole)?;
            self.model.guard_arrays_rect(ds, whole)?;
            self.remove_arrays_in(ds, whole);
            let mut report = RecalcReport::default();
            let last = steps.len();
            for (i, (run, to)) in steps.into_iter().enumerate() {
                let r = self.with_op(Op::DeferPasteRecalc, i + 1 < last, |this| {
                    this.copy_range(ss, run, to)
                });
                let r = r?;
                report.changed.extend(r.changed);
                report.evaluations += r.evaluations;

                if from_filtered {
                    let d = Rect::new(
                        to.row,
                        to.col,
                        to.row + run.rows() - 1,
                        to.col + run.cols() - 1,
                    );
                    let spec = xlcalc_model::pastespecial::PasteSpecial {
                        what: xlcalc_model::pastespecial::PasteWhat::Values,
                        ..Default::default()
                    };
                    let r = self.with_op(Op::DeferPasteRecalc, i + 1 < last, |this| {
                        this.paste_special_one(ss, run, ds, d, &spec)
                    });
                    r?;
                }
            }
            return Ok(report);
        }
        let (nr, nc) =
            if dr.rows().is_multiple_of(src.rows()) && dr.cols().is_multiple_of(src.cols()) {
                (dr.rows() / src.rows(), dr.cols() / src.cols())
            } else {
                (1, 1)
            };
        if nr * nc > 1 {
            let whole = Rect::new(
                dr.r0,
                dr.c0,
                dr.r0 + nr * src.rows() - 1,
                dr.c0 + nc * src.cols() - 1,
            );

            let tile_is_src = |a0: u32, s0: u32, l: u32, reps: u32| {
                s0 >= a0 && (s0 - a0).is_multiple_of(l) && (s0 - a0) / l < reps
            };
            if ss == ds
                && whole.intersects(&src)
                && !(tile_is_src(dr.r0, src.r0, src.rows(), nr)
                    && tile_is_src(dr.c0, src.c0, src.cols(), nc))
            {
                return Err(EditError::Compile(
                    "This selection isn't valid. Make sure the copy and paste areas don't overlap unless they are the same size and shape."
                        .into(),
                ));
            }
            self.model.guard_merges_rect(ds, whole)?;
            self.model.guard_arrays_rect(ds, whole)?;
            if ss == ds && whole.intersects(&src) {
                self.model.guard_arrays_rect(ss, src)?;
            }
            self.remove_arrays_in(ds, whole);
        }
        let tiles: Vec<CellAddr> = (0..nr)
            .flat_map(|ti| {
                (0..nc).map(move |tj| {
                    CellAddr::new(ds, dr.r0 + ti * src.rows(), dr.c0 + tj * src.cols())
                })
            })
            .collect();
        let pairs = self.model.share_pairs(ss, src, &tiles);
        self.with_shares(&pairs, false, |this| {
            let mut report = RecalcReport::default();
            for (k, &to) in tiles.iter().enumerate() {
                let r = this.with_op(Op::DeferPasteRecalc, k + 1 < tiles.len(), |this| {
                    this.copy_range_tile(ss, src, to, None)
                });
                let r = r?;
                report.add_sheets(&r);
                report.changed.extend(r.changed);
                report.evaluations += r.evaluations;
            }
            let all = Rect::new(
                dr.r0,
                dr.c0,
                dr.r0 + nr * src.rows() - 1,
                dr.c0 + nc * src.cols() - 1,
            );
            this.cfv_copy(ss, src, ds, all, false, true);
            Ok(report)
        })
    }
}
impl Workbook {
    pub fn remove_merge(&mut self, sheet: SheetId, r: Rect) {
        self.model.merges.retain(|(s, x)| !(*s == sheet && *x == r));
        calc::rect_changed(&mut self.book_mut(), sheet, r);
    }

    pub fn import_merge(&mut self, sheet: SheetId, r: Rect) {
        if r.r0 != r.r1 || r.c0 != r.c1 {
            self.put_merge(sheet, r);
        }
    }

    pub(crate) fn put_merge(&mut self, sheet: SheetId, r: Rect) {
        self.model
            .merges
            .retain(|(s, x)| !(*s == sheet && x.intersects(&r)));
        self.model.merges.push((sheet, r));
        calc::rect_changed(&mut self.book_mut(), sheet, r);
    }

    pub(crate) fn paste_blocks(&mut self, plan: PasteBlocks) {
        self.paste_arrays(plan.arrays);
        for m in plan.merges {
            debug_assert!(inside(&m, &plan.dest));
            self.model.merges.push((plan.dest_sheet, m));
            calc::rect_changed(&mut self.book_mut(), plan.dest_sheet, m);
        }
    }
}
