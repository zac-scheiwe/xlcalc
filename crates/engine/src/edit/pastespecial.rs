use crate::op::notice;
use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Value;
use xlcalc_fnlib::coerce;
use xlcalc_formula::formula::{Formula, Node};
use xlcalc_model::pastespecial::*;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError, Entry};
use xlcalc_numfmt::LimPrec;
use xlcalc_parser::ast::{BinOp, UnaryOp};
impl Workbook {
    pub(crate) fn moved_formula(&self, fid: u32, to: CellAddr, transpose: Option<Rect>) -> Formula {
        let f = self.model.formula(fid);
        let from = f.addr;
        let root = xlcalc_formula::edit_geom::edit_refs(&f.formula.root, &mut |sh, cref| {
            if let Some(src) = transpose {
                match transpose_ref(cref, sh, from, to, src) {
                    Some(c) => xlcalc_formula::edit_geom::RefEdit::Set(sh.clone(), c),
                    None => xlcalc_formula::edit_geom::RefEdit::Dead(sh.clone()),
                }
            } else {
                self.model.copy_ref_edit(sh, cref, from, to)
            }
        });
        let root = if transpose.is_some() {
            root
        } else {
            self.model.copy_struct_cols(&root, from, to, true)
        };
        Formula {
            root,
            volatile: f.formula.volatile,
            dynamic: f.formula.dynamic.clone(),
            summary: Default::default(),
        }
    }

    pub fn paste_special(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::PasteSpecial, |wb| {
            wb.note_changed(dst_sheet, &[notice::paste_area(src, dst)]);
            wb.paste_special_run(src_sheet, src, dst_sheet, dst, spec)
        })
    }

    pub fn paste_special_keep_borders(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        let (lr, lc) = if spec.transpose {
            (src.cols(), src.rows())
        } else {
            (src.rows(), src.cols())
        };
        let reach = Rect::new(
            dst.r0,
            dst.c0,
            dst.r1.max(dst.r0 + lr - 1).min(MAX_ROWS - 1),
            dst.c1.max(dst.c0 + lc - 1).min(MAX_COLS - 1),
        );
        let kept: Vec<(u32, u32, xlcalc_core::style::Borders)> = if reach.cell_count() <= 1 << 20 {
            (reach.r0..=reach.r1)
                .flat_map(|r| (reach.c0..=reach.c1).map(move |c| (r, c)))
                .map(|(r, c)| {
                    let b = self
                        .model
                        .cell_style(CellAddr::new(dst_sheet, r, c))
                        .borders
                        .clone();
                    (r, c, b)
                })
                .collect()
        } else {
            Vec::new()
        };
        let report = self.paste_special(src_sheet, src, dst_sheet, dst, spec)?;
        for (r, c, b) in kept {
            if self
                .model
                .cell_style(CellAddr::new(dst_sheet, r, c))
                .borders
                != b
            {
                self.model.apply_style_with(
                    dst_sheet,
                    Rect::cell(r, c),
                    &|s: &xlcalc_core::style::Style| xlcalc_core::style::Style {
                        borders: b.clone(),
                        ..s.clone()
                    },
                );
            }
        }
        Ok(report)
    }

    pub fn paste_number_formats(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        transpose: bool,
    ) {
        if self.model.sheet(src_sheet).is_none() || self.model.sheet(dst_sheet).is_none() {
            return;
        }
        let (lr, lc) = if transpose {
            (src.cols(), src.rows())
        } else {
            (src.rows(), src.cols())
        };
        let ok_r = dst.rows().is_multiple_of(lr) || dst.rows() == 1;
        let ok_c = dst.cols().is_multiple_of(lc) || dst.cols() == 1;
        let (reps_r, reps_c) = if ok_r && ok_c {
            ((dst.rows() / lr).max(1), (dst.cols() / lc).max(1))
        } else {
            (1, 1)
        };
        let mut jobs: Vec<(CellAddr, Arc<str>, bool, bool)> = Vec::new();
        for i in 0..src.rows() {
            for j in 0..src.cols() {
                let s = self
                    .model
                    .cell_style(CellAddr::new(src_sheet, src.r0 + i, src.c0 + j));
                let (fmt, custom, implicit) =
                    (s.number_format.clone(), s.custom_code, s.implicit_general);
                let (di, dj) = if transpose { (j, i) } else { (i, j) };
                for tr in 0..reps_r {
                    for tc in 0..reps_c {
                        let (r, c) = (dst.r0 + tr * lr + di, dst.c0 + tc * lc + dj);
                        if r < MAX_ROWS && c < MAX_COLS {
                            jobs.push((
                                CellAddr::new(dst_sheet, r, c),
                                fmt.clone(),
                                custom,
                                implicit,
                            ));
                        }
                    }
                }
            }
        }
        self.command(Command::Format, |wb| {
            for (at, fmt, custom, implicit) in &jobs {
                wb.model.apply_style_with(
                    at.sheet,
                    Rect::cell(at.row, at.col),
                    &|s: &xlcalc_core::style::Style| xlcalc_core::style::Style {
                        number_format: fmt.clone(),
                        custom_code: *custom,
                        implicit_general: *implicit,
                        ..s.clone()
                    },
                );
            }
            RecalcReport::default()
        });
    }

    fn paste_special_run(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        self.model.session.fill_selected.remove(&dst_sheet);
        let r = self.paste_special_body(src_sheet, src, dst_sheet, dst, spec);
        if r.is_ok() {
            self.view_clipboard_op(dst_sheet, dst.r0, dst.c0);
            self.model.view_touch_paste(dst_sheet, src, dst);
        }
        r
    }

    fn paste_special_body(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        if spec.what == PasteWhat::Validation {
            self.paste_validation(src_sheet, src, dst_sheet, dst);
            return Ok(RecalcReport::default());
        }
        let pending =
            self.model.totals_pending(src_sheet, src) || self.model.totals_pending(dst_sheet, dst);

        let block = if dst.is_cell() {
            let (h, w) = (src.rows(), src.cols());
            let (h, w) = if spec.transpose { (w, h) } else { (h, w) };
            Rect::new(dst.r0, dst.c0, dst.r0 + h - 1, dst.c0 + w - 1)
        } else {
            dst
        };
        let r = self.with_paste_block((dst_sheet, block), |this| {
            this.paste_special_raw(src_sheet, src, dst_sheet, dst, spec)
        });
        self.paste_headers_pass(dst_sheet, block);
        if r.is_ok() && matches!(spec.what, PasteWhat::All | PasteWhat::Formats) && !spec.transpose
        {
            let to = Rect::new(
                dst.r0,
                dst.c0,
                dst.r1.max(dst.r0 + src.rows() - 1),
                dst.c1.max(dst.c0 + src.cols() - 1),
            );
            self.cfv_copy(
                src_sheet,
                src,
                dst_sheet,
                to,
                false,
                spec.what == PasteWhat::All,
            );
        }
        if r.is_ok()
            && matches!(
                spec.what,
                PasteWhat::All | PasteWhat::Formulas | PasteWhat::Values
            )
        {
            let (lr, lc) = if spec.transpose {
                (src.cols(), src.rows())
            } else {
                (src.rows(), src.cols())
            };
            let reach = Rect::new(
                dst.r0,
                dst.c0,
                dst.r1.max(dst.r0 + lr - 1),
                dst.c1.max(dst.c0 + lc - 1),
            );
            self.paste_ends_calc(dst_sheet, reach);
        }
        if pending {
            self.restore_totals(src_sheet, src, None);
            self.restore_totals(dst_sheet, dst, Some(dst));
        }

        if r.is_ok() {
            self.notify_cell_change(dst_sheet);
        }
        r
    }

    pub(crate) fn paste_special_raw(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        if let Some(Ok((steps, _, _))) =
            self.view_copy_plan(src_sheet, src, dst_sheet, dst, spec.transpose, true)
        {
            if steps.len() > 1 || steps[0].0 != src {
                let mut report = RecalcReport::default();
                for (run, to) in steps {
                    let (dr, dc) = if spec.transpose {
                        (run.cols(), run.rows())
                    } else {
                        (run.rows(), run.cols())
                    };
                    let d = Rect::new(to.row, to.col, to.row + dr - 1, to.col + dc - 1);
                    let r = self.paste_special_one(src_sheet, run, dst_sheet, d, spec)?;
                    report.changed.extend(r.changed);
                    report.evaluations += r.evaluations;
                }
                return Ok(report);
            }
        }
        self.paste_special_one(src_sheet, src, dst_sheet, dst, spec)
    }

    pub(crate) fn paste_special_one(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        if matches!(spec.what, PasteWhat::All | PasteWhat::Formulas) {
            self.names_follow(src_sheet, src, dst_sheet, true);
        }
        let r = self.paste_special_impl(src_sheet, src, dst_sheet, dst, spec);
        if r.is_ok()
            && matches!(spec.what, PasteWhat::All | PasteWhat::Formats)
            && (spec.op == PasteOp::None || spec.what == PasteWhat::Formats)
        {
            self.paste_merges(src_sheet, src, dst_sheet, dst, spec.transpose);
        }
        r
    }

    fn paste_merges(&mut self, ss: SheetId, src: Rect, ds: SheetId, dst: Rect, transpose: bool) {
        let ms: Vec<Rect> = self
            .model
            .merges(ss)
            .into_iter()
            .filter(|m| src.contains(m.r0, m.c0))
            .map(|m| Rect::new(m.r0, m.c0, m.r1.min(src.r1), m.c1.min(src.c1)))
            .filter(|m| !m.is_cell())
            .collect();
        if ms.is_empty() {
            return;
        }
        let (lr, lc) = if transpose {
            (src.cols(), src.rows())
        } else {
            (src.rows(), src.cols())
        };
        let ok_r = dst.rows().is_multiple_of(lr) || dst.rows() == 1;
        let ok_c = dst.cols().is_multiple_of(lc) || dst.cols() == 1;
        let (reps_r, reps_c) = if ok_r && ok_c {
            ((dst.rows() / lr).max(1), (dst.cols() / lc).max(1))
        } else {
            (1, 1)
        };
        for rr in 0..reps_r {
            for rc in 0..reps_c {
                let (br, bc) = (dst.r0 + rr * lr, dst.c0 + rc * lc);
                for m in &ms {
                    let (i0, j0, i1, j1) =
                        (m.r0 - src.r0, m.c0 - src.c0, m.r1 - src.r0, m.c1 - src.c0);
                    let r = if transpose {
                        Rect::new(br + j0, bc + i0, br + j1, bc + i1)
                    } else {
                        Rect::new(br + i0, bc + j0, br + i1, bc + j1)
                    };
                    self.put_merge(ds, r);
                }
            }
        }
    }

    fn paste_special_impl(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
        spec: &PasteSpecial,
    ) -> Result<RecalcReport, EditError> {
        self.model.sheet(src_sheet).ok_or(EditError::NoSuchSheet)?;
        self.model.sheet(dst_sheet).ok_or(EditError::NoSuchSheet)?;
        let (lr, lc) = if spec.transpose {
            (src.cols(), src.rows())
        } else {
            (src.rows(), src.cols())
        };

        let mut dst = dst;
        let mut keep_merge_one = false;
        let mut dst_merge: Option<Rect> = None;
        if spec.what != PasteWhat::Values && dst.is_cell() {
            dst_merge = self
                .model
                .merges(dst_sheet)
                .into_iter()
                .find(|m| m.contains(dst.r0, dst.c0));
        }
        if let Some(m) = dst_merge {
            if spec.what == PasteWhat::All && lr == 1 && lc == 1 {
                keep_merge_one = true;
                dst = Rect::new(m.r0, m.c0, m.r0, m.c0);
            } else {
                dst = m;
            }
        }

        let ok_r = dst.rows().is_multiple_of(lr) || dst.rows() == 1;
        let ok_c = dst.cols().is_multiple_of(lc) || dst.cols() == 1;
        let (reps_r, reps_c) = if ok_r && ok_c {
            ((dst.rows() / lr).max(1), (dst.cols() / lc).max(1))
        } else {
            (1, 1)
        };
        if dst.r0 as u64 + (reps_r * lr) as u64 > MAX_ROWS as u64
            || dst.c0 as u64 + (reps_c * lc) as u64 > MAX_COLS as u64
        {
            return Err(EditError::Compile(
                "paste area does not fit on the sheet".into(),
            ));
        }

        if (reps_r as u64 * lr as u64) * (reps_c as u64 * lc as u64)
            > xlcalc_model::workbook::MAX_ARRAY_CELLS
            && spec.what != PasteWhat::Formats
        {
            return Err(EditError::Compile("The paste area is too large.".into()));
        }
        let only_formats = spec.what == PasteWhat::Formats;

        if spec.transpose
            && src_sheet == dst_sheet
            && dst.r0 <= src.r1
            && src.r0
                < dst.r0
                    + if only_formats {
                        if dst.is_cell() {
                            lr
                        } else {
                            dst.rows()
                        }
                    } else {
                        reps_r * lr
                    }
            && dst.c0 <= src.c1
            && src.c0
                < dst.c0
                    + if only_formats {
                        if dst.is_cell() {
                            lc
                        } else {
                            dst.cols()
                        }
                    } else {
                        reps_c * lc
                    }
        {
            return Err(EditError::Compile(
                "This selection isn't valid. Make sure the copy and paste areas don't overlap unless they are the same size and shape."
                    .into(),
            ));
        }

        let tile_is_src = |a0: u32, s0: u32, l: u32, reps: u32| {
            s0 >= a0 && (s0 - a0).is_multiple_of(l) && (s0 - a0) / l < reps
        };
        if !spec.transpose
            && reps_r * reps_c > 1
            && src_sheet == dst_sheet
            && src.intersects(&Rect::new(
                dst.r0,
                dst.c0,
                dst.r0 + reps_r * lr - 1,
                dst.c0 + reps_c * lc - 1,
            ))
            && !(tile_is_src(dst.r0, src.r0, lr, reps_r) && tile_is_src(dst.c0, src.c0, lc, reps_c))
        {
            return Err(EditError::Compile(
                "This selection isn't valid. Make sure the copy and paste areas don't overlap unless they are the same size and shape."
                    .into(),
            ));
        }

        let target = Rect::new(
            dst.r0,
            dst.c0,
            dst.r0 + reps_r * lr - 1,
            dst.c0 + reps_c * lc - 1,
        );

        if spec.op != PasteOp::None && spec.what != PasteWhat::Formats {
            let hit = self.model.formula_ids().any(|f| {
                let c = self.model.formula(f);
                c.addr.sheet == dst_sheet
                    && (c
                        .spill
                        .is_some_and(|s| !s.is_cell() && s.intersects(&target))
                        || (target.contains(c.addr.row, c.addr.col)
                            && self
                                .model
                                .sheet(dst_sheet)
                                .is_some_and(|s| s.spills.is_blocked(f))))
            });
            if hit {
                return Err(xlcalc_model::cse_model::part_of_array());
            }
        }
        let orig_tables: Vec<Rect> = self.model.tables.iter().map(|t| t.rect).collect();
        let (unmerge, suspend) =
            self.model
                .guard_paste_merges(dst_sheet, target, dst, keep_merge_one, spec)?;
        let arrays = self.paste_special_arrays(src_sheet, src, dst_sheet, target, spec)?;
        for m in unmerge {
            self.remove_merge(dst_sheet, m);
        }

        self.model.suspend_merges(dst_sheet, &suspend, true);

        let live = spec.op != PasteOp::None
            && spec.what != PasteWhat::Formulas
            && src_sheet == dst_sheet
            && src.intersects(&target);
        let mut live_from: Vec<CellAddr> = Vec::new();
        let mut plan: Vec<(CellAddr, Act)> = Vec::with_capacity(
            (reps_r as usize * lr as usize * reps_c as usize * lc as usize).min(1 << 22),
        );
        let mut fmt_pairs: Vec<(CellAddr, CellAddr)> = Vec::new();
        for rr in 0..reps_r {
            for rc in 0..reps_c {
                for i in 0..lr {
                    for j in 0..lc {
                        let (sr, sc) = if spec.transpose {
                            (src.r0 + j, src.c0 + i)
                        } else {
                            (src.r0 + i, src.c0 + j)
                        };
                        let to =
                            CellAddr::new(dst_sheet, dst.r0 + rr * lr + i, dst.c0 + rc * lc + j);
                        let from = CellAddr::new(src_sheet, sr, sc);
                        let act = if live {
                            live_from.push(from);
                            Act::Skip
                        } else {
                            self.paste_cell(from, to, spec, src)
                        };

                        let skipped = spec.skip_blanks && self.model.src_blank(from);
                        if spec.what != PasteWhat::Values
                            && spec.what != PasteWhat::Formulas
                            && !keep_merge_one
                            && !skipped
                        {
                            fmt_pairs.push((from, to));
                        }
                        plan.push((to, act));
                    }
                }
            }
        }
        if spec.what == PasteWhat::Formats && (dst.rows() > 1 || dst.cols() > 1) {
            let cells = dst.rows() as u64 * dst.cols() as u64;
            if cells <= (1 << 20) {
                fmt_pairs.clear();
                for r in 0..dst.rows() {
                    for c in 0..dst.cols() {
                        let (i, j) = (r % lr, c % lc);
                        let (sr, sc) = if spec.transpose {
                            (src.r0 + j, src.c0 + i)
                        } else {
                            (src.r0 + i, src.c0 + j)
                        };
                        let from = CellAddr::new(src_sheet, sr, sc);
                        if spec.skip_blanks && self.model.src_blank(from) {
                            continue;
                        }
                        fmt_pairs.push((from, CellAddr::new(dst_sheet, dst.r0 + r, dst.c0 + c)));
                    }
                }
            }
        }
        self.model.fmt_copy_pairs(&fmt_pairs);
        let mut report = RecalcReport::default();
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;

        let mut order: Vec<(usize, (CellAddr, Act))> = plan.into_iter().enumerate().collect();
        if live && (dst.r0, dst.c0) > (src.r0, src.c0) {
            order.reverse();
        }
        if !live
            && suspend.is_empty()
            && self.bulk_paste_applies(dst_sheet, target, spec, order.len())
        {
            self.paste_values_bulk(dst_sheet, target, std::mem::take(&mut order), &mut report);
        }
        for (k, (to, act)) in order {
            let act = if live {
                self.paste_cell(live_from[k], to, spec, src)
            } else {
                act
            };
            match act {
                Act::Skip => continue,
                Act::SetCalc(v) => {
                    self.set_value(to, v);
                }
                Act::Set(v) => {
                    let v = match v {
                        Value::Number(n)
                            if spec.op != PasteOp::None && self.model.precision_as_displayed() =>
                        {
                            Value::Number(self.model.precision_value(to, n, LimPrec::Cell))
                        }
                        v => v,
                    };
                    self.set_value_exact(to, v);
                }
                Act::Shared(formula, shown) => {
                    let text = if self.calc.options.eager_text {
                        xlcalc_model::workbook::FormulaText::Printed(
                            self.book().print_node(&formula.root, to),
                        )
                    } else {
                        xlcalc_model::workbook::FormulaText::Pure
                    };
                    self.model.templates.hits += 1;
                    self.set_compiled_formula(to, formula, text);
                    if let Some(fid) = self.model.formula_at(to) {
                        self.model.formula_mut(fid).value = shown;
                    }
                }
                Act::Formula(formula, shown) => {
                    let text = self.book().print_node(&formula.root, to);
                    let non_flipping = formula.dynamic.get() == Some(false);
                    self.set_compiled_formula(to, Arc::new(*formula), text);
                    if let Some(fid) = self.model.formula_at(to) {
                        if non_flipping && spec.op != PasteOp::None {
                            self.model.note_formula_value(fid);
                            self.model.cold_mut(fid).legacy_entry = true;
                        }
                        if let Some(shown) = shown {
                            self.model.formula_mut(fid).value = shown;
                        }
                    }
                }
            }
            report.changed.push(to);
        }
        self.paste_arrays(arrays);
        if self
            .model
            .tables
            .iter()
            .map(|t| t.rect)
            .ne(orig_tables.iter().copied())
        {
            self.model.fmt_copy_pairs(&fmt_pairs);
        }

        if spec.what == PasteWhat::Formats {
            let over: Vec<xlcalc_model::workbook::FormulaId> = self
                .model
                .formula_ids()
                .filter(|&f| {
                    let a = self.model.formula(f).addr;
                    a.sheet == dst_sheet && target.contains(a.row, a.col)
                })
                .collect();
            for f in over {
                calc::mark_dirty(&mut self.book_mut(), f);
            }

            self.mark_area_dependents(dst_sheet, (target.r0, target.c0, target.r1, target.c1));
        }
        self.model.suspend_merges(dst_sheet, &suspend, false);
        self.model.settings.mode = mode;
        if mode == CalcMode::Automatic {
            let r = self.recalc_applied();
            report.evaluations = r.evaluations;
            report.circular = r.circular;
            report.add_sheets(&r);
            report.changed.extend(r.changed);
        }

        let headers: Vec<CellAddr> = report
            .changed
            .iter()
            .copied()
            .filter(|a| {
                self.model.tables.iter().any(|t| {
                    t.sheet == a.sheet
                        && t.header_row() == Some(a.row)
                        && (t.rect.c0..=t.rect.c1).contains(&a.col)
                }) && self.model.formula_at(*a).is_some()
            })
            .collect();
        for a in headers {
            let v = self.book().value(a);
            let text = self.header_text(a, &v);
            self.set_value(a, Value::from(text.as_str()));
        }

        if spec.what != PasteWhat::Formats {
            if let Some((ti, rect, rows, edge)) = self.model.paste_growth(
                dst_sheet,
                target,
                None,
                Some(&orig_tables),
                Some((src_sheet, src)),
                true,
            ) {
                let info = crate::edit::moves::PasteInfo {
                    block: target,
                    carries_fmt: matches!(spec.what, PasteWhat::All | PasteWhat::Formats),
                    protect_blanks: !edge,
                };
                self.grow_table_by_paste(ti, rect, rows, Some(info));
            }
        }
        if spec.what == PasteWhat::All
            && spec.op == PasteOp::None
            && !spec.skip_blanks
            && !spec.transpose
        {
            self.paste_copies_table(src_sheet, src, dst_sheet, target);
        }
        Ok(calc::finish_report(report))
    }
}
impl Workbook {
    fn bulk_paste_applies(
        &self,
        sheet: SheetId,
        target: Rect,
        spec: &PasteSpecial,
        cells: usize,
    ) -> bool {
        let st = &self.calc.state;
        cells > 512
            && !self.edit_options.no_bulk_paste
            && spec.what == PasteWhat::Values
            && spec.op == PasteOp::None
            && self.model.tables.is_empty()
            && self.model.data_tables.is_empty()
            && st.circular.is_empty()
            && !st.walk.in_use()
            && !st.defer_host
            && !st.stale_tables
            && st.creation.is_none()
            && self.model.sheet(sheet).is_some_and(|sh| {
                sh.spills.outside.is_empty() && sh.spills.anchors_wanting_rect(&target).is_empty()
            })
            && (!self.model.has_arrays()
                || self
                    .model
                    .array_blocks(sheet)
                    .iter()
                    .all(|(_, b)| !b.intersects(&target)))
            && self
                .model
                .merges(sheet)
                .iter()
                .all(|m| !m.intersects(&target))
    }

    fn paste_values_bulk(
        &mut self,
        sheet: SheetId,
        target: Rect,
        order: Vec<(usize, (CellAddr, Act))>,
        report: &mut RecalcReport,
    ) {
        self.edit_stats.bulk_pastes += 1;
        if let Some(sh) = self.model.sheet_mut(sheet) {
            sh.spills.touch();
        }
        let cap = order.len().min(self.model.formulas.len()).min(1 << 16);
        let outer_drop = self.calc.state.drop_later.replace(Vec::with_capacity(cap));
        self.calc.graph.begin_removals();
        let mut noted: Vec<CellAddr> = Vec::with_capacity(order.len());
        let mut edits = 0u32;
        for (_, (to, act)) in order {
            let (v, calculated) = match act {
                Act::Set(v) => (v, false),
                Act::SetCalc(v) => (v, true),
                _ => continue,
            };
            edits += 1;
            report.changed.push(to);
            if v.is_blank() {
                let had = self.remove_cell(to);
                if had
                    || self
                        .model
                        .ever_used(sheet)
                        .is_some_and(|u| u.contains(to.row, to.col))
                {
                    noted.push(to);
                }
                continue;
            }
            let v = match v {
                Value::Number(x) if !x.is_finite() => Value::Error(xlcalc_core::XlError::NUM),
                v => v,
            };
            let v = if calculated {
                self.precision_const(to, v)
            } else {
                v
            };
            self.remove_cell(to);
            self.model
                .sheet_mut(sheet)
                .unwrap()
                .cells
                .set(to.row, to.col, Entry::Const(v));
            noted.push(to);
        }
        self.calc.graph.end_removals();
        if noted.len() as u64 == target.rows() as u64 * target.cols() as u64 {
            self.edit_stats.bulk_paste_rects += 1;
            calc::rect_cleared(&mut self.book_mut(), sheet, target);
        } else {
            for a in noted {
                calc::cell_changed(&mut self.book_mut(), a);
            }
        }
        if edits > 0 {
            self.calc.sbr.edits += edits - 1;
            self.sbr_unknown();
        }

        self.calc.state.pass += edits;

        if let Some(gone) = std::mem::replace(&mut self.calc.state.drop_later, outer_drop) {
            match self.calc.state.drop_later.as_mut() {
                Some(outer) => outer.extend(gone),
                None if !gone.is_empty() => rayon::spawn(move || drop(gone)),
                None => {}
            }
        }
    }

    fn paste_cell(&self, from: CellAddr, to: CellAddr, spec: &PasteSpecial, src: Rect) -> Act {
        let entry = self
            .model
            .sheet(from.sheet)
            .and_then(|s| s.cells.get(from.row, from.col))
            .cloned();
        if spec.what == PasteWhat::Formats {
            return Act::Skip;
        }
        let values_only = spec.what == PasteWhat::Values;

        let value = || self.book().value(from);
        let blank = match &entry {
            None => !values_only || matches!(value(), Value::Blank),
            Some(_) => false,
        };
        if blank && spec.skip_blanks && !self.model.in_merge(from) {
            return Act::Skip;
        }
        if spec.op == PasteOp::None {
            return match entry {
                _ if blank => Act::Set(Value::Blank),
                Some(Entry::Formula(_)) if values_only => Act::SetCalc(value()),
                _ if values_only => Act::Set(value()),
                Some(Entry::Const(v)) => Act::Set(v),
                Some(Entry::Formula(fid)) => {
                    let shown = self.model.formula(fid).value_at(from.row, from.col);
                    let f = self.model.formula(fid);
                    if !spec.transpose
                        && !self.calc.options.no_template
                        && f.formula.dynamic.get().is_some()
                        && xlcalc_formula::formula_print::pure(&f.formula.root)
                        && xlcalc_formula::edit_geom::copy_keeps_tree(&f.formula.root, to)
                    {
                        return Act::Shared(f.formula.clone(), shown);
                    }
                    Act::Formula(
                        Box::new(self.moved_formula(fid, to, spec.transpose.then_some(src))),
                        Some(shown),
                    )
                }
                None => Act::Set(Value::Blank),
            };
        }
        let env = self.book().input_env();
        let num = |v: &Value| -> Option<f64> {
            match v {
                Value::Number(n) => Some(*n),
                Value::Text(_) => coerce::to_number(v, env).ok(),
                _ => None,
            }
        };

        let dest_is_formula = matches!(
            self.model
                .sheet(to.sheet)
                .and_then(|s| s.cells.get(to.row, to.col)),
            Some(Entry::Formula(_))
        );

        enum Operand {
            Lit(f64),
            Formula(Box<Formula>),
        }
        let operand = if blank {
            Operand::Lit(0.0)
        } else {
            match &entry {
                Some(Entry::Formula(fid)) if !values_only => {
                    Operand::Formula(Box::new(self.moved_formula(
                        *fid,
                        to,
                        (spec.transpose && !dest_is_formula).then_some(src),
                    )))
                }
                _ => {
                    let v = match &entry {
                        Some(Entry::Const(v)) if !values_only => v.clone(),
                        _ => value(),
                    };

                    let n = match (&entry, &v) {
                        (Some(Entry::Formula(_)), Value::Bool(b)) => Some(f64::from(*b)),
                        _ => num(&v),
                    };
                    match n {
                        Some(n) => Operand::Lit(n),
                        None => return Act::Skip,
                    }
                }
            }
        };
        enum Dest {
            Num(f64),
            Formula(Box<Formula>),
        }
        let dest_entry = self
            .model
            .sheet(to.sheet)
            .and_then(|s| s.cells.get(to.row, to.col))
            .cloned();
        let dest = match dest_entry {
            None => {
                if blank {
                    return Act::Skip;
                }
                Dest::Num(0.0)
            }
            Some(Entry::Const(v)) => match num(&v) {
                Some(n) => Dest::Num(n),
                None => return Act::Skip,
            },
            Some(Entry::Formula(fid)) => {
                let f = self.model.formula(fid);
                Dest::Formula(Box::new(Formula {
                    root: f.formula.root.clone(),
                    volatile: f.formula.volatile,
                    dynamic: f.formula.dynamic.clone(),
                    summary: Default::default(),
                }))
            }
        };
        let op = match spec.op {
            PasteOp::Add => BinOp::Add,
            PasteOp::Sub => BinOp::Sub,
            PasteOp::Mul => BinOp::Mul,
            _ => BinOp::Div,
        };
        let dest_formula = matches!(dest, Dest::Formula(_));

        let lit_operand = matches!(operand, Operand::Lit(_));
        match (dest, operand) {
            (Dest::Num(n), Operand::Lit(s)) => Act::Set(xlcalc_calc::eval::ops::arith(op, n, s)),
            (dest, operand) => {
                let (left, lv) = match dest {
                    Dest::Num(n) => (Node::Lit(Value::Number(n)), false),
                    Dest::Formula(f) => (Node::Paren(Box::new(f.root)), f.volatile),
                };
                let (right, rv) = match operand {
                    Operand::Lit(s) => (Node::Lit(Value::Number(s)), false),
                    Operand::Formula(f) => (Node::Paren(Box::new(f.root)), f.volatile),
                };
                let mut formula = Formula {
                    root: Node::Binary(op, Box::new(left), Box::new(right)),
                    volatile: lv || rv,
                    dynamic: Default::default(),
                    summary: Default::default(),
                };
                if dest_formula && lit_operand {
                } else if dest_formula {
                    formula.dynamic.set(false);
                } else {
                    formula.root = Node::Unary(UnaryOp::ArrayZero, Box::new(formula.root));
                }
                Act::Formula(
                    Box::new(formula),
                    Some(if dest_is_formula {
                        self.book().value(to)
                    } else {
                        Value::Number(0.0)
                    }),
                )
            }
        }
    }
}
