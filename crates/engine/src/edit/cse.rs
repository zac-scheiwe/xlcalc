use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::cse_eval::lift_to_block;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::cse_model::{inside, part_of_array};
use xlcalc_model::merge_edit::ArrayPaste;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{EditError, FormulaId};
impl Workbook {
    fn copied_formula(
        &self,
        fid: FormulaId,
        to: CellAddr,
    ) -> Arc<xlcalc_formula::formula::Formula> {
        let f = &self.model.formula(fid).formula;
        let root = xlcalc_formula::edit_geom::map_refs(&f.root, &mut |_, cref| {
            Some(
                xlcalc_formula::formula_print::cref_text(cref, to)
                    .map(|_| xlcalc_formula::edit_geom::normalize_cref(cref, to)),
            )
        });
        Arc::new(xlcalc_formula::formula::Formula {
            root,
            volatile: f.volatile,
            dynamic: f.dynamic.clone(),
            summary: Default::default(),
        })
    }
}
impl Workbook {
    pub fn set_array_formula(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        text: &str,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::ArrayEntry, |wb| {
            wb.note_changed(sheet, &[rect]);
            wb.set_array_formula_run(sheet, rect, text)
        })
    }

    fn set_array_formula_run(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        text: &str,
    ) -> Result<RecalcReport, EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }

        if let Ok((f, _)) = self.model.compile_normalized(
            text.strip_prefix('=').unwrap_or(text),
            CellAddr::new(sheet, rect.r0, rect.c0),
            self.book().compile_env(),
        ) {
            self.note_hidden_in(&f.root, Some(CellAddr::new(sheet, rect.r0, rect.c0)));
        }

        let rect = if rect.is_cell() {
            self.model
                .array_at(CellAddr::new(sheet, rect.r0, rect.c0))
                .map(|(_, b)| b)
                .filter(|b| !b.is_cell())
                .unwrap_or(rect)
        } else {
            rect
        };

        if self.model.guard_arrays_rect(sheet, rect).is_err() {
            return Err(EditError::Compile(
                "Unable to set the FormulaArray property of the Range class".into(),
            ));
        }
        self.model.guard_merge_array(sheet, rect)?;
        let anchor = CellAddr::new(sheet, rect.r0, rect.c0);
        if !rect.is_cell()
            && self
                .model
                .tables
                .iter()
                .any(|t| t.sheet == sheet && t.rect.intersects(&rect))
        {
            return Err(EditError::Compile(
                "Multi-cell array formulas aren't allowed in tables".into(),
            ));
        }
        if rect.rows() as u64 * rect.cols() as u64 > xlcalc_model::workbook::MAX_ARRAY_CELLS {
            return Err(EditError::Compile(
                "Unable to set the FormulaArray property of the Range class".into(),
            ));
        }
        let body = text.strip_prefix('=').unwrap_or(text);
        let (formula, body) =
            self.model
                .compile_normalized(body, anchor, self.book().compile_env())?;
        let body = {
            let hd = self.calc.host_display();
            body.into_string(
                &self.model,
                hd.as_ref()
                    .map(|f| f as &xlcalc_formula::formula_print::HostDisplay),
                &formula.root,
                anchor,
            )
        };
        let formula = Arc::new(formula);

        if self.model.data_tables_overwritten(sheet, rect).is_err() {
            return Err(EditError::Compile(
                "Unable to set the FormulaArray property of the Range class".into(),
            ));
        }

        for (r, c) in self.model.cells_to_visit(sheet, rect) {
            let a = CellAddr::new(sheet, r, c);
            if self.remove_cell(a) {
                calc::cell_changed(&mut self.book_mut(), a);
            }
        }
        self.set_compiled_formula(anchor, formula, body);
        let fid = self.model.formula_at(anchor).unwrap();
        self.calc.state.topo += 1;
        self.model.formula_mut(fid).array = Some((rect.rows(), rect.cols()));

        self.model.formula(fid).formula.dynamic.set(false);
        self.model.arrays_seen |= !rect.is_cell();

        self.model.formula_mut(fid).value =
            lift_to_block(Value::Number(0.0), rect.rows(), rect.cols());
        if !rect.is_cell() {
            self.model
                .sheet_mut(sheet)
                .unwrap()
                .spills
                .set_active(fid, rect);
            self.model.formula_mut(fid).spill = Some(rect);
            calc::rect_changed(&mut self.book_mut(), sheet, rect);
        }

        let mut table_edit = false;
        if rect.is_cell() && !self.model.tables.is_empty() {
            let grows = self
                .table_expansion(anchor, true)
                .is_some_and(|(_, _, col)| col);
            self.table_auto_expand(anchor, true);
            self.header_edited(anchor);
            self.table_formula_under(anchor);
            if grows {
                self.calc.state.topo += 1;
                self.model.formula_mut(fid).array = None;
            }
            table_edit = true;
        }
        let mut report = if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
        {
            self.recalc_applied()
        } else {
            calc::recalc_only(&mut self.book_mut(), &[anchor])
        };
        report.changed.insert(0, anchor);

        if table_edit && self.table_calc_fill(anchor) {
            if let Some(fid) = self.model.formula_at(anchor) {
                self.calc.state.topo += 1;
                self.model.formula_mut(fid).array = None;
            }
        }
        Ok(calc::finish_report(report))
    }
}
impl Workbook {
    pub fn clear_range(&mut self, sheet: SheetId, rect: Rect) -> Result<RecalcReport, EditError> {
        self.command(Command::ClearContents, |wb| {
            wb.note_changed(sheet, &[rect]);
            wb.clear_range_run(sheet, rect)
        })
    }

    fn clear_range_run(&mut self, sheet: SheetId, rect: Rect) -> Result<RecalcReport, EditError> {
        if let Some(sh) = self.model.sheet_mut(sheet) {
            sh.spills.touch();
        }
        let pending = self.model.totals_pending(sheet, rect);
        let ending = self.model.calc_columns_covered(sheet, rect);

        let r = match self.model.view_visible_runs(sheet, rect) {
            Some(runs) => {
                let mut report = RecalcReport::default();
                let mut res = Ok(());
                for run in runs {
                    match self.clear_range_raw(sheet, run) {
                        Ok(x) => {
                            report.changed.extend(x.changed);
                            report.evaluations += x.evaluations;
                        }
                        Err(e) => {
                            res = Err(e);
                            break;
                        }
                    }
                }
                res.map(|()| report)
            }
            None => self.clear_range_raw(sheet, rect),
        };
        if r.is_ok() {
            self.model.end_calc_columns(&ending);
        }
        if pending {
            self.restore_totals(sheet, rect, Some(rect));
        }
        if r.is_ok() {
            self.notify_cell_change(sheet);
        }

        if let Ok(rep) = &r {
            let volatile_left = self
                .calc
                .state
                .volatile
                .iter()
                .chain(&self.calc.state.host_volatile)
                .any(|&f| {
                    self.model
                        .formulas
                        .get(f as usize)
                        .is_some_and(|c| c.as_ref().is_some_and(|c| c.addr.sheet == sheet))
                });
            let alive = volatile_left
                || rep
                    .changed
                    .iter()
                    .any(|&a| a.sheet == sheet && self.model.formula_at(a).is_some());
            if !alive {
                self.calc.notes.forget_calculated(sheet);
            }
        }
        r
    }

    fn clear_range_raw(&mut self, sheet: SheetId, rect: Rect) -> Result<RecalcReport, EditError> {
        let rect = Rect::new(
            rect.r0,
            rect.c0,
            rect.r1.min(xlcalc_core::address::MAX_ROWS - 1),
            rect.c1.min(xlcalc_core::address::MAX_COLS - 1),
        );
        if rect.r0 > rect.r1 || rect.c0 > rect.c1 {
            return Ok(RecalcReport::default());
        }
        self.model.guard_arrays_rect(sheet, rect)?;
        self.model.guard_merges_rect(sheet, rect)?;

        let table_rects: Vec<Rect> = self
            .model
            .data_tables
            .iter()
            .filter(|t| t.sheet == sheet)
            .map(|t| t.rect)
            .collect();
        self.model.data_tables_overwritten(sheet, rect)?;
        let report = RecalcReport::default();

        self.remove_arrays_in(sheet, rect);
        let visit = self.model.cells_to_visit(sheet, rect);

        let session = visit.len() > 512 && !self.model.tables.is_empty();

        let batch = visit.len() > 512 && !self.edit_options.no_bulk_clear;
        if batch {
            let cap = visit.len().min(self.model.formulas.len()).min(1 << 16);
            self.calc.state.drop_later = Some(Vec::with_capacity(cap));
        }
        let r = self.with_op(Op::HeaderSession, session, |wb| {
            wb.clear_visited(sheet, rect, visit, &table_rects, report)
        });
        if batch {
            if let Some(gone) = self.calc.state.drop_later.take() {
                if !gone.is_empty() {
                    rayon::spawn(move || drop(gone));
                }
            }
        }
        r
    }

    fn clear_visited(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        visit: Vec<(u32, u32)>,
        table_rects: &[Rect],
        mut report: RecalcReport,
    ) -> Result<RecalcReport, EditError> {
        self.drop_header_cache();
        let r = self.clear_visited_cells(sheet, rect, visit, table_rects, &mut report);
        self.drop_header_cache();
        if let Some(sh) = self.model.sheet_mut(sheet) {
            sh.cells.unwatch();
        }
        r.map(|()| report)
    }

    fn clear_visited_cells(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        visit: Vec<(u32, u32)>,
        table_rects: &[Rect],
        report: &mut RecalcReport,
    ) -> Result<(), EditError> {
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
            && visit.len() > 512
        {
            let edited = if self.bulk_clear_applies(sheet, &visit) {
                self.clear_cells_bulk(sheet, rect, visit)
            } else {
                let mut edited = Vec::new();
                for (r, c) in visit {
                    let a = CellAddr::new(sheet, r, c);
                    if self.clear_core(a) {
                        edited.push(a);
                    }
                }
                edited
            };
            if !edited.is_empty() {
                let r = self.after_edit(edited);
                report.add_sheets(&r);
                report.changed.extend(r.changed);
                report.evaluations += r.evaluations;
            }
            return Ok(());
        }
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual
            && visit.len() > 512
            && self.bulk_clear_applies(sheet, &visit)
            && self.manual_bulk_clear_applies(sheet, rect)
        {
            let edited = self.clear_cells_bulk_manual(sheet, rect, visit);
            report.changed.extend(edited);
            return Ok(());
        }
        let n = visit.len();
        self.one_pass(|wb| {
            for (i, (r, c)) in visit.into_iter().enumerate() {
                let a = CellAddr::new(sheet, r, c);

                let in_table = table_rects.iter().any(|t| t.contains(r, c));
                if i + 1 < n
                    && wb.model.formula_at(a).is_none()
                    && (in_table || matches!(wb.book().value(a), xlcalc_core::Value::Blank))
                {
                    if in_table {
                        wb.clear_core(a);
                    }
                    if in_table || wb.model.ever_used(sheet).is_some_and(|u| u.contains(r, c)) {
                        calc::cell_changed(&mut wb.book_mut(), a);
                    }
                    continue;
                }
                let r = wb.with_op(Op::HoldIter, i + 1 < n, |this| this.clear(a));
                report.add_sheets(&r);
                report.changed.extend(r.changed);
                report.evaluations += r.evaluations;
            }
        });
        Ok(())
    }

    fn bulk_clear_applies(&mut self, sheet: SheetId, visit: &[(u32, u32)]) -> bool {
        let st = &self.calc.state;
        !self.edit_options.no_bulk_clear
            && self.model.tables.is_empty()
            && self.model.data_tables.is_empty()
            && st.circular.is_empty()
            && !st.walk.in_use()
            && !st.defer_host
            && visit
                .iter()
                .all(|&(r, c)| self.model.clear_allowed(CellAddr::new(sheet, r, c)))
    }

    fn manual_bulk_clear_applies(&self, sheet: SheetId, rect: Rect) -> bool {
        self.calc.state.creation.is_none()
            && self.model.sheet(sheet).is_some_and(|sh| {
                sh.spills.outside.is_empty() && sh.spills.anchors_wanting_rect(&rect).is_empty()
            })
    }

    fn clear_cells_bulk(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        visit: Vec<(u32, u32)>,
    ) -> Vec<CellAddr> {
        self.remove_and_dirty(sheet, rect, visit, false)
    }

    fn clear_cells_bulk_manual(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        visit: Vec<(u32, u32)>,
    ) -> Vec<CellAddr> {
        let edited = self.remove_and_dirty(sheet, rect, visit, true);
        if !edited.is_empty() {
            self.calc.sbr.edits += edited.len() as u32 - 1;
            self.sbr_unknown();
        }

        self.calc.state.pass += edited.len() as u32;
        edited
    }

    fn remove_and_dirty(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        visit: Vec<(u32, u32)>,
        skip_blank: bool,
    ) -> Vec<CellAddr> {
        let used = self.model.ever_used(sheet);
        self.calc.graph.begin_removals();
        let mut noted: Vec<CellAddr> = Vec::new();
        let mut edited = Vec::with_capacity(visit.len());
        let n = visit.len();
        for (i, (r, c)) in visit.into_iter().enumerate() {
            let a = CellAddr::new(sheet, r, c);
            let in_used = used.is_some_and(|u| u.contains(r, c));
            if skip_blank
                && i + 1 < n
                && self.model.formula_at(a).is_none()
                && matches!(self.book().value(a), Value::Blank)
            {
                if in_used {
                    noted.push(a);
                }
                continue;
            }
            let had = self.remove_cell(a);

            if had || in_used {
                noted.push(a);
            }
            edited.push(a);
        }
        self.calc.graph.end_removals();
        let area = rect.rows() as u64 * rect.cols() as u64;
        self.edit_stats.bulk_clears += 1;
        if noted.len() as u64 == area {
            self.edit_stats.bulk_clear_rects += 1;
            calc::rect_cleared(&mut self.book_mut(), sheet, rect);
        } else {
            for a in noted {
                calc::cell_changed(&mut self.book_mut(), a);
            }
        }
        edited
    }
}
impl Workbook {
    pub(crate) fn paste_array_plan(
        &self,
        ss: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<ArrayPaste, EditError> {
        if !self.model.has_arrays() {
            return Ok(vec![]);
        }
        let dest = paste_dest(src, dst);
        let ds = dst.sheet;
        for (_, b) in self.model.array_blocks(ds) {
            if b.intersects(&dest) && !inside(&b, &dest) {
                return Err(part_of_array());
            }
            if ss == ds && b.intersects(&dest) && b.intersects(&src) && !inside(&b, &src) {
                return Err(part_of_array());
            }
        }
        self.array_copies(ss, src, dst)
    }

    fn array_copies(&self, ss: SheetId, src: Rect, dst: CellAddr) -> Result<ArrayPaste, EditError> {
        let ds = dst.sheet;
        let (dr, dc) = (
            dst.row as i64 - src.r0 as i64,
            dst.col as i64 - src.c0 as i64,
        );
        let mut plan = Vec::new();
        for (fid, b) in self.model.array_blocks(ss) {
            if let Some(i) = b.intersection(&src) {
                let at = CellAddr::new(ds, (i.r0 as i64 + dr) as u32, (i.c0 as i64 + dc) as u32);
                plan.push((at, self.copied_formula(fid, at), (i.rows(), i.cols())));
            }
        }

        for fid in self.model.formula_ids() {
            let f = self.model.formula(fid);
            if f.array == Some((1, 1)) && f.addr.sheet == ss && src.contains(f.addr.row, f.addr.col)
            {
                let at = CellAddr::new(
                    ds,
                    (f.addr.row as i64 + dr) as u32,
                    (f.addr.col as i64 + dc) as u32,
                );
                plan.push((at, self.copied_formula(fid, at), (1, 1)));
            }
        }
        Ok(plan)
    }

    pub(crate) fn remove_arrays_in(&mut self, sheet: SheetId, dest: Rect) {
        if !self.model.has_arrays() {
            return;
        }
        for (fid, b) in self.model.array_blocks(sheet) {
            if inside(&b, &dest) {
                let a = self.model.formula(fid).addr;
                if self.remove_cell(a) {
                    xlcalc_calc::calc::cell_changed(&mut self.book_mut(), a);
                }
            }
        }
    }

    pub(crate) fn paste_arrays(&mut self, plan: ArrayPaste) {
        for (at, formula, (rows, cols)) in plan {
            for r in at.row..at.row + rows {
                for c in at.col..at.col + cols {
                    let a = CellAddr::new(at.sheet, r, c);
                    if self.remove_cell(a) {
                        xlcalc_calc::calc::cell_changed(&mut self.book_mut(), a);
                    }
                }
            }
            let text = self.book().print_node(&formula.root, at);
            self.set_compiled_formula(at, formula.clone(), text);
            let nf = self.model.formula_at(at).unwrap();
            self.calc.state.topo += 1;
            self.model.formula_mut(nf).array = Some((rows, cols));
            self.model.formula(nf).formula.dynamic.set(false);
            self.model.arrays_seen |= rows * cols > 1;
            self.model.formula_mut(nf).value = lift_to_block(Value::Number(0.0), rows, cols);
            if rows * cols > 1 {
                let block = Rect::new(at.row, at.col, at.row + rows - 1, at.col + cols - 1);
                self.model
                    .sheet_mut(at.sheet)
                    .unwrap()
                    .spills
                    .set_active(nf, block);
                self.model.formula_mut(nf).spill = Some(block);
                xlcalc_calc::calc::rect_changed(&mut self.book_mut(), at.sheet, block);
            }
        }
    }

    pub(crate) fn paste_special_arrays(
        &mut self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        target: Rect,
        spec: &xlcalc_model::pastespecial::PasteSpecial,
    ) -> Result<ArrayPaste, EditError> {
        use xlcalc_model::pastespecial::{PasteOp, PasteWhat};
        if !self.model.has_arrays() {
            return Ok(vec![]);
        }
        for (_, b) in self.model.array_blocks(ds) {
            if b.intersects(&target) && (!inside(&b, &target) || spec.op != PasteOp::None) {
                return Err(part_of_array());
            }
        }
        let plain = spec.op == PasteOp::None && spec.what != PasteWhat::Values && !spec.transpose;

        let mut plan = vec![];
        if plain
            && ss == ds
            && target.intersects(&src)
            && self
                .model
                .array_blocks(ss)
                .iter()
                .any(|(_, b)| b.intersects(&target) && b.intersects(&src) && !inside(b, &src))
        {
            return Err(part_of_array());
        }
        if plain
            && target.rows().is_multiple_of(src.rows())
            && target.cols().is_multiple_of(src.cols())
        {
            for tr in 0..target.rows() / src.rows() {
                for tc in 0..target.cols() / src.cols() {
                    let at =
                        CellAddr::new(ds, target.r0 + tr * src.rows(), target.c0 + tc * src.cols());
                    plan.extend(self.array_copies(ss, src, at)?);
                }
            }
        }

        if spec.transpose
            && spec.op == PasteOp::None
            && spec.what != PasteWhat::Values
            && target.rows() == src.cols()
            && target.cols() == src.rows()
        {
            for (fid, b) in self.model.array_blocks(ss) {
                if inside(&b, &src) {
                    let at =
                        CellAddr::new(ds, target.r0 + (b.c0 - src.c0), target.c0 + (b.r0 - src.r0));
                    plan.push((
                        at,
                        Arc::new(self.moved_formula(fid, at, Some(src))),
                        (b.cols(), b.rows()),
                    ));
                }
            }
        }
        self.remove_arrays_in(ds, target);
        Ok(plan)
    }
}

pub(crate) fn paste_dest(src: Rect, dst: CellAddr) -> Rect {
    Rect::new(
        dst.row,
        dst.col,
        dst.row + src.rows() - 1,
        dst.col + src.cols() - 1,
    )
}

#[cfg(test)]
mod member_tests {
    use super::*;

    fn at(sheet: SheetId, row: u32, col: u32) -> CellAddr {
        CellAddr { sheet, row, col }
    }

    fn block(text: &str) -> Vec<Value> {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        for r in 0..6 {
            wb.set_value(at(s, r, 0), Value::Number(f64::from((r + 1) * 10)));
        }
        let rect = Rect {
            r0: 0,
            c0: 2,
            r1: 2,
            c1: 2,
        };
        wb.set_array_formula(s, rect, text).unwrap();
        (0..3).map(|r| wb.book().value(at(s, r, 2))).collect()
    }

    fn numbers(text: &str, want: [f64; 3]) {
        for (got, want) in block(text).iter().zip(want) {
            assert!(got.same_as(&Value::Number(want)), "{text}: {got:?}");
        }
    }

    #[test]
    fn reference_class_lift_is_evaluated_per_member() {
        numbers("=ROWS(OFFSET($A$1,{0;1;2},0))", [1.0, 1.0, 1.0]);
        numbers("=SUM(ROW(OFFSET($A$3,{0;1;2},0)))", [3.0, 4.0, 5.0]);
        numbers("=SUM(IF(TRUE,OFFSET($A$1,{0;1;2},0)))", [10.0, 20.0, 30.0]);
    }

    #[test]
    fn array_class_operand_is_read_whole() {
        numbers("=TYPE(OFFSET($A$1,{0;1;2},0))", [64.0, 64.0, 64.0]);
    }
}
