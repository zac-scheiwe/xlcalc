use crate::op::notice;
use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc::DirtyScope;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Value;
use xlcalc_formula::edit_geom::{
    copy_keeps_tree, edit_refs, encode, map_refs, resolve, shift_cref, targets_sheet, within_limit,
    Axis, Shift,
};
use xlcalc_formula::formula::{CRef, Formula, Node, Rc, SheetRef};
use xlcalc_model::datatable::is_table_formula;
use xlcalc_model::workbook::tables::TableId;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{EditError, Entry, FormulaId};
pub(crate) mod multi;
#[cfg(test)]
mod multi_del_tests;

type SheetFormulas = (TableId, Vec<(u32, FormulaId, Arc<Formula>)>);

type PlannedCell = Result<Value, (Arc<Formula>, xlcalc_model::workbook::FormulaText, Value)>;

pub const MAX_PASTE_CELLS: u64 = 1 << 23;

pub(crate) const MAX_RANGE_OP_CELLS: u64 = 1 << 25;
pub fn range_too_large(r: &Rect) -> Result<(), EditError> {
    if r.rows() as u64 * r.cols() as u64 > MAX_RANGE_OP_CELLS {
        Err(EditError::Compile("The range is too large.".into()))
    } else {
        Ok(())
    }
}

type ExpandSpan = (u32, u32, u32, u32, Vec<bool>, Vec<u32>);

fn tree_fingerprint(n: &Node, h: &mut rustc_hash::FxHasher) -> bool {
    use std::hash::{Hash, Hasher};
    match n {
        Node::Lit(Value::Number(x)) => {
            h.write_u8(1);
            x.to_bits().hash(h);
            true
        }
        Node::Ref(sh, c) => {
            h.write_u8(2);
            sh.hash(h);
            c.hash(h);
            true
        }
        Node::Unary(op, x) => {
            h.write_u8(3);
            std::mem::discriminant(op).hash(h);
            tree_fingerprint(x, h)
        }
        Node::Percent(x) => {
            h.write_u8(4);
            tree_fingerprint(x, h)
        }
        Node::Paren(x) => {
            h.write_u8(5);
            tree_fingerprint(x, h)
        }
        Node::Binary(op, a, b) => {
            h.write_u8(6);
            std::mem::discriminant(op).hash(h);
            tree_fingerprint(a, h) && tree_fingerprint(b, h)
        }
        Node::Func { id, args } => {
            h.write_u8(7);
            id.hash(h);
            args.len().hash(h);
            args.iter().all(|a| tree_fingerprint(a, h))
        }
        _ => false,
    }
}

type RewriteKey = (u64, SheetId, u32, u32);
fn rewrite_key(f: &Formula, old: CellAddr, new: CellAddr, s: &Shift) -> Option<RewriteKey> {
    use std::hash::Hasher;
    let sm = f.summary();
    if !sm.rewrite_memo_ok(old) {
        return None;
    }
    let mut h = rustc_hash::FxHasher::default();
    if !tree_fingerprint(&f.root, &mut h) {
        return None;
    }
    let (a, b) = if s.axis == Axis::Rows {
        (old.row, new.row)
    } else {
        (old.col, new.col)
    };
    Some((h.finish(), old.sheet, a, b))
}

type BulkShift = (SheetId, bool, u32, i64, Option<(u32, u32)>);

pub(crate) struct TreeStamps {
    trees: Vec<Option<(Arc<Formula>, CellAddr)>>,
    frees: u64,
}

impl TreeStamps {
    pub(crate) fn frees_unlinked(&mut self, frees: u64) {
        self.frees = frees;
    }
}

#[derive(Default)]
struct Derived {
    marks: Vec<u8>,

    stale: Vec<(FormulaId, xlcalc_model::workbook::precs::Precs)>,

    cheap: usize,

    shift: Option<BulkShift>,

    multi: Option<(SheetId, multi::RowMap)>,

    groups: Option<Vec<u32>>,

    ids: Option<(Vec<FormulaId>, u64, usize)>,
}
impl Derived {
    fn mark(
        &mut self,
        fid: FormulaId,
        formulas: usize,
        before: xlcalc_model::workbook::precs::Precs,
    ) {
        self.marks.resize(formulas, 0);

        let lines = before.iter().any(|p| p.is_line());
        self.marks[fid as usize] = 1 + lines as u8;
        self.cheap += !lines as usize;
        self.stale.push((fid, before));
    }

    fn mark_cells(&mut self, fid: FormulaId, formulas: usize) {
        self.marks.resize(formulas, 0);
        self.marks[fid as usize] = 1;
        self.cheap += 1;
    }

    fn has(&self, fid: FormulaId) -> bool {
        self.marks.get(fid as usize).copied().unwrap_or(0) != 0
    }

    fn has_ranges(&self, fid: FormulaId) -> bool {
        self.marks.get(fid as usize).copied().unwrap_or(0) == 2
    }
}

fn link_stable(wb: &Workbook, formula: &Formula, host: CellAddr, one_each: bool) -> bool {
    if is_table_formula(formula) || wb.model.sheet(host.sheet).is_none_or(|s| s.kind.is_macro()) {
        return false;
    }

    let s = formula.summary();
    if one_each {
        s.plain_one_each
    } else {
        s.plain
    }
}

fn shift_prec(
    p: &xlcalc_model::workbook::precs::Prec,
    s: &Shift,
) -> Option<xlcalc_model::workbook::precs::Prec> {
    use xlcalc_model::workbook::precs::Prec;
    Some(match p {
        Prec::Cell(sh, r, c) if *sh == s.sheet => {
            let to = s.fast_rect(&Rect::new(*r, *c, *r, *c))?;
            Prec::Cell(*sh, to.r0, to.c0)
        }
        Prec::Range(sh, rect) if *sh == s.sheet => Prec::Range(*sh, s.fast_rect(rect)?),
        Prec::Name(_) => return None,
        other => other.clone(),
    })
}

struct TreeMemo {
    key: Option<(*const Formula, SheetId, u32, i64)>,

    range: (i64, i64),

    filled: bool,
    untouched: bool,

    fast_tree: bool,
}

impl TreeMemo {
    fn new() -> Self {
        TreeMemo {
            key: None,
            range: (0, -1),
            filled: false,
            untouched: false,
            fast_tree: false,
        }
    }

    fn verdicts(
        &mut self,
        f: &Arc<Formula>,
        old: CellAddr,
        new: CellAddr,
        s: &Shift,
    ) -> (bool, bool) {
        let (h, h2, across) = match s.axis {
            Axis::Rows => (old.row, new.row, old.col),
            Axis::Cols => (old.col, new.col, old.row),
        };
        let key = (Arc::as_ptr(f), old.sheet, across, h2 as i64 - h as i64);
        let sm = f.summary();
        if self.key != Some(key) {
            self.key = Some(key);
            self.fast_tree = sm.plain_one_each && sm.pure_text && !is_table_formula(f);
            self.range = sm.deep_range(h2 != h, s);
            self.filled = false;
        }
        if !(self.range.0..=self.range.1).contains(&(h as i64)) {
            return (self.fast_tree, sm.untouched(old, new, s));
        }
        if !self.filled {
            self.untouched = sm.untouched(old, new, s);
            self.filled = true;
            return (self.fast_tree, self.untouched);
        }
        #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
        assert_eq!(
            self.untouched,
            sm.untouched(old, new, s),
            "the remembered verdict of {old:?} is not the summary's"
        );
        (self.fast_tree, self.untouched)
    }
}

pub fn refs_untouched(
    node: &Node,
    f: &mut dyn FnMut(&SheetRef, &CRef) -> Option<Option<CRef>>,
) -> bool {
    let mut same = true;
    xlcalc_formula::formula::walk(node, &mut |n| match n {
        Node::Ref(sheet, cref) if same => {
            same = match f(sheet, cref) {
                None => true,
                Some(Some(c)) => c == *cref,
                Some(None) => false,
            };
        }
        Node::DeadRef(SheetRef::Current) => same = false,
        _ => {}
    });
    same
}

fn shift_abs_corner(cref: &CRef, s: &Shift) -> Option<CRef> {
    let CRef::Area { r0, c0, r1, c1 } = *cref else {
        return None;
    };
    let (a, b) = if s.axis == Axis::Rows {
        (r0, r1)
    } else {
        (c0, c1)
    };
    if a.abs == b.abs {
        return None;
    }
    let move_abs = |rc: Rc| -> Option<Rc> {
        if !rc.abs {
            return Some(rc);
        }
        let j = s.map_index(rc.v as u32)?;
        Some(Rc {
            v: j as i32,
            abs: true,
        })
    };
    let (a, b) = (move_abs(a)?, move_abs(b)?);
    Some(if s.axis == Axis::Rows {
        CRef::Area {
            r0: a,
            c0,
            r1: b,
            c1,
        }
    } else {
        CRef::Area {
            r0,
            c0: a,
            r1,
            c1: b,
        }
    })
}

fn abs_flags(cref: &CRef) -> (Option<bool>, Option<bool>) {
    match *cref {
        CRef::Cell { row, col } => (Some(row.abs), Some(col.abs)),
        CRef::Area { r0, c0, r1, c1 } => (Some(r0.abs && r1.abs), Some(c0.abs && c1.abs)),
        CRef::Cols { c0, c1 } => (None, Some(c0.abs && c1.abs)),
        CRef::Rows { r0, r1 } => (Some(r0.abs && r1.abs), None),
    }
}
impl Workbook {
    fn shifting<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let was = std::mem::replace(&mut self.calc.state.no_empty_call, true);
        let r = f(self);
        self.calc.state.no_empty_call = was;
        self.calc.state.moved_now.clear();
        r
    }

    pub fn insert_rows(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Insert, |wb| {
            wb.note_changed(sheet, &[notice::rows_rect(at, count)]);
            let r = wb.shifting(|wb| wb.insert_rows_run(sheet, at, count))?;
            wb.notify_list_insert(sheet, notice::rows_rect(at, count));
            Ok(r)
        })
    }

    fn insert_rows_run(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        let mut count = count;
        if self.model.filter_mode(sheet) {
            let vis = (at..at.saturating_add(count))
                .filter(|&r| !self.model.row_hidden(sheet, r))
                .count();
            if vis > 0 {
                count = vis as u32;
            }
        }
        let r = self.insert_rows_raw(sheet, at, count);
        if r.is_ok() {
            self.model.view_notify_sel(sheet, at, 0);
        }
        r
    }

    pub fn delete_rows(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Delete, |wb| {
            wb.note_changed(sheet, &[notice::rows_rect(at, count)]);
            let r = wb.shifting(|wb| wb.delete_rows_run(sheet, at, count))?;
            wb.model
                .notify_list_area(sheet, notice::rows_rect(at, count));
            Ok(r)
        })
    }

    fn delete_rows_run(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        let r = self.delete_rows_raw(sheet, at, count);
        if r.is_ok() {
            self.model.view_notify_sel(sheet, at, 0);
        }
        r
    }

    pub fn insert_cols(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Insert, |wb| {
            wb.note_changed(sheet, &[notice::cols_rect(at, count)]);
            let r = wb.shifting(|wb| wb.insert_cols_run(sheet, at, count))?;
            wb.notify_list_insert(sheet, notice::cols_rect(at, count));
            Ok(r)
        })
    }

    fn insert_cols_run(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        let r = self.insert_cols_raw(sheet, at, count);
        if r.is_ok() {
            self.model.view_notify_sel(sheet, 0, at);
        }
        r
    }

    pub fn delete_cols(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Delete, |wb| {
            wb.note_changed(sheet, &[notice::cols_rect(at, count)]);
            let r = wb.shifting(|wb| wb.delete_cols_run(sheet, at, count))?;
            wb.model
                .notify_list_area(sheet, notice::cols_rect(at, count));
            Ok(r)
        })
    }

    fn delete_cols_run(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        self.model.freeze_header_formats(sheet, at, count);
        let r = self.delete_cols_raw(sheet, at, count);
        if r.is_ok() {
            self.model.view_notify_sel(sheet, 0, at);
        }
        r
    }

    pub(crate) fn insert_rows_raw(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        let inside: Vec<SheetFormulas> = self
            .model
            .tables
            .iter()
            .filter(|t| t.sheet == sheet && t.rect.r0 < at && at <= t.rect.r1)
            .map(|t| (t.id, self.calc_column_sources(t, at)))
            .collect();
        let mid: Vec<TableId> = self
            .model
            .tables
            .iter()
            .filter(|t| t.sheet == sheet && t.data_start() < at && at <= t.rect.r1)
            .map(|t| t.id)
            .collect();
        let sh = Shift {
            sheet,
            axis: Axis::Rows,
            at,
            count,
            insert: true,
            limit: None,
            cells: false,
            opts: self.edit_options.shift,
        };
        let report = self.shift(sh)?;
        for id in mid {
            if let Some(t) = self.model.tables.iter_mut().find(|t| t.id == id) {
                t.ins_rows.extend(at..at + count);
            }
        }

        let quiet =
            !(self.calc.state.volatile.is_empty() && self.calc.state.host_volatile.is_empty());
        let hold = !self.calc.state.circular.is_empty();
        for (id, sources) in inside {
            if let Some(ti) = self.model.tables.iter().position(|t| t.id == id) {
                let sources = self.model.calc_sources_shifted(ti, sources, &sh);
                self.model.insert_row_formats(ti, (at, at + count - 1));
                if quiet {
                    self.calc.state.skip_host_volatile = true;
                    self.calc.state.skip_volatile = true;
                    self.in_last_pass(|wb| {
                        wb.with_op(Op::HoldIter, hold || wb.op_on(Op::HoldIter), |wb| {
                            wb.table_fill_new_rows(ti, (at, at + count - 1), &sources, false)
                        })
                    });
                    self.calc.state.skip_host_volatile = false;
                    self.calc.state.skip_volatile = false;
                } else {
                    self.table_fill_new_rows(ti, (at, at + count - 1), &sources, false);
                }
            }
        }
        Ok(report)
    }
}
impl Workbook {
    fn delete_rows_raw(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        if count > 1 && self.model.filter_mode(sheet) {
            let vis: Vec<u32> = (at..at.saturating_add(count))
                .filter(|&r| !self.model.row_hidden(sheet, r))
                .collect();
            if !vis.is_empty() && vis.len() < count as usize {
                let mut report = RecalcReport::default();
                for &r in vis.iter().rev() {
                    report = self.delete_rows_raw(sheet, r, 1)?;
                }
                return Ok(report);
            }
        }
        self.shift(Shift {
            sheet,
            axis: Axis::Rows,
            at,
            count,
            insert: false,
            limit: None,
            cells: false,
            opts: self.edit_options.shift,
        })
    }

    fn insert_cols_raw(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        self.shift(Shift {
            sheet,
            axis: Axis::Cols,
            at,
            count,
            insert: true,
            limit: None,
            cells: false,
            opts: self.edit_options.shift,
        })
    }

    fn delete_cols_raw(
        &mut self,
        sheet: SheetId,
        at: u32,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        if self.model.filter_mode(sheet)
            && (at..at + count).all(|c| self.model.col_hidden(sheet, c))
        {
            return Err(EditError::Compile(
                "Delete method of Range class failed".into(),
            ));
        }
        self.shift(Shift {
            sheet,
            axis: Axis::Cols,
            at,
            count,
            insert: false,
            limit: None,
            cells: false,
            opts: self.edit_options.shift,
        })
    }

    pub fn insert_cells(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        down: bool,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Insert, |wb| {
            wb.note_changed(sheet, &[rect]);
            let r = wb.insert_cells_run(sheet, rect, down)?;

            wb.model.view_ins_del_ez_filter(sheet);
            wb.model.view_notify_sel(sheet, rect.r0, rect.c0);
            wb.model.notify_list_area(sheet, rect);
            Ok(r)
        })
    }

    fn insert_cells_run(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        down: bool,
    ) -> Result<RecalcReport, EditError> {
        if self.model.filter_mode(sheet) {
            return Err(EditError::Compile(
                "Insert method of Range class failed".into(),
            ));
        }
        if let Some(msg) = self.model.autofilter_refuses_insert(sheet, rect, down) {
            return Err(EditError::Compile(msg.into()));
        }
        self.shift_cells(sheet, rect, down, true)
    }
}
impl Workbook {
    pub fn delete_cells(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        up: bool,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Delete, |wb| {
            wb.note_changed(sheet, &[rect]);
            let r = wb.delete_cells_run(sheet, rect, up)?;
            wb.model.notify_list_area(sheet, rect);
            Ok(r)
        })
    }

    fn delete_cells_run(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        up: bool,
    ) -> Result<RecalcReport, EditError> {
        if self.model.filter_mode(sheet)
            && (rect.c0..=rect.c1).all(|c| self.model.col_hidden(sheet, c))
        {
            return Err(EditError::Compile("No cells were found.".into()));
        }

        if up && self.model.filter_mode(sheet) {
            let mut vis: Vec<u32> = (rect.r0..=rect.r1)
                .filter(|&r| !self.model.row_hidden(sheet, r))
                .collect();
            if vis.is_empty() {
                if !rect.is_cell()
                    && self
                        .model
                        .tables
                        .iter()
                        .any(|t| t.sheet == sheet && t.rect.intersects(&rect))
                {
                    return Err(EditError::Compile("No cells were found.".into()));
                }
                vis.extend(rect.r0..=rect.r1);
            }
            let mut report = RecalcReport::default();
            self.model.session.rows_over_header = true;
            for &r in vis.iter().rev() {
                let done = self.delete_rows_raw(sheet, r, 1);
                match done {
                    Ok(d) => report = d,
                    Err(e) => {
                        self.model.session.rows_over_header = false;
                        return Err(e);
                    }
                }
            }
            self.model.session.rows_over_header = false;

            self.model.view_notify_sel(sheet, rect.r0, rect.c0);
            return Ok(report);
        }

        if up
            && self.model.tables.iter().any(|t| {
                t.sheet == sheet
                    && t.rect.intersects(&rect)
                    && self.model.table_filtered(sheet, &t.name)
            })
        {
            return Err(EditError::Compile(
                "Can't move cells in a filtered range or table.".into(),
            ));
        }
        let r = self.shift_cells(sheet, rect, up, false);
        if r.is_ok() {
            self.model.view_ins_del_ez_filter(sheet);
        }
        r
    }

    fn shift_cells(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        rows: bool,
        insert: bool,
    ) -> Result<RecalcReport, EditError> {
        self.model.session.fill_selected.remove(&sheet);
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if rect.r0 > rect.r1 || rect.c0 > rect.c1 || rect.r1 >= MAX_ROWS || rect.c1 >= MAX_COLS {
            return Err(EditError::Compile(
                "the range is outside the worksheet".into(),
            ));
        }
        let (axis, at, count, mut lim) = if rows {
            (Axis::Rows, rect.r0, rect.rows(), (rect.c0, rect.c1))
        } else {
            (Axis::Cols, rect.c0, rect.cols(), (rect.r0, rect.r1))
        };

        let full = if rows {
            rect.is_full_columns()
        } else {
            rect.is_full_rows()
        };
        if full {
            return match (rows, insert) {
                (true, true) => self.insert_rows(sheet, at, count),
                (true, false) => self.delete_rows(sheet, at, count),
                (false, true) => self.insert_cols(sheet, at, count),
                (false, false) => self.delete_cols(sheet, at, count),
            };
        }
        let moves_table =
            || EditError::Compile("This won't work because it would move cells in a table".into());
        let end = at + count - 1;
        let mut grown: Vec<TableId> = Vec::new();
        for t in self.model.tables.iter().filter(|t| t.sheet == sheet) {
            let (ta, tb, p0, p1) = if rows {
                (t.rect.r0, t.rect.r1, t.rect.c0, t.rect.c1)
            } else {
                (t.rect.c0, t.rect.c1, t.rect.r0, t.rect.r1)
            };
            if lim.1 < p0 || lim.0 > p1 || at > tb {
                continue;
            }
            let covers = lim.0 <= p0 && p1 <= lim.1;
            if insert {
                if at <= ta {
                    if !covers {
                        return Err(moves_table());
                    }
                } else if lim == (p0, p1) {
                    if rows {
                        grown.push(t.id);
                    }
                } else {
                    return Err(moves_table());
                }
                continue;
            }
            if end < ta {
                if !covers {
                    return Err(moves_table());
                }
                continue;
            }

            let (bh, th, bo, to) = if rows {
                ((at, end), (ta, tb), lim, (p0, p1))
            } else {
                (lim, (p0, p1), (at, end), (ta, tb))
            };
            let covers_h = bh.0 <= th.0 && th.1 <= bh.1;
            let exact_h = bh == th;

            let first_data = th.0 + u32::from(!rows || t.headers);
            let data_h = bh.0 >= first_data && bh.1 <= th.1;
            let covers_o = bo.0 <= to.0 && to.1 <= bo.1;
            let within_o = to.0 <= bo.0 && bo.1 <= to.1;
            if rows && t.totals && at == tb && !covers_o {
                return Err(moves_table());
            }
            let allowed = if covers_h {
                covers_o || exact_h && within_o
            } else {
                data_h && within_o
            };
            if !allowed {
                return Err(EditError::Compile(
                    "Unable to get the Delete property of the Range class".into(),
                ));
            }

            lim = (lim.0.min(p0), lim.1.max(p1));
        }
        let sources: Vec<SheetFormulas> = grown
            .iter()
            .filter_map(|id| self.model.tables.iter().find(|t| t.id == *id))
            .map(|t| (t.id, self.calc_column_sources(t, at)))
            .collect();
        let sh = Shift {
            sheet,
            axis,
            at,
            count,
            insert,
            limit: Some(lim),
            cells: true,
            opts: self.edit_options.shift,
        };
        let report = self.shift(sh)?;
        for (id, sources) in sources {
            if let Some(ti) = self.model.tables.iter().position(|t| t.id == id) {
                let sources = self.model.calc_sources_shifted(ti, sources, &sh);
                if rows {
                    self.model.apply_col_dxf(ti, at, at + count - 1);
                }
                self.table_fill_new_rows(ti, (at, at + count - 1), &sources, false);
            }
        }
        Ok(report)
    }

    pub(crate) fn shift(&mut self, s: Shift) -> Result<RecalcReport, EditError> {
        self.model.session.fill_selected.remove(&s.sheet);
        let mut s = s;
        if self.model.sheet(s.sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }

        if s.at >= s.max() || s.count > s.max() {
            return Err(EditError::Compile(
                "the position is outside the worksheet".into(),
            ));
        }
        if !s.insert {
            s.count = s.count.min(s.max() - s.at);
        }
        self.model.guard_arrays_shift(&s)?;

        if s.limit.is_none() {
            let span = |t: &xlcalc_model::workbook::tables::Table| match s.axis {
                Axis::Rows => (t.rect.r0, t.rect.r1),
                Axis::Cols => (t.rect.c0, t.rect.c1),
            };
            let on: Vec<(u32, u32)> = self
                .model
                .tables
                .iter()
                .filter(|t| t.sheet == s.sheet)
                .map(span)
                .collect();
            let blocked = if s.insert {
                let hit: Vec<_> = on
                    .iter()
                    .filter(|(a, b)| *a <= s.at && s.at <= *b)
                    .collect();
                hit.len() >= 2 && hit.iter().any(|(a, _)| *a < s.at)
            } else {
                on.iter()
                    .filter(|(a, b)| *a < s.at + s.count && s.at <= *b)
                    .count()
                    >= 2
            };
            if blocked {
                return Err(EditError::Compile(
                    "cannot change rows or columns shared by two tables".into(),
                ));
            }
        }
        if s.axis == Axis::Rows && !s.insert && (s.limit.is_none() || s.cells) {
            let s0 = s;
            let (lo, hi) = (s.at, s.at + s.count);
            let mut clear_first: Option<(Rect, bool)> = None;
            for t in self
                .model
                .tables
                .iter()
                .filter(|t| t.sheet == s0.sheet && s0.rect_in_band(&t.rect))
            {
                let (h, last) = (t.rect.r0, t.rect.r1);
                if t.headers
                    && lo <= h
                    && h < hi
                    && hi <= last
                    && !self.model.session.rows_over_header
                {
                    return Err(EditError::Compile(
                        "cannot delete the header row of a table".into(),
                    ));
                }
                let (d0, d1) = t.data_rows();
                let hg = if t.headers { h } else { d0.saturating_sub(1) };
                if lo > hg && lo <= d0 && hi > d1 {
                    clear_first = Some((
                        Rect::new(d0, t.rect.c0, d0, t.rect.c1),
                        (t.totals && hi <= last) || s0.cells,
                    ));
                    s.at = d0 + 1;
                    s.count = hi - (d0 + 1);
                }
            }
            if let Some((rect, totals_kept)) = clear_first {
                if totals_kept {
                    for c in rect.c0..=rect.c1 {
                        self.clear(CellAddr::new(s.sheet, rect.r0, c));
                    }
                    return self.shift_core(s);
                }

                let r = self.shift_core(s)?;
                for c in rect.c0..=rect.c1 {
                    self.remove_cell(CellAddr::new(s.sheet, rect.r0, c));
                }
                for t in self.model.tables.iter_mut() {
                    if t.sheet == s.sheet && t.rect.c0 == rect.c0 && t.data_start() == rect.r0 {
                        t.emptied = true;
                    }
                }
                self.calc.state.stale_tables = true;
                return Ok(r);
            }
        }
        self.shift_core(s)
    }
}
impl Workbook {
    fn shift_core(&mut self, s: Shift) -> Result<RecalcReport, EditError> {
        if s.count == 0 {
            return Ok(RecalcReport::default());
        }

        let snapshot = (s.limit.is_none() || s.cells)
            .then(|| self.book().formula_snapshot_without(Some(s.sheet)));
        if !s.insert && s.axis == Axis::Cols && s.limit.is_none() {
            self.view_predelete_cols(s.sheet, s.at, s.count);
        }
        if s.insert && s.axis == Axis::Cols && s.limit.is_none() {
            for ti in 0..self.model.tables.len() {
                let t = &self.model.tables[ti];
                if t.sheet == s.sheet && s.at > t.rect.c0 && s.at <= t.rect.c1 {
                    self.resync_table_headers(ti);
                }
            }
        }
        let along = |r: u32, c: u32| if s.axis == Axis::Rows { r } else { c };

        if s.insert {
            let limit = s.max() - s.count;
            let sh = self.model.sheet(s.sheet).unwrap();
            if sh
                .cells
                .iter()
                .any(|(r, c, _)| along(r, c) >= limit && s.in_band(r, c))
            {
                return Err(EditError::Compile(
                    "cannot shift non-blank cells off the worksheet".into(),
                ));
            }
        }

        let data_tables = match self.model.plan_data_table_shift(&s) {
            Ok(d) => d,
            Err(e) => {
                self.model.unmerge_cut_sideways(&s);
                return Err(e);
            }
        };

        self.cfv_shift_all(&s);
        let resplit = self.drawing_shift(&s);
        self.model.object_formulas_shift(&s);
        self.model.doc_mut().spark_shift(&s);
        self.model.doc_mut().hl_shift(&s);
        self.model.doc_mut().notes_shift(&s);
        self.model.apostrophe_shift(&s);
        if self.model.shift_merges(&s) {
            let _ = self.recalc_point();
        }

        let old_cells: Vec<(u32, u32, Entry)> = {
            let sh = self.model.sheet(s.sheet).unwrap();

            let mut v = Vec::with_capacity(sh.cells.len());
            v.extend(sh.cells.iter().map(|(r, c, e)| (r, c, e.clone())));
            v
        };
        let mut moved: Vec<(FormulaId, CellAddr, CellAddr)> =
            Vec::with_capacity(old_cells.len().min(self.model.formulas.len()));
        let mut deleted: Vec<FormulaId> = Vec::new();
        let mut deleted_precs: Vec<(FormulaId, xlcalc_model::workbook::precs::Precs)> = Vec::new();
        let spilling: rustc_hash::FxHashSet<FormulaId> = self
            .model
            .sheets
            .iter()
            .flat_map(|sh| sh.spills.active_ids())
            .collect();
        self.calc.state.spilling = spilling;
        let old_sticky = self.model.sheet(s.sheet).unwrap().cells.sticky_bounds();
        let old_used_r1 = self.model.view_used_r1(s.sheet);
        {
            let sh = self.model.sheet_mut(s.sheet).unwrap();
            sh.cells = xlcalc_model::workbook::CellStore::new(sh.cells.stamps.clone());
            sh.spills = Default::default();
            sh.dirty = Default::default();
        }
        for (r, c, e) in old_cells {
            let (nr, nc) = match s.axis {
                _ if !s.in_band(r, c) => (Some(r), Some(c)),
                Axis::Rows => (s.map_index(r), Some(c)),
                Axis::Cols => (Some(r), s.map_index(c)),
            };
            match (nr, nc) {
                (Some(nr), Some(nc)) => {
                    if let Entry::Formula(fid) = &e {
                        moved.push((
                            *fid,
                            CellAddr::new(s.sheet, r, c),
                            CellAddr::new(s.sheet, nr, nc),
                        ));
                    }
                    self.model
                        .sheet_mut(s.sheet)
                        .unwrap()
                        .cells
                        .set_fresh(nr, nc, e);
                }
                _ => {
                    if let Entry::Formula(fid) = e {
                        deleted.push(fid);
                    }
                }
            }
        }
        self.model.sheet_mut(s.sheet).unwrap().cells.finish_fresh();
        if let Some(b) = old_sticky.map(|b| s.map_sticky(b)) {
            self.model
                .sheet_mut(s.sheet)
                .unwrap()
                .cells
                .extend_sticky(b);
        }

        self.calc.state.shifted = moved
            .iter()
            .filter(|(_, o, n)| o != n)
            .map(|(f, _, _)| *f)
            .collect();
        for fid in deleted {
            let precs = std::mem::take(&mut self.model.formula_mut(fid).precedents);
            deleted_precs.push((fid, precs));
            self.free_formula(fid);
        }
        self.fmt_shift(
            s.sheet,
            s.axis == Axis::Rows,
            s.at,
            s.count,
            s.insert,
            s.limit,
        );
        if s.limit.is_none() {
            self.view_shift(s.sheet, s.axis == Axis::Rows, s.at, s.count, s.insert);
        }

        let rows_move = s.axis == Axis::Rows;
        self.model.view_used_after_shift(
            s.sheet,
            old_used_r1,
            s.at,
            s.count,
            s.insert && rows_move,
        );
        let mut new_addr: Vec<Option<CellAddr>> = vec![None; self.model.formulas.len()];
        for (f, _, n) in &moved {
            new_addr[*f as usize] = Some(*n);
        }

        let expand: Vec<ExpandSpan> = if s.axis == Axis::Rows && s.insert {
            self.model
                .tables
                .iter()
                .filter(|t| t.sheet == s.sheet)
                .filter_map(|t| {
                    let (d0, d1) = t.data_rows();
                    (s.at == d0 || (t.totals && s.at == d1 + 1)).then(|| {
                        (
                            d0,
                            d1,
                            t.rect.c0,
                            t.rect.c1,
                            t.calc.clone(),
                            t.ins_rows.clone(),
                        )
                    })
                })
                .collect()
        } else {
            Vec::new()
        };
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        let listed = (self.calc.state.topo, self.model.formulas.len());
        let total = ids.len();

        let mut keep: rustc_hash::FxHashSet<FormulaId> = Default::default();

        let mut derived = Derived::default();
        let frees_before = self.calc.state.frees;

        let plain_edit = if s.limit.is_none() { !s.cells } else { s.cells };
        let no_expand = (s.limit.is_none() || s.cells) && expand.is_empty();
        let derive = plain_edit
            && expand.is_empty()
            && !self.edit_options.force_full()
            && !self.edit_options.fast_shift_off();

        let fast_loop = derive
            && no_expand
            && !self.edit_options.summary_off()
            && !self.calc.options.eager_text
            && !self.edit_options.text_shadow
            && !self.edit_options.no_lazy_text
            && self
                .model
                .sheet(s.sheet)
                .is_some_and(|sh| !sh.kind.is_macro());
        let rewrite_memo_on = s.limit.is_none()
            && !s.cells
            && expand.is_empty()
            && !self.edit_options.rewrite_memo_off();

        type Rewritten = (Arc<Formula>, Arc<Formula>);
        let mut rewritten: rustc_hash::FxHashMap<RewriteKey, Vec<Rewritten>> = Default::default();
        let mut memo = TreeMemo::new();
        for &fid in &ids {
            let (old, new) = {
                let old = self.model.formula(fid).addr;
                (old, new_addr[fid as usize].unwrap_or(old))
            };
            let mut edit = |sheet: &SheetRef, cref: &CRef| -> Option<Option<CRef>> {
                if targets_sheet(sheet, old.sheet, s.sheet) && within_limit(cref, old, &s) {
                    let mut shifted = shift_cref(cref, old, new, &s);
                    if let (
                        Ok(CRef::Area {
                            r0: nr0,
                            c0: nc0,
                            r1: nr1,
                            c1: nc1,
                        }),
                        CRef::Area { r0, c0, r1, c1 },
                    ) = (&mut shifted, cref)
                    {
                        let rows = (
                            resolve(*r0, old.row, MAX_ROWS),
                            resolve(*r1, old.row, MAX_ROWS),
                        );
                        let cols = (
                            resolve(*c0, old.col, MAX_COLS),
                            resolve(*c1, old.col, MAX_COLS),
                        );
                        if let ((Some(a), Some(b)), (Some(x), Some(y))) = (rows, cols) {
                            let (x, y) = (x.min(y), x.max(y));
                            if expand.iter().any(|(d0, d1, c0, c1, calc, added)| {
                                let in_calc = old.sheet == s.sheet
                                    && !added.contains(&old.row)
                                    && (*d0..=*d1).contains(&old.row)
                                    && (*c0..=*c1).contains(&old.col)
                                    && calc.get((old.col - c0) as usize).copied().unwrap_or(false);
                                !in_calc && a <= *d0 && b == *d1 && x >= *c0 && y <= *c1
                            }) {
                                *nr0 = encode(a, r0.abs, new.row);
                                *nr1 = encode(b + s.count, r1.abs, new.row);
                                let _ = (nc0, nc1, c0, c1);
                            }
                        }
                    }
                    Some(shifted.ok())
                } else if let Some(c) = targets_sheet(sheet, old.sheet, s.sheet)
                    .then(|| s.straddle(cref, old, new))
                    .flatten()
                {
                    Some(Some(c))
                } else if old != new {
                    Some(shift_cref(cref, old, new, &Shift { count: 0, ..s }).ok())
                } else {
                    None
                }
            };

            if fast_loop && old != new && old.sheet == s.sheet {
                let f = self.model.formula(fid);
                if let (true, true) = memo.verdicts(&f.formula, old, new, &s) {
                    #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
                    assert!(
                        refs_untouched(&f.formula.root, &mut edit),
                        "the summary calls the references of {old:?} untouched, the tree does not"
                    );
                    let slots = self.model.formulas.len();
                    let mut cell = self.model.formula_mut_quiet(fid);

                    let follows = |p: &xlcalc_model::workbook::precs::Prec| {
                        (matches!(
                            p,
                            xlcalc_model::workbook::precs::Prec::Cell(..)
                                | xlcalc_model::workbook::precs::Prec::Range(..)
                        ) && !p.is_line())
                        .then(|| shift_prec(p, &s))
                        .flatten()
                    };

                    let shifted = if let [p] = &mut cell.precedents[..] {
                        follows(p).map(|n| *p = n).is_some()
                    } else if cell.precedents.iter().all(|p| follows(p).is_some()) {
                        for p in cell.precedents.iter_mut() {
                            if let Some(n) = shift_prec(p, &s) {
                                *p = n;
                            }
                        }
                        true
                    } else {
                        false
                    };
                    if shifted {
                        cell.addr = new;
                        cell.cold().text = xlcalc_model::workbook::FormulaText::Pure;
                        cell.spill = None;
                        derived.mark_cells(fid, slots);
                        continue;
                    }
                }
            }
            let formula = self.model.formula(fid).formula.clone();
            let summarised = no_expand
                && !self.edit_options.summary_off()
                && memo.verdicts(&formula, old, new, &s).1;
            #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
            if summarised {
                assert!(
                    refs_untouched(&formula.root, &mut edit),
                    "the summary calls the references of {old:?} untouched, the tree does not"
                );
            }
            let unchanged = summarised || {
                self.edit_stats.tree_walks += 1;
                refs_untouched(&formula.root, &mut edit)
            };

            let across = s.limit.is_some()
                && self.model.formula(fid).precedents.iter().any(|p| {
                    matches!(p, xlcalc_model::workbook::precs::Prec::Range(sh, r)
                        if *sh == s.sheet && !s.rect_in_band(r) && !s.rect_outside_band(r))
                });
            if unchanged
                && old == new
                && !across
                && !self.edit_options.force_full()
                && link_stable(self, &formula, old, false)
            {
                #[cfg(any(debug_assertions, feature = "shift-xcheck"))]
                {
                    let printed = self.book().print_node(&formula.root, new);
                    assert!(
                        printed == *self.book().cell_text(fid),
                        "stored text {:?} of {old:?} is not canonical ({printed:?})",
                        self.book().cell_text(fid)
                    );
                }
                self.model.formula_mut(fid).spill = None;
                keep.insert(fid);
                continue;
            }
            let memo_key = (!unchanged && rewrite_memo_on)
                .then(|| rewrite_key(&formula, old, new, &s))
                .flatten();
            let from_memo = memo_key.and_then(|k| {
                rewritten.get(&k)?.iter().find_map(|(src, out)| {
                    (src.volatile == formula.volatile
                        && src.dynamic.get() == formula.dynamic.get()
                        && crate::edit::share::same_tree(&src.root, &formula.root))
                    .then(|| out.clone())
                })
            });
            let compiled = if unchanged {
                formula.clone()
            } else if let Some(out) = from_memo {
                self.edit_stats.rewrite_hits += 1;
                #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
                assert_eq!(
                    format!("{:?}", out.root),
                    format!("{:?}", map_refs(&formula.root, &mut edit)),
                    "the memoised rewrite of {old:?} is not the rewrite"
                );
                out
            } else {
                let out = Arc::new(Formula {
                    root: map_refs(&formula.root, &mut edit),
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                });
                if let Some(k) = memo_key {
                    rewritten
                        .entry(k)
                        .or_default()
                        .push((formula.clone(), out.clone()));
                }
                out
            };

            let lazy = old.sheet == s.sheet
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
                    if let Some(p) = cell.precedents.iter().map(|p| shift_prec(p, &s)).collect() {
                        let before = std::mem::replace(&mut cell.precedents, p);
                        derived.mark(fid, slots, before);
                    }
                } else if cell.precedents.iter().all(|p| shift_prec(p, &s).is_some()) {
                    for p in cell.precedents.iter_mut() {
                        if let Some(n) = shift_prec(p, &s) {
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

            if old.sheet != s.sheet && text.as_deref() != Some(&*self.book().cell_text(fid)) {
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

        let mut kept = Vec::new();

        let mut gone: Vec<(String, Vec<String>)> = Vec::new();

        let mut headers: Vec<(SheetId, u32, u32, String)> = Vec::new();
        let mut new_cols: Vec<(TableId, u32)> = Vec::new();

        let mut removed: Vec<String> = Vec::new();

        let shadowed: Vec<TableId> = (0..self.model.tables.len())
            .filter(|&ti| self.model.table_name_shadowed(ti))
            .map(|ti| self.model.tables[ti].id)
            .collect();
        for mut t in std::mem::take(&mut self.model.tables) {
            if t.sheet != s.sheet || (s.limit.is_some() && !(s.cells && s.rect_in_band(&t.rect))) {
                kept.push(t);
                continue;
            }
            let (a, b) = match s.axis {
                Axis::Rows => (t.rect.r0, t.rect.r1),
                Axis::Cols => (t.rect.c0, t.rect.c1),
            };
            let Some((na, nb)) = s.map_span(a, b) else {
                if !shadowed.contains(&t.id) {
                    removed.push(t.name.clone());
                }
                continue;
            };
            match s.axis {
                Axis::Rows => {
                    if t.totals && !s.insert && s.map_index(b).is_none() {
                        t.totals = false;
                    }
                    t.rect.r0 = na;
                    t.rect.r1 = nb;
                    t.ins_rows = t.ins_rows.iter().filter_map(|r| s.map_index(*r)).collect();
                }
                Axis::Cols => {
                    if s.insert && s.at > a && s.at <= b {
                        let pos = (s.at - a) as usize;
                        for k in 0..s.count as usize {
                            let left = t.columns[pos - 1].clone();

                            let next = t
                                .headers
                                .then(|| {
                                    xlcalc_model::workbook::tables::next_header_name(
                                        &left, &t.columns,
                                    )
                                })
                                .flatten();
                            let name = if let Some(n) = next {
                                n
                            } else {
                                let mut n = 1;
                                while t.column_index(&format!("Column{n}")).is_some() {
                                    n += 1;
                                }
                                format!("Column{n}")
                            };
                            if t.headers {
                                headers.push((t.sheet, t.rect.r0, s.at + k as u32, name.clone()));
                            }
                            t.columns.insert(pos + k, name);
                            t.column_ids.insert(
                                pos + k,
                                xlcalc_model::workbook::tables::ColumnId::take(
                                    &mut self.model.next_column_id,
                                ),
                            );
                            new_cols.push((t.id, s.at + k as u32));
                            t.calc.resize(t.columns.len() - 1, false);
                            t.calc.insert(pos + k, false);

                            t.flags.resize(t.columns.len() - 1, 0);
                            t.flags
                                .insert(pos + k, xlcalc_model::workbook::tables::FLAG_BLANK);
                        }
                    } else if !s.insert {
                        let (lo, hi) = (s.at, s.at + s.count);
                        let mut i = 0;
                        let mut removed = Vec::new();
                        t.calc.resize(t.columns.len(), false);
                        let calc_old = std::mem::take(&mut t.calc);
                        t.calc = calc_old
                            .iter()
                            .enumerate()
                            .filter(|(j, _)| {
                                let c = a + *j as u32;
                                !(c >= lo && c < hi)
                            })
                            .map(|(_, v)| *v)
                            .collect();
                        t.flags.resize(t.columns.len(), 0);
                        let flags_old = std::mem::take(&mut t.flags);
                        t.flags = flags_old
                            .iter()
                            .enumerate()
                            .filter(|(j, _)| {
                                let c = a + *j as u32;
                                !(c >= lo && c < hi)
                            })
                            .map(|(_, v)| *v)
                            .collect();
                        let ids_old = std::mem::take(&mut t.column_ids);
                        t.column_ids = ids_old
                            .into_iter()
                            .enumerate()
                            .filter(|(j, _)| {
                                let c = a + *j as u32;
                                !(c >= lo && c < hi)
                            })
                            .map(|(_, v)| v)
                            .collect();
                        t.columns.retain(|name| {
                            let c = a + i;
                            i += 1;
                            let keep = !(c >= lo && c < hi);
                            if !keep {
                                removed.push(name.clone());
                            }
                            keep
                        });
                        if !removed.is_empty() && !shadowed.contains(&t.id) {
                            gone.push((t.name.clone(), removed));
                        }
                    }
                    t.rect.c0 = na;
                    t.rect.c1 = nb;
                }
            }
            kept.push(t);
        }
        self.model.tables = kept;
        for (sheet, r, c, name) in headers {
            if let Some(sh) = self.model.sheet_mut(sheet) {
                sh.cells.set(r, c, Entry::Const(Value::from(name.as_str())));
            }
        }
        self.drawing_resplit(&resplit);

        for (id, c) in new_cols {
            if let Some(ti) = self.model.tables.iter().position(|t| t.id == id) {
                self.model.init_col_dxf(ti, c);
            }
        }
        if !gone.is_empty() || !removed.is_empty() {
            let ids: Vec<FormulaId> = self.model.formula_ids().collect();
            for fid in ids {
                let formula = self.model.formula(fid).formula.clone();
                let mut changed = false;
                let root = xlcalc_formula::formula::map_node(&formula.root, &mut |n| match n {
                    Node::StructRef { table, .. }
                        if removed
                            .iter()
                            .any(|r| xlcalc_core::text::eq_ordinal_ci(r, table)) =>
                    {
                        changed = true;
                        Some(Node::DeadRef(SheetRef::Current))
                    }
                    Node::StructRef { table, spec, .. } => {
                        let (a, b) = spec.cols.as_ref()?;
                        let dead = gone.iter().any(|(t, cols)| {
                            xlcalc_core::text::eq_ordinal_ci(t, table)
                                && cols.iter().any(|c| {
                                    xlcalc_core::text::eq_ordinal_ci(c, a)
                                        || xlcalc_core::text::eq_ordinal_ci(c, b)
                                })
                        });
                        changed |= dead;
                        dead.then_some(Node::DeadRef(SheetRef::Current))
                    }
                    _ => None,
                });
                if changed {
                    let host = self.model.formula(fid).addr;
                    let text = self.book().print_node(&root, host);
                    let mut f = self.model.formula_mut(fid);
                    f.formula = Arc::new(Formula {
                        root,
                        volatile: formula.volatile,
                        dynamic: formula.dynamic.clone(),
                        summary: Default::default(),
                    });
                    f.set_text(text);
                }
            }

            for t in self.model.tables.iter_mut() {
                for (_, snap) in t.calc_snap.iter_mut() {
                    let mut changed = false;
                    let root = xlcalc_formula::formula::map_node(&snap.root, &mut |n| match n {
                        Node::StructRef { table, spec, .. } => {
                            let (a, b) = spec.cols.as_ref()?;
                            let dead = gone.iter().any(|(t, cols)| {
                                xlcalc_core::text::eq_ordinal_ci(t, table)
                                    && cols.iter().any(|c| {
                                        xlcalc_core::text::eq_ordinal_ci(c, a)
                                            || xlcalc_core::text::eq_ordinal_ci(c, b)
                                    })
                            });
                            changed |= dead;
                            dead.then_some(Node::DeadRef(SheetRef::Current))
                        }
                        _ => None,
                    });
                    if changed {
                        *snap = Arc::new(Formula {
                            root,
                            volatile: snap.volatile,
                            dynamic: snap.dynamic.clone(),
                            summary: Default::default(),
                        });
                    }
                }
            }
        }
        self.model.pivots_shift(&s);
        self.model.doc_mut().track_shift(&s);

        let names: Vec<_> = self
            .model
            .names
            .iter()
            .filter(|d| {
                !(self.model.names.is_settled(d)
                    && !self.edit_options.summary_off()
                    && !d.formula.summary().may_target(d.host().sheet, s.sheet))
            })
            .cloned()
            .collect();
        self.edit_stats.names_rewritten += names.len() as u64;
        #[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
        for d in self.model.names.iter() {
            if self.model.names.is_settled(d)
                && !d.formula.summary().may_target(d.host().sheet, s.sheet)
            {
                let mut again = d.clone();
                again.refers_to = self.book().print_node(&d.formula.root, d.host());
                again.refresh_info();
                assert!(
                    again.refers_to == d.refers_to
                        && format!("{:?}", again.def_info) == format!("{:?}", d.def_info),
                    "settled name {:?} is not what an edit would write",
                    d.name
                );
            }
        }
        for mut def in names {
            let host = def.host();
            let root = map_refs(&def.formula.root, &mut |sheet, cref| {
                let (rows, cols) = abs_flags(cref);
                let along = if s.axis == Axis::Rows { rows } else { cols };
                let fixed = if s.cells {
                    rows == Some(true) && cols == Some(true)
                } else {
                    along != Some(false)
                };
                if s.insert
                    && s.limit.is_none()
                    && !s.cells
                    && targets_sheet(sheet, host.sheet, s.sheet)
                {
                    if let Some(c) = shift_abs_corner(cref, &s) {
                        return Some(Some(c));
                    }
                }

                if !targets_sheet(sheet, host.sheet, s.sheet) || !fixed {
                    None
                } else if within_limit(cref, host, &s) {
                    Some(shift_cref(cref, host, host, &s).ok())
                } else if s.limit.is_none() || s.cells {
                    s.straddle(cref, host, host).map(Some)
                } else {
                    None
                }
            });

            let root = xlcalc_formula::formula::map_node(&root, &mut |n| match n {
                Node::StructRef { table, spec, .. } => {
                    let dead = removed
                        .iter()
                        .any(|r| xlcalc_core::text::eq_ordinal_ci(r, table))
                        || spec.cols.as_ref().is_some_and(|(a, b)| {
                            gone.iter().any(|(t, cols)| {
                                xlcalc_core::text::eq_ordinal_ci(t, table)
                                    && cols.iter().any(|c| {
                                        xlcalc_core::text::eq_ordinal_ci(c, a)
                                            || xlcalc_core::text::eq_ordinal_ci(c, b)
                                    })
                            })
                        });
                    dead.then_some(Node::DeadRef(SheetRef::Current))
                }
                _ => None,
            });
            def.refers_to = self.book().print_node(&root, host);
            def.refresh_info();
            def.formula = Arc::new(Formula {
                root,
                volatile: def.formula.volatile,
                dynamic: def.formula.dynamic.clone(),
                summary: Default::default(),
            });
            self.model.names.insert(def.clone());
            self.model.names.mark_settled(&def);
        }
        self.model.data_tables = data_tables;

        if let Some(before) = snapshot {
            self.calc.state.relink_scope = Some(DirtyScope {
                inert: derive && !self.edit_options.inert_off(),
                to_calc: vec![s.sheet],
                ..DirtyScope::new(s.sheet, before)
            });
        }

        let retain = (cfg!(any(test, debug_assertions, feature = "shift-xcheck"))
            && total.is_multiple_of(2))
            || (total - keep.len() - derived.cheap) * 16 <= total;

        let retain =
            retain && !self.edit_options.force_full() && self.calc.state.frees == frees_before;
        if retain {
            self.calc.graph.begin_log();
            for (fid, precs) in &deleted_precs {
                self.calc.graph.remove(*fid, precs);
            }

            for (fid, precs) in &derived.stale {
                if self.model.formulas[*fid as usize].is_none() {
                    self.calc.graph.remove(*fid, precs);
                    continue;
                }
                for p in precs.iter().filter(|p| p.is_line()) {
                    self.calc.graph.remove(*fid, std::slice::from_ref(p));
                }
            }

            if derive {
                derived.shift = Some((
                    s.sheet,
                    s.axis == Axis::Rows,
                    if s.insert { s.at } else { s.at + s.count },
                    if s.insert {
                        s.count as i64
                    } else {
                        -(s.count as i64)
                    },
                    s.limit,
                ));
            }
        }
        derived.ids = Some((ids, listed.0, listed.1));
        let r = self.relink_and_recalc_keeping(Some(keep), retain, derived);
        Ok(r)
    }
}
impl Workbook {
    pub fn relink_and_recalc(&mut self) -> RecalcReport {
        self.relink_and_recalc_keeping(None, false, Derived::default())
    }

    pub(crate) fn tree_stamps(&self) -> Option<TreeStamps> {
        if self.edit_options.no_retained_relink {
            return None;
        }
        Some(TreeStamps {
            trees: self
                .model
                .formulas
                .iter()
                .map(|f| f.as_ref().map(|f| (f.formula.clone(), f.addr)))
                .collect(),
            frees: self.calc.state.frees,
        })
    }

    pub(crate) fn relink_and_recalc_unchanged(
        &mut self,
        stamps: Option<TreeStamps>,
    ) -> RecalcReport {
        let Some(stamps) = stamps.filter(|s| s.frees == self.calc.state.frees) else {
            return self.relink_and_recalc();
        };
        let keep: rustc_hash::FxHashSet<FormulaId> = self
            .model
            .formula_ids()
            .filter(|&fid| {
                let c = self.model.formula(fid);
                stamps
                    .trees
                    .get(fid as usize)
                    .and_then(|t| t.as_ref())
                    .is_some_and(|(t, at)| Arc::ptr_eq(t, &c.formula) && *at == c.addr)
                    && link_stable(self, &c.formula, c.addr, false)
            })
            .collect();
        drop(stamps);
        self.edit_stats.retained_relinks += 1;
        self.edit_stats.retained_kept += keep.len() as u64;
        self.relink_and_recalc_keeping(Some(keep), true, Derived::default())
    }

    fn relink_and_recalc_keeping(
        &mut self,
        keep: Option<rustc_hash::FxHashSet<FormulaId>>,
        retain: bool,
        mut derived: Derived,
    ) -> RecalcReport {
        let scope = self.calc.state.relink_scope.take();

        let live: Vec<FormulaId> = match derived.ids.take() {
            Some((ids, topo, len))
                if topo == self.calc.state.topo && len == self.model.formulas.len() =>
            {
                #[cfg(any(debug_assertions, feature = "shift-xcheck"))]
                assert!(
                    ids.iter().copied().eq(self.model.formula_ids()),
                    "the edit's list of formulas is not the live one"
                );
                ids
            }
            _ => self.model.formula_ids().collect(),
        };
        let circular_before = if scope.is_some() {
            std::mem::take(&mut self.calc.state.circular)
        } else {
            Default::default()
        };

        let mut dirty_before: rustc_hash::FxHashSet<FormulaId> = Default::default();
        #[cfg(debug_assertions)]
        let dirty_check: rustc_hash::FxHashSet<FormulaId> = if scope.is_some() {
            live.iter()
                .copied()
                .filter(|&f| self.model.hot(f).dirty)
                .collect()
        } else {
            Default::default()
        };

        let manual = self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual;

        let may_skip = manual && scope.as_ref().is_some_and(|s| s.inert);
        let mut lazy: Vec<usize> = Vec::new();
        let mut before: Vec<(FormulaId, Value, Option<Rect>)> = if manual {
            live.iter()
                .copied()
                .enumerate()
                .map(|(i, f)| {
                    if may_skip {
                        let cell = self.model.formula(f);
                        if cell.formula.summary().inert
                            && !cell.formula.volatile
                            && !matches!(cell.value, Value::Array(_))
                        {
                            lazy.push(i);
                            return (f, Value::Blank, None);
                        }
                    }
                    let a = self.model.formula(f).addr;

                    let blocked = self.model.sheet(a.sheet).and_then(|s| {
                        s.spills.blocked_rect(f).filter(|r| {
                            s.cells
                                .iter_rect(*r)
                                .any(|(rr, cc, _)| (rr, cc) != (a.row, a.col))
                                || s.spills.active_overlapping(*r)
                        })
                    });
                    (f, self.model.formula(f).value.clone(), blocked)
                })
                .collect()
        } else {
            Vec::new()
        };
        match &keep {
            Some(keep) if retain => {
                for &fid in &live {
                    if !keep.contains(&fid) && !derived.has(fid) {
                        let precs = std::mem::take(&mut self.model.formula_mut(fid).precedents);
                        self.calc.graph.remove(fid, &precs);
                        self.calc.state.volatile.remove(&fid);
                        self.model.set_volatile(fid, false);
                    }
                }
                if let Some((sheet, rows, first, delta, limit)) = derived.shift {
                    self.calc
                        .graph
                        .shift_points(sheet, rows, first, delta, limit);
                    self.calc
                        .graph
                        .shift_areas(sheet, rows, first, delta, limit);
                }
                if let Some((sheet, map)) = &derived.multi {
                    self.calc.graph.remap_rows(*sheet, &|r| map.map(r));
                }
            }
            _ => {
                self.calc.graph = self.calc.graph.fresh();
                self.calc.state.volatile.clear();
                self.model.clear_volatile();
            }
        }
        self.calc.state.circular.clear();
        self.calc.state.dirty_list.clear();

        if self.calc.state.spilling.is_empty() {
            self.calc.state.spilling = self
                .model
                .sheets
                .iter()
                .flat_map(|sh| sh.spills.active_ids())
                .collect();
        }
        let mut spilling = std::mem::take(&mut self.calc.state.spilling);
        if scope.as_ref().is_some_and(|s| s.keep_chain) {
            spilling.clear();
        }
        for sh in &mut self.model.sheets {
            sh.spills.reset();
            sh.dirty = Default::default();
        }
        xlcalc_calc::cse_eval::reserve_array_blocks(&mut self.model);

        let shifted = std::mem::take(&mut self.calc.state.shifted);
        self.calc.state.moved_now.clone_from(&shifted);

        let mt = self.model.settings.multi_threaded;
        let (ids, from_map) = match &derived.groups {
            Some(groups) => {
                let (mut ids, from_map) =
                    self.book()
                        .chain_order(&spilling, &Default::default(), false);
                if mt {
                    ids.sort_by_key(|&f| std::cmp::Reverse(groups[f as usize]));
                }
                (ids, from_map)
            }
            None => self.book().chain_order(&spilling, &shifted, mt),
        };
        self.calc.stats.chain_from_map += from_map as u64;

        let keep_walk = self.calc.state.walk.in_use();
        self.calc.state.keep_walk = false;
        self.chain_reset(&ids);
        if keep_walk {
            let keys: rustc_hash::FxHashMap<FormulaId, i64> =
                ids.iter().map(|&f| (f, self.model.hot(f).seq)).collect();
            let epoch = self.calc.state.chain_epoch;
            self.calc.state.walk.renumber(&keys, epoch);
        }

        let inert_on = scope.as_ref().is_some_and(|s| s.inert)
            && self.model.data_tables.is_empty()
            && spilling.is_empty()
            && !self.calc.state.defer_host;
        let mut chain_ok = inert_on;

        let mut range_latest: rustc_hash::FxHashMap<(SheetId, u32, u32, u32, u32), i64> =
            Default::default();

        const RANGE_BUDGET: u64 = 8_000_000;
        let mut range_budget = RANGE_BUDGET;
        let mut inert_ids: Vec<bool> = Vec::new();
        if inert_on {
            inert_ids.reserve(ids.len());
        }

        let rebuilt = scope.as_ref().filter(|s| s.inert).map(|s| s.sheet);
        for &fid in &ids {
            {
                let mut cell = if rebuilt.is_some_and(|sh| self.model.formula(fid).addr.sheet == sh)
                {
                    self.model.formula_mut_quiet(fid)
                } else {
                    self.model.formula_mut(fid)
                };
                let h = cell.hot();
                if h.dirty && scope.is_some() {
                    dirty_before.insert(fid);
                }
                h.dirty = false;
                h.on_stack = false;
                h.active = false;
            }
            if keep.as_ref().is_some_and(|k| k.contains(&fid)) {
                if !retain {
                    self.relink_from_precedents(fid);
                }
            } else if derived.has(fid) {
                if !retain {
                    self.relink_from_precedents(fid);
                } else if derived.has_ranges(fid) {
                    let precs = std::mem::take(&mut self.model.formula_mut(fid).precedents);
                    for p in precs.iter().filter(|p| p.is_line()) {
                        self.calc.graph.add(fid, std::slice::from_ref(p));
                    }
                    self.model.formula_mut(fid).precedents = precs;
                }
            } else {
                self.model.formula_mut_quiet(fid).precedents.clear();
                self.link_formula(fid);
            }
            if chain_ok {
                let f = self.model.formula(fid);
                let own = self.model.hot(fid).seq;

                chain_ok = f.array.is_none()
                    && f.spill.is_none()
                    && f.precedents.iter().all(|p| match p {
                        xlcalc_model::workbook::precs::Prec::Cell(sh, r, c) => self
                            .model
                            .formula_at(CellAddr::new(*sh, *r, *c))
                            .is_none_or(|g| self.model.hot(g).seq < own),
                        xlcalc_model::workbook::precs::Prec::Range(sh, rect) => {
                            let latest = *range_latest
                                .entry((*sh, rect.r0, rect.c0, rect.r1, rect.c1))
                                .or_insert_with(|| {
                                    let mut latest = i64::MIN;
                                    if let Some(s) = self.model.sheet(*sh) {
                                        range_budget =
                                            range_budget.saturating_sub(rect.cell_count() / 64 + 8);
                                        s.cells.for_each_in(*rect, |_, _, e| {
                                            if let Entry::Formula(g) = e {
                                                latest = latest.max(self.model.hot(*g).seq);
                                            }
                                        });
                                    }
                                    latest
                                });
                            latest < own
                        }
                        xlcalc_model::workbook::precs::Prec::Name(_) => false,
                    })
                    && range_budget > 0;
                inert_ids.push(
                    f.formula.summary().inert
                        && (keep.as_ref().is_some_and(|k| k.contains(&fid)) || derived.has(fid))
                        && !f.formula.volatile
                        && !matches!(f.value, Value::Array(_))
                        && !self.calc.state.volatile.contains(&fid)
                        && !self.calc.state.host_volatile.contains(&fid),
                );
            }
        }

        calc::dep_cache_follow(&mut self.book_mut());
        #[cfg(debug_assertions)]
        for fid in &ids {
            assert_eq!(
                dirty_before.contains(fid),
                dirty_check.contains(fid),
                "the dirty flag of {fid} changed before the relink read it"
            );
        }
        #[cfg(any(debug_assertions, feature = "shift-xcheck"))]
        if keep.is_some() {
            self.check_graph_current();
        }
        for fid in std::mem::take(&mut self.calc.state.dt_seed) {
            if self
                .model
                .formulas
                .get(fid as usize)
                .is_some_and(|f| f.is_some())
            {
                calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
        let mut redirty: Vec<FormulaId> = Vec::new();
        let chain_ids: Vec<FormulaId> = if chain_ok && manual && !lazy.is_empty() {
            ids.clone()
        } else {
            Vec::new()
        };
        let mut skipped: Vec<bool> = if manual && !lazy.is_empty() {
            vec![false; self.model.formulas.len()]
        } else {
            Vec::new()
        };

        self.with_op(Op::DtBlock, true, |this| {
            for (i, fid) in ids.into_iter().enumerate() {
                if chain_ok
                    && inert_ids[i]
                    && !dirty_before.contains(&fid)
                    && !circular_before.contains(&fid)
                {
                    if let Some(k) = skipped.get_mut(fid as usize) {
                        *k = true;
                    }

                    if scope.as_ref().is_some_and(|s| s.dirties(this.book(), fid)) {
                        if manual && this.calc.state.cmd_manual {
                            redirty.push(fid);
                        }
                        let sheet = this.model.formula(fid).addr.sheet;
                        if !this.calc.state.inert_sheets.contains(&sheet) {
                            this.calc.state.inert_sheets.push(sheet);
                        }
                        this.edit_stats.inert_skipped += 1;
                        if this
                            .model
                            .formula(fid)
                            .precedents
                            .iter()
                            .any(|p| matches!(p, xlcalc_model::workbook::precs::Prec::Range(..)))
                        {
                            this.edit_stats.inert_skipped_ranges += 1;
                        }
                    }
                    continue;
                }
                if scope.as_ref().is_none_or(|s| {
                    s.dirties(this.book(), fid)
                        || dirty_before.contains(&fid)
                        || circular_before.contains(&fid)
                }) {
                    calc::mark_dirty(&mut this.book_mut(), fid);
                    if manual && this.calc.state.cmd_manual && scope.is_some() {
                        redirty.push(fid);
                    }
                }
            }
        });

        let mut dropped: Vec<bool> = Vec::new();
        if !lazy.is_empty() {
            dropped = vec![false; before.len()];
            for &i in &lazy {
                let fid = before[i].0;
                let cell = self.model.formula(fid);
                if skipped[fid as usize] && !self.model.hot(fid).dirty {
                    dropped[i] = true;
                } else {
                    before[i].1 = cell.value.clone();
                }
            }
        }

        for &fid in scope.iter().flat_map(|s| s.spared.iter()) {
            let f = self.model.formula(fid);
            if let (false, Some(rect)) = (self.model.hot(fid).dirty, f.spill) {
                let sheet = f.addr.sheet;
                if let Some(sh) = self.model.sheet_mut(sheet) {
                    sh.spills.set_active(fid, rect);
                }
            }
        }

        let circ = (
            self.calc.state.circular_ref.clone(),
            self.calc.state.circ_iterating,
        );
        let report = if manual {
            self.not_a_pass(Workbook::recalc_applied)
        } else {
            self.recalc_applied()
        };
        if manual {
            (self.calc.state.circular_ref, self.calc.state.circ_iterating) = circ;
        }
        if !manual {
            let stuck: Vec<FormulaId> = self
                .calc
                .state
                .circular
                .iter()
                .copied()
                .filter(|&f| {
                    self.model
                        .formulas
                        .get(f as usize)
                        .is_some_and(|c| c.is_some())
                })
                .collect();
            for fid in stuck {
                let f = self.model.formula(fid);
                if !self.model.hot(fid).dirty || f.spill.is_some() {
                    continue;
                }
                let addr = f.addr;
                let Value::Array(a) = &f.value else { continue };
                if a.rows < 2 && a.cols < 2 {
                    continue;
                }
                let rect = Rect::new(
                    addr.row,
                    addr.col,
                    addr.row + a.rows - 1,
                    addr.col + a.cols - 1,
                );
                if let Some(sh) = self.model.sheet_mut(addr.sheet) {
                    sh.spills.set_active(fid, rect);
                }
                self.model.formula_mut(fid).spill = Some(rect);
            }
        }
        for (i, (fid, old, was_blocked)) in before.into_iter().enumerate() {
            if dropped.get(i).copied().unwrap_or(false) {
                continue;
            }
            let addr = self.model.formula(fid).addr;

            let old_fits = match &old {
                Value::Array(a) if a.rows > 1 || a.cols > 1 => {
                    let r = Rect::new(
                        addr.row,
                        addr.col,
                        addr.row + a.rows - 1,
                        addr.col + a.cols - 1,
                    );
                    self.model.sheet(addr.sheet).is_some_and(|s| {
                        !s.cells
                            .iter_rect(r)
                            .any(|(rr, cc, _)| (rr, cc) != (addr.row, addr.col))
                            && !s.spills.active_overlapping(r)
                    })
                }
                _ => false,
            };

            let had_spill = was_blocked.is_some()
                || matches!(&old, Value::Array(a) if a.rows > 1 || a.cols > 1);
            let blocked = !old_fits
                && had_spill
                && self
                    .model
                    .sheet(addr.sheet)
                    .is_some_and(|s| s.spills.is_blocked(fid));

            let unblocked = match (was_blocked, self.model.formula(fid).spill) {
                (Some(w), Some(n)) => w.rows() == n.rows() && w.cols() == n.cols(),
                _ => false,
            };
            let anchor_moved = blocked || unblocked;
            if self
                .model
                .formulas
                .get(fid as usize)
                .is_some_and(|f| f.is_some())
                && (!self.model.formula(fid).value.same_as(&old)
                    || (self.model.hot(fid).dirty && self.model.formula(fid).spill.is_none()))
                && !anchor_moved
            {
                let (addr, was_spilling) = (
                    self.model.formula(fid).addr,
                    self.model.formula(fid).spill.is_some(),
                );
                let rect = match &old {
                    Value::Array(a) if a.rows > 1 || a.cols > 1 => Some(Rect::new(
                        addr.row,
                        addr.col,
                        addr.row + a.rows - 1,
                        addr.col + a.cols - 1,
                    )),
                    _ => None,
                };

                let hit = rect.filter(|r| {
                    self.model.sheet(addr.sheet).is_some_and(|s| {
                        s.cells
                            .iter_rect(*r)
                            .any(|(rr, cc, _)| (rr, cc) != (addr.row, addr.col))
                    })
                });
                if let Some(r) = hit {
                    if let Some(sh) = self.model.sheet_mut(addr.sheet) {
                        sh.spills.set_blocked(fid, r);
                    }
                    self.model.formula_mut(fid).spill = None;
                    self.model.formula_mut(fid).value = Value::Error(xlcalc_core::XlError::SPILL);
                    self.set_dirty(fid, true);
                    self.calc.state.dirty_list.push(fid);
                    continue;
                }
                if rect.is_some() || was_spilling {
                    if let Some(sh) = self.model.sheet_mut(addr.sheet) {
                        sh.spills.remove(fid);
                        if let Some(r) = rect {
                            sh.spills.set_active(fid, r);
                        }
                    }
                }
                self.model.formula_mut(fid).spill = rect;
                self.model.formula_mut(fid).value = old;
                self.set_dirty(fid, true);
                self.calc.state.dirty_list.push(fid);
            }
        }

        let live = redirty.iter().all(|&f| {
            self.model
                .formulas
                .get(f as usize)
                .is_some_and(|c| c.is_some())
        });
        let walk_only = self.edit_options.no_redirty_inert;
        if walk_only || !(!chain_ids.is_empty() && live && self.redirty_inert(&chain_ids, &redirty))
        {
            for fid in redirty {
                if self
                    .model
                    .hot
                    .get(fid as usize)
                    .is_some_and(|h| h.live && !h.dirty)
                {
                    calc::mark_dirty(&mut self.book_mut(), fid);
                }
            }
        }
        report
    }

    fn redirty_inert(&mut self, chain: &[FormulaId], redirty: &[FormulaId]) -> bool {
        if !self.model.data_tables.is_empty()
            || self.calc.state.defer_host
            || self.calc.state.walk.tracking()
            || redirty.iter().any(|&f| {
                let c = self.model.formula(f);
                c.spill.is_some() || c.array.is_some()
            })
        {
            return false;
        }
        let mut marked = vec![false; self.model.formulas.len()];
        for &f in redirty {
            marked[f as usize] = true;
        }

        let was_dirty: Vec<bool> = self.model.hot.iter().map(|h| h.dirty).collect();
        let mut budget: u64 = 4_000_000;
        for &f in chain {
            let c = self.model.formula(f);
            if marked[f as usize] || self.model.hot(f).dirty {
                continue;
            }
            for p in &c.precedents {
                match p {
                    xlcalc_model::workbook::precs::Prec::Name(_) => return false,
                    xlcalc_model::workbook::precs::Prec::Range(_, r) => {
                        let cost = r.cell_count() / 64 + 8;
                        if budget < cost {
                            return false;
                        }
                        budget -= cost;
                    }
                    xlcalc_model::workbook::precs::Prec::Cell(..) => {}
                }
            }
        }
        for &f in redirty {
            if !self.model.hot(f).dirty {
                self.set_dirty(f, true);
                self.calc.state.dirty_list.push(f);
                self.calc.state.entered.push(f);
                if !self.calc.state.settled.is_empty() {
                    self.calc.state.settled.remove(&f);
                }
            }
        }
        for &f in chain {
            let c = self.model.formula(f);
            if marked[f as usize] || self.model.hot(f).dirty {
                continue;
            }
            let reads_dirty = c.precedents.iter().any(|p| match p {
                xlcalc_model::workbook::precs::Prec::Cell(sh, r, col) => self
                    .model
                    .formula_at(CellAddr::new(*sh, *r, *col))
                    .is_some_and(|g| self.model.hot(g).dirty && !was_dirty[g as usize]),
                xlcalc_model::workbook::precs::Prec::Range(sh, rect) => {
                    let mut hit = false;
                    if let Some(s) = self.model.sheet(*sh) {
                        s.cells.for_each_in(*rect, |_, _, e| {
                            if let Entry::Formula(g) = e {
                                hit |= self.model.hot(*g).dirty && !was_dirty[*g as usize];
                            }
                        });
                    }
                    hit
                }
                xlcalc_model::workbook::precs::Prec::Name(_) => false,
            });
            if reads_dirty {
                calc::mark_dirty(&mut self.book_mut(), f);
            }
        }
        true
    }

    pub fn copy_range(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<RecalcReport, EditError> {
        let to = Rect::new(
            dst.row,
            dst.col,
            dst.row.saturating_add(src.rows() - 1),
            dst.col.saturating_add(src.cols() - 1),
        );
        self.copy_range_tile(src_sheet, src, dst, Some(to))
    }

    pub(crate) fn copy_range_tile(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
        cf: Option<Rect>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Copy, |wb| {
            wb.note_changed(dst.sheet, &[notice::paste_area(src, notice::cell(dst))]);
            let report = wb.copy_range_run(src_sheet, src, dst)?;
            if let Some(to) = cf {
                wb.cfv_copy(src_sheet, src, dst.sheet, to, false, true);
            }
            wb.model.notify_list_select(dst.sheet, dst.row, dst.col);
            Ok(report)
        })
    }

    fn copy_range_run(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
    ) -> Result<RecalcReport, EditError> {
        if let Some(sh) = self.model.sheet_mut(dst.sheet) {
            sh.spills.touch();
        }
        let pairs = self.model.share_pairs(src_sheet, src, &[dst]);
        self.with_shares(&pairs, false, |wb| {
            wb.copy_range_with(src_sheet, src, dst, false)
        })
    }

    pub fn copy_range_with(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
        fill: bool,
    ) -> Result<RecalcReport, EditError> {
        let r = self.copy_range_with_cells(src_sheet, src, dst, fill);
        if fill && r.is_ok() {
            let to = Rect::new(
                dst.row,
                dst.col,
                dst.row + src.rows() - 1,
                dst.col + src.cols() - 1,
            );
            self.cfv_copy(src_sheet, src, dst.sheet, to, true, true);
        }
        r
    }

    fn copy_range_with_cells(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst: CellAddr,
        fill: bool,
    ) -> Result<RecalcReport, EditError> {
        if src.r0 > src.r1 || src.c0 > src.c1 || src.r1 >= MAX_ROWS || src.c1 >= MAX_COLS {
            return Err(EditError::Compile(
                "the range is outside the worksheet".into(),
            ));
        }
        let dr = dst.row as i64 - src.r0 as i64;
        let dc = dst.col as i64 - src.c0 as i64;
        if dst.row as u64 + src.rows() as u64 > MAX_ROWS as u64
            || dst.col as u64 + src.cols() as u64 > MAX_COLS as u64
        {
            return Err(EditError::Compile(
                "paste area does not fit on the sheet".into(),
            ));
        }
        self.model.sheet(src_sheet).ok_or(EditError::NoSuchSheet)?;
        self.model.sheet(dst.sheet).ok_or(EditError::NoSuchSheet)?;
        if src.rows() as u64 * src.cols() as u64 > MAX_PASTE_CELLS {
            return Err(EditError::Compile("The paste area is too large.".into()));
        }

        let room = self.model.tables.iter().find_map(|t| {
            let r = t.rect;
            let fits = t.sheet == dst.sheet
                && t.sheet == src_sheet
                && !t.totals
                && t.list_sel
                && src.intersects(&r)
                && dst.row == r.r1 + 1
                && r.c0 <= dst.col
                && dst.col + src.cols() - 1 <= r.c1;
            if !fits {
                return None;
            }
            let area = Rect::new(dst.row, r.c0, dst.row + src.rows() - 1, r.c1);
            self.model.first_busy_row(dst.sheet, area).map(|_| area)
        });
        if let Some(area) = room {
            self.insert_cells(dst.sheet, area, true)?;
        }
        self.names_follow(src_sheet, src, dst.sheet, true);
        let orig_tables: Vec<Rect> = self.model.tables.iter().map(|t| t.rect).collect();

        let late = if fill {
            Vec::new()
        } else {
            let to = Rect::new(
                dst.row,
                dst.col,
                dst.row + src.rows() - 1,
                dst.col + src.cols() - 1,
            );
            self.model.late_candidates(dst.sheet, to, false)
        };

        if !fill
            && src_sheet == dst.sheet
            && Rect::new(
                dst.row,
                dst.col,
                dst.row + src.rows() - 1,
                dst.col + src.cols() - 1,
            )
            .intersects(&src)
            && self
                .model
                .merges(src_sheet)
                .iter()
                .any(|m| m.intersects(&src) && !xlcalc_model::cse_model::inside(m, &src))
        {
            return Err(xlcalc_model::merge::merged_cell());
        }
        let blocks = self.paste_blocks_plan(src_sheet, src, dst)?;

        self.model.data_tables_overwritten(
            dst.sheet,
            Rect::new(
                dst.row,
                dst.col,
                dst.row + src.rows() - 1,
                dst.col + src.cols() - 1,
            ),
        )?;
        let entries: Vec<(u32, u32, Entry)> = {
            let sh = self.model.sheet(src_sheet).ok_or(EditError::NoSuchSheet)?;
            sh.cells
                .iter_rect(src)
                .map(|(r, c, e)| (r, c, e.clone()))
                .collect()
        };

        let by_pos: rustc_hash::FxHashMap<(u32, u32), usize> = if entries.len() > 8 {
            entries
                .iter()
                .enumerate()
                .map(|(i, e)| ((e.0, e.1), i))
                .collect()
        } else {
            Default::default()
        };
        let entry_at = |r: u32, c: u32| -> Option<&Entry> {
            if entries.len() > 8 {
                by_pos.get(&(r, c)).map(|&i| &entries[i].2)
            } else {
                entries.iter().find(|e| (e.0, e.1) == (r, c)).map(|e| &e.2)
            }
        };
        let mut plan: Vec<(CellAddr, PlannedCell)> = Vec::new();
        for r in src.r0..=src.r1 {
            for c in src.c0..=src.c1 {
                let to = CellAddr::new(dst.sheet, (r as i64 + dr) as u32, (c as i64 + dc) as u32);
                match entry_at(r, c) {
                    None => {
                        let in_header = src.rows() == 1
                            && entries.is_empty()
                            && self.model.tables.iter().any(|t| {
                                t.sheet == to.sheet
                                    && t.header_row() == Some(to.row)
                                    && (t.rect.c0..=t.rect.c1).contains(&to.col)
                                    && !(src.cols() > 1 && dst.col <= t.rect.c0)
                            });
                        if !in_header {
                            plan.push((to, Ok(Value::Blank)));
                        }
                    }
                    Some(Entry::Const(v)) => plan.push((to, Ok(v.clone()))),

                    Some(Entry::Formula(fid))
                        if is_table_formula(&self.model.formula(*fid).formula) =>
                    {
                        plan.push((to, Ok(self.model.formula(*fid).value.clone())))
                    }
                    Some(Entry::Formula(fid)) => {
                        let f = self.model.formula(*fid);
                        let from = f.addr;

                        if !self.calc.options.no_template
                            && f.formula.dynamic.get().is_some()
                            && self.shared_root(to).is_none()
                            && xlcalc_formula::formula_print::pure(&f.formula.root)
                            && copy_keeps_tree(&f.formula.root, to)
                        {
                            let text = if self.calc.options.eager_text {
                                xlcalc_model::workbook::FormulaText::Printed(
                                    self.book().print_node(&f.formula.root, to),
                                )
                            } else {
                                xlcalc_model::workbook::FormulaText::Pure
                            };
                            plan.push((
                                to,
                                Err((f.formula.clone(), text, f.value_at(f.addr.row, f.addr.col))),
                            ));
                            self.model.templates.hits += 1;
                            continue;
                        }
                        let root = edit_refs(&f.formula.root, &mut |sh, cref| {
                            self.model.copy_ref_edit(sh, cref, from, to)
                        });
                        let root = self.model.copy_struct_cols(&root, from, to, !fill);

                        let root = self.shared_root(to).unwrap_or(root);
                        let text = self.book().print_node(&root, to);
                        plan.push((
                            to,
                            Err((
                                Arc::new(Formula {
                                    root,
                                    volatile: f.formula.volatile,
                                    dynamic: f.formula.dynamic.clone(),
                                    summary: Default::default(),
                                }),
                                xlcalc_model::workbook::FormulaText::Printed(text),
                                f.value_at(f.addr.row, f.addr.col),
                            )),
                        ));
                    }
                }
            }
        }
        self.model.fmt_copy_block(src_sheet, src, dst);
        let mut report = RecalcReport::default();
        let mode = self.model.settings.mode;
        self.model.settings.mode = xlcalc_model::workbook::CalcMode::Manual;
        let fmt_src = (src_sheet, src);

        if src.cols() > 1 {
            let headers: Vec<CellAddr> = plan
                .iter()
                .filter(|(to, what)| {
                    matches!(what, Ok(Value::Blank))
                        && self.model.tables.iter().any(|t| {
                            t.sheet == to.sheet
                                && t.header_row() == Some(to.row)
                                && (t.rect.c0..=t.rect.c1).contains(&to.col)
                                && dst.col <= t.rect.c0
                        })
                })
                .map(|(to, _)| *to)
                .collect();
            if headers.len() > 1 {
                for (i, &to) in headers.iter().enumerate() {
                    self.set_value_exact(to, Value::from(format!("\u{1}{i}").as_str()));
                }
            }
        }
        for (to, what) in plan {
            match what {
                Ok(Value::Blank) => {
                    self.with_op(Op::PasteHeader, true, |wb| {
                        wb.set_value_exact(to, Value::Blank)
                    });
                }
                Ok(v) => {
                    self.set_value_exact(to, v);
                }
                Err((formula, text, shown)) => {
                    if let Some(fid) = self
                        .model
                        .formula_at(to)
                        .filter(|_| src_sheet == dst.sheet && dr == 0 && dc == 0)
                    {
                        let f = self.model.formula(fid);
                        let same = match &text {
                            xlcalc_model::workbook::FormulaText::Printed(t)
                            | xlcalc_model::workbook::FormulaText::Shadow(t) => {
                                *self.book().cell_text(fid) == **t
                            }
                            xlcalc_model::workbook::FormulaText::Pure => {
                                *self.book().cell_text(fid)
                                    == *self.book().print_node(&formula.root, to)
                            }
                        };
                        if same && f.array.is_none() && f.spill.is_none() {
                            calc::cell_changed(&mut self.book_mut(), to);
                            report.changed.push(to);
                            continue;
                        }
                    }
                    self.set_compiled_formula(to, formula, text);
                    self.note_share(to);
                    {
                        if let Some(fid) = self.model.formula_at(to) {
                            self.model.formula_mut(fid).value = shown;
                        }
                    }
                }
            }
            report.changed.push(to);
        }
        self.paste_blocks(blocks);

        if self
            .model
            .tables
            .iter()
            .map(|t| t.rect)
            .ne(orig_tables.iter().copied())
        {
            self.model.fmt_copy_block(fmt_src.0, fmt_src.1, dst);

            if self.model.tables.len() == orig_tables.len() {
                for (ti, &o) in orig_tables.iter().enumerate() {
                    let t = self.model.tables[ti].rect;
                    if self.model.tables[ti].sheet != dst.sheet
                        || self.model.tables[ti].totals
                        || t.r1 <= o.r1
                        || (t.r0, t.c0, t.c1) != (o.r0, o.c0, o.c1)
                    {
                        continue;
                    }
                    for r in o.r1 + 1..=t.r1 {
                        self.model
                            .extend_row_formats(dst.sheet, Rect::new(t.r0, t.c0, r, t.c1));
                    }
                }
            }
        }
        self.model.settings.mode = mode;
        if mode == xlcalc_model::workbook::CalcMode::Automatic && !self.op_on(Op::DeferPasteRecalc)
        {
            let r = self.recalc_applied();
            report.evaluations = r.evaluations;
            report.circular = r.circular;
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
                }) && matches!(
                    self.model
                        .sheet(a.sheet)
                        .and_then(|s| s.cells.get(a.row, a.col)),
                    Some(Entry::Formula(_))
                )
            })
            .collect();
        for a in headers {
            let text = xlcalc_fnlib::coerce::to_text(&self.book().value(a))
                .map(|t| t.to_string())
                .unwrap_or_else(|e| e.to_string());
            self.set_value(a, Value::from(text.as_str()));
        }

        let dest = Rect::new(
            dst.row,
            dst.col,
            dst.row + src.rows() - 1,
            dst.col + src.cols() - 1,
        );
        self.model.note_late_formats(dst.sheet, late);
        if !self.op_on(Op::NoAutoExpand) {
            self.model.note_pasted_col_formats(dst.sheet, dest);
        }
        self.paste_ends_calc(dst.sheet, dest);

        if let Some((ti, rect, rows, edge)) = Some(self.model.paste_growth(
            dst.sheet,
            dest,
            None,
            Some(&orig_tables),
            Some((src_sheet, src)),
            self.model.sheet_count() == 1,
        ))
        .flatten()
        .filter(|g| !(self.op_on(Op::NoAutoExpand) && g.2))
        {
            let info = crate::edit::moves::PasteInfo {
                block: dest,
                carries_fmt: true,
                protect_blanks: !edge,
            };
            self.grow_table_by_paste(ti, rect, rows, Some(info));
        }

        if let Some(area) = room {
            if let Some(ti) = self.model.tables.iter().position(|t| {
                t.sheet == dst.sheet && t.rect.c0 == area.c0 && t.rect.r1 + 1 == area.r0
            }) {
                let mut rect = self.model.tables[ti].rect;
                rect.r1 = area.r1;
                let info = crate::edit::moves::PasteInfo {
                    block: dest,
                    carries_fmt: true,
                    protect_blanks: true,
                };
                self.grow_table_by_paste(ti, rect, true, Some(info));
            }
        }

        if src_sheet == dst.sheet && !self.op_on(Op::NoAutoExpand) {
            self.paste_fills_calc_column(src, dest);
        }
        if !self.op_on(Op::NoAutoExpand) {
            self.paste_copies_table(src_sheet, src, dst.sheet, dest);
        }
        Ok(calc::finish_report(report))
    }

    fn paste_fills_calc_column(&mut self, src: Rect, dest: Rect) {
        let Some(ti) = self.model.tables.iter().position(|t| {
            let (d0, d1) = t.data_rows();
            let in_t = |r: Rect| r.r0 >= d0 && r.r1 <= d1 && r.c0 >= t.rect.c0 && r.c1 <= t.rect.c1;
            in_t(src) && in_t(dest) && src.rows() >= 2 && dest.rows() < d1 - d0 + 1
        }) else {
            return;
        };
        let t = &self.model.tables[ti];
        let sh = t.sheet;
        let cols: Vec<u32> = (dest.c0..=dest.c1)
            .filter(|c| {
                let sc = src.c0 + (c - dest.c0) % src.cols();
                t.calc
                    .get((sc - t.rect.c0) as usize)
                    .copied()
                    .unwrap_or(false)
                    && t.calc
                        .get((c - t.rect.c0) as usize)
                        .copied()
                        .unwrap_or(false)
            })
            .collect();
        for c in cols {
            let a = CellAddr::new(sh, dest.r0, c);
            if self.model.formula_at(a).is_some() {
                self.calc_fill_column(ti, a);
            }
        }
    }

    pub fn fill(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Fill, |wb| {
            wb.note_changed(sheet, &[src.union_bounds(&dst)]);

            wb.creating_formulas(|wb| wb.fill_run(sheet, src, dst))
        })
    }

    fn fill_run(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
    ) -> Result<RecalcReport, EditError> {
        if dst.rows() as u64 * dst.cols() as u64 > MAX_PASTE_CELLS {
            return Err(EditError::Compile("The fill range is too large.".into()));
        }

        let held_now = self.calc.state.fixed_now;
        if held_now.is_none() {
            self.calc.state.fixed_now = Some(xlcalc_model::workbook::current_serial());
        }

        let per_part = self.model.sheet(sheet).map_or(0, |sh| {
            sh.cells
                .iter_rect(src)
                .filter(|(_, _, e)| matches!(e, Entry::Formula(_)))
                .count()
        });
        let parts =
            dst.rows().div_ceil(src.rows()) as usize * dst.cols().div_ceil(src.cols()) as usize;
        let cells = dst.rows() as usize * dst.cols() as usize;
        self.model
            .formulas
            .reserve(per_part.saturating_mul(parts).min(cells));
        let r = self.fill_parts(sheet, src, dst);
        self.calc.state.fixed_now = held_now;
        r
    }

    fn fill_parts(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
    ) -> Result<RecalcReport, EditError> {
        self.one_pass(|wb| {
            let mut report = RecalcReport::default();

            let held = wb.calc.state.skip_volatile;
            let mut first_part = true;

            let parts =
                (dst.rows().div_ceil(src.rows()) * dst.cols().div_ceil(src.cols())) as usize;
            let mut done = 0;
            let mut r = dst.r0;
            while r <= dst.r1 {
                let mut c = dst.c0;
                while c <= dst.c1 {
                    let h = src.rows().min(dst.r1 - r + 1);
                    let w = src.cols().min(dst.c1 - c + 1);
                    let part = Rect::new(src.r0, src.c0, src.r0 + h - 1, src.c0 + w - 1);
                    done += 1;
                    let rep =
                        wb.with_op(Op::HoldIter, done < parts || wb.op_on(Op::HoldIter), |wb| {
                            wb.copy_range_with(sheet, part, CellAddr::new(sheet, r, c), true)
                        });
                    if first_part {
                        first_part = false;
                        wb.calc.state.skip_volatile = true;
                    }
                    let rep = match rep {
                        Ok(rep) => rep,
                        Err(e) => {
                            wb.calc.state.skip_volatile = held;
                            return Err(e);
                        }
                    };
                    report.evaluations += rep.evaluations;
                    report.changed.extend(rep.changed);
                    c += src.cols();
                }
                r += src.rows();
            }
            wb.calc.state.skip_volatile = held;
            Ok(calc::finish_report(report))
        })
    }
}

#[cfg(any(test, debug_assertions, feature = "shift-xcheck"))]
impl Workbook {
    pub(crate) fn check_graph_current(&self) {
        let mut fresh = xlcalc_calc::graph::DepGraph::default();
        let mut volatile = rustc_hash::FxHashSet::default();
        for fid in self.model.formula_ids() {
            let f = self.model.formula(fid);
            let precs = xlcalc_calc::graph::collect_precedents(self.book(), &f.formula, f.addr);
            assert!(
                precs == f.precedents,
                "stale precedents of formula {fid} at {:?}: {:?} vs {:?}",
                f.addr,
                f.precedents,
                precs
            );
            fresh.add(fid, &precs);
            if f.formula.volatile {
                volatile.insert(fid);
            }
        }
        assert!(
            fresh.contents() == self.calc.graph.contents(),
            "the retained dependency graph differs from a fresh one"
        );
        assert!(
            volatile == self.calc.state.volatile,
            "the volatile set differs from a fresh one"
        );
    }
}
impl Workbook {
    pub fn ext_source_shift(
        &mut self,
        link: usize,
        sheet: &str,
        rows: bool,
        at: u32,
        count: u32,
        insert: bool,
    ) -> Option<RecalcReport> {
        let ghost = self.model.ext_ghost(link, sheet)?;
        let s = Shift {
            sheet: ghost,
            axis: if rows { Axis::Rows } else { Axis::Cols },
            at,
            count,
            insert,
            limit: None,
            cells: false,
            opts: self.edit_options.shift,
        };
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        let mut any = false;
        for fid in ids {
            let (addr, formula) = {
                let f = self.model.formula(fid);
                (f.addr, f.formula.clone())
            };
            let mut hit = false;
            let root = map_refs(&formula.root, &mut |sh, cref| {
                if *sh != SheetRef::Sheet(ghost) {
                    return None;
                }
                let c = shift_cref(cref, addr, addr, &s).ok();
                if c.as_ref() != Some(cref) {
                    hit = true;
                    Some(c)
                } else {
                    None
                }
            });
            if !hit {
                continue;
            }
            any = true;
            let text = self.book().print_node(&root, addr);
            let mut f = self.model.formula_mut(fid);
            f.formula = Arc::new(Formula {
                root,
                volatile: formula.volatile,
                dynamic: formula.dynamic.clone(),
                summary: Default::default(),
            });
            f.set_text(text);
            f.spill = None;
        }
        any.then(|| self.relink_and_recalc())
    }
}

#[cfg(test)]
mod name_users {
    use super::*;

    #[test]
    fn an_insert_calculates_the_listed_names_users() {
        let mut wb = Workbook::new();
        let p = wb.model.sheet_at(0).id;
        let q = wb.add_sheet("Q").unwrap();
        let r = wb.add_sheet("R").unwrap();
        wb.set_input(CellAddr::new(q, 0, 1), "u").unwrap();
        wb.set_input(CellAddr::new(q, 1, 1), "3").unwrap();
        wb.add_table("Tq", q, Rect::new(0, 1, 1, 1)).unwrap();
        for (name, refers_to, scope) in [
            ("nmA", "=Q!$Z$9", None),
            ("nmN", "=nmA+1", None),
            ("nm3d", "=SUM(Q:R!$Z$9)", None),
            ("nmT", "=Tq[u]", None),
            ("loc", "=5", None),
            ("loc", "=Q!$Z$9", Some(q)),
        ] {
            wb.define_name(name, refers_to, scope).unwrap();
        }
        let readers = ["=nmA", "=nmN", "=SUM(nm3d)", "=SUM(nmT)", "=loc", "=Q!loc"];
        for (row, f) in readers.iter().enumerate() {
            wb.set_input(CellAddr::new(p, row as u32, 0), f).unwrap();
        }

        assert_eq!(wb.insert_rows(q, 40, 1).unwrap().evaluations, 5);

        assert_eq!(wb.insert_rows(r, 40, 1).unwrap().evaluations, 1);
    }
}

#[cfg(test)]
mod shift_differential {
    use super::*;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self, n: u32) -> u32 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            (self.0 % n as u64) as u32
        }
    }

    fn state(wb: &Workbook, sheets: &[SheetId]) -> String {
        let mut out = String::new();
        for &s in sheets {
            for r in 0..40 {
                for c in 0..8 {
                    let a = CellAddr::new(s, r, c);
                    if let Some(t) = wb.book().formula_text(a) {
                        out += &format!(
                            "{a:?} {t} {:?} {}
",
                            wb.book().value(a),
                            wb.book().cell_text(wb.model.formula_at(a).unwrap_or(0))
                        );
                    }
                }
            }
        }
        out += &wb.debug_chain();
        let mut names: Vec<String> = wb
            .model
            .names
            .iter()
            .map(|d| format!("{} {:?} {} {:?}", d.name, d.scope, d.refers_to, d.def_info))
            .collect();
        names.sort();
        out += &format!(
            "{names:?}
"
        );

        for fid in wb.model.formula_ids() {
            let f = wb.model.formula(fid);
            let fh = wb.model.hot(fid);
            out += &format!("{fid} {:?} {:?} dirty={}\n", f.addr, f.precedents, fh.dirty);
        }
        out += &format!("{:?}\n", wb.calc.graph.contents());
        wb.check_graph_current();
        out
    }

    #[derive(Clone, Copy)]
    enum Mode {
        Fast,
        General,
        Full,

        NoSummary,
    }

    fn run(seed: u64, mode: Mode) -> Vec<String> {
        let mut rng = Rng(seed * 2654435761 + 88172645463325252);
        let mut wb = Workbook::new();
        wb.edit_options.shift.force_full = matches!(mode, Mode::Full);
        wb.edit_options.shift.no_fast_shift = matches!(mode, Mode::General);
        wb.edit_options.no_summary = matches!(mode, Mode::NoSummary);
        let p = wb.model.sheet_at(0).id;
        let q = wb.add_sheet("Q").unwrap();
        let sheets = [p, q];
        wb.define_name("nm", "=Q!$A$3", None).unwrap();
        wb.define_name("nmx", "=P!$A$2+P!A5", None).unwrap();
        wb.define_name("cst", "=0.5 + 1", None).unwrap();
        wb.define_name("onlyq", "=sum( q!a1:a3 ) * 2", None)
            .unwrap();
        wb.define_name("locp", "=P!$A$2", Some(q)).unwrap();
        wb.define_name("locq", "=Q!$B$2:$B$4", Some(q)).unwrap();
        wb.define_name("relq", "=Q!A1", Some(p)).unwrap();
        wb.set_input(CellAddr::new(p, 20, 5), "h").unwrap();
        for r in 21..25 {
            wb.set_input(CellAddr::new(p, r, 5), &format!("{r}"))
                .unwrap();
        }
        wb.add_table("T1", p, Rect::new(20, 5, 24, 5)).unwrap();
        for s in sheets {
            for r in 0..12 {
                wb.set_input(CellAddr::new(s, r, 0), &format!("{}", rng.next(50)))
                    .unwrap();
            }
        }
        for s in sheets {
            for r in 0..30u32 {
                let k = rng.next(10) + 1;
                let (ra, rb) = (rng.next(25) + 1, rng.next(25) + 1);
                let ca = ["A", "$A", "B", "$B", "C"][rng.next(5) as usize];
                let dol = ["", "$"][rng.next(2) as usize];
                let f = match rng.next(27) {
                    20 => format!("=A{ra}+$B${rb}+B{k}"),
                    21 => format!("=$A${ra}*{ca}{rb}"),
                    22 => format!("=SUM($A$1:A{ra})+SUM(B{ra}:B{rb})"),
                    23 => format!("=INDEX(A:A,{k})+B{ra}"),
                    24 => format!("=Q!$A${ra}+Q!A{rb}+A{k}"),
                    25 => format!("=SUM(A{ra}:B{rb})+C{k}"),
                    26 => format!("=A{ra}+A{rb}+A{k}+B{ra}"),
                    9 => format!("={ca}{dol}{ra}+{ca}{dol}{rb}"),
                    10 => format!("=SUM({ca}{dol}{ra}:{ca}{dol}{rb})"),
                    11 => format!("=SUM($A$1:{dol}A{ra})*{dol}B{rb}"),
                    12 => format!("=Q!{ca}{dol}{ra}+Q!$B${rb}"),
                    13 => format!("=SUM(Q!A{ra}:B{rb})-P!A{k}"),
                    14 => format!("=SUM(P:Q!{ca}{dol}{ra}:{ca}{rb})"),
                    15 => format!("=SUM(T1[h])+{ca}{ra}"),
                    16 => format!("=nmx+{ca}{dol}{ra}"),
                    17 => format!("=SUMIF(A1:A{ra},\">1\",B1:B{rb})"),
                    18 => format!("=IF({ca}{ra}>1,{ca}{rb},A{k})&\"x\""),
                    19 => format!("=A{ra}:A{rb}"),
                    _ => String::new(),
                };
                let f = if f.is_empty() {
                    match rng.next(9) {
                        0 => format!("=A{}*2", r % 12 + 1),
                        1 => format!("=SUM($A$1:A{})", r % 12 + 1),
                        2 => format!("=B{}+SUM(A1:A{k})", r.max(1)),
                        3 => format!("=Q!A{k}+1"),
                        4 => "=SUM(A:A)".to_string(),
                        5 => "=nm+1".to_string(),
                        6 => format!("=NOW()*0+A{k}"),
                        7 => format!("=SUM(P:Q!A1:A{k})"),
                        _ => format!("=SUM(2:{})", k + 1),
                    }
                } else {
                    f
                };
                let col = 1 + rng.next(3);
                let _ = wb.set_input(CellAddr::new(s, r, col), &f);
            }
        }
        let mut log = vec![state(&wb, &sheets)];
        for _ in 0..25 {
            let s = sheets[rng.next(2) as usize];
            let at = rng.next(20);
            let n = rng.next(3) + 1;
            let rect = Rect::new(at, at % 4, at + n, at % 4 + rng.next(2));
            let _ = match rng.next(7) {
                0 => wb.insert_rows(s, at, n),
                1 => wb.delete_rows(s, at, n),
                2 => wb.insert_cols(s, at % 6, n),
                3 => wb.delete_cols(s, at % 6, n),
                4 => wb.insert_cells(s, rect, true),
                5 => wb.delete_cells(s, rect, true),
                _ => wb.delete_cells(s, rect, false),
            };
            log.push(state(&wb, &sheets));
        }
        log
    }

    #[test]
    fn limited_cell_edits_fast_equals_general() {
        let fs = [
            "=SUM(A2:A4)",
            "=SUM(A2:A4 A3:B3)",
            "=SUM(A2:INDEX(A:A,4))",
            "=SUM(A3:A3)",
            "=SUM(A2:A4,A6:A7)",
            "=SUM((A2:A4,A6:A7))",
            "=SUM(A4:A2)",
            "=SUM(B2:A4)",
            "=INDEX(A1:A8,3)",
            "=SUM(OFFSET(A2,0,0,3,1))",
            "=ROWS(A2:A4)",
            "=SUM(A2:A4*B2:B4)",
            "=SUMPRODUCT(A2:A4,B2:B4)",
            "=SUM($A$2:A4)",
            "=COUNTA(A2:C4)",
            "=SUM(A5:A5:A6)",
        ];
        let edits: [(Rect, bool, bool); 5] = [
            (Rect::new(2, 1, 3, 1), true, true),
            (Rect::new(1, 0, 2, 0), false, true),
            (Rect::new(1, 1, 1, 1), true, false),
            (Rect::new(3, 0, 3, 0), false, false),
            (Rect::new(3, 0, 3, 2), false, true),
        ];
        let go = |mode: Mode| {
            let mut wb = Workbook::new();
            wb.edit_options.shift.force_full = matches!(mode, Mode::Full);
            wb.edit_options.shift.no_fast_shift = matches!(mode, Mode::General);
            let p = wb.model.sheet_at(0).id;
            for r in 0..8u32 {
                for c in 0..3u32 {
                    wb.set_input(CellAddr::new(p, r, c), &format!("{}", (r + 1) * (c + 1)))
                        .unwrap();
                }
            }
            for (i, f) in fs.iter().enumerate() {
                wb.set_input(CellAddr::new(p, i as u32, 4), f).unwrap();
            }
            let mut log = vec![state(&wb, &[p])];
            for (rect, insert, down) in edits {
                if insert {
                    wb.insert_cells(p, rect, down).unwrap();
                } else {
                    wb.delete_cells(p, rect, down).unwrap();
                }
                log.push(state(&wb, &[p]));
            }
            log
        };
        let (a, b) = (go(Mode::Fast), go(Mode::General));
        for (i, (x, y)) in a.iter().zip(&b).enumerate() {
            assert_eq!(x, y, "step {i}");
        }
    }

    #[test]
    fn limited_cell_edit_sequences_fast_equal_general() {
        let go = |seed: u64, mode: Mode| {
            let mut rng = Rng(seed * 2654435761 + 88172645463325252);
            let mut wb = Workbook::new();
            wb.edit_options.shift.force_full = matches!(mode, Mode::Full);
            wb.edit_options.shift.no_fast_shift = matches!(mode, Mode::General);
            let p = wb.model.sheet_at(0).id;
            let q = wb.add_sheet("Q").unwrap();
            for s in [p, q] {
                for r in 0..10u32 {
                    for c in 0..4u32 {
                        let v = rng.next(40) + 1;
                        wb.set_input(CellAddr::new(s, r, c), &format!("{v}"))
                            .unwrap();
                    }
                }
            }
            for r in 0..24u32 {
                let (a, b) = (rng.next(10) + 1, rng.next(10) + 1);
                let (x, y) = (
                    ["A", "B", "C", "D"][rng.next(4) as usize],
                    ["A", "B", "C", "D"][rng.next(4) as usize],
                );
                let f = match rng.next(11) {
                    0 => format!("=SUM({x}{a}:{y}{b})"),
                    1 => format!("=MAX({x}{a}:{y}{b})+{x}{b}"),
                    2 => format!("={x}{a}*2+{y}{b}"),
                    3 => format!("=SUM({x}:{x})"),
                    4 => format!("=Q!{x}{a}+SUM(Q!{x}{a}:{y}{b})"),
                    5 => format!("=AVERAGE({x}{a}:{y}{b})"),
                    6 => format!("=SUM({x}{a}:{x}{b})-{y}{a}"),
                    7 => format!("=IF({x}{a}>20,SUM({x}{a}:{y}{b}),{y}{b})"),
                    8 => format!("=SUM($A$1:{y}{b})"),
                    9 => format!("=INDEX({x}1:{y}10,{a},1)"),
                    _ => format!("=ROUND(SUM({x}{a}:{y}{b})/3,2)"),
                };
                let (s, col) = ([p, q][rng.next(2) as usize], 5 + rng.next(2));
                wb.set_input(CellAddr::new(s, r, col), &f).unwrap();
            }
            wb.recalc();
            let mut log = vec![state(&wb, &[p, q])];
            for _ in 0..8 {
                let s = [p, q][rng.next(2) as usize];
                let (r0, c0) = (rng.next(10), rng.next(5));
                let band = Rect::new(r0, c0, r0 + rng.next(3), c0 + rng.next(3));
                let _ = match rng.next(8) {
                    0 => wb.insert_cells(s, band, true),
                    1 => wb.insert_cells(s, band, false),
                    2 | 3 => wb.delete_cells(s, band, true),
                    4 | 5 => wb.delete_cells(s, band, false),
                    6 => {
                        wb.set_value(
                            CellAddr::new(s, rng.next(10), rng.next(4)),
                            xlcalc_core::Value::Number(rng.next(90) as f64),
                        );
                        Ok(wb.recalc())
                    }
                    _ => wb.insert_rows(s, rng.next(10), 1),
                };
                log.push(state(&wb, &[p, q]));
            }
            log
        };
        for seed in 1..300u64 {
            let (a, b) = (go(seed, Mode::Fast), go(seed, Mode::General));
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
        }
    }

    #[test]
    fn affected_only_equals_full() {
        for seed in 1..40u64 {
            let (a, b) = (run(seed, Mode::General), run(seed, Mode::Full));
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
        }
    }

    #[test]
    fn fast_shift_equals_general() {
        for seed in 1..150u64 {
            let (a, b) = (run(seed, Mode::Fast), run(seed, Mode::General));
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
        }
    }

    #[test]
    fn rewrite_memo_equals_the_rewrite() {
        let go = |seed: u64, memo: bool| -> (Vec<String>, usize) {
            let mut rng = Rng(seed * 2654435761 + 88172645463325252);
            let mut wb = Workbook::new();
            wb.edit_options.no_rewrite_memo = !memo;
            let p = wb.model.sheet_at(0).id;
            let q = wb.add_sheet("Q").unwrap();
            let sheets = [p, q];
            wb.define_name("nm", "=Q!$A$3", None).unwrap();
            wb.define_name("nmr", "=P!A1", Some(q)).unwrap();
            wb.set_input(CellAddr::new(p, 30, 7), "h").unwrap();
            for r in 31..34 {
                wb.set_input(CellAddr::new(p, r, 7), &format!("{r}"))
                    .unwrap();
            }
            wb.add_table("T1", p, Rect::new(30, 7, 33, 7)).unwrap();
            for s in sheets {
                for r in 0..30 {
                    for c in 0..4 {
                        wb.set_input(CellAddr::new(s, r, c), &format!("{}", rng.next(60)))
                            .unwrap();
                    }
                }
            }
            let shapes: [&str; 18] = [
                "=A{r}*2",
                "=C{r}+A{r}",
                "=$A$1+B{r}",
                "=SUM(A{r}:C{r})",
                "=Q!A{r}+Q!$B$2",
                "=SUM($A$1:A{r})",
                "=SUM(2:3)+A{r}",
                "=INDEX(A:A,2)+C{r}",
                "=nm+A{r}",
                "=SUM(T1[h])+A{r}",
                "=B{r}+SUM(A{r}:A{r})",
                "=SUM(Q!A{r}:B{r})",
                "=IF(A{r}>9,B{r},C{r})",
                "=nmr+B{r}",
                "=SUM(P:Q!A{r})",
                "=A{r}:B{r}",
                "=-A{r}%+(B{r})",
                "=A{r}+A{r}",
            ];
            for (b, s) in [p, q, p, q, p, q].into_iter().enumerate() {
                let shape = shapes[rng.next(18) as usize];
                let col = 4 + rng.next(4);
                let r0 = rng.next(12) + b as u32 % 2;
                for k in 0..12 {
                    let r = r0 + k + 1;
                    let _ = wb.set_input(
                        CellAddr::new(s, r0 + k, col),
                        &shape.replace("{r}", &r.to_string()),
                    );
                }
            }
            if rng.next(2) == 0 {
                let _ = wb.merge_cells(p, Rect::new(2, 9, 3, 10), false);
            }
            wb.recalc();
            let mut log = vec![state(&wb, &sheets)];
            for _ in 0..10 {
                let s = sheets[rng.next(2) as usize];
                let at = rng.next(14);
                let n = rng.next(3) + 1;
                let band = Rect::new(at, at % 5, at + n, at % 5 + rng.next(3));
                let _ = match rng.next(9) {
                    0 | 1 => wb.insert_cols(s, rng.next(8), n),
                    2 | 3 => wb.delete_cols(s, rng.next(8), n),
                    4 => wb.insert_rows(s, at, n),
                    5 => wb.delete_rows(s, at, n),
                    6 => wb.insert_cells(s, band, rng.next(2) == 0),
                    7 => wb.delete_cells(s, band, rng.next(2) == 0),
                    _ => {
                        wb.set_value(
                            CellAddr::new(s, rng.next(10), rng.next(4)),
                            xlcalc_core::Value::Number(rng.next(90) as f64),
                        );
                        Ok(wb.recalc())
                    }
                };
                log.push(state(&wb, &sheets));
            }
            let hits = wb.edit_stats.rewrite_hits as usize;
            (log, hits)
        };
        let mut hits = 0;
        for seed in 1..200u64 {
            let ((a, h), (b, _)) = (go(seed, true), go(seed, false));
            hits += h;
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
        }
        assert!(hits > 2000, "the memo ran only {hits} times");
    }

    #[test]
    fn summary_equals_the_walk() {
        for seed in 1..150u64 {
            let (a, b) = (run(seed, Mode::Fast), run(seed, Mode::NoSummary));
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
        }
    }

    #[derive(Clone, Copy, PartialEq)]
    enum Inert {
        On,

        Off,

        NoLazyText,

        NoRedirty,
    }

    fn values(wb: &Workbook, sheets: &[SheetId]) -> String {
        let mut out = String::new();
        for &s in sheets {
            for r in 0..60 {
                for c in 0..6 {
                    out += &format!("{:?} ", wb.book().value(CellAddr::new(s, r, c)));
                }
            }
        }
        out
    }

    fn run_inert(seed: u64, mode: Inert) -> (Vec<String>, usize, usize) {
        let mut rng = Rng(seed * 2654435761 + 88172645463325252);
        let mut cells = Rng(seed * 7919 + 1442695040888963407);
        let mut wb = Workbook::new();
        wb.edit_options.no_inert = mode == Inert::Off;
        wb.edit_options.no_lazy_text = mode == Inert::NoLazyText;
        wb.edit_options.no_redirty_inert = mode == Inert::NoRedirty;
        let p = wb.model.sheet_at(0).id;
        let q = wb.add_sheet("Q").unwrap();
        let sheets = [p, q];
        let mut log = Vec::new();
        for s in sheets {
            for r in 0..8 {
                wb.set_input(CellAddr::new(s, r, 0), &format!("{}", rng.next(50)))
                    .unwrap();
            }
        }

        let order = rng.next(3) > 0;
        for s in sheets {
            for r in 1..40u32 {
                let (a, k) = (rng.next(r.min(8)) + 1, rng.next(5) + 1);

                let kind = rng.next(24);
                let banned: &[u32] = match seed % 4 {
                    0 => &[5, 6, 7, 9, 20, 21, 22, 23],
                    1 => &[6, 7, 9, 23],
                    2 => &[5, 6, 9, 23],
                    _ => &[],
                };
                let kind = if banned.contains(&kind) { 0 } else { kind };
                let f = match kind {
                    0 => format!("=B{r}*2"),
                    1 => format!("=A{a}+B{}", r.max(2) - 1),
                    2 => format!("=IF(A{a}>5,B{},C{})&\"x\"", r.max(2) - 1, r.max(2) - 1),
                    3 => format!("=ROUND(B{}*1.5,1)+MAX(A{a},A{k})", r.max(2) - 1),
                    4 => format!("=ABS(C{})-A{k}", r.max(2) - 1),
                    5 => format!("=ROW()+A{a}"),
                    6 => format!("=SUM(A1:A{})", k + 2),
                    7 => "=NOW()*0+A1".to_string(),
                    8 => format!("=Q!A{a}+A{k}"),
                    9 => format!("=SUM($A$1:A{a})+B{}", r.max(2) - 1),
                    10 => format!("=UPPER(LEFT(C{},2))", r.max(2) - 1),
                    11 => format!("=$A${a}+1"),
                    12 => format!("=B{}+1", r + 1),

                    20 => format!("=SUM(A{a}:B{})", r.max(2) - 1),
                    21 => format!("=MAX(A1:A3)-MIN(B{}:C{})", r.max(2) - 1, r.max(2) - 1),
                    22 => format!("=AVERAGE(A{a}:A{})*2+B{}", a + 2, r.max(2) - 1),
                    23 => format!("=SUM(B{}:B{})", r + 1, r + 3),
                    _ => format!("=B{}+1", r.max(2) - 1),
                };
                let col = 1 + rng.next(2);
                let _ = wb.set_input(CellAddr::new(s, r, col), &f);
            }
        }
        if order {
            wb.full_recalc();
        }
        log.push(state(&wb, &sheets));

        let mut manual = seed.is_multiple_of(3);
        if manual {
            wb.set_mode(xlcalc_model::workbook::CalcMode::Manual);
        }
        for _ in 0..22 {
            let s = sheets[rng.next(2) as usize];
            let at = rng.next(30);
            let n = rng.next(3) + 1;

            let step = rng.next(12);
            let c0 = cells.next(3);
            let band = Rect::new(at, c0, at + n - 1, c0 + cells.next(3));
            let step = if cells.next(5) == 0 {
                12 + cells.next(4)
            } else {
                step
            };
            let report = match step {
                0..=2 => Some(wb.insert_rows(s, at, n)),
                3 | 4 => Some(wb.delete_rows(s, at, n)),
                5 => Some(wb.insert_cols(s, at % 4, n)),
                6 => Some(wb.delete_cols(s, at % 4, n)),
                7 => {
                    manual = !manual;
                    wb.set_mode(if manual {
                        xlcalc_model::workbook::CalcMode::Manual
                    } else {
                        xlcalc_model::workbook::CalcMode::Automatic
                    });
                    None
                }
                8 => Some(Ok(wb.set_value(
                    CellAddr::new(s, rng.next(8), 0),
                    xlcalc_core::Value::Number(rng.next(100) as f64),
                ))),
                9 => Some(Ok(wb.recalc())),
                12 => Some(wb.insert_cells(s, band, true)),
                13 => Some(wb.delete_cells(s, band, true)),
                14 => Some(wb.delete_cells(s, band, false)),

                15 => {
                    let (r, k) = (cells.next(30) + 1, cells.next(30) + 1);
                    let f = format!("=B{k}+{r}");
                    Some(wb.set_input(CellAddr::new(s, r, 1 + cells.next(2)), &f))
                }
                _ => Some(wb.insert_rows(s, at % 5, 1)),
            };
            let mut line = String::new();
            if let Some(Ok(r)) = report {
                let mut changed: Vec<String> = r.changed.iter().map(|a| format!("{a:?}")).collect();
                changed.sort();
                let mut shs: Vec<String> = r.sheets.iter().map(|a| format!("{a:?}")).collect();
                shs.sort();
                line += &format!(
                    "{changed:?} {shs:?}
"
                );
            }
            line += &format!(
                "{:?}
",
                wb.take_notices()
            );
            line += &state(&wb, &sheets);
            line += &values(&wb, &sheets);
            log.push(line);
            if !manual && rng.next(3) == 0 {
                let before = values(&wb, &sheets);
                wb.full_recalc();
                assert_eq!(before, values(&wb, &sheets), "seed {seed}: stale value");
                let _ = wb.take_notices();
            }
        }
        let skipped = wb.edit_stats.inert_skipped as usize;
        let ranged = wb.edit_stats.inert_skipped_ranges as usize;
        (log, skipped, ranged)
    }

    #[test]
    fn inert_formulas_left_clean_equal_reevaluation() {
        let (mut skipped, mut ranged) = (0, 0);
        for seed in 1..200u64 {
            let (a, n, rn) = run_inert(seed, Inert::On);
            let (b, _, _) = run_inert(seed, Inert::Off);
            skipped += n;
            ranged += rn;
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                if x != y {
                    let mut msg = String::new();
                    for (l, r) in x.lines().zip(y.lines()).filter(|(l, r)| l != r) {
                        msg += &format!(
                            "
  on  {l}
  off {r}"
                        );
                    }
                    panic!("seed {seed}, step {i}:{msg}");
                }
            }
        }
        assert!(skipped > 500, "only {skipped} formulas were left clean");
        assert!(ranged > 50, "only {ranged} range readers were left clean");
    }

    #[test]
    fn redirty_inert_equals_the_walks() {
        for seed in 1..150u64 {
            let (a, _, _) = run_inert(seed, Inert::On);
            let (b, _, _) = run_inert(seed, Inert::NoRedirty);
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                if x != y {
                    let mut msg = String::new();
                    for (l, r) in x.lines().zip(y.lines()).filter(|(l, r)| l != r) {
                        msg += &format!(
                            "
  redirty {l}
  walks   {r}"
                        );
                    }
                    panic!("seed {seed}, step {i}:{msg}");
                }
            }
        }
    }

    #[test]
    fn redirty_inert_equals_a_walk_from_each() {
        let mut taken = 0;
        let mut stopped = 0;
        for seed in 1..400u64 {
            let build = |walks: bool| {
                let mut rng = Rng(seed * 2654435761 + 88172645463325252);
                let mut wb = Workbook::new();
                let p = wb.model.sheet_at(0).id;
                let q = wb.add_sheet("Q").unwrap();
                for s in [p, q] {
                    for r in 0..6 {
                        wb.set_input(CellAddr::new(s, r, 0), &format!("{}", rng.next(50)))
                            .unwrap();
                    }
                    for r in 1..30u32 {
                        let (a, k) = (rng.next(6) + 1, rng.next(r) + 1);
                        let f = match rng.next(6) {
                            0 => format!("=A{a}+1"),
                            1 => format!("=B{k}+C{k}"),
                            2 => format!("=SUM(B1:B{k})"),
                            3 => format!("=Q!B{k}*2"),
                            4 => format!("=C{k}+B{k}"),
                            _ => format!("=B{}+A{a}", r.max(1)),
                        };
                        let _ = wb.set_input(CellAddr::new(s, r, 1 + rng.next(2)), &f);
                    }
                }
                wb.full_recalc();
                wb.set_mode(xlcalc_model::workbook::CalcMode::Manual);
                let mut chain: Vec<FormulaId> = wb.model.formula_ids().collect();
                chain.sort_by_key(|&f| wb.model.hot(f).seq);

                let mut redirty = Vec::new();
                for &f in &chain {
                    match rng.next(8) {
                        0 | 1 => {
                            wb.set_dirty(f, true);
                            wb.calc.state.dirty_list.push(f);
                        }
                        2 => redirty.push(f),
                        _ => {}
                    }
                }
                let stops = redirty.iter().filter(|&&f| !wb.model.hot(f).dirty).count();
                if walks {
                    for &f in &redirty {
                        if !wb.model.hot(f).dirty {
                            calc::mark_dirty(&mut wb.book_mut(), f);
                        }
                    }
                } else {
                    assert!(wb.redirty_inert(&chain, &redirty), "seed {seed}");
                }
                let mut dirty: Vec<FormulaId> = chain
                    .iter()
                    .copied()
                    .filter(|&f| wb.model.hot(f).dirty)
                    .collect();
                dirty.sort_unstable();
                let mut list = wb.calc.state.dirty_list.clone();
                list.sort_unstable();
                let mut entered = wb.calc.state.entered.clone();
                entered.sort_unstable();
                (dirty, list, entered, stops)
            };
            let (a, b) = (build(false), build(true));
            assert_eq!(
                (&a.0, &a.1, &a.2),
                (&b.0, &b.1, &b.2),
                "seed {seed}: redirty_inert and the walks differ"
            );
            taken += a.0.len();
            stopped += a.3;
        }
        assert!(
            taken > 1000 && stopped > 100,
            "{taken} dirty, {stopped} sources"
        );
    }

    #[test]
    fn lazy_text_of_moved_formulas_equals_the_print() {
        for seed in 1..60u64 {
            let (a, _, _) = run_inert(seed, Inert::On);
            let (b, _, _) = run_inert(seed, Inert::NoLazyText);
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
        }
    }

    #[test]
    fn snapshot_predicate_equals_text_compare() {
        for seed in 1..13u64 {
            let mut rng = Rng(seed * 2654435761 + 88172645463325252);
            let mut wb = Workbook::new();
            let p = wb.model.sheet_at(0).id;
            let q = wb.add_sheet("Q").unwrap();
            let r = wb.add_sheet("R").unwrap();
            let sheets = [p, q, r];
            wb.define_name("nm", "=Q!$A$3", None).unwrap();
            wb.define_name("locp", "=P!$A$2", Some(q)).unwrap();
            for s in sheets {
                for row in 0..10 {
                    wb.set_input(CellAddr::new(s, row, 0), &format!("{}", rng.next(50)))
                        .unwrap();
                }
                for row in 0..12u32 {
                    let (a, b, k) = (rng.next(25) + 1, rng.next(25) + 1, rng.next(8) + 1);
                    let f = match rng.next(12) {
                        0 => format!("=A{a}+B{b}"),
                        1 => format!("=$A${a}+A{k}"),
                        2 => format!("=SUM(A{a}:B{b})"),
                        3 => format!("=Q!A{a}+R!$A${b}"),
                        4 => format!("=nm+A{k}"),
                        5 => format!("=SUM(P:R!A{a}:A{b})"),
                        6 => format!("=ROW()+A{a}"),
                        7 => format!("=A{}+1", row.max(1)),
                        8 => format!("=SUM(2:{})+A:A", k + 1),
                        9 => format!("=IF(A{a}>1,\"x\",B{b})&\"y\""),
                        10 => format!("=locp+R!B{k}"),
                        _ => format!("=A{a}*{k}"),
                    };
                    let _ = wb.set_input(CellAddr::new(s, row, 1 + rng.next(3)), &f);
                }
            }
            let mut renames = 0;
            for _ in 0..25 {
                let s = sheets[rng.next(3) as usize];
                let at = rng.next(20);
                let n = rng.next(3) + 1;
                let rect = Rect::new(at, at % 4, at + n, at % 4 + rng.next(2));
                let to = CellAddr::new(s, rng.next(25), rng.next(6));
                let op = rng.next(12);
                let _ = match op {
                    0 => wb.insert_rows(s, at, n),
                    1 => wb.delete_rows(s, at, n),
                    2 => wb.insert_cols(s, at % 6, n),
                    3 => wb.delete_cols(s, at % 6, n),
                    4 => wb.insert_cells(s, rect, true),
                    5 => wb.delete_cells(s, rect, false),
                    6 | 7 => wb.move_range(s, rect, to),
                    8 => {
                        renames += 1;
                        wb.rename_sheet(s, &format!("W_{renames}"))
                    }
                    _ => wb.insert_rows(s, at, 1),
                };
            }
        }
    }

    #[test]
    fn snapshot_predicate_over_sheet_delete() {
        for seed in 1..30u64 {
            let mut rng = Rng(seed * 2654435761 + 88172645463325252);
            let mut wb = Workbook::new();
            let p = wb.model.sheet_at(0).id;
            let q = wb.add_sheet("Q").unwrap();
            let r = wb.add_sheet("R").unwrap();
            wb.define_name("nm", "=Q!$A$3", None).unwrap();
            for (i, s) in [p, q, r].into_iter().enumerate() {
                for row in 0..6u32 {
                    let k = rng.next(5) + 1;
                    let f = match rng.next(5) {
                        0 => format!("=A{k}+Q!A{k}"),
                        1 => format!("=R!$A${k}+nm"),
                        2 => format!("=SUM(P:R!A1:A{k})"),
                        3 => format!("=A{k}+1"),
                        _ => format!("=Q!A{k}*R!B{k}"),
                    };
                    let _ = wb.set_input(CellAddr::new(s, row, 1 + i as u32 % 2), &f);
                }
            }
            let _ = wb.insert_rows(p, rng.next(5), 1);
            let _ = wb.delete_sheet([q, r][rng.next(2) as usize]);
        }
    }

    #[test]
    fn untouched_names_are_not_rewritten() {
        let rewritten = |off: bool| {
            let mut wb = Workbook::new();
            wb.edit_options.no_summary = off;
            let p = wb.model.sheet_at(0).id;
            let q = wb.add_sheet("Q").unwrap();
            for i in 0..20 {
                wb.define_name(&format!("nmq_{i}"), &format!("=Q!$A${}", i + 1), None)
                    .unwrap();
            }
            wb.define_name("nmp", "=P!$A$1", None).unwrap();
            wb.define_name("nmc", "=0.25", None).unwrap();
            wb.insert_rows(p, 5, 1).unwrap();
            wb.edit_stats.names_rewritten = 0;
            wb.insert_rows(p, 5, 1).unwrap();
            wb.insert_rows(p, 5, 1).unwrap();
            let n = wb.edit_stats.names_rewritten as usize;

            assert_eq!(wb.model.names.get("NMP", None).unwrap().refers_to, "P!$A$1");
            wb.insert_rows(q, 0, 1).unwrap();
            assert_eq!(
                wb.model.names.get("NMQ_0", None).unwrap().refers_to,
                "Q!$A$2"
            );
            n
        };

        assert_eq!(rewritten(false), 2);
        assert_eq!(rewritten(true), 2 * 22);
    }

    #[test]
    fn a_chain_insert_walks_no_tree() {
        let walks = |off: bool| {
            let mut wb = Workbook::new();
            wb.edit_options.no_summary = off;
            let s = wb.model.sheet_at(0).id;
            wb.set_input(CellAddr::new(s, 0, 0), "1").unwrap();
            for r in 1..300u32 {
                wb.set_input(CellAddr::new(s, r, 0), &format!("=A{r}+1"))
                    .unwrap();
            }
            wb.edit_stats.tree_walks = 0;
            wb.insert_rows(s, 0, 1).unwrap();
            let n = wb.edit_stats.tree_walks as usize;
            assert_eq!(
                wb.book().formula_text(CellAddr::new(s, 300, 0)).as_deref(),
                Some("=A300+1")
            );
            n
        };
        assert_eq!(walks(false), 0);
        assert_eq!(walks(true), 299);
    }

    #[test]
    fn summary_rules() {
        let mut wb = Workbook::new();
        let p = wb.model.sheet_at(0).id;
        let q = wb.add_sheet("Q").unwrap();
        let rows = |at, count, insert| Shift {
            sheet: p,
            axis: Axis::Rows,
            at,
            count,
            insert,
            limit: None,
            cells: false,
            opts: Default::default(),
        };
        let check = |wb: &mut Workbook, f: &str, host: u32, new: u32, s: &Shift| {
            let a = CellAddr::new(p, host, 1);
            wb.set_input(a, f).unwrap();
            let fid = wb.model.formula_at(a).unwrap();
            let formula = wb.model.formula(fid).formula.clone();
            formula.summary().untouched(a, CellAddr::new(p, new, 1), s)
        };

        assert!(check(&mut wb, "=A99+1", 99, 100, &rows(50, 1, true)));

        assert!(!check(&mut wb, "=A9+1", 99, 100, &rows(50, 1, true)));

        assert!(!check(&mut wb, "=A99+1", 10, 10, &rows(50, 1, true)));

        assert!(check(&mut wb, "=$A$3+A99", 99, 100, &rows(50, 1, true)));

        assert!(!check(&mut wb, "=$A$90+A99", 99, 100, &rows(50, 1, true)));

        assert!(!check(
            &mut wb,
            "=SUM($A$3:A99)",
            99,
            100,
            &rows(50, 1, true)
        ));

        assert!(check(&mut wb, "=SUM($A$3:A9)", 10, 10, &rows(50, 1, true)));

        assert!(!check(&mut wb, "=Q!A99", 99, 100, &rows(50, 1, true)));
        assert!(check(&mut wb, "=Q!$A$99", 99, 100, &rows(50, 1, true)));

        assert!(check(&mut wb, "=A99+1", 99, 98, &rows(50, 1, false)));
        assert!(!check(&mut wb, "=A40+1", 99, 98, &rows(50, 1, false)));
        let _ = q;
    }

    #[test]
    fn fast_rect_equals_the_adjuster() {
        let mut answered = 0;
        for axis in [Axis::Rows, Axis::Cols] {
            let max = if axis == Axis::Rows {
                MAX_ROWS
            } else {
                MAX_COLS
            };
            for at in (0..9).chain(max - 6..max - 1) {
                for count in 1..5u32 {
                    for insert in [true, false] {
                        if !insert && at + count > max {
                            continue;
                        }
                        for limit in [None, Some((1, 3)), Some((2, 5)), Some((0, 16383))] {
                            let s = Shift {
                                sheet: SheetId(0),
                                axis,
                                at,
                                count,
                                insert,
                                limit,
                                cells: limit.is_some(),
                                opts: Default::default(),
                            };
                            let pts: Vec<u32> = (0..14).chain(max - 8..max).collect();
                            for &lo in &pts {
                                for &hi in pts.iter().filter(|&&h| h >= lo) {
                                    for (o0, o1) in
                                        [(0, 0), (2, 5), (0, 16383), (1, 3), (3, 4), (6, 9)]
                                    {
                                        let r = match axis {
                                            Axis::Rows => Rect::new(lo, o0, hi, o1),
                                            Axis::Cols => Rect::new(o0, lo, o1, hi),
                                        };
                                        if let Some(f) = s.fast_rect(&r) {
                                            answered += 1;
                                            let g =
                                                xlcalc_formula::adjust::AdjustContext::of_shift(&s)
                                                    .area(&r);
                                            assert_eq!(Some(f), g, "{s:?} {r:?}");
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
        assert!(answered > 10_000);
    }
}

#[cfg(test)]
mod chain_differential {
    use super::*;
    use xlcalc_model::workbook::CalcMode;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self, n: u32) -> u32 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            (self.0 % n as u64) as u32
        }
    }

    fn chain_state(wb: &Workbook) -> String {
        let mut out = format!(
            "epoch {} top {}\n",
            wb.calc.state.chain_epoch, wb.calc.state.next_new_seq
        );
        out += &format!("{:?}\n", wb.calc.state.chain.iter().collect::<Vec<_>>());
        for fid in wb.model.formula_ids() {
            let f = wb.model.formula(fid);
            let fh = wb.model.hot(fid);
            out += &format!("{fid} {:?} seq {} {:?}\n", f.addr, fh.seq, f.value);
        }
        out += &wb.debug_chain();
        out
    }

    fn run(seed: u64, old: bool) -> (Vec<String>, u64, u64) {
        let mut rng = Rng(seed * 2654435761 + 88172645463325252);
        let mut wb = Workbook::new();
        wb.calc.options.no_chain_fast = old;
        let p = wb.model.sheet_at(0).id;
        let q = wb.add_sheet("Q").unwrap();
        let sheets = [p, q];
        wb.model.set_multi_threaded(rng.next(2) == 0);
        for s in sheets {
            for r in 0..10 {
                wb.set_input(CellAddr::new(s, r, 0), &format!("{}", rng.next(50)))
                    .unwrap();
            }
        }
        let mut log = Vec::new();
        for step in 0..40 {
            let s = sheets[rng.next(2) as usize];
            let at = rng.next(14);
            let n = rng.next(3) + 1;
            let (r, c) = (rng.next(20), 1 + rng.next(3));
            let k = rng.next(9) + 1;
            match rng.next(16) {
                0 | 1 => {
                    let f = match rng.next(8) {
                        0 => format!("=A{k}+1"),
                        1 => format!("=SUM(A1:A{k})"),
                        2 => format!("=Q!A{k}*2"),
                        3 => "=SEQUENCE(3)".to_string(),
                        4 => format!("=A1:A{k}*2"),
                        5 => format!("=B{}+1", r + 1),
                        6 => format!("=P!A{k}+Q!A{k}"),
                        _ => format!("=NOW()*0+A{k}"),
                    };
                    let _ = wb.set_input(CellAddr::new(s, r, c), &f);
                }
                2 => {
                    let _ = wb.set_array_formula(
                        s,
                        Rect::new(r, 5, r + 1, 5),
                        &format!("=A{k}:A{}*3", k + 1),
                    );
                }
                3 => {
                    wb.model.set_multi_threaded(rng.next(2) == 0);
                }
                4 => {
                    wb.set_mode(if rng.next(2) == 0 {
                        CalcMode::Manual
                    } else {
                        CalcMode::Automatic
                    });
                }
                5 => {
                    wb.recalc();
                }
                6 => {
                    let _ = (rng.next(3), rng.next(2));
                }
                7 | 8 => {
                    let _ = wb.insert_rows(s, at, n);
                }
                9 => {
                    let _ = wb.delete_rows(s, at, n);
                }
                10 => {
                    let _ = wb.insert_cols(s, at % 6, n);
                }
                11 => {
                    let _ = wb.delete_cols(s, at % 6, n);
                }
                12 => {
                    let _ = wb.insert_cells(s, Rect::new(at, at % 4, at + n, at % 4 + 1), true);
                }
                13 => {
                    let _ = wb.delete_cells(s, Rect::new(at, at % 4, at + n, at % 4 + 1), false);
                }
                _ => {
                    let _ = wb.insert_rows(s, at, 1);
                    let _ = wb.delete_rows(s, at + 5, 1);
                }
            }
            log.push(format!("step {step}\n{}", chain_state(&wb)));
        }
        (log, wb.calc.stats.chain_from_map, wb.calc.stats.chain_kept)
    }

    #[test]
    fn chain_without_resort_equals_the_old_relink() {
        let mut steps = 0;
        let (mut from_map, mut kept) = (0, 0);
        for seed in 1..60u64 {
            let ((a, fm, k), (b, _, _)) = (run(seed, false), run(seed, true));
            for (i, (x, y)) in a.iter().zip(&b).enumerate() {
                assert_eq!(x, y, "seed {seed}, step {i}");
            }
            steps += a.len();
            from_map += fm;
            kept += k;
        }
        assert!(steps > 1000);

        println!("relinks from the map {from_map}, chains kept {kept}");
        assert!(from_map > 500 && kept > 100, "{from_map} {kept}");
    }
}
