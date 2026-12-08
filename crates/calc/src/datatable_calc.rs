use crate::calc;
use crate::host::BookMut;
use crate::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::datatable::{inputs, is_table_formula, DataTable};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{Entry, FormulaId};

pub fn table_cell_dirtied(wb: &mut BookMut<'_>, addr: CellAddr) {
    if wb.op_on(Op::DtBlock) {
        return;
    }
    for t in &mut wb.model.data_tables {
        if t.contains_interior(addr) {
            t.dirty = true;
        }
    }
}

pub fn mark_self_fed(wb: &mut BookMut<'_>) {
    for i in 0..wb.model.data_tables.len() {
        if !wb.model.data_tables[i].dirty && self_fed(wb, &wb.model.data_tables[i]) {
            wb.model.data_tables[i].dirty = true;
        }
    }
}

fn self_fed(wb: &BookMut<'_>, t: &DataTable) -> bool {
    let Some(ins) = inputs(wb.model, t) else {
        return false;
    };
    let targets: Vec<CellAddr> = ins.iter().filter_map(|(_, a)| *a).collect();
    if targets.is_empty() {
        return false;
    }
    let mut firsts = Vec::new();
    if ins[0].0 {
        firsts.push(CellAddr::new(t.sheet, t.rect.r0, t.rect.c0 + 1));
    }
    if ins[1].0 {
        firsts.push(CellAddr::new(t.sheet, t.rect.r0 + 1, t.rect.c0));
    }
    let mut seen: rustc_hash::FxHashSet<FormulaId> = Default::default();
    let mut work: Vec<FormulaId> = firsts
        .iter()
        .filter_map(|&a| wb.model.formula_at(a))
        .collect();
    while let Some(f) = work.pop() {
        if !seen.insert(f) {
            continue;
        }
        let cell = wb.model.formula(f);
        if is_table_formula(&cell.formula) {
            continue;
        }
        for p in &cell.precedents {
            let (s, rect) = match p {
                xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => (*s, Rect::cell(*r, *c)),
                xlcalc_model::workbook::precs::Prec::Range(s, rect) => (*s, *rect),
                _ => continue,
            };
            if targets
                .iter()
                .any(|a| a.sheet == s && rect.contains(a.row, a.col))
            {
                return true;
            }
            if let Some(sh) = wb.model.sheet(s) {
                for (_, _, e) in sh.cells.iter_rect(rect) {
                    if let Entry::Formula(g) = e {
                        work.push(*g);
                    }
                }
            }
        }
    }
    false
}

fn reads_results(wb: &BookMut<'_>, t: &DataTable, u: &DataTable) -> bool {
    let target = u.interior();
    let mut seen: rustc_hash::FxHashSet<FormulaId> = Default::default();
    let mut work: Vec<FormulaId> = Vec::new();
    let start = Rect::new(t.rect.r0, t.rect.c0, t.rect.r1, t.rect.c1);
    let push_rect = |sheet: SheetId, rect: Rect, work: &mut Vec<FormulaId>| {
        if let Some(sh) = wb.model.sheet(sheet) {
            for (_, _, e) in sh.cells.iter_rect(rect) {
                if let Entry::Formula(f) = e {
                    work.push(*f);
                }
            }
        }
    };

    push_rect(
        t.sheet,
        Rect::new(start.r0, start.c0, start.r0, start.c1),
        &mut work,
    );
    push_rect(
        t.sheet,
        Rect::new(start.r0, start.c0, start.r1, start.c0),
        &mut work,
    );
    while let Some(f) = work.pop() {
        if !seen.insert(f) {
            continue;
        }
        let cell = wb.model.formula(f);
        if is_table_formula(&cell.formula) {
            continue;
        }
        for p in &cell.precedents {
            let (s, rect) = match p {
                xlcalc_model::workbook::precs::Prec::Cell(s, r, c) => (*s, Rect::cell(*r, *c)),
                xlcalc_model::workbook::precs::Prec::Range(s, rect) => (*s, *rect),
                _ => continue,
            };
            if s == u.sheet && rect.intersects(&target) {
                return true;
            }
            push_rect(s, rect, &mut work);
        }
    }
    false
}

pub fn table_pass(wb: &mut BookMut<'_>, report: &mut RecalcReport) {
    if !wb.model.data_tables.iter().any(|t| t.dirty) {
        return;
    }
    wb.with_op(Op::DtBlock, true, |wb| loop {
        let dirty: Vec<usize> = (0..wb.model.data_tables.len())
            .filter(|&i| wb.model.data_tables[i].dirty)
            .collect();
        let Some(&first) = dirty.first() else {
            break;
        };
        let pick = dirty
            .iter()
            .copied()
            .find(|&i| {
                !dirty.iter().any(|&j| {
                    j != i && reads_results(wb, &wb.model.data_tables[i], &wb.model.data_tables[j])
                })
            })
            .unwrap_or(first);
        wb.model.data_tables[pick].dirty = false;
        let t = wb.model.data_tables[pick].clone();
        compute(wb, &t, report);
    });
}

fn put(wb: &mut BookMut<'_>, a: CellAddr, e: Option<Entry>) {
    set_entry(wb, a, e);
    calc::cell_changed(wb, a);
}

fn set_entry(wb: &mut BookMut<'_>, a: CellAddr, e: Option<Entry>) {
    let sh = wb.model.sheet_mut(a.sheet).unwrap();
    match e {
        Some(e) => {
            sh.cells.set(a.row, a.col, e);
        }
        None => {
            sh.cells.remove(a.row, a.col);
        }
    }
}

struct Marks {
    epoch: u64,
    list: Vec<FormulaId>,

    words: Vec<(SheetId, u32, u32, u64)>,
    cols: Vec<(SheetId, u32)>,
}

impl Marks {
    fn new(wb: &BookMut<'_>, list: Vec<FormulaId>) -> Marks {
        let mut pos: Vec<(SheetId, u32, u32)> = list
            .iter()
            .map(|&f| {
                let a = wb.model.formula(f).addr;
                (a.sheet, a.col, a.row)
            })
            .collect();
        pos.sort_unstable();
        let mut words: Vec<(SheetId, u32, u32, u64)> = Vec::new();
        let mut cols: Vec<(SheetId, u32)> = Vec::new();
        for (s, c, r) in pos {
            let base = r & !63;
            match words.last_mut() {
                Some(w) if (w.0, w.1, w.2) == (s, c, base) => w.3 |= 1 << (r & 63),
                _ => words.push((s, c, base, 1 << (r & 63))),
            }
            if cols.last() != Some(&(s, c)) {
                cols.push((s, c));
            }
        }
        Marks {
            epoch: wb.calc.graph.epoch(),
            list,
            words,
            cols,
        }
    }
}

fn marks_fixed(wb: &BookMut<'_>, ins: &[CellAddr]) -> bool {
    let st = &wb.calc.state;
    !wb.calc.options.no_table_replay
        && !wb.calc.options.legacy_sched
        && st.dirty_list.is_empty()
        && !st.walk.in_use()
        && !st.defer_host
        && wb.model.sheets.iter().all(|s| s.dirty.is_empty())
        && ins.iter().all(|a| {
            wb.model.sheet(a.sheet).is_some_and(|sh| {
                sh.spills.owner_of(a.row, a.col).is_none()
                    && sh.spills.anchors_wanting(a.row, a.col).is_empty()
            })
        })
}

fn plain_marks(wb: &BookMut<'_>, list: &[FormulaId], clean: bool) -> bool {
    list.iter().all(|&f| {
        wb.model
            .formulas
            .get(f as usize)
            .and_then(|c| c.as_ref())
            .is_some_and(|c| !(clean && wb.model.hot(f).dirty) && c.spill.is_none())
    })
}

fn replay_marks(wb: &mut BookMut<'_>, m: &Marks) {
    wb.calc.state.pre.clear();
    for &f in &m.list {
        let h = wb.model.hot_mut(f);
        debug_assert!(h.live && !h.dirty);
        h.dirty = true;
    }
    for &(s, col, base, bits) in &m.words {
        if let Some(sh) = wb.model.sheet_mut(s) {
            sh.dirty.insert_bits(base, col, bits);
        }
    }
    for &(s, col) in &m.cols {
        if let Some(sh) = wb.model.sheet(s) {
            sh.cells.note_unclean(col);
        }
    }
    let st = &mut wb.calc.state;
    st.dirty_list.extend_from_slice(&m.list);
    if wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
        st.entered.extend_from_slice(&m.list);
        if !st.settled.is_empty() {
            for f in &m.list {
                st.settled.remove(f);
            }
        }
    }
}

fn compute(wb: &mut BookMut<'_>, t: &DataTable, report: &mut RecalcReport) {
    let Some([(has_row, row_in), (has_col, col_in)]) = inputs(wb.model, t) else {
        return;
    };
    let int = t.interior();

    let spills = |a: Option<CellAddr>| {
        a.and_then(|a| wb.model.formula_at(a)).is_some_and(|fid| {
            wb.model.formula(fid).spill.is_some()
                || wb
                    .model
                    .sheet(t.sheet)
                    .is_some_and(|sh| sh.spills.is_blocked(fid))
        })
    };
    if (has_row && row_in.is_none())
        || (has_col && col_in.is_none())
        || spills(row_in)
        || spills(col_in)
    {
        let v = Value::Error(xlcalc_core::XlError::REF);
        for r in int.r0..=int.r1 {
            for c in int.c0..=int.c1 {
                let dst = CellAddr::new(t.sheet, r, c);
                if let Some(fid) = wb.model.formula_at(dst) {
                    if is_table_formula(&wb.model.formula(fid).formula) {
                        if !wb.model.formula(fid).value.same_as(&v) {
                            report.changed.push(dst);
                        }
                        debug_assert!(!v.contains_circ());
                        wb.model.formula_mut(fid).value = v.clone();
                    }
                }
            }
        }
        calc::rect_changed(wb, t.sheet, int);
        let r = calc::recalc_cells(wb);
        report.evaluations += r.evaluations;
        report.add_sheets(&r);
        report.changed.extend(r.changed);
        return;
    }
    let at = |r, c| CellAddr::new(t.sheet, r, c);

    type Unit = (Vec<(CellAddr, CellAddr)>, Vec<(CellAddr, CellAddr)>);
    let mut units: Vec<Unit> = Vec::new();
    let (r0, c0) = (t.rect.r0, t.rect.c0);
    match (row_in, col_in) {
        (Some(ri), Some(ci)) => {
            for r in int.r0..=int.r1 {
                for c in int.c0..=int.c1 {
                    units.push((
                        vec![(ri, at(r0, c)), (ci, at(r, c0))],
                        vec![(at(r, c), at(r0, c0))],
                    ));
                }
            }
        }
        (None, Some(ci)) => {
            for r in int.r0..=int.r1 {
                units.push((
                    vec![(ci, at(r, c0))],
                    (int.c0..=int.c1).map(|c| (at(r, c), at(r0, c))).collect(),
                ));
            }
        }
        (Some(ri), None) => {
            for c in int.c0..=int.c1 {
                units.push((
                    vec![(ri, at(r0, c))],
                    (int.r0..=int.r1).map(|r| (at(r, c), at(r, c0))).collect(),
                ));
            }
        }
        (None, None) => return,
    }
    let mut saved: Vec<(CellAddr, Option<Entry>)> = Vec::new();
    for a in [row_in, col_in].into_iter().flatten() {
        if !saved.iter().any(|(s, _)| *s == a) {
            let e = wb
                .model
                .sheet(a.sheet)
                .and_then(|s| s.cells.get(a.row, a.col).cloned());
            saved.push((a, e));
        }
    }

    let legacy = wb.calc.options.legacy_table_report;
    let replay_on = !wb.calc.options.no_table_replay;
    let mut seen: rustc_hash::FxHashSet<CellAddr> = Default::default();

    let mut last: Vec<CellAddr> = Vec::new();
    let mut absorb = |report: &mut RecalcReport, r: RecalcReport| {
        report.evaluations += r.evaluations;
        report.add_sheets(&r);
        if legacy {
            report.changed.extend(r.changed);
        } else if replay_on && r.changed == last {
        } else {
            report
                .changed
                .extend(r.changed.iter().copied().filter(|&a| seen.insert(a)));
            if replay_on {
                last = r.changed;
            }
        }
    };

    let ins: Vec<CellAddr> = saved.iter().map(|(a, _)| *a).collect();
    let replayable = !saved
        .iter()
        .any(|(_, e)| matches!(e, Some(Entry::Formula(_))));
    let mut marks: Option<Marks> = None;
    let mut vals: Vec<(CellAddr, Value)> = Vec::new();
    for (subs, writes) in units {
        vals.clear();
        vals.extend(subs.iter().map(|&(i, h)| (i, wb.model.value(h))));
        let fixed = replayable && marks_fixed(wb, &ins);
        let replay = fixed
            && marks.as_ref().is_some_and(|m| {
                m.epoch == wb.calc.graph.epoch() && plain_marks(wb, &m.list, true)
            });
        for (i, v) in vals.drain(..) {
            let e = (!v.is_blank()).then_some(Entry::Const(v));
            if replay {
                set_entry(wb, i, e);
            } else {
                put(wb, i, e);
            }
        }
        if let Some(m) = marks.as_ref().filter(|_| replay) {
            replay_marks(wb, m);
            wb.calc.stats.table_replays += 1;
        } else if fixed {
            let list = wb.calc.state.dirty_list.clone();
            marks = plain_marks(wb, &list, false).then(|| Marks::new(wb, list));
        }
        wb.calc.state.hot_list = replay;
        let r = if legacy {
            calc::recalc_cells(wb)
        } else {
            calc::recalc_cells_raw(wb)
        };
        wb.calc.state.hot_list = false;
        absorb(report, r);
        let results: Vec<(CellAddr, Value)> = writes
            .iter()
            .map(|&(dst, m)| {
                let v = wb.model.value(m);
                (dst, if v.is_blank() { Value::Number(0.0) } else { v })
            })
            .collect();
        for (dst, v) in results {
            let Some(fid) = wb.model.formula_at(dst) else {
                continue;
            };
            if !is_table_formula(&wb.model.formula(fid).formula) {
                continue;
            }
            if !wb.model.formula(fid).value.same_as(&v) {
                report.changed.push(dst);
            }
            debug_assert!(!v.contains_circ());
            wb.model.formula_mut(fid).value = v;
        }
    }
    for (a, e) in saved {
        put(wb, a, e);
    }
    calc::rect_changed(wb, t.sheet, int);
    let r = calc::recalc_cells(wb);
    absorb(report, r);
}
