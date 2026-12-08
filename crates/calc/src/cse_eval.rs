use crate::host::BookMut;
use std::sync::Arc;
use xlcalc_core::address::Rect;
use xlcalc_core::{Array, Value};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{FormulaId, Model};

pub fn lift_to_block(value: Value, rows: u32, cols: u32) -> Value {
    let a = match value {
        Value::Array(a) => a,
        v if rows == 1 && cols == 1 => return v,
        v => Arc::new(Array::new(1, 1, vec![v])),
    };
    if rows == 1 && cols == 1 {
        return a.data[0].clone();
    }
    if a.rows == rows && a.cols == cols {
        return Value::Array(a);
    }
    let na = Value::Error(xlcalc_core::XlError::NA);

    let mut data = Vec::with_capacity(rows as usize * cols as usize);
    for r in 0..rows {
        let row_src = (a.rows < 2).then_some(0).or((r < a.rows).then_some(r));
        for c in 0..cols {
            let col_src = (a.cols < 2).then_some(0).or((c < a.cols).then_some(c));
            data.push(match (row_src, col_src) {
                (Some(rr), Some(cc)) => a.get(rr, cc).clone(),
                _ => na.clone(),
            });
        }
    }
    Array::new(rows, cols, data).into_value()
}

pub fn lift_to_block_circ(value: Value, rows: u32, cols: u32) -> Value {
    let (vr, vc) = match &value {
        Value::Array(a) => (a.rows, a.cols),
        _ => (1, 1),
    };
    let all_circ = match &value {
        Value::Array(a) => a
            .data
            .iter()
            .all(|v| matches!(v, Value::Error(xlcalc_core::XlError::CIRC))),
        v => matches!(v, Value::Error(xlcalc_core::XlError::CIRC)),
    };
    let fitted = lift_to_block(value, rows, cols);
    match fitted {
        Value::Array(a) if all_circ => {
            let data = a
                .data
                .iter()
                .enumerate()
                .map(|(i, v)| {
                    let (r, c) = (i as u32 / cols, i as u32 % cols);
                    if (vr > 1 && r >= vr) || (vc > 1 && c >= vc) {
                        Value::Error(xlcalc_core::XlError::CIRC)
                    } else {
                        v.clone()
                    }
                })
                .collect();
            Array::new(rows, cols, data).into_value()
        }
        v => v,
    }
}

pub fn settle_array(
    wb: &mut BookMut<'_>,
    fid: FormulaId,
    report: &mut RecalcReport,
) -> Option<(Value, Vec<FormulaId>, Option<bool>)> {
    let (rows, cols) = wb.model.formula(fid).array?;
    if reads_own_cell(wb, fid) {
        return None;
    }
    let (saved, saved_spill) = {
        let f = wb.model.formula(fid);
        (f.value.clone(), f.spill)
    };
    let block = wb.model.array_block(fid);
    let mut prev = lift_to_block(Value::Error(xlcalc_core::XlError::CIRC), rows, cols);
    let mut out = None;
    for _ in 0..rows * cols + 1 {
        {
            let mut f = wb.model.formula_mut(fid);
            f.value = prev.clone();
            f.spill = block.filter(|b| !b.is_cell());
        }
        let (v, interrupt, sources, host_volatile) = {
            let f = wb.model.formula(fid);
            let mut ctx = crate::eval::EvalCtx::new(&*wb, f.addr);
            ctx.own = Some(fid);
            ctx.allow_partial = true;
            let v = crate::eval::eval_formula(&mut ctx, &f.formula.root);
            (
                v,
                ctx.interrupt,
                ctx.circ_sources,
                ctx.observed.host_volatile,
            )
        };
        report.evaluated(wb.model.formula(fid).addr.sheet);
        if interrupt.is_some() {
            break;
        }
        let next = lift_to_block_circ(v, rows, cols);
        if next.same_as(&prev) {
            out = Some((next, sources, host_volatile));
            break;
        }
        prev = next;
    }
    let mut f = wb.model.formula_mut(fid);
    f.value = saved;
    f.spill = saved_spill;
    out
}

pub fn reads_own_cell(wb: &BookMut<'_>, fid: FormulaId) -> bool {
    use xlcalc_formula::formula::{CRef, Node, SheetRef};
    let Some(block) = wb.model.array_block(fid) else {
        return false;
    };
    let host = wb.model.formula(fid).addr;
    let mut hit = false;
    xlcalc_formula::formula::walk(&wb.model.formula(fid).formula.root, &mut |n| {
        if let Node::Ref(sr, CRef::Cell { row, col }) = n {
            if matches!(sr, SheetRef::Current | SheetRef::Own) || *sr == SheetRef::Sheet(host.sheet)
            {
                if let (Some(r), Some(c)) = (
                    row.resolve(host.row, 1 << 20, false),
                    col.resolve(host.col, 1 << 14, false),
                ) {
                    hit |= block.contains(r, c);
                }
            }
        }
    });
    hit
}

pub fn reserve_array_blocks(model: &mut Model) {
    if !model.has_arrays() {
        return;
    }
    let ids: Vec<FormulaId> = model.formula_ids().collect();
    for fid in ids {
        if let Some(b) = model.array_block(fid).filter(|b: &Rect| !b.is_cell()) {
            let sheet = model.formula(fid).addr.sheet;
            if let Some(sh) = model.sheet_mut(sheet) {
                sh.spills.set_active(fid, b);
            }
            let mut f = model.formula_mut(fid);
            f.spill = Some(b);
            if !matches!(f.value, Value::Array(_)) {
                f.value = lift_to_block(f.value.clone(), b.rows(), b.cols());
            }
        }
    }
}

#[cfg(test)]
mod lift_tests {
    use super::*;
    use xlcalc_core::XlError;

    fn arr(rows: u32, cols: u32) -> Value {
        Array::new(
            rows,
            cols,
            (0..rows * cols)
                .map(|i| Value::Number(i as f64 + 1.0))
                .collect(),
        )
        .into_value()
    }

    fn cells(v: &Value) -> Vec<Value> {
        match v {
            Value::Array(a) => a.data.to_vec(),
            v => vec![v.clone()],
        }
    }

    fn same(got: &Value, want: Vec<Value>) {
        let got = cells(got);
        assert_eq!(got.len(), want.len());
        for (g, w) in got.iter().zip(&want) {
            assert!(g.same_as(w), "{g:?} != {w:?}");
        }
    }

    fn n(x: f64) -> Value {
        Value::Number(x)
    }

    #[test]
    fn scalar_repeats_and_one_cell_block_takes_first_element() {
        same(&lift_to_block(n(7.0), 2, 2), vec![n(7.0); 4]);
        same(&lift_to_block(n(7.0), 1, 1), vec![n(7.0)]);
        same(&lift_to_block(arr(2, 2), 1, 1), vec![n(1.0)]);
    }

    #[test]
    fn one_wide_dimensions_repeat_the_rest_is_na() {
        let na = Value::Error(XlError::NA);
        let v = lift_to_block(arr(1, 2), 2, 3);
        same(
            &v,
            vec![n(1.0), n(2.0), na.clone(), n(1.0), n(2.0), na.clone()],
        );
        let v = lift_to_block(arr(2, 1), 3, 2);
        same(
            &v,
            vec![n(1.0), n(1.0), n(2.0), n(2.0), na.clone(), na.clone()],
        );
        let v = lift_to_block(arr(2, 2), 3, 3);
        same(
            &v,
            vec![
                n(1.0),
                n(2.0),
                na.clone(),
                n(3.0),
                n(4.0),
                na.clone(),
                na.clone(),
                na.clone(),
                na,
            ],
        );
    }

    #[test]
    fn extra_elements_are_dropped() {
        let v = lift_to_block(arr(3, 3), 2, 2);
        same(&v, vec![n(1.0), n(2.0), n(4.0), n(5.0)]);
    }
}
