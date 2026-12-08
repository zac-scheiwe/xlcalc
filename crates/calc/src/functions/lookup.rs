use std::cmp::Ordering;

use super::{args, lazy, lookup_index, FnDef, MANY};
use crate::eval::call::{call_lifted, lifted_branch};
use crate::eval::ops::compare;
use crate::eval::EvalCtx;
use xlcalc_core::address::{col_to_letters, parse_a1_rect, Rect, MAX_COLS, MAX_ROWS};
use xlcalc_core::number::ffuzz;
use xlcalc_core::number::sfix;
use xlcalc_core::text::Wildcard;
use xlcalc_core::{Array, Value, XlError};
use xlcalc_fnlib::args::array_or_scalar;
use xlcalc_fnlib::args::boolean;
use xlcalc_fnlib::args::ifuzz;
use xlcalc_fnlib::args::opval;
use xlcalc_fnlib::args::text;
use xlcalc_fnlib::args::Grid;
use xlcalc_fnlib::args::R;
use xlcalc_fnlib::types::{Area, Operand, Reference};
use xlcalc_formula::formula::Node;
use xlcalc_model::workbook::Entry;

pub const DEFS: &[FnDef] = &[
    args("ROW", 0, 1, "R", |c, o| row_col(c, o, true)),
    args("COLUMN", 0, 1, "R", |c, o| row_col(c, o, false)),
    args("ROWS", 1, 1, "R", |c, o| rows_cols(c, o, true)),
    args("COLUMNS", 1, 1, "R", |c, o| rows_cols(c, o, false)),
    args("AREAS", 1, 1, "R", |_, o| match &o[0] {
        Operand::Ref(r) => Operand::Val(Value::Number(r.areas().len() as f64)),
        Operand::Val(Value::Error(e)) => Operand::err(*e),
        _ => Operand::err(XlError::VALUE),
    }),
    args("INDEX", 2, 4, "RVVV", index),
    args("MATCH", 2, 3, "RRR", match_outer),
    args("VLOOKUP", 3, 4, "RRRR", |c, o| vhlookup_outer(c, o, true)),
    args("HLOOKUP", 3, 4, "RRRR", |c, o| vhlookup_outer(c, o, false)),
    lazy("CHOOSE", 2, MANY, choose),
    args("OFFSET", 3, 5, "RRRRR", offset),
    args("INDIRECT", 1, 2, "RR", indirect),
    args("ADDRESS", 2, 5, "VVVVV", address),
    args("TRANSPOSE", 1, 1, "R", transpose),
];

fn row_col(ctx: &mut EvalCtx, ops: &[Operand], row: bool) -> Operand {
    let rect = match ops.first() {
        None | Some(Operand::Missing) => ctx
            .wb
            .model
            .host_block(ctx.host)
            .unwrap_or(Rect::cell(ctx.host.row, ctx.host.col)),
        Some(Operand::Ref(r)) => match r.single() {
            Some(a) => a.rect,
            None => return Operand::err(XlError::REF),
        },
        Some(Operand::Val(Value::Error(e))) => return Operand::err(*e),
        Some(_) => return Operand::err(XlError::VALUE),
    };
    let (start, n) = if row {
        (rect.r0, rect.rows())
    } else {
        (rect.c0, rect.cols())
    };

    if n == 1
        && (ctx.node_cls == xlcalc_formula::formula::classes::Class::Val
            || ctx.in_lambda
            || ctx.dynamic_host())
    {
        return Operand::Val(Value::Number(start as f64 + 1.0));
    }
    let data: Vec<Value> = (0..n)
        .map(|i| Value::Number((start + i) as f64 + 1.0))
        .collect();
    Operand::Val(
        if row {
            Array::column(data)
        } else {
            Array::row(data)
        }
        .into_value(),
    )
}

fn rows_cols(_ctx: &mut EvalCtx, ops: &[Operand], rows: bool) -> Operand {
    let (r, c) = match &ops[0] {
        Operand::Ref(Reference::Grid(g)) => (g.rows, g.cols),
        Operand::Ref(r) => match r.single() {
            Some(a) => (a.rect.rows(), a.rect.cols()),
            None => return Operand::err(XlError::REF),
        },
        Operand::Val(Value::Array(a)) => (a.rows, a.cols),
        Operand::Val(Value::Error(e)) => return Operand::err(*e),
        _ => (1, 1),
    };
    Operand::Val(Value::Number(if rows { r } else { c } as f64))
}

fn index(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(Operand::Val(Value::Error(e))) = ops.first() {
        return Operand::err(*e);
    }
    let num_arg = |ctx: &EvalCtx, o: Option<&Operand>| -> R<Option<f64>> {
        match o {
            None | Some(Operand::Missing) => Ok(None),
            Some(Operand::Val(v)) => ctx
                .to_number(v)
                .map(|n| Some(if n < 0.0 { ffuzz(n) } else { ifuzz(n) })),
            Some(Operand::Ref(_)) => Err(XlError::VALUE),
        }
    };
    let (row, col, area_n) = match (|| {
        Ok((
            num_arg(ctx, ops.get(1))?,
            num_arg(ctx, ops.get(2))?,
            num_arg(ctx, ops.get(3))?,
        ))
    })() {
        Ok(t) => t,
        Err(e) => return Operand::err(e),
    };
    let explicit_col = ops.len() > 2;

    if (ops.len() > 3 && area_n.is_none())
        || area_n.is_some_and(|k| k < 1.0)
        || row.is_some_and(|x| x < 0.0)
        || col.is_some_and(|x| x < 0.0)
    {
        return Operand::err(XlError::VALUE);
    }
    match &ops[0] {
        Operand::Ref(Reference::Grid(g)) => match pick(g.rows, g.cols, row, col, explicit_col) {
            Ok((r0, r1, c0, c1)) if r0 == r1 && c0 == c1 && (explicit_col || g.rows == 1) => {
                g.broadcast_get(r0, c0)
            }
            Ok((r0, r1, c0, c1)) => {
                let items = (r0..=r1)
                    .flat_map(|r| (c0..=c1).map(move |c| (r, c)))
                    .map(|(r, c)| g.items[(r * g.cols + c) as usize])
                    .collect();
                Operand::Ref(Reference::Grid(std::sync::Arc::new(
                    xlcalc_fnlib::types::RefGrid::new(r1 - r0 + 1, c1 - c0 + 1, items),
                )))
            }
            Err(e) => Operand::err(e),
        },
        Operand::Ref(r) => {
            let k = area_n.unwrap_or(1.0);
            if k as usize > r.areas().len() {
                return Operand::err(XlError::REF);
            }
            let a = r.areas()[k as usize - 1];

            if !explicit_col && a.rect.rows() > 1 && a.rect.cols() > 1 {
                return Operand::err(XlError::REF);
            }
            match pick(a.rect.rows(), a.rect.cols(), row, col, explicit_col) {
                Ok((r0, r1, c0, c1)) => Operand::Ref(Reference::Area(Area {
                    sheet: a.sheet,
                    rect: Rect::new(
                        a.rect.r0 + r0,
                        a.rect.c0 + c0,
                        a.rect.r0 + r1,
                        a.rect.c0 + c1,
                    ),
                })),
                Err(e) => Operand::err(e),
            }
        }
        Operand::Val(v) => {
            let scalar_src = !matches!(v, Value::Array(_) | Value::Error(_));
            let arr = match v {
                Value::Array(a) => a.clone(),
                Value::Error(e) => return Operand::err(*e),
                other => std::sync::Arc::new(Array::new(1, 1, vec![other.clone()])),
            };
            if area_n.is_some_and(|k| k > 1.0) {
                return Operand::err(XlError::REF);
            }
            match pick(arr.rows, arr.cols, row, col, explicit_col) {
                Ok((r0, r1, c0, c1)) => {
                    let slice = if explicit_col {
                        row.is_none_or(|x| x == 0.0) || col.is_none_or(|x| x == 0.0)
                    } else {
                        arr.rows > 1 || row.is_none_or(|x| x == 0.0)
                    };
                    let n = (r1 - r0 + 1, c1 - c0 + 1);
                    let get = |r: u32, c: u32| arr.get(r0 + r, c0 + c).clone();
                    Operand::Val(if slice {
                        let mut a = Array::from_fn(n.0, n.1, get);
                        a.scalar_slice = scalar_src;
                        a.into_value()
                    } else {
                        array_or_scalar(n.0, n.1, get)
                    })
                }
                Err(e) => Operand::err(e),
            }
        }
        Operand::Missing => Operand::err(XlError::VALUE),
    }
}

fn pick(
    rows: u32,
    cols: u32,
    row: Option<f64>,
    col: Option<f64>,
    explicit_col: bool,
) -> R<(u32, u32, u32, u32)> {
    let mut row = row.unwrap_or(0.0);
    let mut col = col.unwrap_or(0.0);
    if row < 0.0 || col < 0.0 {
        return Err(XlError::VALUE);
    }

    if rows == 1 && !explicit_col && cols > 1 {
        col = row;
        row = 0.0;
    }
    if row > rows as f64 || col > cols as f64 {
        return Err(XlError::REF);
    }
    let (r0, r1) = if row == 0.0 {
        (0, rows - 1)
    } else {
        (row as u32 - 1, row as u32 - 1)
    };
    let (c0, c1) = if col == 0.0 {
        (0, cols - 1)
    } else {
        (col as u32 - 1, col as u32 - 1)
    };
    Ok((r0, r1, c0, c1))
}

struct Line<'g> {
    grid: &'g Grid,
    vertical: bool,
    fixed: u32,
    len: u32,
}

impl Line<'_> {
    fn get(&self, ctx: &mut EvalCtx, i: u32) -> Value {
        if self.vertical {
            self.grid.get(ctx, i, self.fixed)
        } else {
            self.grid.get(ctx, self.fixed, i)
        }
    }
}

fn same_kind(a: &Value, b: &Value) -> bool {
    matches!(
        (a, b),
        (Value::Number(_), Value::Number(_))
            | (Value::Text(_), Value::Text(_))
            | (Value::Bool(_), Value::Bool(_))
    )
}

fn line_values(ctx: &mut EvalCtx, line: &Line) -> Vec<Value> {
    match line.grid {
        xlcalc_fnlib::args::Grid::Area(a) => {
            let rect = if line.vertical {
                Rect::new(
                    a.rect.r0,
                    a.rect.c0 + line.fixed,
                    a.rect.r0 + line.len - 1,
                    a.rect.c0 + line.fixed,
                )
            } else {
                Rect::new(
                    a.rect.r0 + line.fixed,
                    a.rect.c0,
                    a.rect.r0 + line.fixed,
                    a.rect.c0 + line.len - 1,
                )
            };
            let used = ctx.wb.model.sheet(a.sheet).and_then(|s| s.bounded(&rect));
            let Some(used) = used else { return Vec::new() };

            let rect = Rect::new(rect.r0, rect.c0, used.r1, used.c1);
            let mut out = vec![
                Value::Blank;
                if line.vertical {
                    rect.rows()
                } else {
                    rect.cols()
                } as usize
            ];
            let area = Area {
                sheet: a.sheet,
                rect,
            };
            ctx.visit_area(&area, |r, c, v| {
                out[if line.vertical { r } else { c } as usize] = v.clone()
            });
            out
        }
        _ => (0..line.len).map(|i| line.get(ctx, i)).collect(),
    }
}

fn exact_find(ctx: &mut EvalCtx, line: &Line, target: &Value, wildcards: bool) -> Option<u32> {
    let pattern = match target {
        Value::Text(s) if wildcards && Wildcard::has_wildcards(s) => Some(Wildcard::new(s)),
        _ => None,
    };
    let is_hit = |v: &Value| match (&pattern, v) {
        (Some(p), Value::Text(s)) => p.matches(s),
        (Some(_), _) => false,
        (None, Value::Text(s)) => {
            matches!(target, Value::Text(t) if xlcalc_core::text::eq_ordinal_ci(t, s))
        }

        (None, Value::Number(n)) => matches!(target, Value::Number(t) if t == n),
        _ => same_kind(target, v) && compare(target, v) == Ordering::Equal,
    };

    if let xlcalc_fnlib::args::Grid::Area(a) = line.grid {
        let rect = if line.vertical {
            Rect::new(
                a.rect.r0,
                a.rect.c0 + line.fixed,
                a.rect.r0 + line.len - 1,
                a.rect.c0 + line.fixed,
            )
        } else {
            Rect::new(
                a.rect.r0 + line.fixed,
                a.rect.c0,
                a.rect.r0 + line.fixed,
                a.rect.c0 + line.len - 1,
            )
        };

        if let Some(pos) = lookup_index::find(
            ctx,
            a.sheet,
            &rect,
            line.vertical,
            target,
            xlcalc_model::workbook::store_cache::Kind::Ordinal,
            false,
        ) {
            return pos;
        }
        let mut found = None;
        let area = Area {
            sheet: a.sheet,
            rect,
        };
        ctx.visit_area_until(&area, |r, c, v| {
            if is_hit(v) {
                found = Some(if line.vertical { r } else { c });
                return false;
            }
            true
        });
        return if ctx.interrupted() { None } else { found };
    }
    for i in 0..line.len {
        let v = line.get(ctx, i);
        if matches!(v, Value::Error(XlError::CIRC)) {
            ctx.circ_used();
            return None;
        }
        if is_hit(&v) {
            return Some(i);
        }
    }
    None
}

fn approx_cmp(a: &Value, b: &Value) -> Ordering {
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => x.partial_cmp(y).unwrap_or(Ordering::Equal),

        (Value::Text(x), Value::Text(y)) => xlcalc_core::text::compare_ci(
            xlcalc_core::text::cut255(x),
            xlcalc_core::text::cut255(y),
        ),
        (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
        (Value::Error(x), Value::Error(y)) => x.cmp(y),
        _ => Ordering::Equal,
    }
}

fn approx_find(ctx: &mut EvalCtx, line: &Line, target: &Value, descending: bool) -> Option<u32> {
    if line.len == 0 {
        return None;
    }

    if let Some((sheet, r0, c0)) = clean_line(ctx, line) {
        let (dr, dc) = if line.vertical { (1, 0) } else { (0, 1) };
        let wb = ctx.wb;
        let at = |i: u32| -> &Value {
            match sheet.cells.get(r0 + dr * i, c0 + dc * i) {
                Some(Entry::Const(v)) => v,

                Some(Entry::Formula(fid)) => &wb.model.formula(*fid).value,
                _ => &BLANK,
            }
        };
        return approx_probe(line.len, target, descending, at);
    }
    let values = line_values(ctx, line);
    approx_probe(line.len, target, descending, |i| {
        values.get(i as usize).unwrap_or(&BLANK)
    })
}

static BLANK: Value = Value::Blank;

fn clean_line<'a>(
    ctx: &EvalCtx<'a>,
    line: &Line,
) -> Option<(&'a xlcalc_model::workbook::Sheet, u32, u32)> {
    let xlcalc_fnlib::args::Grid::Area(a) = line.grid else {
        return None;
    };
    let (r0, c0) = if line.vertical {
        (a.rect.r0, a.rect.c0 + line.fixed)
    } else {
        (a.rect.r0 + line.fixed, a.rect.c0)
    };
    let (r1, c1) = if line.vertical {
        (r0 + line.len - 1, c0)
    } else {
        (r0, c0 + line.len - 1)
    };

    let sh = lookup_index::clean_rect(ctx, a.sheet, &Rect::new(r0, c0, r1, c1))?;
    Some((sh, r0, c0))
}

fn approx_probe<'v>(
    len: u32,
    target: &Value,
    descending: bool,
    at: impl Fn(u32) -> &'v Value,
) -> Option<u32> {
    if descending {
        let mut best = None;
        for i in 0..len {
            let v = at(i);
            if !same_kind(target, v) {
                continue;
            }
            match approx_cmp(v, target) {
                Ordering::Equal => return Some(i),
                Ordering::Greater => best = Some(i),
                Ordering::Less => break,
            }
        }
        return best;
    }
    let sign = |i: i64| -> i32 {
        if i < 0 || i >= len as i64 {
            return 2;
        }
        let v = at(i as u32);
        if !same_kind(target, v) {
            return 2;
        }
        match approx_cmp(v, target) {
            Ordering::Less => -1,
            Ordering::Equal => 0,
            Ordering::Greater => 1,
        }
    };
    u32::try_from(rwcol_binary_search(len as i64, sign)).ok()
}

pub fn rwcol_binary_search(len: i64, mut sign: impl FnMut(i64) -> i32) -> i64 {
    let (first, last) = (0i64, len - 1);
    let (mut lo, mut hi) = (first, last);
    let mut mid = (first + last) / 2;
    let mut in_equal_run = false;
    loop {
        let mut s = sign(mid);
        if s == 2 {
            let mut probe = mid;
            if mid < hi {
                probe = mid + 1;
                while probe <= hi {
                    s = sign(probe);
                    if s != 2 {
                        break;
                    }
                    probe += 1;
                }
            }
            if s == 2 {
                s = 1;
                mid = (lo + hi) / 2;
            } else {
                mid = probe;
            }
        }
        if s == 0 {
            if last <= mid {
                return mid;
            }
            mid += 1;
            in_equal_run = true;
            lo = mid;
            hi = mid;
            continue;
        }
        let before = mid - 1;
        if s == -1 {
            lo = mid + 1;
        } else {
            hi = before;
        }
        if hi < lo {
            if in_equal_run {
                return before;
            }
            if s != 1 {
                return mid;
            }
            mid = before;
            hi = before;
            lo = before;
            if before < first {
                return before;
            }
        } else {
            mid = (lo + hi) / 2;
        }
    }
}

const LIFT_MATCH: FnDef = args("MATCH", 2, 3, "VRV", |_, _| Operand::Missing);
const LIFT_VHLOOKUP: FnDef = args("VLOOKUP", 3, 4, "VRRV", |_, _| Operand::Missing);

fn plain_lookup_args(
    ctx: &mut EvalCtx,
    ops: &[Operand],
    third_is_index: bool,
) -> Option<([Operand; 4], usize)> {
    if ctx.wb.calc.options.no_plain_lookup_args || ops.len() > 4 {
        return None;
    }
    let tail_ok = |o: &Operand| matches!(o, Operand::Val(Value::Number(_) | Value::Bool(_)));
    let rest = ops.get(2..)?;
    let shape_ok = if third_is_index {
        matches!(rest, [i, tail @ ..] if tail_ok(i) && tail.len() <= 1 && tail.iter().all(tail_ok))
    } else {
        rest.len() <= 1 && rest.iter().all(tail_ok)
    };
    let table_ok = matches!(&ops[1], Operand::Ref(Reference::Area(_)));
    let key_ok = match &ops[0] {
        Operand::Val(Value::Number(_)) => true,
        Operand::Ref(Reference::Area(a)) => a.rect.is_cell(),
        _ => false,
    };
    if !(shape_ok && table_ok && key_ok) {
        return None;
    }
    ctx.tally
        .plain_lookup_hits
        .set(ctx.tally.plain_lookup_hits.get() + 1);
    let mut buf = [
        Operand::Missing,
        Operand::Missing,
        Operand::Missing,
        Operand::Missing,
    ];
    for (slot, o) in buf.iter_mut().zip(ops).skip(1) {
        *slot = o.clone();
    }
    buf[0] = match &ops[0] {
        Operand::Ref(_) => Operand::Val(ctx.deref(ops[0].clone())),
        o => o.clone(),
    };
    Some((buf, ops.len()))
}

fn match_outer(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some((buf, n)) = plain_lookup_args(ctx, ops, false) {
        if ctx.interrupted() {
            return Operand::err(XlError::CALC);
        }
        return match_scalar(ctx, &buf[..n]);
    }
    let mut ops = ops.to_vec();

    if text_table(ctx, &ops[1]) || matches!(&ops[0], Operand::Val(Value::Error(_))) {
        let shape = match ops.get(2) {
            Some(Operand::Val(Value::Array(a))) => Some((a.rows, a.cols)),
            _ => None,
        };
        if ops.len() > 2 {
            ops[2] = Operand::Missing;
        }
        let r = call_lifted(ctx, &LIFT_MATCH, ops, &mut |ctx, o| match_scalar(ctx, o));
        return match (shape, r) {
            (Some((rows, cols)), Operand::Val(v)) if !matches!(v, Value::Array(_)) => {
                Operand::Val(Array::filled(rows, cols, v).into_value())
            }
            (_, r) => r,
        };
    }

    if let Some(mt) = ops.get(2).cloned() {
        if let Operand::Ref(_) = mt {
            if is_array_arg(&mt) {
                let first = match &mt {
                    Operand::Ref(r) if r.single().is_some() && is_array_arg(&ops[0]) => {
                        match ctx.deref(mt.clone()) {
                            Value::Array(a) => Some(a.data[0].clone()),
                            v => Some(v),
                        }
                    }
                    _ => None,
                };
                if let Some(v) = first {
                    ops[2] = Operand::Val(v);
                } else {
                    match super::super::eval::refs::implicit_intersection(ctx, mt) {
                        Operand::Ref(r) => ops[2] = Operand::Val(ctx.deref(Operand::Ref(r))),
                        _ => return Operand::err(XlError::REF),
                    }
                }
            } else {
                match ctx.deref(mt.clone()) {
                    Value::Error(_) => return Operand::err(XlError::REF),
                    v @ Value::Text(_) if ctx.to_number(&v).is_err() => {
                        return Operand::err(XlError::REF)
                    }
                    _ => {}
                }
            }
        }
    }
    call_lifted(ctx, &LIFT_MATCH, ops, &mut |ctx, o| match_scalar(ctx, o))
}

fn text_table(ctx: &EvalCtx, op: &Operand) -> bool {
    matches!(op, Operand::Val(v @ Value::Text(_)) if ctx.to_number(v).is_err())
}

fn index_elem(ctx: &EvalCtx, v: &Value) -> Value {
    match v {
        Value::Blank => Value::Number(0.0),
        v if v.is_cell_empty() => Value::Number(0.0),
        v => Value::Number(ctx.to_number(v).map_or(f64::INFINITY, f64::trunc)),
    }
}

fn index_array_error(a: &Array, width: u32) -> Option<XlError> {
    a.data.iter().find_map(|v| match v {
        Value::Number(n) if sfix(*n) == i32::MIN as i64 => Some(XlError::REF),
        Value::Number(n) if sfix(*n) < 1 => Some(XlError::VALUE),
        Value::Number(n) if sfix(*n) > width as i64 => Some(XlError::REF),
        _ => None,
    })
}

fn is_array_arg(op: &Operand) -> bool {
    match op {
        Operand::Val(Value::Array(_)) => true,
        Operand::Ref(r) => r.single().is_none_or(|a| !a.rect.is_cell()),
        _ => false,
    }
}

fn vhlookup_outer(ctx: &mut EvalCtx, ops: &[Operand], vertical: bool) -> Operand {
    if let Some((buf, n)) = plain_lookup_args(ctx, ops, true) {
        if ctx.interrupted() {
            return Operand::err(XlError::CALC);
        }
        return vhlookup_scalar(ctx, &buf[..n], vertical);
    }
    let mut ops = ops.to_vec();

    let shaped = is_array_arg(&ops[0]) || ops.get(3).is_some_and(is_array_arg);
    let idx = std::mem::replace(&mut ops[2], Operand::Missing);
    ops[2] = match idx {
        Operand::Missing => Operand::Missing,

        op @ Operand::Ref(_) if matches!(&op, Operand::Ref(r) if r.single().is_none()) => op,
        op => {
            let from_ref = matches!(op, Operand::Ref(_));
            match ctx.deref(op) {
                Value::Array(a) => {
                    let conv: Vec<Value> = a.data.iter().map(|v| index_elem(ctx, v)).collect();
                    if shaped || conv.len() == 1 {
                        Operand::Val(conv[0].clone())
                    } else {
                        Operand::Val(Array::new(a.rows, a.cols, conv).into_value())
                    }
                }
                v if from_ref => Operand::Val(index_elem(ctx, &v)),
                v => Operand::Val(v),
            }
        }
    };
    call_lifted(ctx, &LIFT_VHLOOKUP, ops, &mut |ctx, o| {
        vhlookup_scalar(ctx, o, vertical)
    })
}

fn match_scalar(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let target = match &ops[0] {
        Operand::Val(Value::Error(e)) => return Operand::err(*e),

        Operand::Val(Value::Text(t)) if xlcalc_core::text::utf16_len(t) > 255 => {
            return Operand::err(XlError::VALUE)
        }
        Operand::Val(Value::Blank) | Operand::Missing => Value::Number(0.0),
        Operand::Val(v) => v.clone(),
        _ => Value::Number(0.0),
    };
    if let Operand::Val(Value::Error(e)) = &ops[1] {
        return Operand::err(*e);
    }
    let mode = match ops.get(2) {
        None => 1.0,

        Some(Operand::Missing) => 0.0,
        Some(Operand::Val(v)) => match ctx.to_number(v) {
            Ok(n) => {
                if n > 0.0 {
                    1.0
                } else if n < 0.0 {
                    -1.0
                } else {
                    0.0
                }
            }
            Err(e) => return Operand::err(e),
        },
        Some(_) => return Operand::err(XlError::VALUE),
    };
    if let Some(e) = scalar_table_error(ctx, &ops[1]) {
        return Operand::err(e);
    }
    let grid = match &ops[1] {
        Operand::Val(Value::Error(e)) => return Operand::err(*e),
        op => match xlcalc_fnlib::args::Grid::from_operand(op) {
            Ok(g) => g,
            Err(e) => return Operand::err(e),
        },
    };
    if grid.rows() > 1 && grid.cols() > 1 {
        return Operand::err(XlError::NA);
    }
    let vertical = grid.cols() == 1;
    let len = if vertical { grid.rows() } else { grid.cols() };
    let line = Line {
        grid: &grid,
        vertical,
        fixed: 0,
        len,
    };
    let pos = if mode == 0.0 {
        exact_find(ctx, &line, &target, true)
    } else {
        if let xlcalc_fnlib::args::Grid::Array(a) = &grid {
            if Value::Array(a.clone()).contains_circ() {
                ctx.circ_used();
            }
        }
        approx_find(ctx, &line, &target, mode < 0.0)
    };
    match pos {
        Some(i) => Operand::Val(Value::Number(i as f64 + 1.0)),
        None => Operand::err(XlError::NA),
    }
}

fn vhlookup_scalar(ctx: &mut EvalCtx, ops: &[Operand], vertical: bool) -> Operand {
    let target = match &ops[0] {
        Operand::Val(Value::Error(e)) => return Operand::err(*e),

        Operand::Val(Value::Text(t)) if xlcalc_core::text::utf16_len(t) > 255 => {
            return Operand::err(XlError::VALUE)
        }
        Operand::Val(Value::Blank) | Operand::Missing => Value::Number(0.0),
        Operand::Val(v) => v.clone(),
        _ => Value::Number(0.0),
    };
    if let Operand::Val(Value::Error(e)) = &ops[1] {
        return Operand::err(*e);
    }
    if text_table(ctx, &ops[1]) {
        return Operand::err(XlError::VALUE);
    }

    let idx = match &ops[2] {
        Operand::Val(Value::Array(a)) => Err(a.clone()),

        Operand::Val(Value::Lambda(_)) => Ok(f64::INFINITY),
        Operand::Val(v) => match ctx.to_number(v) {
            Ok(n) => Ok(sfix(n) as f64),
            Err(e) => return Operand::err(e),
        },
        Operand::Ref(_) => Ok(f64::INFINITY),
        _ => Ok(f64::NAN),
    };
    let approx = match ops.get(3) {
        None => true,
        Some(Operand::Missing) => false,
        Some(Operand::Val(v)) => match boolean(v) {
            Ok(b) => b,
            Err(e) => return Operand::err(e),
        },
        Some(_) => return Operand::err(XlError::VALUE),
    };
    if let Some(e) = scalar_table_error(ctx, &ops[1]) {
        return Operand::err(e);
    }
    let grid = match xlcalc_fnlib::args::Grid::from_operand(&ops[1]) {
        Ok(g) => g,
        Err(e) => return Operand::err(e),
    };
    let (len, width) = if vertical {
        (grid.rows(), grid.cols())
    } else {
        (grid.cols(), grid.rows())
    };
    let line = Line {
        grid: &grid,
        vertical,
        fixed: 0,
        len,
    };
    let pos = if approx {
        approx_find(ctx, &line, &target, false)
    } else {
        exact_find(ctx, &line, &target, true)
    };

    let Some(i) = pos else {
        return Operand::err(XlError::NA);
    };
    let pick = |ctx: &mut EvalCtx, idx: f64| {
        if idx == i32::MIN as f64 {
            return Value::Error(XlError::REF);
        }
        if idx.is_nan() || idx < 1.0 {
            return Value::Error(XlError::VALUE);
        }
        if idx > width as f64 {
            return Value::Error(XlError::REF);
        }
        let k = idx as u32 - 1;
        if vertical {
            grid.get(ctx, i, k)
        } else {
            grid.get(ctx, k, i)
        }
    };
    match idx {
        Ok(idx) => Operand::Val(pick(ctx, idx)),

        Err(arr) => {
            if let Some(e) = index_array_error(&arr, width) {
                return Operand::err(e);
            }
            let data = arr
                .data
                .iter()
                .map(|v| {
                    let n = ctx.to_number(v).map_or(f64::NAN, |x| sfix(x) as f64);
                    pick(ctx, n)
                })
                .collect();
            Operand::Val(Array::new(arr.rows, arr.cols, data).into_value())
        }
    }
}

pub fn choose_pick(ctx: &EvalCtx, v: &Value, n: usize) -> R<usize> {
    let k = ctx.to_number(v)?.trunc();
    if k < 1.0 || k > n as f64 {
        Err(XlError::VALUE)
    } else {
        Ok(k as usize)
    }
}

fn choose(ctx: &mut EvalCtx, args: &[Node]) -> Operand {
    let i = ctx.eval_selector(&args[0]);
    let n = args.len() - 1;
    let pick = |ctx: &EvalCtx, v: &Value| choose_pick(ctx, v, n);
    match i {
        Value::Array(a) => {
            let mut choices: Vec<Value> = Vec::with_capacity(n + 1);
            choices.push(Value::Blank);
            let (mut rows, mut cols) = (a.rows, a.cols);
            for node in &args[1..] {
                let x = match node {
                    Node::Missing => Operand::Val(Value::Number(0.0)),
                    node => ctx.eval(node),
                };
                let v = lifted_branch(ctx, x);
                if let Value::Array(b) = &v {
                    rows = rows.max(b.rows);
                    cols = cols.max(b.cols);
                }
                choices.push(v);
            }
            if ctx.shape_too_big(rows, cols) {
                return Operand::err(XlError::NUM);
            }
            let mut out = Vec::with_capacity(rows as usize * cols as usize);
            for r in 0..rows {
                for c in 0..cols {
                    let v = a.broadcast_get(r, c);
                    out.push(match pick(ctx, &v) {
                        Ok(k) => match &choices[k] {
                            Value::Array(b) => match b.broadcast_get(r, c) {
                                Value::Blank => Value::Number(0.0),
                                x => x,
                            },
                            Value::Blank => Value::Number(0.0),
                            other => other.clone(),
                        },
                        Err(e) => Value::Error(match v {
                            Value::Error(ev) => ev,
                            _ => e,
                        }),
                    });
                }
            }
            Operand::Val(Array::new(rows, cols, out).into_value())
        }
        v => match pick(ctx, &v) {
            Ok(k) => match &args[k] {
                Node::Missing => Operand::Missing,
                node => ctx.eval(node),
            },
            Err(e) => Operand::err(e),
        },
    }
}

fn offset(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let mut args = ops.to_vec();
    let mut shape: Option<(u32, u32)> = None;
    for op in args.iter_mut().skip(1) {
        if let Operand::Ref(_) = op {
            let r = std::mem::replace(op, Operand::Missing);
            *op = Operand::Val(ctx.deref(r));
        }
        if let Operand::Val(Value::Array(a)) = op {
            let (r, c) = shape.unwrap_or((1, 1));
            shape = Some((r.max(a.rows), c.max(a.cols)));
        }
    }
    if ctx.interrupted() {
        return Operand::err(XlError::CALC);
    }
    let Some((rows, cols)) = shape else {
        return offset_one(ctx, &args);
    };
    if ctx.shape_too_big(rows, cols) {
        return Operand::err(XlError::NUM);
    }
    let mut items = Vec::with_capacity(rows as usize * cols as usize);
    let mut elem = args.clone();
    for r in 0..rows {
        for c in 0..cols {
            for (i, op) in args.iter().enumerate().skip(1) {
                if let Operand::Val(Value::Array(a)) = op {
                    elem[i] = Operand::Val(a.broadcast_get(r, c));
                }
            }
            items.push(match offset_one(ctx, &elem) {
                Operand::Ref(Reference::Area(a)) => Ok(a),
                Operand::Val(Value::Error(e)) => Err(e),
                _ => Err(XlError::VALUE),
            });
        }
    }
    Operand::Ref(Reference::Grid(std::sync::Arc::new(
        xlcalc_fnlib::types::RefGrid::new(rows, cols, items),
    )))
}

fn offset_one(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let n = |ctx: &EvalCtx, o: Option<&Operand>, d: f64| -> R<(f64, bool, bool)> {
        match o {
            None | Some(Operand::Missing) => Ok((d, false, d > 0.0)),
            Some(Operand::Val(v)) => ctx.to_number(v).map(|x| (x.trunc(), x == 0.0, x > 0.0)),
            Some(_) => Err(XlError::VALUE),
        }
    };
    let base = match &ops[0] {
        Operand::Ref(r) => match r.single() {
            Some(a) => *a,
            None => {
                for i in 1..ops.len().min(5) {
                    if let Err(e) = n(ctx, ops.get(i), 0.0) {
                        return Operand::err(e);
                    }
                }
                return Operand::err(XlError::VALUE);
            }
        },
        Operand::Val(Value::Error(e)) => return Operand::err(*e),
        _ => return Operand::err(XlError::VALUE),
    };

    let r = (|| {
        let dr = n(ctx, ops.get(1), 0.0)?.0;
        let dc = n(ctx, ops.get(2), 0.0)?.0;
        let (h, hz, hp) = n(ctx, ops.get(3), base.rect.rows() as f64)?;
        let (w, wz, wp) = n(ctx, ops.get(4), base.rect.cols() as f64)?;

        if hz || wz {
            return Err(XlError::REF);
        }
        let r0 = base.rect.r0 as f64 + dr;
        let c0 = base.rect.c0 as f64 + dc;
        let (r0, r1) = if h > 0.0 || hp {
            (r0, r0 + h - 1.0)
        } else {
            (r0 + h + 1.0, r0)
        };
        let (c0, c1) = if w > 0.0 || wp {
            (c0, c0 + w - 1.0)
        } else {
            (c0 + w + 1.0, c0)
        };
        let (r0, r1) = if r0 > r1 { (r1, r0) } else { (r0, r1) };
        let (c0, c1) = if c0 > c1 { (c1, c0) } else { (c0, c1) };
        if r0 < 0.0 || c0 < 0.0 || r1 >= MAX_ROWS as f64 || c1 >= MAX_COLS as f64 {
            return Err(XlError::REF);
        }
        Ok(Area {
            sheet: base.sheet,
            rect: Rect::new(r0 as u32, c0 as u32, r1 as u32, c1 as u32),
        })
    })();
    match r {
        Ok(a) => Operand::Ref(Reference::Area(a)),
        Err(e) => Operand::err(e),
    }
}

pub fn parse_r1c1(s: &str, host_row: u32, host_col: u32) -> Option<Rect> {
    fn part(s: &str, letter: u8, host: u32, max: u32) -> Option<(u32, usize)> {
        let b = s.as_bytes();
        if b.first()?.to_ascii_uppercase() != letter {
            return None;
        }
        if b.get(1) == Some(&b'[') {
            let end = s.find(']')?;
            let body = &s[2..end];
            let digits = body.strip_prefix(['+', '-']).unwrap_or(body);
            if digits.is_empty() || !digits.bytes().all(|c| c.is_ascii_digit()) {
                return None;
            }
            let off: i64 = body.parse().ok()?;
            if off.abs() >= max as i64 {
                return None;
            }
            return Some(((host as i64 + off).rem_euclid(max as i64) as u32, end + 1));
        }
        let mut i = 1;
        while i < b.len() && b[i].is_ascii_digit() {
            i += 1;
        }
        if i == 1 {
            return Some((host, 1));
        }
        let n: u32 = s[1..i].parse().ok()?;
        (1..=max).contains(&n).then_some((n - 1, i))
    }

    let one = |t: &str| -> Option<(Option<u32>, Option<u32>)> {
        match t.as_bytes().first()?.to_ascii_uppercase() {
            b'R' => {
                let (r, i) = part(t, b'R', host_row, MAX_ROWS)?;
                if i == t.len() {
                    return Some((Some(r), None));
                }
                let (c, j) = part(&t[i..], b'C', host_col, MAX_COLS)?;
                (i + j == t.len()).then_some((Some(r), Some(c)))
            }
            b'C' => {
                let (c, i) = part(t, b'C', host_col, MAX_COLS)?;
                (i == t.len()).then_some((None, Some(c)))
            }
            _ => None,
        }
    };
    let rect = |a: (Option<u32>, Option<u32>), b: (Option<u32>, Option<u32>)| -> Option<Rect> {
        match (a, b) {
            ((Some(r0), Some(c0)), (Some(r1), Some(c1))) => Some(Rect::new(r0, c0, r1, c1)),
            ((Some(r0), None), (Some(r1), None)) => Some(Rect::new(r0, 0, r1, MAX_COLS - 1)),
            ((None, Some(c0)), (None, Some(c1))) => Some(Rect::new(0, c0, MAX_ROWS - 1, c1)),
            _ => None,
        }
    };
    match s.split_once(':') {
        Some((a, b)) => rect(
            one(a.trim_end_matches(INDIRECT_BLANKS))?,
            one(b.trim_start_matches(INDIRECT_BLANKS))?,
        ),
        None => {
            let t = one(s)?;
            rect(t, t)
        }
    }
}

const INDIRECT_BLANKS: [char; 2] = [' ', '\n'];

fn indirect(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if ctx.in_evaluate {
        return Operand::err(XlError::REF);
    }
    let first = match &ops[0] {
        Operand::Ref(_) => Operand::Val(ctx.deref(ops[0].clone())),
        o => o.clone(),
    };
    if let Operand::Val(Value::Array(a)) = &first {
        let mut elem = ops.to_vec();
        let mut items = Vec::with_capacity(a.data.len());
        for e in a.data.iter() {
            elem[0] = Operand::Val(e.clone());
            items.push(match indirect_one(ctx, &elem) {
                Operand::Ref(Reference::Area(x)) => Ok(x),
                Operand::Val(Value::Error(x)) => Err(x),
                _ => Err(XlError::VALUE),
            });
        }
        return Operand::Ref(Reference::Grid(std::sync::Arc::new(
            xlcalc_fnlib::types::RefGrid::new(a.rows, a.cols, items),
        )));
    }
    let mut ops = ops.to_vec();
    ops[0] = first;
    indirect_one(ctx, &ops)
}

fn indirect_one(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let s = match &ops[0] {
        Operand::Val(v) => match text(v) {
            Ok(s) => s,
            Err(e) => return Operand::err(e),
        },
        _ => return Operand::err(XlError::REF),
    };
    let a1 = match ops.get(1) {
        None => true,

        Some(Operand::Missing) => false,

        Some(op) => match ctx.deref(op.clone()) {
            Value::Array(a) => {
                let data = a
                    .data
                    .iter()
                    .map(|e| match e {
                        Value::Error(e) => Value::Error(*e),
                        e => match indirect_one(ctx, &[ops[0].clone(), Operand::Val(e.clone())]) {
                            Operand::Val(Value::Error(x)) => Value::Error(x),
                            _ => Value::Error(XlError::VALUE),
                        },
                    })
                    .collect();
                return Operand::Val(Array::new(a.rows, a.cols, data).into_value());
            }
            v => match boolean(&v) {
                Ok(b) => b,
                Err(e) => return Operand::err(e),
            },
        },
    };
    let s = s.trim_end_matches(INDIRECT_BLANKS);
    let (sheet, body) = match s.rfind('!') {
        Some(i) => {
            let raw = &s[..i];
            if raw.contains('[') {
                let text = raw.trim_matches('\x27').replace("''", "'");
                return match ctx.wb.model.ext_find_open(&text) {
                    Some(id) => {
                        indirect_at(ctx, a1, id, s[i + 1..].trim_start_matches(INDIRECT_BLANKS))
                    }
                    None => Operand::err(XlError::REF),
                };
            }
            let name = match raw.strip_prefix('\'').and_then(|r| r.strip_suffix('\'')) {
                Some(inner) if !inner.replace("''", "").contains('\'') => {
                    Some(inner.replace("''", "'"))
                }
                Some(_) => None,
                None => xlcalc_parser::print::bare_sheet_name_ok(raw).then(|| raw.to_string()),
            };
            let Some(name) = name else {
                return Operand::err(XlError::REF);
            };
            match ctx.wb.model.sheet_by_name(&name) {
                Some(sh) if sh.kind != xlcalc_model::workbook::SheetKind::Chart => {
                    (sh.id, s[i + 1..].trim_start_matches(INDIRECT_BLANKS))
                }
                Some(_) => return Operand::err(XlError::REF),
                None => return Operand::err(XlError::REF),
            }
        }
        None => (ctx.host.sheet, s),
    };
    indirect_at(ctx, a1, sheet, body)
}

fn indirect_at(
    ctx: &mut EvalCtx,
    a1: bool,
    sheet: xlcalc_core::address::SheetId,
    body: &str,
) -> Operand {
    if let Some(cell) = body
        .strip_suffix('#')
        .map(|c| c.trim_end_matches(INDIRECT_BLANKS))
    {
        let rect = if a1 {
            parse_a1_rect(&cell.replace('$', ""))
        } else {
            parse_r1c1(cell, ctx.host.row, ctx.host.col)
        };
        return match rect {
            Some(r) if r.rows() == 1 && r.cols() == 1 => {
                let out = crate::eval::refs::spill_ref(
                    ctx,
                    Operand::Ref(Reference::Area(Area { sheet, rect: r })),
                );

                let at = xlcalc_core::address::CellAddr::new(sheet, r.r0, r.c0);
                let plain =
                    matches!(out, Operand::Ref(_)) && !crate::eval::fdyn::cached(ctx.wb, at);
                if plain {
                    Operand::err(XlError::REF)
                } else {
                    out
                }
            }
            _ => Operand::err(XlError::REF),
        };
    }
    let rect = if a1 {
        match body.split_once(':') {
            Some((x, y)) => parse_a1_rect(
                &format!(
                    "{}:{}",
                    x.trim_end_matches(INDIRECT_BLANKS),
                    y.trim_start_matches(INDIRECT_BLANKS)
                )
                .replace('$', ""),
            ),
            None => parse_a1_rect(&body.replace('$', "")),
        }
    } else {
        parse_r1c1(body, ctx.host.row, ctx.host.col)
    };
    match rect {
        Some(rect) => Operand::Ref(Reference::Area(Area { sheet, rect })),
        None => {
            let key = body.to_uppercase();
            if let Some(def) = ctx.wb.model.names.lookup(&key, ctx.host.sheet) {
                let mut root = &def.formula.root;
                while let xlcalc_formula::formula::Node::Ws { node, .. }
                | xlcalc_formula::formula::Node::Paren(node) = root
                {
                    root = node;
                }
                if !matches!(
                    root,
                    xlcalc_formula::formula::Node::Ref(..)
                        | xlcalc_formula::formula::Node::StructRef { .. }
                        | xlcalc_formula::formula::Node::DeadRef(..)
                ) {
                    return Operand::err(XlError::REF);
                }

                let host = ctx.host;
                ctx.host = xlcalc_core::address::CellAddr::new(host.sheet, 0, 0);
                let v = crate::eval::refs::eval_name(ctx, &key, None);
                ctx.host = host;

                if let Operand::Ref(r) = &v {
                    if r.is_span() {
                        return Operand::err(XlError::REF);
                    }
                    return v;
                }
            }

            match ctx.wb.table_text_area(body, ctx.host) {
                Some(Ok(a)) => return Operand::Ref(Reference::Area(a)),
                Some(Err(e)) => return Operand::err(e),
                None => {}
            }
            Operand::err(XlError::REF)
        }
    }
}

fn address(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let get = |ctx: &EvalCtx, i: usize, d: f64| -> R<f64> {
        match ops.get(i) {
            None | Some(Operand::Missing) => Ok(d),

            Some(Operand::Val(v)) => ctx.to_number(v).map(|x| sfix(x) as f64),
            Some(_) => Err(XlError::VALUE),
        }
    };
    opval((|| {
        let row = get(ctx, 0, 0.0)?;
        let col = get(ctx, 1, 0.0)?;
        let abs = get(ctx, 2, 1.0)?;
        let a1 = match ops.get(3) {
            None | Some(Operand::Missing) => true,
            Some(Operand::Val(v)) => boolean(v)?,
            Some(_) => return Err(XlError::VALUE),
        };
        if !(1.0..=4.0).contains(&abs) {
            return Err(XlError::VALUE);
        }
        let (ra, ca) = match abs as u32 {
            1 => (true, true),
            2 => (true, false),
            3 => (false, true),
            _ => (false, false),
        };

        let (mr, mc) = (MAX_ROWS as f64, MAX_COLS as f64);
        let row_ok = if a1 || ra {
            (1.0..=mr).contains(&row)
        } else {
            row > -mr && row < mr
        };
        let col_ok = if a1 || ca {
            (1.0..=mc).contains(&col)
        } else {
            col > -mc && col < mc
        };
        if !row_ok || !col_ok {
            return Err(XlError::VALUE);
        }
        let body = if a1 {
            format!(
                "{}{}{}{}",
                if ca { "$" } else { "" },
                col_to_letters(col as u32 - 1),
                if ra { "$" } else { "" },
                row as u32
            )
        } else {
            let r = if ra {
                format!("R{}", row)
            } else if row == 0.0 {
                "R".to_string()
            } else {
                format!("R[{}]", row)
            };
            let c = if ca {
                format!("C{}", col)
            } else if col == 0.0 {
                "C".to_string()
            } else {
                format!("C[{}]", col)
            };
            format!("{r}{c}")
        };
        let sheet = match ops.get(4) {
            None | Some(Operand::Missing) => None,
            Some(Operand::Val(v)) => Some(text(v)?),
            Some(_) => return Err(XlError::VALUE),
        };

        let Some(s) = sheet else {
            return Ok(Value::from(body));
        };
        if s.encode_utf16().count() > 255 {
            return Err(XlError::VALUE);
        }
        let name = xlcalc_parser::print::sheet_name_text(&s);
        let used = name.encode_utf16().count();
        if used > ADDRESS_BUFFER {
            return Err(XlError::VALUE);
        }
        let room = ADDRESS_BUFFER.saturating_sub(used + 1);
        Ok(Value::from(format!("{name}!{}", clip_ref(&body, room))))
    })())
}

const ADDRESS_BUFFER: usize = 0x102;

fn clip_ref(body: &str, room: usize) -> String {
    let mut out = String::new();
    let mut rest = body;
    while let Some(c) = rest.chars().next() {
        let digits = rest.len() - rest.trim_start_matches(|c: char| c.is_ascii_digit()).len();
        let n = digits.max(c.len_utf8());
        if out.len() + n <= room {
            out.push_str(&rest[..n]);
        }
        rest = &rest[n..];
    }
    out
}

fn transpose(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Operand::Ref(Reference::Grid(g)) = &ops[0] {
        let (rows, cols) = (g.cols, g.rows);
        let items = (0..rows * cols)
            .map(|i| g.items[((i % cols) * g.cols + i / cols) as usize])
            .collect();
        return Operand::Ref(Reference::Grid(std::sync::Arc::new(
            xlcalc_fnlib::types::RefGrid::new(rows, cols, items),
        )));
    }
    let grid = match xlcalc_fnlib::args::Grid::from_operand(&ops[0]) {
        Ok(g) => g,
        Err(e) => return Operand::err(e),
    };
    let a = grid.to_array(ctx);
    let keep = matches!(&ops[0], Operand::Val(Value::Array(_)));
    let (rows, cols) = (a.cols, a.rows);

    let get = |r: u32, c: u32| match a.get(c, r) {
        Value::Blank if a.len() == 1 => Value::Number(0.0),
        v => v.clone(),
    };
    if keep {
        let data = (0..rows * cols).map(|i| get(i / cols, i % cols)).collect();
        return Operand::Val(xlcalc_core::Array::new(rows, cols, data).into_value());
    }
    Operand::Val(array_or_scalar(rows, cols, get))
}

fn scalar_table_error(ctx: &EvalCtx, op: &Operand) -> Option<XlError> {
    match op {
        Operand::Missing => Some(XlError::NA),
        Operand::Ref(r) if r.single().is_none() => Some(XlError::NA),
        Operand::Val(Value::Error(e)) => Some(*e),
        Operand::Val(v @ Value::Text(_)) => Some(if ctx.to_number(v).is_ok() {
            XlError::NA
        } else {
            XlError::VALUE
        }),
        Operand::Val(Value::Number(_) | Value::Bool(_)) => Some(XlError::NA),
        _ => None,
    }
}

#[cfg(test)]
mod binary_search_tests {
    use super::rwcol_binary_search;

    fn find(signs: &[i32], len: i64) -> i64 {
        rwcol_binary_search(len, |i| signs.get(i as usize).copied().unwrap_or(2))
    }

    #[test]
    fn branch_edges_of_the_binary_search() {
        assert_eq!(find(&[-1, -1, 1, 1], 4), 1);
        assert_eq!(find(&[1, 1], 2), -1);
        assert_eq!(find(&[-1, -1, -1], 3), 2);

        assert_eq!(find(&[-1, 0, 0, 0, 1], 5), 3);
        assert_eq!(find(&[0, 0, 2, 0], 4), 1);

        assert_eq!(find(&[-1, 2, 2, 1], 4), 0);

        assert_eq!(find(&[2, 2, 2], 3), -1);

        assert_eq!(find(&[-1, -1, 2, 2], 4), 1);

        assert_eq!(find(&[1, -1, 1, 1], 4), 1);
    }
}
