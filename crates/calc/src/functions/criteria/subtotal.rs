use rustc_hash::FxHashMap;

use super::stats;
use crate::eval::refs::implicit_intersection;
use crate::eval::EvalCtx;
use crate::functions;
use xlcalc_core::number;
use xlcalc_core::{Array, Value, XlError};
use xlcalc_fnlib::types::{Operand, Reference};
use xlcalc_formula::formula::{walk, Node};
use xlcalc_model::workbook::{Entry, FormulaId};

type R<T> = Result<T, XlError>;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Func {
    Average,
    Count,
    CountA,
    Max,
    Min,
    Product,
    StDevS,
    StDevP,
    Sum,
    VarS,
    VarP,
    Median,
    Mode,
    Large,
    Small,
    PctInc,
    QuartInc,
    PctExc,
    QuartExc,
}

impl Func {
    fn from_index(n: f64) -> Option<Func> {
        use Func::*;
        Some(match n as i64 {
            1 => Average,
            2 => Count,
            3 => CountA,
            4 => Max,
            5 => Min,
            6 => Product,
            7 => StDevS,
            8 => StDevP,
            9 => Sum,
            10 => VarS,
            11 => VarP,
            12 => Median,
            13 => Mode,
            14 => Large,
            15 => Small,
            16 => PctInc,
            17 => QuartInc,
            18 => PctExc,
            19 => QuartExc,
            _ => return None,
        })
    }
}

fn scalar_num(ctx: &EvalCtx, op: &Operand) -> R<f64> {
    match op {
        Operand::Val(v) => ctx
            .to_number(v)
            .map(|x| xlcalc_core::number::sfix(x) as f64),
        Operand::Missing => Err(XlError::VALUE),
        Operand::Ref(_) => Err(XlError::VALUE),
    }
}

pub fn is_subtotal_formula(wb: crate::host::BookRef<'_>, fid: FormulaId) -> bool {
    let mut found = false;
    walk(&wb.model.formula(fid).formula.root, &mut |n| {
        if let Node::Func { id, .. } = n {
            let name = functions::def(*id).name;
            if name == "SUBTOTAL" || name == "AGGREGATE" {
                found = true;
            }
        }
    });
    found
}

pub fn is_bare_subtotal_cell(
    wb: crate::host::BookRef<'_>,
    addr: xlcalc_core::address::CellAddr,
) -> bool {
    let Some(Entry::Formula(fid)) = wb
        .model
        .sheet(addr.sheet)
        .and_then(|s| s.cells.get(addr.row, addr.col))
    else {
        return false;
    };
    matches!(&wb.model.formula(*fid).formula.root, Node::Func { id, .. } if functions::def(*id).name == "SUBTOTAL")
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Hide {
    No,

    Always,

    IfFiltered,
}

fn gather_ref(
    ctx: &mut EvalCtx,
    r: &Reference,
    skip_nested: bool,
    skip_errors: bool,
    hide: Hide,
    mut push: impl FnMut(&Value),
) -> R<()> {
    let areas = r.areas();
    if areas.iter().any(|a| a.sheet != areas[0].sheet) {
        return Err(XlError::VALUE);
    }
    let wb = ctx.wb;
    let mut cache: FxHashMap<FormulaId, bool> = FxHashMap::default();
    for area in areas {
        let sh = wb.model.sheet(area.sheet);
        let (r0, c0) = (area.rect.r0, area.rect.c0);
        let skip_hidden = match hide {
            Hide::No => false,
            Hide::Always => true,
            Hide::IfFiltered => wb.model.filter_mode_for_subtotal(area.sheet),
        };
        let hidden = if skip_hidden {
            wb.model.hidden_rows_in(area.sheet, r0, area.rect.r1)
        } else {
            Vec::new()
        };
        ctx.visit_area_lazy_flagged(
            area,
            |r, _| hidden.is_empty() || hidden.binary_search(&(r0 + r)).is_err(),
            |r, c, v, maybe_formula| {
                if skip_errors && v.is_error() {
                    return true;
                }
                if skip_nested && maybe_formula {
                    if let Some(sh) = sh {
                        let (ar, ac) = (r0 + r, c0 + c);
                        let fid = match sh.cells.get(ar, ac) {
                            Some(Entry::Formula(f)) => Some(*f),
                            Some(Entry::Const(_)) => None,
                            None => sh.spills.owner_of(ar, ac),
                        };
                        if let Some(fid) = fid {
                            if *cache
                                .entry(fid)
                                .or_insert_with(|| is_subtotal_formula(wb, fid))
                            {
                                return true;
                            }
                        }
                    }
                }
                push(v);
                true
            },
        );
    }
    Ok(())
}

struct Sink {
    f: Func,
    stream: bool,
    nums: Vec<f64>,

    err: Option<XlError>,
    n: usize,
    counta: usize,
    acc: f64,
    last: (f64, f64),
    ext: Option<f64>,
}

impl Sink {
    fn new(f: Func) -> Sink {
        use Func::*;
        Sink {
            f,
            stream: matches!(f, Sum | Average | Count | CountA | Max | Min),
            nums: Vec::new(),
            err: None,
            n: 0,
            counta: 0,
            acc: 0.0,
            last: (0.0, 0.0),
            ext: None,
        }
    }

    #[inline]
    fn push(&mut self, v: &Value) {
        match v {
            Value::Number(x) => {
                self.counta += 1;
                if !self.stream {
                    self.nums.push(*x);
                    return;
                }
                let x = *x;
                self.n += 1;
                match self.f {
                    Func::Sum | Func::Average => {
                        self.last = (self.acc, x);
                        self.acc = xlcalc_core::x87::add(self.acc, x);
                    }
                    Func::Max => {
                        self.ext = Some(match self.ext {
                            Some(m) if x > m => x,
                            Some(m) => m,
                            None => x,
                        })
                    }
                    Func::Min => {
                        self.ext = Some(match self.ext {
                            Some(m) if x < m => x,
                            Some(m) => m,
                            None => x,
                        })
                    }
                    _ => {}
                }
            }
            Value::Error(e) => {
                self.counta += 1;
                self.err.get_or_insert(*e);
            }
            Value::Blank => {}
            _ => self.counta += 1,
        }
    }

    fn finish(self, k: f64) -> R<Value> {
        use Func::*;
        match self.f {
            Count => return Ok(Value::Number(self.n as f64)),
            CountA => return Ok(Value::Number(self.counta as f64)),
            _ => {}
        }
        if let Some(e) = self.err {
            return Err(e);
        }
        if !self.stream {
            return apply_numbers(self.f, self.nums, k);
        }
        let r = match self.f {
            Sum => number::snap_add(self.last.0, self.last.1, self.acc),
            Average => {
                if self.n == 0 {
                    return Err(XlError::DIV0);
                }
                number::snap_add(self.last.0, self.last.1, self.acc) / self.n as f64
            }
            _ => self.ext.unwrap_or(0.0),
        };
        Ok(Value::num(r))
    }
}

fn numbers(vals: &[Value]) -> R<Vec<f64>> {
    let mut v = Vec::with_capacity(vals.len());
    for x in vals {
        match x {
            Value::Number(n) => v.push(*n),
            Value::Error(e) => return Err(*e),
            _ => {}
        }
    }
    Ok(v)
}

fn apply(f: Func, vals: &[Value], k: f64) -> R<Value> {
    use Func::*;
    match f {
        Count => {
            return Ok(Value::Number(
                vals.iter()
                    .filter(|v| matches!(v, Value::Number(_)))
                    .count() as f64,
            ))
        }
        CountA => {
            return Ok(Value::Number(
                vals.iter().filter(|v| !v.is_blank()).count() as f64
            ))
        }
        _ => {}
    }
    apply_numbers(f, numbers(vals)?, k)
}

fn apply_numbers(f: Func, v: Vec<f64>, k: f64) -> R<Value> {
    use Func::*;
    let r = match f {
        Sum => stats::snapped_sum(&v),
        Average => {
            if v.is_empty() {
                return Err(XlError::DIV0);
            }
            stats::snapped_sum(&v) / v.len() as f64
        }
        Max => stats::max(&v),
        Min => stats::min(&v),
        Product => {
            if v.is_empty() {
                0.0
            } else {
                v.iter().fold(1.0, |a, x| a * x)
            }
        }
        StDevS => stats::stdev(&v, true)?,
        StDevP => stats::stdev(&v, false)?,
        VarS => stats::var(&v, true)?,
        VarP => stats::var(&v, false)?,
        Median => stats::median(&v)?,
        Mode => stats::mode(&v)?,
        Large => stats::kth(&v, k, true)?,
        Small => stats::kth(&v, k, false)?,
        PctInc => stats::percentile_inc(&v, k)?,
        QuartInc => stats::quartile_inc(&v, k)?,
        PctExc => stats::percentile_exc(&v, k)?,
        QuartExc => stats::quartile_exc(&v, k)?,
        Count | CountA => unreachable!(),
    };
    Ok(Value::num(r))
}

pub fn subtotal(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(Operand::Val(Value::Error(e))) = ops
        .iter()
        .skip(1)
        .find(|o| matches!(o, Operand::Val(Value::Error(_))))
    {
        if let Operand::Val(v) = &ops[0] {
            return Operand::Val(Value::Error(match ctx.to_number(v) {
                Ok(_) => *e,
                Err(x) => x,
            }));
        }
    }
    let r = (|| {
        let n = scalar_num(ctx, &ops[0])?;
        let f = match n as i64 {
            1..=11 => Func::from_index(n),
            101..=111 => Func::from_index(n - 100.0),
            _ => None,
        }
        .ok_or(XlError::VALUE)?;
        let mut sink = Sink::new(f);

        let hide = if n >= 100.0
            || ops[1..].iter().any(|op| {
                matches!(op, Operand::Ref(r)
                    if r.areas().iter().any(|a| ctx.wb.model.filter_mode_for_subtotal(a.sheet)))
            }) {
            Hide::Always
        } else {
            Hide::IfFiltered
        };
        for op in &ops[1..] {
            match op {
                Operand::Ref(r) => gather_ref(ctx, r, true, false, hide, |v| sink.push(v))?,
                Operand::Val(Value::Error(e)) => return Err(*e),
                _ => return Err(XlError::VALUE),
            }
        }
        if ctx.interrupted() {
            return Err(XlError::CALC);
        }
        sink.finish(0.0)
    })();
    Operand::Val(r.unwrap_or_else(Value::Error))
}

pub fn aggregate(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let mut ops = ops.to_vec();
    let mut grids: Vec<(usize, std::sync::Arc<Array>)> = Vec::new();
    for i in [0usize, 1, 3] {
        if i >= ops.len() {
            continue;
        }
        if i < 3 {
            if let Operand::Ref(_) = &ops[i] {
                let v = ctx.deref(ops[i].clone());
                ops[i] = Operand::Val(v);
            }
        }
        if let Operand::Val(Value::Array(a)) = &ops[i] {
            grids.push((i, a.clone()));
        }
    }
    if grids.is_empty() {
        return aggregate_one(ctx, &ops);
    }

    let mode_multi_k = ops.len() == 4
        && grids.iter().any(|g| g.0 == 3)
        && matches!(ops[0], Operand::Val(Value::Number(n)) if n == 13.0)
        && matches!(&ops[2], Operand::Ref(xlcalc_fnlib::types::Reference::Multi(a)) if a.len() > 1);
    let rows = grids.iter().map(|g| g.1.rows).max().unwrap();
    let cols = grids.iter().map(|g| g.1.cols).max().unwrap();
    let mut data = Vec::with_capacity(rows as usize * cols as usize);
    for r in 0..rows {
        for c in 0..cols {
            let mut call = ops.clone();
            for (i, a) in &grids {
                let miss = (a.rows > 1 && r >= a.rows) || (a.cols > 1 && c >= a.cols);
                call[*i] = Operand::Val(if miss {
                    Value::Error(XlError::NA)
                } else {
                    a.get(
                        if a.rows > 1 { r } else { 0 },
                        if a.cols > 1 { c } else { 0 },
                    )
                    .clone()
                });
            }
            let v = match aggregate_one(ctx, &call) {
                Operand::Val(Value::Error(XlError::NA)) if mode_multi_k => {
                    Value::Error(XlError::VALUE)
                }
                Operand::Val(Value::Array(a)) => a.data[0].clone(),
                Operand::Val(v) => v,
                other => ctx.deref(other),
            };
            data.push(v);
        }
    }
    Operand::Val(Array::new(rows, cols, data).into_value())
}

fn aggregate_one(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(Operand::Val(Value::Error(e))) = ops.first() {
        return Operand::err(*e);
    }
    let r = (|| {
        let n = scalar_num(ctx, &ops[0])?;
        let f = if (1.0..20.0).contains(&n) {
            Func::from_index(n)
        } else {
            None
        };
        let Some(f) = f else {
            if let Some(Operand::Val(Value::Array(a))) = ops.get(3).filter(|_| ops.len() == 4) {
                return Ok(Array::new(
                    a.rows,
                    a.cols,
                    vec![Value::Error(XlError::VALUE); a.data.len()],
                )
                .into_value());
            }
            return Err(XlError::VALUE);
        };
        let opt = match &ops[1] {
            Operand::Missing => 0.0,
            op => scalar_num(ctx, op)?,
        };
        if !(0.0..=7.0).contains(&opt) {
            return Err(XlError::VALUE);
        }
        let opt = opt as u32;
        let skip_nested = opt <= 3;
        let skip_errors = matches!(opt, 2 | 3 | 6 | 7);
        let hide = if opt % 2 == 1 { Hide::Always } else { Hide::No };
        let mut vals = Vec::new();
        if n < 14.0 {
            if let Some(Operand::Val(Value::Array(a))) = ops.get(3).filter(|_| ops.len() == 4) {
                return Ok(Array::new(
                    a.rows,
                    a.cols,
                    vec![Value::Error(XlError::VALUE); a.data.len()],
                )
                .into_value());
            }
            for op in &ops[2..] {
                match op {
                    Operand::Ref(xlcalc_fnlib::types::Reference::Grid(_)) => {
                        return Err(XlError::VALUE)
                    }

                    Operand::Ref(xlcalc_fnlib::types::Reference::Multi(areas))
                        if matches!(f, Func::Mode) && areas.len() > 1 =>
                    {
                        return Err(if skip_errors {
                            XlError::NA
                        } else {
                            XlError::VALUE
                        });
                    }
                    Operand::Ref(r) => gather_ref(ctx, r, skip_nested, skip_errors, hide, |v| {
                        vals.push(v.clone())
                    })?,
                    Operand::Val(Value::Error(e)) => return Err(*e),
                    _ => return Err(XlError::VALUE),
                }
            }
            if ctx.interrupted() {
                return Err(XlError::CALC);
            }
            return apply(f, &vals, 0.0);
        }
        if ops.len() != 4 {
            return Err(XlError::VALUE);
        }
        match &ops[2] {
            Operand::Ref(xlcalc_fnlib::types::Reference::Grid(_)) => return Err(XlError::NA),
            Operand::Ref(r) => gather_ref(ctx, r, skip_nested, skip_errors, hide, |v| {
                vals.push(v.clone())
            })?,
            Operand::Val(Value::Array(a)) => {
                vals.extend(
                    a.data
                        .iter()
                        .filter(|v| !(skip_errors && v.is_error()))
                        .cloned(),
                );
            }
            Operand::Val(Value::Number(x)) => vals.push(Value::Number(*x)),

            Operand::Val(Value::Error(e)) => return Err(*e),
            Operand::Val(_) => {}
            Operand::Missing => return Err(XlError::VALUE),
        }

        let k = match &ops[3] {
            Operand::Missing => Value::Blank,
            Operand::Ref(_) => {
                let op = implicit_intersection(ctx, ops[3].clone());
                ctx.deref(op)
            }
            Operand::Val(v) => v.clone(),
        };
        if ctx.interrupted() {
            return Err(XlError::CALC);
        }
        let one = |ctx: &EvalCtx, k: &Value| -> Value {
            match ctx.to_number(k) {
                Ok(k) => apply(f, &vals, k).unwrap_or_else(Value::Error),
                Err(e) => Value::Error(e),
            }
        };
        Ok(match &k {
            Value::Array(a) => {
                Array::new(a.rows, a.cols, a.data.iter().map(|x| one(ctx, x)).collect())
                    .into_value()
            }
            k => one(ctx, k),
        })
    })();

    let text_head = ops.iter().take(2).any(|o| match o {
        Operand::Val(v @ Value::Text(_)) => ctx.to_number(v).is_err(),
        _ => false,
    });
    if let (Err(XlError::VALUE), false) = (&r, text_head) {
        for (i, op) in ops.iter().enumerate().skip(1) {
            let e = match op {
                Operand::Val(Value::Error(e)) => Some(*e),
                Operand::Ref(rf) if i == 1 && rf.single().is_some() => {
                    match ctx.deref(op.clone()) {
                        Value::Error(e) => Some(e),
                        _ => None,
                    }
                }
                _ => None,
            };
            if let Some(e) = e {
                return Operand::Val(Value::Error(e));
            }
        }
    }
    Operand::Val(r.unwrap_or_else(Value::Error))
}
