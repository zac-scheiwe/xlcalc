use crate::args::R;
use crate::host::Host;
use crate::types::Operand;
use xlcalc_core::datetime::DateSystem;
use xlcalc_core::{Array, Value, XlError};

pub type Arg = Option<Value>;

pub type Imp = fn(&mut dyn Host, &[Arg]) -> Value;

pub fn call_ex(
    ctx: &mut dyn Host,
    ops: &[Operand],
    array_params: &[usize],
    quirk: bool,
    late: bool,
    f: Imp,
) -> Operand {
    let mut vals: Vec<Arg> = Vec::with_capacity(ops.len());
    let mut multi: Vec<(usize, Value, Value)> = Vec::new();
    for (i, op) in ops.iter().enumerate() {
        let is_array_param = array_params.contains(&i);
        let v = match op {
            Operand::Missing => None,
            Operand::Ref(crate::types::Reference::Grid(g)) => Some(ctx.grid_cells(g)),
            Operand::Ref(r) => {
                let Some(area) = r.single() else {
                    return Operand::err(XlError::VALUE);
                };
                if !is_array_param && !area.rect.is_cell() {
                    if quirk {
                        let first = ctx.cell_value(area.sheet, area.rect.r0, area.rect.c0);
                        let last = ctx.cell_value(area.sheet, area.rect.r1, area.rect.c1);
                        multi.push((i, first, last));
                    } else {
                        multi.push((
                            i,
                            Value::Error(XlError::VALUE),
                            Value::Error(XlError::VALUE),
                        ));
                    }
                    vals.push(Some(Value::Error(XlError::VALUE)));
                    continue;
                }
                Some(ctx.deref(op.clone()))
            }
            Operand::Val(v) => Some(v.clone()),
        };
        vals.push(v);
    }
    if ctx.interrupted() {
        return Operand::err(XlError::CALC);
    }
    let mut shape: Option<(u32, u32)> = None;
    let mut lifted = Vec::new();
    for (i, v) in vals.iter().enumerate() {
        if array_params.contains(&i) {
            continue;
        }
        if let Some(Value::Array(a)) = v {
            let (r, c) = shape.unwrap_or((1, 1));
            shape = Some((r.max(a.rows), c.max(a.cols)));
            lifted.push(i);
        }
    }
    let Some((rows, cols)) = shape else {
        if !multi.is_empty() && !late {
            return Operand::err(XlError::VALUE);
        }
        return Operand::Val(f(ctx, &vals));
    };
    let mut elem = vals.clone();
    let mut data = Vec::with_capacity(rows as usize * cols as usize);
    for r in 0..rows {
        for c in 0..cols {
            for &i in &lifted {
                if let Some(Value::Array(a)) = &vals[i] {
                    elem[i] = Some(a.broadcast_get(r, c));
                }
            }
            for (i, first, last) in &multi {
                elem[*i] = Some(match r * cols + c {
                    0 => Value::Error(XlError::VALUE),
                    1 => first.clone(),
                    _ => last.clone(),
                });
            }
            data.push(f(ctx, &elem));
        }
    }
    Operand::Val(Array::new(rows, cols, data).into_value())
}

pub fn num_of(ctx: &dyn Host, v: &Value) -> R<f64> {
    match v {
        Value::Number(n) => Ok(*n),
        Value::Blank => Ok(0.0),
        Value::Text(_) => ctx.to_number_atp(v),
        Value::Error(e) => Err(*e),
        Value::Bool(_) | Value::Array(_) => Err(XlError::VALUE),
        Value::Lambda(_) => Err(XlError::CALC),
    }
}

pub fn req(ctx: &dyn Host, a: &[Arg], i: usize) -> R<f64> {
    match a.get(i) {
        Some(Some(v)) => num_of(ctx, v),
        _ => Err(XlError::NA),
    }
}

pub fn opt(ctx: &dyn Host, a: &[Arg], i: usize, default: f64) -> R<f64> {
    match a.get(i) {
        Some(Some(v)) => num_of(ctx, v),
        _ => Ok(default),
    }
}

pub fn date_system(ctx: &dyn Host) -> DateSystem {
    ctx.date_system()
}

pub fn check_date(ctx: &dyn Host, x: f64) -> R<i64> {
    if x < 0.0 || x >= date_system(ctx).max_serial() + 1.0 {
        return Err(XlError::NUM);
    }
    Ok(x.floor() as i64)
}

pub fn date(ctx: &dyn Host, a: &[Arg], i: usize) -> R<i64> {
    let x = req(ctx, a, i)?;
    let shift = a
        .get(i)
        .and_then(|v| v.as_ref())
        .map_or(0.0, |v| ctx.atp_text_shift(v));
    check_date(ctx, x).map(|d| d - shift as i64)
}

pub fn kernel_offset(ctx: &dyn Host) -> i64 {
    if date_system(ctx) == DateSystem::D1904 {
        1462
    } else {
        0
    }
}

pub fn kernel_date(ctx: &dyn Host, a: &[Arg], i: usize) -> R<i64> {
    date(ctx, a, i).map(|d| d + kernel_offset(ctx))
}

pub fn basis(ctx: &dyn Host, a: &[Arg], i: usize) -> R<i32> {
    let raw = opt(ctx, a, i, 0.0)?;
    let b = raw.trunc();
    if raw < 0.0 || !(0.0..=4.0).contains(&b) {
        return Err(XlError::NUM);
    }
    Ok(b as i32)
}

pub fn frequency(x: f64) -> R<i32> {
    let f = x.trunc();
    if f == 1.0 || f == 2.0 || f == 4.0 {
        Ok(f as i32)
    } else {
        Err(XlError::NUM)
    }
}

pub fn out(r: R<f64>) -> Value {
    match r {
        Ok(x) => Value::num(x),
        Err(e) => Value::Error(e),
    }
}
