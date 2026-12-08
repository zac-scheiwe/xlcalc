use super::{args, scalar, FnDef, MANY};
use crate::eval::EvalCtx;
use xlcalc_core::number;
use xlcalc_core::{Value, XlError};
use xlcalc_fnlib::args::check_array_args;
use xlcalc_fnlib::args::err;
use xlcalc_fnlib::args::ifuzz;
use xlcalc_fnlib::args::num;
use xlcalc_fnlib::args::opt_num;
use xlcalc_fnlib::args::opval;
use xlcalc_fnlib::args::val;
use xlcalc_fnlib::args::visit_numbers;
use xlcalc_fnlib::args::R;
use xlcalc_fnlib::args::SUM_POLICY;
use xlcalc_fnlib::engineering::atp;
use xlcalc_fnlib::mathk::round_decimal;
use xlcalc_fnlib::mathk::xl_combin;
use xlcalc_fnlib::mathk::RoundMode;
use xlcalc_fnlib::types::Operand;

pub const DEFS: &[FnDef] = &[
    args("SUM", 1, MANY, "R", sum),
    args("PRODUCT", 1, MANY, "R", product),
    args("SUMSQ", 1, MANY, "R", sumsq),
    args("SUMPRODUCT", 1, MANY, "R", sumproduct),
    args("GCD", 1, MANY, "R", gcd),
    args("LCM", 1, MANY, "R", lcm),
    scalar("ABS", 1, 1, |c, a| m1(c, a, f64::abs)),
    scalar("SIGN", 1, 1, |c, a| {
        m1(c, a, |x| {
            if x > 0.0 {
                1.0
            } else if x < 0.0 {
                -1.0
            } else {
                0.0
            }
        })
    }),
    scalar("INT", 1, 1, |c, a| m1(c, a, int_fn)),
    scalar("TRUNC", 1, 2, trunc_fn),
    scalar("ROUND", 2, 2, |c, a| {
        round_fn(c, a, xlcalc_fnlib::mathk::RoundMode::HalfAway)
    }),
    scalar("ROUNDUP", 2, 2, |c, a| {
        round_fn(c, a, xlcalc_fnlib::mathk::RoundMode::Up)
    }),
    scalar("ROUNDDOWN", 2, 2, |c, a| {
        round_fn(c, a, xlcalc_fnlib::mathk::RoundMode::Down)
    }),
    args("MROUND", 2, 2, "R", mround),
    scalar("CEILING", 2, 2, ceiling),
    scalar("FLOOR", 2, 2, floor),
    args("CEILING.MATH", 1, 3, "VVV", |c, o| {
        with_default_sig(c, o, ceiling_math)
    }),
    args("FLOOR.MATH", 1, 3, "VVV", |c, o| {
        with_default_sig(c, o, floor_math)
    }),
    args("CEILING.PRECISE", 1, 2, "VV", |c, o| {
        with_default_sig(c, o, |c, a| precise(c, a, true))
    }),
    args("FLOOR.PRECISE", 1, 2, "VV", |c, o| {
        with_default_sig(c, o, |c, a| precise(c, a, false))
    }),
    args("ISO.CEILING", 1, 2, "VV", |c, o| {
        with_default_sig(c, o, |c, a| precise(c, a, true))
    }),
    scalar("EVEN", 1, 1, |c, a| m1(c, a, |x| even_odd(x, true))),
    scalar("ODD", 1, 1, |c, a| m1(c, a, |x| even_odd(x, false))),
    scalar("MOD", 2, 2, modulo),
    args("QUOTIENT", 2, 2, "R", quotient),
    scalar("POWER", 2, 2, |c, a| {
        val((|| {
            Ok(crate::eval::ops::power(num(c, &a[0])?, num(c, &a[1])?))
        })())
    }),
    scalar("SQRT", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x < 0.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::x87::sqrt(x))
            }
        })
    }),
    args("SQRTPI", 1, 1, "R", sqrtpi),
    scalar("EXP", 1, 1, |c, a| m1(c, a, xlcalc_core::x87::exp)),
    scalar("LN", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x <= 0.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::x87::ln(x))
            }
        })
    }),
    scalar("LOG10", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x <= 0.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::x87::log10(x))
            }
        })
    }),
    scalar("LOG", 1, 2, log),
    scalar("PI", 0, 0, |_, _| Value::Number(std::f64::consts::PI)),
    scalar("FACT", 1, 1, fact),
    args("FACTDOUBLE", 1, 1, "R", fact_double),
    scalar("COMBIN", 2, 2, combin),
    scalar("PERMUT", 2, 2, permut),
    scalar("SIN", 1, 1, |c, a| trig(c, a, xlcalc_core::x87::sin)),
    scalar("COS", 1, 1, |c, a| trig(c, a, xlcalc_core::x87::cos)),
    scalar("TAN", 1, 1, |c, a| trig(c, a, xlcalc_core::x87::tan)),
    scalar("ASIN", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x.abs() > 1.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::xmath::asin(x))
            }
        })
    }),
    scalar("ACOS", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x.abs() > 1.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::xmath::acos(x))
            }
        })
    }),
    scalar("ATAN", 1, 1, |c, a| m1(c, a, xlcalc_core::x87::atan)),
    scalar("ATAN2", 2, 2, atan2),
    scalar("SINH", 1, 1, |c, a| m1(c, a, xlcalc_core::xmath::sinh)),
    scalar("COSH", 1, 1, |c, a| m1(c, a, xlcalc_core::xmath::cosh)),
    scalar("TANH", 1, 1, |c, a| m1(c, a, xlcalc_core::xmath::tanh)),
    scalar("ASINH", 1, 1, |c, a| m1(c, a, xlcalc_core::xmath::asinh)),
    scalar("ACOSH", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x < 1.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::xmath::acosh(x))
            }
        })
    }),
    scalar("ATANH", 1, 1, |c, a| {
        m1r(c, a, |x| {
            if x.abs() >= 1.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::xmath::atanh(x))
            }
        })
    }),
    scalar("DEGREES", 1, 1, |c, a| m1(c, a, f64::to_degrees)),
    scalar("RADIANS", 1, 1, |c, a| {
        m1(c, a, |x| {
            xlcalc_core::x87::mul(x, std::f64::consts::PI / 180.0)
        })
    }),
    scalar("RAND", 0, 0, |c, _| Value::Number(c.random())),
    args("RANDBETWEEN", 2, 2, "R", randbetween),
];

fn int_fn(x: f64) -> f64 {
    if x.abs() < 1e15 {
        xlcalc_core::number::round15(x).floor()
    } else {
        x.floor()
    }
}

fn m1(ctx: &mut EvalCtx, a: &[Value], f: impl Fn(f64) -> f64) -> Value {
    match num(ctx, &a[0]) {
        Ok(x) => Value::num(f(x)),
        Err(e) => err(e),
    }
}

fn m1r(ctx: &mut EvalCtx, a: &[Value], f: impl Fn(f64) -> R<f64>) -> Value {
    val(num(ctx, &a[0]).and_then(f).map(Value::num))
}

fn trig(ctx: &mut EvalCtx, a: &[Value], f: impl Fn(f64) -> f64) -> Value {
    m1r(ctx, a, |x| {
        if x.abs() >= 134_217_728.0 {
            Err(XlError::NUM)
        } else {
            Ok(f(x))
        }
    })
}

fn sum(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let [Operand::Ref(r)] = ops {
        if let Some(a) = r.single() {
            if let Some(v) = super::sum_cache::sum_column(ctx, a.sheet, &a.rect) {
                return opval(Ok(Value::num(v)));
            }
        }
    }

    let (mut acc, mut last) = (0.0f64, (0.0f64, 0.0f64));
    let r = visit_numbers(ctx, ops, SUM_POLICY, |x| {
        last = (acc, x);
        acc = xlcalc_core::x87::add(acc, x);
    });
    let acc = number::snap_add(last.0, last.1, acc);
    opval(r.map(|_| Value::num(acc)))
}

fn product(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let mut acc = 1.0f64;
    let mut any = false;

    let ops: Vec<Operand> = ops
        .iter()
        .filter(|o| !matches!(o, Operand::Missing))
        .cloned()
        .collect();
    let r = visit_numbers(ctx, &ops, SUM_POLICY, |x| {
        acc = xlcalc_core::x87::mul(acc, x);
        any = true;
    });
    opval(r.map(|_| Value::num(if any { acc } else { 0.0 })))
}

fn sumsq(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let mut acc = 0.0f64;

    let r = visit_numbers(ctx, ops, SUM_POLICY, |x| {
        acc = xlcalc_core::x87::add(acc, xlcalc_core::x87::mul(x, x))
    });
    opval(r.map(|_| Value::num(acc)))
}

#[derive(Clone, Copy)]
enum PCell {
    Zero,
    Num(f64),
    Err(XlError),
}

fn cell_of(v: &Value) -> PCell {
    match v {
        Value::Number(n) => PCell::Num(*n),
        Value::Error(e) => PCell::Err(*e),
        _ => PCell::Zero,
    }
}

fn sumproduct_lockstep(ctx: &mut EvalCtx, ops: &[Operand]) -> Option<Operand> {
    if ctx.wb.calc.options.no_sumproduct_lockstep {
        return None;
    }
    let mut areas = Vec::with_capacity(ops.len());
    for op in ops {
        let Operand::Ref(r) = op else { return None };
        let a = *r.single()?;
        if a.rect.is_cell() {
            return None;
        }
        areas.push(a);
    }
    let (rows, cols) = (areas[0].rect.rows(), areas[0].rect.cols());
    if rows as u64 * cols as u64 > xlcalc_model::workbook::MAX_ARRAY_CELLS {
        return None;
    }
    let wb = ctx.wb;
    let mut bounds = Vec::with_capacity(areas.len());
    for a in &areas {
        if a.rect.rows() != rows || a.rect.cols() != cols {
            return None;
        }
        let sh = wb.model.sheet(a.sheet)?;
        let b = sh.bounded(&a.rect);
        if let Some(b) = &b {
            if !sh.spills.is_empty() && !sh.spills.intersecting(b).is_empty() {
                return None;
            }
        }
        bounds.push((sh, b));
    }
    ctx.tally
        .sumproduct_lockstep
        .set(ctx.tally.sumproduct_lockstep.get() + 1);

    let defer = ctx.begin_deferred_reads();

    const CHUNK: u32 = 512;
    let w = cols as usize;
    let mut bufs = vec![vec![PCell::Zero; CHUNK.min(rows) as usize * w]; areas.len()];
    let mut first_err: Vec<Option<XlError>> = vec![None; areas.len()];
    let mut acc = 0.0;
    let mut start = 0;
    'rows: while start < rows {
        let n = CHUNK.min(rows - start);
        for (k, a) in areas.iter().enumerate() {
            let buf = &mut bufs[k];
            buf[..n as usize * w].fill(PCell::Zero);
            let (sh, b) = &bounds[k];
            if let Some(b) = b {
                let first = a.rect.r0 + start;
                let (lo, hi) = (first.max(b.r0), (first + n - 1).min(b.r1));
                if lo <= hi {
                    for c in b.c0..=b.c1 {
                        let x = (c - a.rect.c0) as usize;
                        sh.cells.for_each_in_col(c, lo, hi, |row, e| {
                            buf[(row - first) as usize * w + x] = match e {
                                xlcalc_model::workbook::Entry::Const(v) => cell_of(v),
                                xlcalc_model::workbook::Entry::Formula(fid) => {
                                    cell_of(&ctx.formula_value(*fid, row, c))
                                }
                            };
                            ctx.interrupt.is_none()
                        });
                    }
                }
            }
            if ctx.interrupt.is_some() {
                break 'rows;
            }
            if first_err[k].is_none() {
                first_err[k] = buf[..n as usize * w].iter().find_map(|c| match c {
                    PCell::Err(e) => Some(*e),
                    _ => None,
                });
            }
        }
        start += n;
        if first_err.iter().any(Option::is_some) {
            continue;
        }
        for i in 0..n as usize * w {
            let mut p = 1.0;
            for buf in &bufs {
                match buf[i] {
                    PCell::Num(x) => p = xlcalc_core::x87::mul(p, x),
                    _ => p = 0.0,
                }
            }
            acc = xlcalc_core::x87::add(acc, p);
        }
    }
    ctx.end_deferred_reads(defer);
    Some(match first_err.into_iter().flatten().next() {
        Some(e) => Operand::err(e),
        None => Operand::Val(Value::num(acc)),
    })
}

fn sumproduct(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(r) = sumproduct_lockstep(ctx, ops) {
        return r;
    }
    let mut grids = Vec::with_capacity(ops.len());
    for op in ops {
        if let Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g)) = op {
            if let Some(e) = g.first_error() {
                return Operand::err(e);
            }
            grids.push(std::sync::Arc::new(xlcalc_core::Array::new(
                g.rows,
                g.cols,
                vec![Value::Blank; g.items.len()],
            )));
            continue;
        }
        if let Err(e) = check_array_args(ctx, &[op]) {
            return Operand::err(e);
        }
        match xlcalc_fnlib::args::Grid::from_operand(op) {
            Ok(g) => grids.push(g.to_array(ctx)),
            Err(e) => return Operand::err(e),
        }
    }
    let (rows, cols) = (grids[0].rows, grids[0].cols);
    if grids.iter().any(|g| g.rows != rows || g.cols != cols) {
        for g in &grids {
            for v in g.data.iter() {
                if let Value::Error(e) = v {
                    return Operand::err(*e);
                }
            }
        }
        return Operand::err(XlError::VALUE);
    }

    for g in &grids {
        for v in g.data.iter() {
            if let Value::Error(e) = v {
                return Operand::err(*e);
            }
        }
    }
    let mut acc = 0.0;
    for i in 0..grids[0].len() {
        let mut p = 1.0;
        for g in &grids {
            match &g.data[i] {
                Value::Number(n) => p = xlcalc_core::x87::mul(p, *n),
                Value::Error(e) => return Operand::err(*e),
                _ => p = 0.0,
            }
        }
        acc = xlcalc_core::x87::add(acc, p);
    }
    Operand::Val(Value::num(acc))
}

fn integers(ctx: &mut EvalCtx, ops: &[Operand]) -> R<Vec<f64>> {
    let mut vals: Vec<Value> = Vec::new();
    let mut skipped = false;
    for (i, op) in ops.iter().enumerate() {
        match op {
            Operand::Missing if i == 0 => return Err(XlError::NA),
            Operand::Missing => skipped = true,
            Operand::Val(Value::Array(a)) => vals.extend(a.data.iter().cloned()),
            Operand::Val(v) => vals.push(v.clone()),
            Operand::Ref(r) => {
                for area in r.areas() {
                    match ctx.area_array(area) {
                        Value::Array(a) => vals.extend(a.data.iter().cloned()),
                        Value::Blank => skipped = true,
                        v => vals.push(v),
                    }
                }
            }
        }
    }
    if vals.is_empty() && skipped {
        return Err(XlError::VALUE);
    }
    let mut nums = Vec::with_capacity(vals.len());
    for v in &vals {
        nums.push(match v {
            Value::Number(n) => *n,
            Value::Blank => 0.0,
            Value::Bool(_) => return Err(XlError::VALUE),
            Value::Error(e) => return Err(*e),
            v => ctx.to_number(v)?,
        });
    }
    nums.into_iter()
        .map(|n| {
            let t = n.trunc();
            if n < 0.0 || t > 9.007_199_254_740_992e15 {
                Err(XlError::NUM)
            } else {
                Ok(t)
            }
        })
        .collect()
}

fn gcd2(mut a: f64, mut b: f64) -> f64 {
    while b != 0.0 {
        let t = a % b;
        a = b;
        b = t;
    }
    a
}

fn gcd(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    opval(integers(ctx, ops).map(|v| {
        let mut it = v.into_iter().rev();
        let first = it.next().unwrap_or(0.0);
        Value::num(it.fold(first, |acc, n| gcd2(n, acc)))
    }))
}

fn lcm(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    const LIMIT: f64 = 9.007_199_254_740_992e15;
    opval(integers(ctx, ops).and_then(|v| {
        if v.len() == 1 {
            return Ok(Value::num(v[0]));
        }
        let mut acc = v[0];
        for &n in v.iter().rev() {
            if n == 0.0 {
                return Ok(Value::Number(0.0));
            }
            let g = gcd2(n, acc);
            let t = xlcalc_core::x87::mul(xlcalc_core::x87::div(acc, g), n);
            if !t.is_finite() {
                return Err(XlError::NUM);
            }
            if t > acc {
                acc = t;
            }
        }
        if acc > LIMIT {
            return Err(XlError::NUM);
        }
        Ok(Value::num(acc))
    }))
}

fn view_rounded_denormal(x: f64) -> Option<f64> {
    let v = if (x.to_bits() >> 52) & 0x7ff == 0 {
        x
    } else {
        number::round15(x)
    };
    ((v.to_bits() >> 52) & 0x7ff == 0).then_some(v)
}

pub fn round_half_away(x: f64, d: f64) -> Value {
    let n = ifuzz(d).clamp(-2147483647.0, 2147483647.0) as i32;

    if (x.to_bits() >> 52) & 0x7ff == 0 {
        return Value::Number(0.0);
    }
    Value::num(round_decimal(
        x,
        n,
        xlcalc_fnlib::mathk::RoundMode::HalfAway,
    ))
}

fn round_fn(ctx: &mut EvalCtx, a: &[Value], mode: RoundMode) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let d = num(ctx, &a[1])?;
        if !matches!(mode, xlcalc_fnlib::mathk::RoundMode::HalfAway) {
            if let Some(v) = view_rounded_denormal(x) {
                return Ok(Value::num(v));
            }
        }
        if matches!(mode, xlcalc_fnlib::mathk::RoundMode::HalfAway) {
            return Ok(round_half_away(x, d));
        }
        if matches!(mode, xlcalc_fnlib::mathk::RoundMode::Down) {
            return Ok(Value::num(round_decimal(x, trunc_digits(d), mode)));
        }

        let t = round_decimal(x, trunc_digits(d), xlcalc_fnlib::mathk::RoundMode::Down);
        if !x.is_finite() || t == number::round15(x) {
            return Ok(Value::num(t));
        }
        let n2 = trunc_digits_unit(d);
        if n2 <= -309 {
            return Err(XlError::NUM);
        }
        let unit: f64 = format!("1e{}", -n2).parse().unwrap_or(0.0);

        let unit = if unit < f64::MIN_POSITIVE { 0.0 } else { unit };
        Ok(Value::num(number::normalize(t + x.signum() * unit)))
    })())
}

fn trunc_digits(d: f64) -> i32 {
    trunc_count(d, 100)
}

fn trunc_digits_unit(d: f64) -> i32 {
    trunc_count(d, 309)
}

fn trunc_count(d: f64, neg16: i32) -> i32 {
    let a = d.abs().trunc();
    let u = if a < 4294967296.0 { a as u32 } else { u32::MAX };
    let lo = u as u16 as i16;
    let n = if lo < 0 { neg16 } else { lo as i32 };
    if d > 0.0 {
        n
    } else {
        -n
    }
}

fn trunc_fn(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let d = trunc_digits(opt_num(ctx, a, 1, 0.0)?);
        if let Some(v) = view_rounded_denormal(x) {
            return Ok(Value::num(v));
        }
        Ok(Value::num(round_decimal(
            x,
            d,
            xlcalc_fnlib::mathk::RoundMode::Down,
        )))
    })())
}

fn sqrtpi(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        atp::out((|| {
            let x = atp::req_num(ctx, a, 0)?;
            if x < 0.0 {
                Err(XlError::NUM)
            } else {
                Ok(xlcalc_core::x87::sqrt(xlcalc_core::x87::mul(
                    x,
                    std::f64::consts::PI,
                )))
            }
        })())
    })
}

pub fn div_ppa(x: f64, s: f64) -> Result<f64, XlError> {
    if (s.to_bits() >> 52) & 0x7ff == 0 {
        return Err(XlError::DIV0);
    }
    xlcalc_core::x87::chk(xlcalc_core::x87::div(x, s))
}

fn mul_chk(a: f64, b: f64) -> Result<f64, XlError> {
    xlcalc_core::x87::chk(xlcalc_core::x87::mul(a, b))
}

fn mround(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "aa", |ctx, a, _| {
        val((|| {
            let x = atp::req_num(ctx, a, 0)?;
            let m = atp::req_num(ctx, a, 1)?;
            if m == 0.0 {
                return Ok(Value::Number(0.0));
            }
            if x != 0.0 && x.is_sign_negative() != m.is_sign_negative() {
                return Err(XlError::NUM);
            }
            let q = xlcalc_core::x87::chk(xlcalc_core::x87::div(x, m))?;
            let f = q.floor();
            let f = if xlcalc_core::x87::sub(q, f) >= xlcalc_core::x87::sub(0.5, 5e-15) {
                xlcalc_core::x87::add(f, 1.0)
            } else {
                f
            };
            Ok(Value::num(mul_chk(f, m)?))
        })())
    })
}

fn ceiling(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let s = num(ctx, &a[1])?;
        if x > 0.0 && s < 0.0 {
            return Err(XlError::NUM);
        }
        if x == 0.0 || s == 0.0 {
            return Ok(Value::Number(0.0));
        }
        let q = div_ppa(x, s)?;
        Ok(Value::num(mul_chk(ceil_tol(q), s)?))
    })())
}

fn floor(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let s = num(ctx, &a[1])?;
        if x > 0.0 && s < 0.0 {
            return Err(XlError::NUM);
        }
        if x == 0.0 {
            return Ok(Value::Number(0.0));
        }
        let q = div_ppa(x, s)?;
        Ok(Value::num(mul_chk(floor_tol(q), s)?))
    })())
}

fn ceil_tol(q: f64) -> f64 {
    round_decimal(
        q,
        0,
        if q >= 0.0 {
            xlcalc_fnlib::mathk::RoundMode::Up
        } else {
            xlcalc_fnlib::mathk::RoundMode::Down
        },
    )
}

fn floor_tol(q: f64) -> f64 {
    round_decimal(
        q,
        0,
        if q >= 0.0 {
            xlcalc_fnlib::mathk::RoundMode::Down
        } else {
            xlcalc_fnlib::mathk::RoundMode::Up
        },
    )
}

fn with_default_sig(
    ctx: &mut EvalCtx,
    ops: &[Operand],
    f: impl Fn(&mut EvalCtx, &[Value]) -> Value,
) -> Operand {
    let vals: Vec<Value> = ops
        .iter()
        .enumerate()
        .map(|(i, o)| match o {
            Operand::Val(v) => v.clone(),
            _ if i == 1 => Value::Number(1.0),
            _ => Value::Blank,
        })
        .collect();
    Operand::Val(f(ctx, &vals))
}

fn ceiling_math(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let s = opt_num(ctx, a, 1, 1.0)?.abs();
        let mode = opt_num(ctx, a, 2, 0.0)?;
        if s == 0.0 || x == 0.0 {
            return Ok(Value::Number(0.0));
        }
        let q = div_ppa(x, s)?;
        let r = if x < 0.0 && mode != 0.0 {
            round_decimal(q, 0, xlcalc_fnlib::mathk::RoundMode::Up)
        } else {
            ceil_tol(q)
        };
        Ok(Value::num(mul_chk(r, s)?))
    })())
}

fn floor_math(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let s = opt_num(ctx, a, 1, 1.0)?.abs();
        let mode = opt_num(ctx, a, 2, 0.0)?;
        if s == 0.0 || x == 0.0 {
            return Ok(Value::Number(0.0));
        }
        let q = div_ppa(x, s)?;
        let r = if x < 0.0 && mode != 0.0 {
            round_decimal(q, 0, xlcalc_fnlib::mathk::RoundMode::Down)
        } else {
            floor_tol(q)
        };
        Ok(Value::num(mul_chk(r, s)?))
    })())
}

fn precise(ctx: &mut EvalCtx, a: &[Value], up: bool) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let s = opt_num(ctx, a, 1, 1.0)?.abs();
        if s == 0.0 || x == 0.0 {
            return Ok(Value::Number(0.0));
        }
        let q = div_ppa(x, s)?;
        let r = if up { ceil_tol(q) } else { floor_tol(q) };
        Ok(Value::num(mul_chk(r, s)?))
    })())
}

fn even_odd(x: f64, even: bool) -> f64 {
    let sign = if x < 0.0 { -1.0 } else { 1.0 };
    let a = x.abs();
    let mut n = a.ceil();
    if even {
        if n % 2.0 != 0.0 {
            n += 1.0;
        }
    } else if n % 2.0 == 0.0 {
        n += 1.0;
    }
    sign * n
}

fn modulo(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let n = num(ctx, &a[0])?;
        let d = num(ctx, &a[1])?;
        mod_core(n, d).map(Value::num)
    })())
}

#[inline]
pub fn mod_core(n: f64, d: f64) -> Result<f64, XlError> {
    if (d.to_bits() >> 48) & 0x7fff == 0 {
        return Err(XlError::DIV0);
    }
    let (an, ad) = (n.abs(), d.abs());
    let mut r = if an < ad {
        an
    } else if an == ad {
        0.0
    } else {
        if xlcalc_core::x87::div(an, ad).to_bits() >= 0x4270_624d_e9b0_0000 {
            return Err(XlError::NUM);
        }
        an % ad
    };
    if n.is_sign_negative() != d.is_sign_negative() {
        r = xlcalc_core::x87::add(-r, ad);
        if r == ad {
            r = 0.0;
        }
    }
    if d.is_sign_negative() {
        r = -r;
    }
    if r != 0.0 && (r.to_bits() >> 52) & 0x7ff == 0 {
        return Err(XlError::NUM);
    }
    Ok(r)
}

fn quotient(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "bb", |ctx, a, _| {
        val((|| {
            let n = atp::req_num(ctx, a, 0)?;
            let d = atp::req_num(ctx, a, 1)?;
            if d == 0.0 {
                return Err(XlError::DIV0);
            }
            Ok(Value::num(
                xlcalc_core::x87::chk(xlcalc_core::x87::div(n, d))?.trunc(),
            ))
        })())
    })
}

fn log(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let b = opt_num(ctx, a, 1, 10.0)?;
        if x <= 0.0 || b <= 0.0 {
            return Err(XlError::NUM);
        }
        if b == 1.0 {
            return Err(XlError::DIV0);
        }

        if a.len() < 2 {
            return Ok(Value::num(xlcalc_core::x87::log10(x)));
        }
        Ok(Value::num(xlcalc_core::x87::div(
            xlcalc_core::x87::ln(x),
            xlcalc_core::x87::ln(b),
        )))
    })())
}

fn fact(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let n = num(ctx, &a[0])?;
        if n < 0.0 {
            return Err(XlError::NUM);
        }
        let n = ifuzz(n);
        if n >= 171.0 {
            return Err(XlError::NUM);
        }
        let mut acc = 1.0f64;
        let mut i = n;
        while i >= 2.0 {
            acc = xlcalc_core::x87::mul(acc, i);
            if !acc.is_finite() {
                return Err(XlError::NUM);
            }
            i -= 1.0;
        }
        Ok(Value::num(acc))
    })())
}

fn fact_double(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val((|| {
            let n = atp::req_num(ctx, a, 0)?;
            if n < -1.0 {
                return Err(XlError::NUM);
            }
            let n = n.floor();
            if n > 300.0 {
                return Err(XlError::NUM);
            }
            let mut acc = 1.0f64;
            let mut i = n;
            while i > 1.0 {
                acc = xlcalc_core::x87::mul(acc, i);
                if !acc.is_finite() {
                    return Err(XlError::NUM);
                }
                i -= 2.0;
            }
            Ok(Value::num(acc))
        })())
    })
}

fn comb_test(x: f64) -> Result<f64, XlError> {
    let tiny = x.to_bits() & 0x7FFF_0000_0000_0000 == 0;
    if (x < 0.0 && !tiny) || x >= 2147483647.0 {
        return Err(XlError::NUM);
    }
    Ok(x.trunc())
}

fn combin(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let (n, k) = (num(ctx, &a[0])?, num(ctx, &a[1])?);
        let (n, k) = (comb_test(n)?, comb_test(k)?);
        if k > n {
            return Err(XlError::NUM);
        }
        Ok(Value::num(xl_combin(n, k)))
    })())
}

fn permut(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let (n, k) = (num(ctx, &a[0])?, num(ctx, &a[1])?);
        let (n, k) = (comb_test(n)?, comb_test(k)?);
        if k > n {
            return Err(XlError::NUM);
        }
        let mut acc = 1.0f64;
        let mut i = k - 1.0;
        while i >= 0.0 {
            acc = xlcalc_core::x87::mul(acc, n - i);
            i -= 1.0;
        }
        Ok(Value::num(acc))
    })())
}

fn atan2(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let y = num(ctx, &a[1])?;
        if x == 0.0 && y == 0.0 {
            return Err(XlError::DIV0);
        }

        if x != 0.0 && !xlcalc_core::x87::div(y, x).is_finite() {
            return Err(XlError::NUM);
        }
        Ok(Value::num(xlcalc_core::xmath::atan2(y, x)))
    })())
}

fn randbetween(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "aa", |ctx, a, _| {
        val((|| {
            let hi = atp::req_num(ctx, a, 1)?;
            let lo = atp::req_num(ctx, a, 0)?;
            if lo > hi {
                return Err(XlError::NUM);
            }
            let (c, f) = (lo.ceil(), hi.floor());
            let range = xlcalc_core::x87::add(xlcalc_core::x87::sub(f, c), 1.0);
            let r = ctx.random();
            Ok(Value::num(
                xlcalc_core::x87::add(xlcalc_core::x87::mul(r, range).floor(), c) + 0.0,
            ))
        })())
    })
}
