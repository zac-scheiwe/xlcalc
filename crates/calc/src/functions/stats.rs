use super::{args, sum_cache, FnDef, MANY, MANY254};
use crate::eval::EvalCtx;
use xlcalc_core::x87;
use xlcalc_core::{Value, XlError};
use xlcalc_fnlib::args::collect_numbers;
use xlcalc_fnlib::args::opval;
use xlcalc_fnlib::args::visit_numbers;
use xlcalc_fnlib::args::AggPolicy;
use xlcalc_fnlib::args::AVGA_POLICY;
use xlcalc_fnlib::args::A_POLICY;
use xlcalc_fnlib::args::COUNT_POLICY;
use xlcalc_fnlib::args::R;
use xlcalc_fnlib::args::SKIP_LONG_POLICY;
use xlcalc_fnlib::args::SUM_POLICY;
use xlcalc_fnlib::types::Operand;

pub const DEFS: &[FnDef] = &[
    args("COUNT", 1, MANY, "R", count),
    args("COUNTA", 1, MANY, "R", counta),
    args("COUNTBLANK", 1, 1, "R", countblank),
    args("AVERAGE", 1, MANY, "R", average),
    args("AVERAGEA", 1, MANY, "R", |c, o| {
        stream_average(c, o, AVGA_POLICY)
    }),
    args("MIN", 1, MANY, "R", |c, o| extreme(c, o, false)),
    args("MAX", 1, MANY, "R", |c, o| extreme(c, o, true)),
    args("MINA", 1, MANY, "R", |c, o| {
        stream_extreme(c, o, A_POLICY, false)
    }),
    args("MAXA", 1, MANY, "R", |c, o| {
        stream_extreme(c, o, A_POLICY, true)
    }),
    args("MEDIAN", 1, MANY, "R", |c, o| {
        agg(c, o, SKIP_LONG_POLICY, median)
    }),
    args("VAR.S", 1, MANY254, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| var(v, true))
    }),
    args("VAR", 1, MANY, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| var(v, true))
    }),
    args("VAR.P", 1, MANY254, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| var(v, false))
    }),
    args("VARP", 1, MANY, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| var(v, false))
    }),
    args("VARA", 1, MANY, "R", |c, o| {
        agg(c, o, A_POLICY, |v| var(v, true))
    }),
    args("VARPA", 1, MANY, "R", |c, o| {
        agg(c, o, A_POLICY, |v| var(v, false))
    }),
    args("STDEV.S", 1, MANY254, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| stdev(v, true))
    }),
    args("STDEV", 1, MANY, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| stdev(v, true))
    }),
    args("STDEV.P", 1, MANY254, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| stdev(v, false))
    }),
    args("STDEVP", 1, MANY, "R", |c, o| {
        agg(c, o, SUM_POLICY, |v| stdev(v, false))
    }),
    args("STDEVA", 1, MANY, "R", |c, o| {
        agg(c, o, A_POLICY, |v| stdev(v, true))
    }),
    args("STDEVPA", 1, MANY, "R", |c, o| {
        agg(c, o, A_POLICY, |v| stdev(v, false))
    }),
    args("DEVSQ", 1, MANY, "R", |c, o| agg(c, o, SUM_POLICY, devsq)),
    args("AVEDEV", 1, MANY, "R", |c, o| agg(c, o, SUM_POLICY, avedev)),
    args("GEOMEAN", 1, MANY, "R", |c, o| {
        agg(c, o, SUM_POLICY, geomean)
    }),
    args("HARMEAN", 1, MANY, "R", |c, o| {
        agg(c, o, SKIP_LONG_POLICY, harmean)
    }),
    args("LARGE", 2, 2, "XV", |c, o| kth(c, o, true)),
    args("SMALL", 2, 2, "XV", |c, o| kth(c, o, false)),
];

fn one_area(ops: &[Operand]) -> Option<&xlcalc_fnlib::types::Area> {
    match ops {
        [Operand::Ref(r)] => r.single(),
        _ => None,
    }
}

fn count(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(a) = one_area(ops) {
        if let Some(n) = sum_cache::count_column(ctx, a.sheet, &a.rect) {
            return Operand::Val(Value::Number(n));
        }
    }
    let mut n = 0.0;
    let r = visit_numbers(ctx, ops, COUNT_POLICY, |_| n += 1.0);
    opval(r.map(|_| Value::Number(n)))
}

fn counta(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(a) = one_area(ops) {
        if let Some(n) = sum_cache::counta_column(ctx, a.sheet, &a.rect) {
            return Operand::Val(Value::Number(n));
        }
    }
    let mut n = 0.0;
    for op in ops {
        match op {
            Operand::Missing => n += 1.0,

            Operand::Val(Value::Array(a)) => n += a.data.len() as f64,
            Operand::Val(Value::Blank) => {}
            Operand::Val(_) => n += 1.0,

            Operand::Ref(xlcalc_fnlib::types::Reference::Grid(g)) => n += g.items.len() as f64,
            Operand::Ref(r) => {
                for area in r.areas() {
                    ctx.visit_area(area, |_, _, v| {
                        if !v.is_blank() {
                            n += 1.0
                        }
                    });
                }
            }
        }
    }
    Operand::Val(Value::Number(n))
}

fn countblank(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    match &ops[0] {
        Operand::Ref(r) => {
            let Some(area) = r.single() else {
                return Operand::err(XlError::VALUE);
            };
            let area = *area;
            let total = area.rect.cell_count() as f64;
            let mut filled = 0.0;
            ctx.visit_area(&area, |_, _, v| match v {
                Value::Text(s) if s.is_empty() => {}
                Value::Blank => {}
                _ => filled += 1.0,
            });
            Operand::Val(Value::Number(total - filled))
        }
        Operand::Val(Value::Error(e)) => Operand::err(*e),
        _ => Operand::err(XlError::VALUE),
    }
}

fn agg(
    ctx: &mut EvalCtx,
    ops: &[Operand],
    p: AggPolicy,
    f: impl Fn(&mut [f64]) -> R<f64>,
) -> Operand {
    opval(
        collect_numbers(ctx, ops, p)
            .and_then(|mut v| f(&mut v))
            .map(Value::num),
    )
}

fn x87_mean(v: &[f64]) -> f64 {
    let mut s = 0.0;
    for &x in v {
        s = xlcalc_core::x87::add(s, x);
    }
    xlcalc_core::x87::div(s, v.len() as f64)
}

fn extreme(ctx: &mut EvalCtx, ops: &[Operand], is_max: bool) -> Operand {
    if let Some(a) = one_area(ops) {
        if let Some(m) = sum_cache::extreme_column(ctx, a.sheet, &a.rect, is_max) {
            return Operand::Val(Value::num(m.unwrap_or(0.0)));
        }
    }
    stream_extreme(ctx, ops, SUM_POLICY, is_max)
}

fn average(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(a) = one_area(ops) {
        if let Some((s, n)) = sum_cache::average_column(ctx, a.sheet, &a.rect) {
            return opval(if n == 0 {
                Err(XlError::DIV0)
            } else {
                Ok(Value::num(xlcalc_core::x87::div(s, f64::from(n))))
            });
        }
    }
    stream_average(ctx, ops, SUM_POLICY)
}

fn stream_extreme(ctx: &mut EvalCtx, ops: &[Operand], p: AggPolicy, is_max: bool) -> Operand {
    let mut m: Option<f64> = None;
    let r = visit_numbers(ctx, ops, p, |x| {
        m = Some(m.map_or(x, |m| if is_max { m.max(x) } else { m.min(x) }));
    });
    opval(r.map(|_| Value::num(m.unwrap_or(0.0))))
}

fn stream_average(ctx: &mut EvalCtx, ops: &[Operand], p: AggPolicy) -> Operand {
    let (mut acc, mut last, mut n) = (0.0f64, (0.0f64, 0.0f64), 0usize);
    let r = visit_numbers(ctx, ops, p, |x| {
        last = (acc, x);
        acc = xlcalc_core::x87::add(acc, x);
        n += 1;
    });
    opval(r.and_then(|_| {
        if n == 0 {
            return Err(XlError::DIV0);
        }
        let acc = xlcalc_core::number::snap_add(last.0, last.1, acc);
        Ok(Value::num(xlcalc_core::x87::div(acc, n as f64)))
    }))
}

fn median(v: &mut [f64]) -> R<f64> {
    if v.is_empty() {
        return Err(XlError::NUM);
    }
    v.sort_by(|a, b| a.partial_cmp(b).unwrap());
    let n = v.len();
    Ok(if n % 2 == 1 {
        v[n / 2]
    } else {
        xlcalc_core::x87::add(
            v[n / 2 - 1],
            xlcalc_core::x87::mul(xlcalc_core::x87::sub(v[n / 2], v[n / 2 - 1]), 0.5),
        )
    })
}

fn devsq(v: &mut [f64]) -> R<f64> {
    if v.is_empty() {
        return Err(XlError::NUM);
    }

    let m = x87_mean(v);
    let mut acc = 0.0;
    for &x in v.iter() {
        let d = xlcalc_core::x87::sub(x, m);
        acc = xlcalc_core::x87::add(acc, xlcalc_core::x87::mul(d, d));
    }
    Ok(acc)
}

fn var(v: &mut [f64], sample: bool) -> R<f64> {
    let n = v.len() as f64;
    if n < 1.0 {
        return Err(XlError::DIV0);
    }
    crate::functions::criteria::stats::var(v, sample)
}

fn stdev(v: &mut [f64], sample: bool) -> R<f64> {
    var(v, sample).map(xlcalc_core::x87::sqrt)
}

fn avedev(v: &mut [f64]) -> R<f64> {
    if v.is_empty() {
        return Err(XlError::NUM);
    }
    let m = x87_mean(v);
    let mut acc = 0.0;
    for &x in v.iter() {
        acc = xlcalc_core::x87::add(acc, xlcalc_core::x87::sub(x, m).abs());
    }
    Ok(xlcalc_core::x87::div(acc, v.len() as f64))
}

fn geomean(v: &mut [f64]) -> R<f64> {
    if v.is_empty() || v.iter().any(|&x| x <= 0.0) {
        return Err(XlError::NUM);
    }

    let n = v.len() as i64;
    if n == 1 {
        return Ok(v[0]);
    }
    let (mut m, mut e) = (1.0f64, 0i64);
    for &x in v.iter() {
        let (mx, ex) = frexp1(x);
        m = xlcalc_core::x87::mul(m, mx);
        if !m.is_finite() {
            return Err(XlError::NUM);
        }
        e += ex;
    }
    let (mm, em) = frexp1(m);
    e += em;
    let r = e % n;
    let q = e / n;
    let with_field = |x: f64, add: i64| {
        let bits = x.to_bits();
        let f = (((bits >> 52) & 0x7ff) as i64 + add).rem_euclid(2048) as u64;
        f64::from_bits((bits & !(0x7ffu64 << 52)) | (f << 52))
    };
    let base = with_field(mm, if r > 1000 { 1000 } else { r });
    let root = xlcalc_core::x87::exp(xlcalc_core::x87::mul(
        xlcalc_core::x87::ln(base),
        xlcalc_core::x87::div(1.0, n as f64),
    ));
    let mut res = with_field(root, q);
    if r > 1000 {
        let t = xlcalc_core::x87::mul(n as f64, f64::from_bits(0x3FF7_1547_652B_82FF));
        res = xlcalc_core::x87::mul(
            xlcalc_core::x87::exp(xlcalc_core::x87::div((r - 1000) as f64, t)),
            res,
        );
    }
    if res.is_finite() {
        Ok(res)
    } else {
        Err(XlError::NUM)
    }
}

fn frexp1(x: f64) -> (f64, i64) {
    let bits = x.to_bits();
    let exp = ((bits >> 52) & 0x7ff) as i64;
    if exp == 0 {
        let (m, e) = frexp1(x * 2f64.powi(64));
        return (m, e - 64);
    }
    (
        f64::from_bits((bits & !(0x7ffu64 << 52)) | (1023u64 << 52)),
        exp - 1023,
    )
}

fn harmean(v: &mut [f64]) -> R<f64> {
    if v.is_empty() {
        return Err(XlError::NA);
    }
    if v.iter().any(|&x| x <= 0.0) {
        return Err(XlError::NUM);
    }

    let mut sum = 0.0;
    for &x in v.iter() {
        sum = x87::add(sum, x87::div(1.0, x));
    }
    Ok(x87::div(1.0, x87::div(sum, v.len() as f64)))
}

fn kth(ctx: &mut EvalCtx, ops: &[Operand], largest: bool) -> Operand {
    let k = match &ops[1] {
        Operand::Val(v) => match ctx.to_number(v) {
            Ok(k) => k,
            Err(e) => return Operand::err(e),
        },
        _ => return Operand::err(XlError::NUM),
    };
    let v = match collect_numbers(ctx, &ops[..1], SKIP_LONG_POLICY) {
        Ok(v) => v,
        Err(e) => return Operand::err(e),
    };
    match crate::functions::criteria::stats::kth(&v, k, largest) {
        Ok(x) => Operand::Val(Value::Number(x)),
        Err(e) => Operand::err(e),
    }
}

#[cfg(test)]
mod stream_tests {
    use super::*;
    use crate::test_support::{Rng, TestBook};

    fn average(v: &mut [f64]) -> R<f64> {
        if v.is_empty() {
            return Err(XlError::DIV0);
        }

        let acc = crate::functions::criteria::stats::snapped_sum(v);
        Ok(xlcalc_core::x87::div(acc, v.len() as f64))
    }

    fn min(v: &mut [f64]) -> R<f64> {
        Ok(v.iter()
            .copied()
            .fold(None, |m: Option<f64>, x| Some(m.map_or(x, |m| m.min(x))))
            .unwrap_or(0.0))
    }

    fn max(v: &mut [f64]) -> R<f64> {
        Ok(v.iter()
            .copied()
            .fold(None, |m: Option<f64>, x| Some(m.map_or(x, |m| m.max(x))))
            .unwrap_or(0.0))
    }

    fn cell(g: &mut Rng, with_errors: bool) -> Option<Value> {
        Some(match g.next(16) {
            0 => Value::Number(0.1),
            1 => Value::Number(0.2),
            2 => Value::Number(-0.3),
            3 => Value::Number(-0.0),
            4 => Value::Number(1e-300),
            5 => Value::Number(1e300),
            6 => Value::from("text"),
            7 => Value::Bool(true),
            8 => return None,
            9 if with_errors => Value::Error(XlError::DIV0),
            10 => Value::Number(0.1 + 0.2),
            11 => Value::Number(g.next(100) as f64 + 0.5),
            12 => Value::from("5"),
            _ => Value::Number(g.next(2000) as f64 / 8.0 - 100.0),
        })
    }

    fn num(x: f64) -> Operand {
        Operand::Val(Value::Number(x))
    }

    #[test]
    fn streaming_min_max_average_match_the_collected_path() {
        for seed in 0..40u64 {
            let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x51);
            let mut tb = TestBook::new();
            let rows = 1 + g.next(60);
            let errors = seed % 3 == 0;
            for r in 0..rows {
                for c in 0..3 {
                    if let Some(v) = cell(&mut g, errors && r % 7 == 3) {
                        tb.put(r, c, v);
                    }
                }
            }
            let a = tb.area(0, 0, rows - 1, 0);
            let c1 = tb.area(0, 2, rows - 1, 2);
            let arr = |rows, cols, v: &[f64]| {
                Operand::Val(Value::Array(std::sync::Arc::new(xlcalc_core::Array::new(
                    rows,
                    cols,
                    v.iter().map(|&x| Value::Number(x)).collect(),
                ))))
            };
            let args: Vec<Vec<Operand>> = vec![
                vec![a.clone()],
                vec![tb.area(0, 0, rows - 1, 2)],
                vec![a.clone(), c1],
                vec![
                    tb.area(0, 1, rows - 1, 1),
                    num(1.0),
                    Operand::Val(Value::from("2")),
                    Operand::Val(Value::Bool(true)),
                ],
                vec![arr(2, 2, &[1.0, 2.0, 3.0, 4.0]), a.clone()],
                vec![Operand::Val(Value::from("x")), a.clone()],
                vec![a.clone(), Operand::Missing, num(3.0)],
                vec![tb.area(25, 25, 33, 25)],
                vec![arr(1, 3, &[0.1, 0.2, -0.3])],
                vec![num(0.1), num(0.2), num(-0.3)],
                vec![Operand::err(XlError::NA), num(1.0)],
                vec![tb.area(rows, 3, rows, 3)],
            ];
            let book = tb.0.book();
            let mut ctx = EvalCtx::new(book, tb.host());
            for (i, ops) in args.iter().enumerate() {
                for (name, p, is_max) in [
                    ("MIN", SUM_POLICY, false),
                    ("MAX", SUM_POLICY, true),
                    ("MINA", A_POLICY, false),
                    ("MAXA", A_POLICY, true),
                ] {
                    let new = stream_extreme(&mut ctx, ops, p, is_max);
                    let old = agg(&mut ctx, ops, p, if is_max { max } else { min });
                    assert_eq!(
                        format!("{new:?}"),
                        format!("{old:?}"),
                        "seed {seed} {name} {i}"
                    );
                }
                for (name, p) in [("AVERAGE", SUM_POLICY), ("AVERAGEA", AVGA_POLICY)] {
                    let new = stream_average(&mut ctx, ops, p);
                    let old = agg(&mut ctx, ops, p, average);
                    assert_eq!(
                        format!("{new:?}"),
                        format!("{old:?}"),
                        "seed {seed} {name} {i}"
                    );
                }
            }
        }
    }
}
