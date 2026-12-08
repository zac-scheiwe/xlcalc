use super::atp::{self, Arg};
use super::days;
use crate::args::{boolean, num, opt_num, val, R};
use crate::host::Host;
use crate::mathk::{round_decimal, RoundMode};
use xlcalc_core::number::sfix;
use xlcalc_core::x87;
use xlcalc_core::xmath;
use xlcalc_core::{Value, XlError};

fn finite(x: f64) -> R<f64> {
    if x.is_finite() {
        Ok(x)
    } else {
        Err(XlError::NUM)
    }
}

pub fn sln(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let (cost, salvage, life) = (num(ctx, &a[0])?, num(ctx, &a[1])?, num(ctx, &a[2])?);
        if life == 0.0 {
            return Err(XlError::DIV0);
        }

        finite(x87::div(x87::sub(cost, salvage), life)).map(Value::num)
    })())
}

pub fn syd(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let (cost, salvage, life, per) = (
            num(ctx, &a[0])?,
            num(ctx, &a[1])?,
            num(ctx, &a[2])?,
            num(ctx, &a[3])?,
        );
        if salvage < 0.0 || life <= 0.0 || per <= 0.0 || per > life {
            return Err(XlError::NUM);
        }

        let l1 = x87::add(life, 1.0);

        let store = |x: f64| if x.is_finite() { x } else { 0.0 };
        let num = x87::mul(x87::sub(cost, salvage), x87::sub(l1, per));
        let den = x87::div(store(x87::mul(life, l1)), 2.0);
        if den == 0.0 {
            return Err(XlError::DIV0);
        }
        finite(x87::div(num, den)).map(Value::num)
    })())
}

fn ddb_core(cost: f64, salvage: f64, life: f64, period: f64, factor: f64) -> f64 {
    use xlcalc_core::x87::{div, mul, sub};

    let rate = if life == 0.0 { 0.0 } else { div(factor, life) };
    let book = if rate >= 1.0 {
        if period <= 1.0 {
            cost
        } else {
            0.0
        }
    } else {
        mul(
            cost,
            xlcalc_core::xmath::pow(sub(1.0, rate), sub(period, 1.0).max(0.0)),
        )
    };
    let d = mul(book, rate);
    let left = sub(book, salvage);
    let d = if sub(left, d) < 0.0 { left } else { d };
    if d < 0.0 {
        0.0
    } else {
        d
    }
}

pub fn ddb(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let (cost, salvage, life, period) = (
            num(ctx, &a[0])?,
            num(ctx, &a[1])?,
            num(ctx, &a[2])?,
            num(ctx, &a[3])?,
        );
        let factor = opt_num(ctx, a, 4, 2.0)?;
        if cost < 0.0
            || salvage < 0.0
            || life <= 0.0
            || period <= 0.0
            || period > life
            || factor <= 0.0
        {
            return Err(XlError::NUM);
        }
        finite(ddb_core(cost, salvage, life, period, factor)).map(Value::num)
    })())
}

pub fn db(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let (cost, salvage, life, period) = (
            num(ctx, &a[0])?,
            num(ctx, &a[1])?,
            num(ctx, &a[2])?,
            num(ctx, &a[3])?,
        );

        let month = sfix(opt_num(ctx, a, 4, 12.0)?) as f64;
        if cost < 0.0
            || salvage < 0.0
            || life <= 0.0
            || period <= 0.0
            || !(1.0..=12.0).contains(&month)
        {
            return Err(XlError::NUM);
        }

        let fixp = |x: f64| -> i32 {
            let t = x.abs().trunc();
            (if t < 4294967296.0 { t as u32 } else { u32::MAX }) as i32
        };
        let (life_i, period_i) = (fixp(life), fixp(period));
        let partial = period_i > life_i;
        if partial && (month == 12.0 || period_i > life_i.wrapping_add(1)) {
            return Err(XlError::NUM);
        }
        let pf = (period_i as f64).max(1.0);
        if cost == 0.0 {
            return Ok(Value::Number(0.0));
        }

        use xlcalc_core::x87::{div, mul, sub};
        let rate = sub(
            1.0,
            xlcalc_core::xmath::pow(div(salvage, cost), div(1.0, life)),
        );
        let rate = round_decimal(rate, 3, RoundMode::HalfAway);
        let first = mul(div(month, 12.0), mul(cost, rate));

        if pf == 1.0 && !partial {
            return finite(first).map(Value::num);
        }
        let mut book = sub(cost, first);
        let mut d = 0.0;
        let imax = (life_i as f64).min(pf) as i64;
        for _ in 2..=imax {
            d = mul(book, rate);
            book = sub(book, d);
        }
        if partial {
            d = mul(mul(rate, div(book, 12.0)), 12.0 - month);
        }
        finite(d).map(Value::num)
    })())
}

fn vdb_switch(cost: f64, salvage: f64, life: f64, start: f64, end: f64, factor: f64) -> R<f64> {
    let f = std::cell::RefCell::new(xlcalc_core::x87::MathFlag::default());
    let add = |a: f64, b: f64| f.borrow_mut().add(a, b);
    let sub = |a: f64, b: f64| f.borrow_mut().add(a, -b);
    let mul = |a: f64, b: f64| f.borrow_mut().mul(a, b);
    let div = |a: f64, b: f64| f.borrow_mut().div(a, b);
    let done = |v: f64| f.borrow().result(v);
    let rate = div(factor, life);
    let whole = start.floor();
    let raw1 = ddb_core(cost, salvage, life, 1.0, factor);
    let sln1 = div(sub(cost, salvage), life);
    if sub(sln1, raw1) > 0.0 {
        let v = mul(sln1, sub(end, start));
        return done(v);
    }
    let phase = sub(start, whole);
    let mut book = sub(cost, mul(phase, raw1));
    let mut life_rem = sub(life, phase);

    let period = |book: f64, life_rem: f64| {
        let raw = mul(book, rate);
        let left = sub(book, salvage);
        if sub(left, raw) < 0.0 {
            (left, raw, None)
        } else {
            (raw, raw, Some(div(left, life_rem)))
        }
    };
    let switch = |s: Option<f64>, raw: f64| s.is_some_and(|s| sub(s, raw) > 0.0);
    let mut k = 0.0;
    while k < whole {
        let (d, raw, s) = period(book, life_rem);
        if switch(s, raw) {
            let v = mul(s.unwrap(), sub(end, start));
            return done(v);
        }
        book = sub(book, d);
        life_rem = sub(life_rem, 1.0);
        k += 1.0;
    }
    let mut total = 0.0;
    let mut cur = start;
    loop {
        let (d, raw, s) = period(book, life_rem);
        if switch(s, raw) {
            let v = add(total, mul(s.unwrap(), sub(end, cur)));
            return done(v);
        }
        let rem = sub(end, cur);
        if sub(rem, 1.0) > 0.0 {
            total = add(total, d);
            book = sub(book, d);
            cur = add(cur, 1.0);
            life_rem = sub(life_rem, 1.0);
        } else {
            let v = add(total, mul(d, rem));
            return done(v);
        }
    }
}

pub fn vdb(ctx: &mut dyn Host, a: &[Value]) -> Value {
    val((|| {
        let (cost, salvage, life, start, end) = (
            num(ctx, &a[0])?,
            num(ctx, &a[1])?,
            num(ctx, &a[2])?,
            num(ctx, &a[3])?,
            num(ctx, &a[4])?,
        );
        let factor = opt_num(ctx, a, 5, 2.0)?;
        let no_switch = match a.get(6) {
            None => false,
            Some(v) => boolean(v)?,
        };
        if start < 0.0
            || end < start
            || end > life
            || cost < 0.0
            || salvage < 0.0
            || factor < 0.0
            || life < 0.0
        {
            return Err(XlError::NUM);
        }
        let int_start = start.floor();
        let int_end = end.ceil();
        let mut result = 0.0;
        if no_switch {
            if life == 0.0 {
                return Err(XlError::DIV0);
            }

            use xlcalc_core::x87::{add, mul, sub};
            let mut i = int_start + 1.0;
            while i <= int_end {
                let term = ddb_core(cost, salvage, life, i, factor);
                if i == int_start + 1.0 {
                    result = add(result, mul(term, sub(sub(i, 1.0), start)));
                }
                result = if i == int_end {
                    add(result, mul(term, add(1.0, sub(end, int_end))))
                } else {
                    add(result, term)
                };
                i += 1.0;
            }
        } else {
            result = vdb_switch(cost, salvage, life, start, end, factor)?;
        }
        finite(result).map(Value::num)
    })())
}

struct Amor {
    cost: f64,
    purchased: i64,
    first: i64,
    salvage: f64,
    period: f64,
    period_raw: f64,
    rate: f64,
    basis: i32,
}

fn amor_args(ctx: &dyn Host, a: &[Arg]) -> R<Amor> {
    let cost = atp::req(ctx, a, 0)?;
    let purchased = atp::date(ctx, a, 1)?;
    let first = atp::date(ctx, a, 2)?;
    let salvage = atp::req(ctx, a, 3)?;
    let period = atp::req(ctx, a, 4)?;
    let rate = atp::req(ctx, a, 5)?;

    if cost <= 0.0
        || salvage < 0.0
        || salvage > cost
        || period < 0.0
        || rate <= 0.0
        || purchased > first
    {
        return Err(XlError::NUM);
    }
    let basis = atp::basis(ctx, a, 6)?;
    if basis == 2 {
        return Err(XlError::NUM);
    }
    Ok(Amor {
        cost,
        purchased,
        first,
        salvage,
        period: period.trunc(),
        period_raw: period,
        rate,
        basis,
    })
}

fn round0(x: f64) -> f64 {
    round_decimal(x, 0, RoundMode::HalfAway)
}

fn amor_yearfrac(sys: xlcalc_core::datetime::DateSystem, p: i64, f: i64, basis: i32) -> R<f64> {
    if p == f {
        return Ok(1.0);
    }
    if basis != 1 && basis != 3 {
        return Ok(x87::div(
            days::count_days(sys, p, f, basis, false, true) as f64,
            360.0,
        ));
    }
    let not_leap_day = |serial: i64| {
        let t = days::ymd(sys, serial);
        if t.m == 2 && t.d == 29 {
            serial - 1
        } else {
            serial
        }
    };
    let n = (not_leap_day(f) - not_leap_day(p)) as f64;
    let diy = if basis == 3 || !days::is_leap(days::ymd(sys, p).y) {
        365.0
    } else {
        366.0
    };
    Ok(x87::div(n, diy))
}

pub fn amordegrc(ctx: &mut dyn Host, a: &[Arg]) -> Value {
    atp::out((|| {
        let m = amor_args(ctx, a)?;
        let sys = atp::date_system(ctx);
        let life = x87::div(1.0, m.rate);
        if life <= 2.0 {
            return Err(XlError::NUM);
        }
        let coef = if life > 6.0 {
            2.5
        } else if life > 4.0 {
            2.0
        } else {
            1.5
        };

        if m.cost == m.salvage || m.period_raw > life.ceil() {
            return Ok(0.0);
        }
        let rate = x87::mul(m.rate, coef);
        let yf = amor_yearfrac(sys, m.purchased, m.first, m.basis)?;

        let mut n = life.ceil();
        if m.purchased == m.first {
            n -= 1.0;
        }
        let halves = n - 2.0 >= 1.0;
        let d0 = x87::mul(x87::mul(yf, rate), m.cost);

        let d0 = round0(round0(d0).min(x87::sub(m.cost, m.salvage)));
        if m.period == 0.0 {
            return Ok(d0);
        }
        let mut book = x87::sub(m.cost, d0);
        let mut half = 0.0;
        let mut d = 0.0;
        let mut k = 1.0;
        while k <= m.period {
            d = if book < m.salvage {
                0.0
            } else if halves && k == n - 2.0 {
                half = x87::mul(book, 0.5);
                half
            } else if halves && k == n - 1.0 {
                half
            } else if halves && k >= n {
                0.0
            } else {
                x87::mul(rate, book)
            };
            book = x87::sub(book, d);
            if d == 0.0 {
                break;
            }
            k += 1.0;
        }
        Ok(round0(d))
    })())
}

pub fn amorlinc(ctx: &mut dyn Host, a: &[Arg]) -> Value {
    atp::out((|| {
        let m = amor_args(ctx, a)?;

        let m = Amor {
            period: if m.period_raw > 0.0 && m.period_raw < 1.0 {
                1.0
            } else {
                m.period_raw.trunc()
            },
            ..m
        };
        let sys = atp::date_system(ctx);

        let one = x87::mul(m.cost, m.rate);
        let delta = x87::sub(m.cost, m.salvage);
        let yf = amor_yearfrac(sys, m.purchased, m.first, m.basis)?;
        let r0 = x87::mul(x87::mul(yf, m.rate), m.cost);
        if m.period == 0.0 {
            return Ok(r0.min(delta));
        }

        if m.period > x87::div(1.0, m.rate).ceil() {
            return Ok(0.0);
        }
        let rem = x87::sub(delta, r0.min(delta));
        let r = amorlinc_steps(rem, one, m.period);
        Ok(if r > 0.0 { r } else { 0.0 })
    })())
}

fn amorlinc_steps(mut rem: f64, mut one: f64, period: f64) -> f64 {
    let mut done = 0.0;
    while done < period {
        if one > rem {
            one = rem;
        }
        let left = period - done;
        let jump = if rem >= f64::MIN_POSITIVE && one >= 0.0 {
            amorlinc_jump(rem, one, left)
        } else {
            None
        };
        match jump {
            Some((new_rem, n)) => {
                rem = new_rem;
                done += n;
            }
            None => {
                rem = x87::sub(rem, one);
                if rem < 0.0 {
                    rem = 0.0;
                }
                done += 1.0;
            }
        }
    }
    one
}

fn amorlinc_jump(rem: f64, one: f64, left: f64) -> Option<(f64, f64)> {
    let e = ((rem.to_bits() >> 52) & 0x7ff) as i32 - 1023;
    let up = |x: f64, k: i32| x * 2f64.powi(k / 2) * 2f64.powi(k - k / 2);
    let m = up(rem, 52 - e);
    let t = up(one, 52 - e);
    let frac = t - t.floor();
    if (frac - 0.5).abs() < 1.0 / 512.0 || t >= 4503599627370496.0 {
        return None;
    }
    let q = t.round();
    if q == 0.0 {
        return Some((rem, left));
    }
    let floor = 4503599627370496.0;
    let n = ((m - floor) / q)
        .floor()
        .min(((m - t) / q).floor())
        .min(left);
    if n < 1.0 {
        return None;
    }
    Some((up(m - n * q, e - 52), n))
}

fn dollar(ctx: &mut dyn Host, a: &[Arg], to_decimal: bool) -> Value {
    atp::out((|| {
        let x = atp::req(ctx, a, 0)?;

        let frac = atp::req(ctx, a, 1)?.floor();
        if frac < 0.0 {
            return Err(XlError::NUM);
        }
        if frac == 0.0 {
            return Err(XlError::DIV0);
        }
        let sign = if x < 0.0 { -1.0 } else { 1.0 };
        let ax = x.abs();
        let int = ax.trunc();

        let f = x87::sub(ax, int);
        let scale = xmath::pow(10.0, x87::log10(frac).ceil());
        let r = if to_decimal {
            x87::div(x87::mul(f, scale), frac)
        } else {
            x87::div(x87::mul(f, frac), scale)
        };
        finite(sign * x87::add(int, r))
    })())
}

pub fn dollarde(ctx: &mut dyn Host, a: &[Arg]) -> Value {
    dollar(ctx, a, true)
}

pub fn dollarfr(ctx: &mut dyn Host, a: &[Arg]) -> Value {
    dollar(ctx, a, false)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn naive(mut rem: f64, mut one: f64, period: u32) -> f64 {
        for _ in 0..period {
            if one > rem {
                one = rem;
            }
            rem = x87::sub(rem, one);
            if rem < 0.0 {
                rem = 0.0;
            }
        }
        one
    }

    #[test]
    fn amorlinc_jump_matches_stepwise_loop() {
        let cases = [
            (900.0, 1e-3, 700_000),
            (900.0 - 1e-6, 1.0000000000000002e-6, 900_000),
            (1234.5678, 0.0123, 100_000),
            (1234.5678, 0.0123, 100_300),
            (50.0, 7.0, 20),
            (1e-3, 1e-9, 1_000_000),
            (1.0, 0.1, 15),
            (3.0, 0.5, 9),
            (900.0, 1e-17, 100_000),
        ];
        for (rem, one, period) in cases {
            let got = amorlinc_steps(rem, one, f64::from(period));
            let want = naive(rem, one, period);
            assert_eq!(got.to_bits(), want.to_bits(), "{rem} {one} {period}");
        }
    }

    #[test]
    fn amorlinc_huge_counts_finish_at_once() {
        let start = std::time::Instant::now();
        assert_eq!(amorlinc_steps(900.0, 1e-12, 1e9), 1e-12);
        assert_eq!(amorlinc_steps(900.0, 1e-9, 1e9), 1e-9);
        assert_eq!(amorlinc_steps(900.0, 0.0, 1e300), 0.0);
        assert!(start.elapsed().as_secs() < 5);
    }
}
