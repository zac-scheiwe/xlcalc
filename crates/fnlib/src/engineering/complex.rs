use super::atp::{self, R};
use super::TRIG_LIMIT;
use crate::args::val;
use crate::coerce::parse_number_text;
use crate::host::Host;
use crate::types::Operand;
use xlcalc_core::x87::MathFlag;
use xlcalc_core::{Value, XlError};

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct C {
    pub re: f64,
    pub im: f64,
}

impl C {
    pub const fn new(re: f64, im: f64) -> C {
        C { re, im }
    }

    fn is_zero(self) -> bool {
        self.re == 0.0 && self.im == 0.0
    }

    fn finite(self) -> bool {
        self.re.is_finite() && self.im.is_finite()
    }

    pub fn mul(self, o: C) -> C {
        use xlcalc_core::x87::{add, mul, sub};
        C::new(
            sub(mul(self.re, o.re), mul(self.im, o.im)),
            add(mul(self.re, o.im), mul(self.im, o.re)),
        )
    }

    pub fn div(self, o: C) -> C {
        use xlcalc_core::x87::{add, div, mul, sub};
        let (a, b, c, d) = (self.re, self.im, o.re, o.im);
        let by_c = c.abs() >= d.abs();
        let (r, den) = if by_c {
            let r = div(d, c);
            (r, add(c, mul(d, r)))
        } else {
            let r = div(c, d);
            (r, add(mul(c, r), d))
        };
        if !den.is_finite() {
            return C::new(f64::INFINITY, f64::INFINITY);
        }
        if by_c {
            C::new(div(add(a, mul(b, r)), den), div(sub(b, mul(a, r)), den))
        } else {
            C::new(div(add(mul(a, r), b), den), div(sub(mul(b, r), a), den))
        }
    }

    pub fn abs(self) -> f64 {
        use xlcalc_core::x87::{add, div, mul, sqrt};
        let (a, b) = (self.re.abs(), self.im.abs());
        let (big, small) = if a >= b { (a, b) } else { (b, a) };
        if big == 0.0 {
            return 0.0;
        }
        let r = div(small, big);
        mul(sqrt(add(mul(r, r), 1.0)), big)
    }

    pub fn modulus(self) -> f64 {
        use xlcalc_core::x87::{add, mul, sqrt};
        sqrt(add(mul(self.re, self.re), mul(self.im, self.im)))
    }

    pub fn arg(self) -> Option<f64> {
        use std::f64::consts::{FRAC_PI_2, PI};
        use xlcalc_core::x87::{add, atan, div, sub};
        let (y, x) = (self.im, self.re);
        if x == 0.0 {
            return Some(if y < 0.0 { -FRAC_PI_2 } else { FRAC_PI_2 });
        }
        let q = div(y, x);
        if !q.is_finite() {
            return None;
        }
        let t = atan(q);
        Some(if x > 0.0 {
            t + 0.0
        } else if y < 0.0 {
            sub(t, PI)
        } else {
            add(t, PI)
        })
    }
}

pub type Suffix = Option<char>;

fn digits15(x: f64) -> (String, i32) {
    let s = format!("{:.14e}", x.abs());
    let (mant, exp) = s.split_once('e').unwrap();
    let exp: i32 = exp.parse().unwrap();
    let mut digits: String = mant.chars().filter(|c| c.is_ascii_digit()).collect();
    while digits.len() > 1 && digits.ends_with('0') {
        digits.pop();
    }
    (digits, exp)
}

pub fn fmt_part(x: f64) -> String {
    xlcalc_core::number::format_literal(xlcalc_core::number::round15(x))
}

pub fn format(z: C, suffix: Suffix) -> R<String> {
    if !z.finite() {
        return Err(XlError::NUM);
    }
    let sfx = suffix.unwrap_or('i');
    let re = xlcalc_core::number::normalize(z.re);
    let im = xlcalc_core::number::normalize(z.im);

    let too_big = |v: f64| {
        v != 0.0 && {
            let (d, e) = digits15(v.abs());
            e > 308 || e == 308 && format!("{d:0<15}").as_str() > "179769313486231"
        }
    };
    if too_big(re) || too_big(im) {
        return Err(XlError::NUM);
    }
    let imag = |v: f64| -> String {
        let a = if v.abs() == 1.0 {
            String::new()
        } else {
            fmt_part(v.abs())
        };
        format!("{}{}{}", if v < 0.0 { "-" } else { "" }, a, sfx)
    };
    Ok(if im == 0.0 {
        fmt_part(re)
    } else if re == 0.0 {
        imag(im)
    } else {
        let i = imag(im);
        if im > 0.0 {
            format!("{}+{}", fmt_part(re), i)
        } else {
            format!("{}{}", fmt_part(re), i)
        }
    })
}

fn plain(ctx: &dyn Host, s: &str) -> Option<f64> {
    use crate::coerce::NumberKind;
    let p = parse_number_text(s, ctx.parse_env())?;
    if matches!(p.kind, NumberKind::Date | NumberKind::DateTime)
        && (s.contains('-') || (!s.contains('/') && !s.chars().any(|c| c.is_alphabetic())))
    {
        return None;
    }
    Some(p.value)
}

pub fn parse_text(ctx: &dyn Host, s: &str) -> Option<(C, Suffix)> {
    if let Some(v) = plain(ctx, s) {
        return Some((C::new(v, 0.0), None));
    }
    let t = s.trim_matches(' ');
    let sfx = t.chars().last()?;
    if sfx != 'i' && sfx != 'j' {
        return None;
    }
    let body = &t[..t.len() - 1];
    let b = body.as_bytes();
    let split =
        (1..b.len()).find(|&i| (b[i] == b'+' || b[i] == b'-') && !matches!(b[i - 1], b'e' | b'E'));
    let coef = |s: &str| -> Option<f64> {
        let s = s.trim_matches(' ');
        match s {
            "" | "+" => Some(1.0),
            "-" => Some(-1.0),
            _ => plain(ctx, s),
        }
    };
    let z = match split {
        None => C::new(0.0, coef(body)?),
        Some(i) => {
            let re = plain(ctx, body[..i].trim_matches(' '))?;
            let rest = body[i + 1..].trim_matches(' ');
            let c = if rest.is_empty() {
                1.0
            } else {
                plain(ctx, rest)?
            };
            C::new(re, if b[i] == b'-' { -c } else { c })
        }
    };
    Some((z, Some(sfx)))
}

pub fn parse(ctx: &dyn Host, v: &Value) -> R<(C, Suffix)> {
    match v {
        Value::Number(n) => Ok((C::new(*n, 0.0), None)),
        Value::Blank => Ok((C::new(0.0, 0.0), None)),
        Value::Text(s) => parse_text(ctx, s).ok_or(XlError::NUM),
        Value::Error(e) => Err(*e),
        _ => Err(XlError::VALUE),
    }
}

fn req(ctx: &dyn Host, a: &[Option<Value>], i: usize) -> R<(C, Suffix)> {
    match a.get(i) {
        Some(Some(v)) => parse(ctx, v),
        _ => Err(XlError::NA),
    }
}

fn join(a: Suffix, b: Suffix, mixed: XlError) -> R<Suffix> {
    match (a, b) {
        (Some(x), Some(y)) if x != y => Err(mixed),
        (Some(x), _) | (_, Some(x)) => Ok(Some(x)),
        _ => Ok(None),
    }
}

pub fn complex_fn(ctx: &mut dyn Host, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val((|| {
            let re = atp::req_num(ctx, a, 0);
            let im = atp::req_num(ctx, a, 1);
            let sfx = (|| {
                Ok(match a.get(2) {
                    Some(Some(Value::Text(s))) => match &**s {
                        "" | "i" => 'i',
                        "j" => 'j',
                        _ => return Err(XlError::VALUE),
                    },
                    Some(Some(Value::Blank)) | Some(None) | None => 'i',
                    Some(Some(Value::Error(e))) => return Err(*e),
                    Some(Some(_)) => return Err(XlError::VALUE),
                })
            })();

            let sfx: char = sfx?;
            let (re, im) = (re?, im?);
            Ok(Value::from(format(C::new(re, im), Some(sfx))?))
        })())
    })
}

pub fn to_number(ctx: &mut dyn Host, ops: &[Operand], f: fn(C) -> R<f64>) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val(req(ctx, a, 0).and_then(|(z, _)| f(z)).map(Value::num))
    })
}

pub fn unary(ctx: &mut dyn Host, ops: &[Operand], f: fn(C) -> R<C>) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val((|| {
            let (z, sfx) = req(ctx, a, 0)?;
            Ok(Value::from(format(f(z)?, sfx)?))
        })())
    })
}

pub fn imargument(z: C) -> R<f64> {
    if z.is_zero() {
        return Err(XlError::DIV0);
    }

    z.arg().ok_or(XlError::DIV0)
}

pub fn imsub(ctx: &mut dyn Host, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val((|| {
            let (x, sx) = req(ctx, a, 0)?;
            let (y, sy) = req(ctx, a, 1)?;
            let s = join(sx, sy, XlError::NUM)?;

            let part = |a: f64, b: f64| {
                let v = xlcalc_core::x87::sub(a, b);
                if v.is_finite() {
                    v
                } else {
                    0.0
                }
            };
            Ok(Value::from(format(
                C::new(part(x.re, y.re), part(x.im, y.im)),
                s,
            )?))
        })())
    })
}

pub fn imdiv(ctx: &mut dyn Host, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val((|| {
            let (x, sx) = req(ctx, a, 0)?;
            let (y, sy) = req(ctx, a, 1)?;
            let s = join(sx, sy, XlError::NUM)?;
            if y.is_zero() {
                return Err(XlError::NUM);
            }
            Ok(Value::from(format(x.div(y), s)?))
        })())
    })
}

pub fn impower(ctx: &mut dyn Host, ops: &[Operand]) -> Operand {
    atp::call(ctx, ops, "a", |ctx, a, _| {
        val((|| {
            let (z, sfx) = req(ctx, a, 0)?;
            let n = atp::req_num(ctx, a, 1)?;
            Ok(Value::from(format(power(z, n)?, sfx)?))
        })())
    })
}

pub fn power(z: C, n: f64) -> R<C> {
    if z.is_zero() {
        return if n > 0.0 {
            Ok(C::new(0.0, 0.0))
        } else {
            Err(XlError::NUM)
        };
    }

    if z.im == 0.0 && z.re > 0.0 {
        let r = xlcalc_core::xmath::pow(z.re, n);
        if !r.is_finite() {
            return Err(XlError::NUM);
        }
        return Ok(C::new(r, 0.0));
    }
    let m = if z.re == 0.0 {
        z.im.abs()
    } else {
        let sq = xlcalc_core::x87::add(
            xlcalc_core::x87::mul(z.re, z.re),
            xlcalc_core::x87::mul(z.im, z.im),
        );
        if !sq.is_finite() {
            return Err(XlError::NUM);
        }
        xlcalc_core::x87::sqrt(sq)
    };
    if m == 0.0 {
        return if n > 0.0 {
            Ok(C::new(0.0, 0.0))
        } else {
            Err(XlError::NUM)
        };
    }
    let r = xlcalc_core::xmath::pow(m, n);
    let t = xlcalc_core::x87::mul(n, z.arg().ok_or(XlError::NUM)?);
    let re = xlcalc_core::x87::mul(clamped_trig(t, xlcalc_core::x87::cos), r);
    let im = xlcalc_core::x87::mul(clamped_trig(t, xlcalc_core::x87::sin), r);
    if !re.is_finite() || !im.is_finite() {
        return Err(XlError::NUM);
    }
    Ok(C::new(re, im))
}

pub fn fold(ctx: &mut dyn Host, ops: &[Operand], product: bool) -> Operand {
    if ops.first().is_none_or(|o| o.is_missing()) {
        return Operand::err(XlError::NA);
    }
    let r: R<Value> = (|| {
        let mut acc: Option<C> = None;
        let mut sfx: Suffix = None;
        for op in ops {
            atp::visit_list(ctx, op, |ctx, v| {
                let (z, s) = parse(ctx, v)?;
                sfx = join(sfx, s, XlError::VALUE)?;
                acc = Some(match acc {
                    None => z,
                    Some(a) if product => a.mul(z),
                    Some(a) => C::new(
                        xlcalc_core::x87::add(a.re, z.re),
                        xlcalc_core::x87::add(a.im, z.im),
                    ),
                });
                Ok(())
            })?;
        }
        let z = acc.unwrap_or(C::new(0.0, 0.0));
        if !z.finite() {
            return Err(XlError::VALUE);
        }
        Ok(Value::from(format(z, sfx)?))
    })();
    Operand::Val(val(r))
}

fn trig_sin(x: f64) -> R<f64> {
    if x.abs() >= TRIG_LIMIT {
        return Err(XlError::NUM);
    }
    Ok(xlcalc_core::x87::sin(x))
}

fn trig_cos(x: f64) -> R<f64> {
    if x.abs() >= TRIG_LIMIT {
        return Err(XlError::NUM);
    }
    Ok(xlcalc_core::x87::cos(x))
}

fn scale(m: f64, f: f64) -> f64 {
    if m == 0.0 {
        0.0
    } else {
        xlcalc_core::x87::mul(m, f)
    }
}

pub fn imsqrt(z: C) -> R<C> {
    if z.is_zero() {
        return Ok(z);
    }

    use xlcalc_core::x87::{div, mul, sqrt};
    let r = sqrt(z.modulus());
    let t = div(z.arg().unwrap_or(0.0), 2.0);
    Ok(C::new(mul(trig_cos(t)?, r), mul(trig_sin(t)?, r)))
}

fn clamped_trig(t: f64, f: fn(f64) -> f64) -> f64 {
    if t.abs() > 134_217_727.0 {
        f64::MAX
    } else {
        f(t)
    }
}

fn exp_clamped(x: f64) -> f64 {
    if x > 709.7 {
        f64::MAX
    } else if x <= -709.0 {
        0.0
    } else {
        let e = xlcalc_core::x87::exp(x);
        if e.is_finite() {
            e
        } else {
            f64::MAX
        }
    }
}

pub fn imexp(z: C) -> R<C> {
    let e = exp_clamped(z.re);

    if e == 0.0 {
        return Ok(C::new(0.0, 0.0));
    }
    Ok(C::new(
        scale(clamped_trig(z.im, xlcalc_core::x87::cos), e),
        scale(clamped_trig(z.im, xlcalc_core::x87::sin), e),
    ))
}

pub fn imln(z: C) -> R<C> {
    if z.is_zero() {
        return Err(XlError::NUM);
    }

    let m = if z.im == 0.0 {
        z.re.abs()
    } else if z.re == 0.0 {
        z.im.abs()
    } else {
        z.modulus()
    };
    Ok(C::new(
        xlcalc_core::x87::ln(m),
        z.arg().ok_or(XlError::NUM)?,
    ))
}

fn imlog_k(z: C, k: f64) -> R<C> {
    let l = imln(z)?;
    Ok(C::new(
        xlcalc_core::x87::mul(l.re, k),
        xlcalc_core::x87::mul(l.im, k),
    ))
}

pub fn imlog10(z: C) -> R<C> {
    imlog_k(z, std::f64::consts::LOG10_E)
}

pub fn imlog2(z: C) -> R<C> {
    imlog_k(z, f64::from_bits(0x3FF71547652B82FF))
}

fn sin_cos_e(z: C) -> R<(f64, f64, f64, f64)> {
    let s = clamped_trig(z.re, xlcalc_core::x87::sin);
    let c = clamped_trig(z.re, xlcalc_core::x87::cos);

    let e = exp_clamped(z.im);
    if e < f64::MIN_POSITIVE || e >= f64::MAX {
        return Err(XlError::NUM);
    }
    let ie = xlcalc_core::x87::div(1.0, e);
    Ok((
        s,
        c,
        xlcalc_core::x87::add(ie, e),
        xlcalc_core::x87::sub(e, ie),
    ))
}

fn half(t: f64, h: f64) -> f64 {
    if t == 0.0 {
        0.0
    } else {
        xlcalc_core::x87::mul(xlcalc_core::x87::mul(h, t), 0.5)
    }
}

pub fn imsin(z: C) -> R<C> {
    let (s, c, ch2, sh2) = sin_cos_e(z)?;
    Ok(C::new(half(s, ch2), half(c, sh2)))
}

pub fn imcos(z: C) -> R<C> {
    let (s, c, ch2, sh2) = sin_cos_e(z)?;
    Ok(C::new(half(c, ch2), -half(s, sh2)))
}

fn sinh_cosh(z: C, cosh: bool) -> R<C> {
    let (x, y) = (z.re, z.im);
    let mut f = MathFlag::default();
    let num = |_| XlError::NUM;
    if y == 0.0 {
        let v = if cosh {
            cosh2(&mut f, -x)
        } else {
            sinh2n(&mut f, -x)
        };
        let r = f.div(v, 2.0);
        return finish_complex(&f, C::new(r, 0.0));
    }
    let (s, c) = (trig_sin(y).map_err(num)?, trig_cos(y).map_err(num)?);
    if x > 709.0 || x < -708.0 {
        let ax = x.abs();
        let mut big = |t: f64| -> R<f64> {
            let h = f.div(t, 2.0);
            if h <= 0.0 || h.is_nan() {
                return Err(XlError::NUM);
            }
            Ok(f.exp(xlcalc_core::x87::add(xlcalc_core::x87::ln(h), ax)))
        };
        let (mut re, mut im) = (big(c)?, big(s)?);
        if x < 0.0 {
            if cosh {
                im = -im;
            } else {
                re = -re;
            }
        }
        return finish_complex(&f, C::new(re, im));
    }
    let sh = sinh2n(&mut f, -x);
    let ch = cosh2(&mut f, -x);
    let (a, b) = if cosh { (ch, sh) } else { (sh, ch) };
    let c2 = f.div(c, 2.0);
    let re = f.mul(c2, a);
    let s2 = f.div(s, 2.0);
    let im = f.mul(s2, b);
    finish_complex(&f, C::new(re, im))
}

pub fn imsinh(z: C) -> R<C> {
    sinh_cosh(z, false)
}

pub fn imcosh(z: C) -> R<C> {
    sinh_cosh(z, true)
}

fn tan_cot(z: C, cot: bool) -> Option<R<C>> {
    if z.im == 0.0 {
        let t = xlcalc_core::x87::tan(z.re);
        return Some(Ok(C::new(
            if cot {
                xlcalc_core::x87::div(1.0, t)
            } else {
                t
            },
            0.0,
        )));
    }

    use xlcalc_core::x87::{add, div, mul, sub};
    let (s, c) = (trig_sin(z.re).ok()?, trig_cos(z.re).ok()?);
    let b = mul(z.im, 2.0);
    let mut f = MathFlag::default();
    let sh2 = -sinh2n(&mut f, b);
    let ch2 = cosh2(&mut f, b);
    let (t, u) = if cot { (c, s) } else { (s, c) };
    let t4 = mul(4.0, t);
    let d = sub(add(ch2, 2.0), mul(t4, t));
    let im = div(sh2, d);
    let w = C::new(div(mul(t4, u), d), if cot { -im } else { im });
    w.finite().then_some(Ok(w))
}

pub fn imtan(z: C) -> R<C> {
    if hyp_band(z.im) != 0 {
        return Ok(C::new(0.0, 1f64.copysign(z.im)));
    }

    if z.re.abs() < TRIG_LIMIT {
        if let Some(w) = tan_cot(z, false) {
            return w;
        }
    }
    Err(XlError::NUM)
}

fn recip(z: C) -> R<C> {
    if z.re.is_infinite() || z.im.is_infinite() {
        return Ok(C::new(0.0, 0.0));
    }
    if z.is_zero() {
        return Err(XlError::NUM);
    }
    Ok(C::new(1.0, 0.0).div(z))
}

fn sinh2n(f: &mut MathFlag, t: f64) -> f64 {
    let a = t.abs();
    if a > 20.0 {
        let e = f.exp(a);
        return if t > 0.0 { -e } else { e };
    }
    if a > 0.01 {
        let e = f.exp(t);
        let ie = f.div(1.0, e);
        return f.sub(ie, e);
    }
    let u = -t;
    let u2 = f.mul(u, 2.0);
    let uu = f.mul(u, u);
    let a3 = f.mul(uu, u);
    let a3 = f.div(a3, 3.0);
    let s = f.add(a3, u2);
    let a5 = f.mul(a3, uu);
    let a5 = f.div(a5, 20.0);
    f.add(a5, s)
}

fn cosh2(f: &mut MathFlag, t: f64) -> f64 {
    let a = t.abs();
    if a > 20.0 {
        return f.exp(a);
    }
    if a > 1e-4 {
        let e = f.exp(t);
        let ie = f.div(1.0, e);
        return f.add(ie, e);
    }
    let tt = f.mul(t, t);
    let s = f.add(tt, 2.0);
    let a4 = f.mul(tt, tt);
    let a4 = f.div(a4, 12.0);
    f.add(a4, s)
}

fn hyp_band(v: f64) -> u8 {
    if (-354.0..=354.5).contains(&v) {
        0
    } else if (-708.0..=709.0).contains(&v) {
        1
    } else {
        2
    }
}

fn finish_complex(f: &MathFlag, w: C) -> R<C> {
    if f.0 != 0 {
        Err(XlError::NUM)
    } else {
        Ok(C::new(w.re + 0.0, w.im + 0.0))
    }
}

fn sec_csc(z: C, csc: bool) -> R<C> {
    let (x, y) = (z.re, z.im);
    let mut f = MathFlag::default();
    let num = |_| XlError::NUM;
    if y == 0.0 {
        let t = if csc { trig_sin(x) } else { trig_cos(x) }.map_err(num)?;
        let r = f.div(1.0, t);
        return finish_complex(&f, C::new(r, 0.0));
    }
    let band = hyp_band(y);
    if band == 2 {
        return Ok(C::new(0.0, 0.0));
    }
    let (s, c) = (trig_sin(x).map_err(num)?, trig_cos(x).map_err(num)?);

    let (m1, m2) = if csc {
        (f.mul(s, 2.0), f.mul(c, 2.0))
    } else {
        (f.mul(c, 2.0), f.mul(s, -2.0))
    };
    let sh = sinh2n(&mut f, y);
    let ch = cosh2(&mut f, y);
    if band == 1 {
        let w = C::new(f.div(m1, ch), f.div(m2, sh));
        return finish_complex(&f, w);
    }
    let y2 = f.mul(y, 2.0);
    let ch2 = cosh2(&mut f, y2);
    let ch2 = f.sub(ch2, 2.0);
    let sq = f.mul(m1, m1);
    let d = f.add(sq, ch2);
    let re = f.div(ch, d);
    let re = f.mul(re, m1);
    let im = f.div(sh, d);
    let im = f.mul(im, m2);
    finish_complex(&f, C::new(re, im))
}

pub fn imsec(z: C) -> R<C> {
    sec_csc(z, false)
}

pub fn imcsc(z: C) -> R<C> {
    sec_csc(z, true)
}

pub fn imcot(z: C) -> R<C> {
    if hyp_band(z.im) != 0 {
        return Ok(C::new(0.0, -1f64.copysign(z.im)));
    }

    if z.im == 0.0 && z.re.abs() >= TRIG_LIMIT {
        return Ok(C::new(0.0, 0.0));
    }
    if z.re.abs() < TRIG_LIMIT {
        match tan_cot(z, true) {
            Some(Ok(w)) if w.finite() => return Ok(w),

            None => return Err(XlError::NUM),
            _ => {}
        }
    }
    recip(imtan(z)?)
}

fn sech_csch(z: C, csch: bool) -> R<C> {
    let (x, y) = (z.re, z.im);
    let mut f = MathFlag::default();
    let num = |_| XlError::NUM;
    if y == 0.0 {
        let h = if csch {
            sinh2n(&mut f, -x)
        } else {
            cosh2(&mut f, -x)
        };
        if f.0 != 0 {
            return Ok(C::new(0.0, 0.0));
        }
        let r = f.div(2.0, h);
        return finish_complex(&f, C::new(r, 0.0));
    }
    match hyp_band(x) {
        2 => Ok(C::new(0.0, 0.0)),
        1 => {
            let sh = sinh2n(&mut f, x);
            let ch = cosh2(&mut f, x);
            let c2 = f.mul(trig_cos(y).map_err(num)?, 2.0);
            let re = f.div(c2, if csch { sh } else { ch });
            let s2 = f.mul(trig_sin(y).map_err(num)?, 2.0);
            let im = f.div(s2, if csch { ch } else { sh });
            finish_complex(&f, C::new(re, im))
        }
        _ => {
            let sh = sinh2n(&mut f, -x);
            let ch = cosh2(&mut f, -x);
            let c2 = f.mul(trig_cos(y).map_err(num)?, 2.0);
            let (re_n, im_n, d);
            if csch {
                re_n = f.mul(c2, sh);
                let s2 = f.mul(trig_sin(y).map_err(num)?, -2.0);
                im_n = f.mul(s2, ch);
                let ss = f.mul(s2, s2);
                let a = f.mul(sh, sh);
                d = f.add(a, ss);
            } else {
                re_n = f.mul(c2, ch);
                let cc = f.mul(c2, c2);
                let s2 = f.mul(trig_sin(y).map_err(num)?, -2.0);
                im_n = f.mul(s2, sh);
                let a = f.mul(sh, sh);
                d = f.add(a, cc);
            }
            let w = C::new(f.div(re_n, d), f.div(im_n, d));
            finish_complex(&f, w)
        }
    }
}

pub fn imsech(z: C) -> R<C> {
    sech_csch(z, false)
}

pub fn imcsch(z: C) -> R<C> {
    sech_csch(z, true)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn argument_and_division_overflow() {
        let z = C::new(1e-300, 1e100);
        assert_eq!(z.arg(), None);
        assert_eq!(imargument(z), Err(XlError::DIV0));
        assert_eq!(imln(z), Err(XlError::NUM));
        assert_eq!(power(z, 2.0), Err(XlError::NUM));
        assert_eq!(imsqrt(z).unwrap().im, 0.0);
        assert!(!C::new(1.0, 0.0).div(C::new(1e308, 1e308)).finite());
        assert!(!imsin(C::new(134_217_727.5, 0.0)).unwrap().finite());
        assert!(imsin(C::new(134_217_727.0, 0.0)).unwrap().finite());

        assert_eq!(fmt_part(1_125_899_906_842_625.0), "1125899906842630");
    }

    #[test]
    fn formatting() {
        assert_eq!(fmt_part(1e20), "100000000000000000000");
        assert_eq!(fmt_part(1e21), "1E+21");
        assert_eq!(fmt_part(1e-19), "0.0000000000000000001");
        assert_eq!(fmt_part(1.2e-19), "1.2E-19");
        assert_eq!(fmt_part(1.23456789012345e-6), "1.23456789012345E-06");
        assert_eq!(fmt_part(1.0 / 3.0), "0.333333333333333");
        assert_eq!(format(C::new(0.0, -1.0), None).unwrap(), "-i");
        assert_eq!(format(C::new(1.5, -2.25), Some('j')).unwrap(), "1.5-2.25j");
        assert_eq!(format(C::new(0.0, 0.0), None).unwrap(), "0");
    }
}
