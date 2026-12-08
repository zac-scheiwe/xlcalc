use crate::dd::DD;

const NATIVE: bool = cfg!(all(target_arch = "x86_64", not(feature = "x87-emulate")));

const TRIG_MAX: f64 = 134217728.0;

#[cfg(target_arch = "x86_64")]
#[path = "x87/native.rs"]
mod native;

#[cfg(not(target_arch = "x86_64"))]
mod native {
    pub fn none(_: f64) -> f64 {
        unreachable!("the x87 instructions need x86_64")
    }
    pub use none as atan_abs;
    pub use none as cos_abs;
    pub use none as exp;
    pub use none as ln;
    pub use none as log10;
    pub use none as sin_abs;
    pub use none as tan_abs;
    pub fn cw_is_excel() -> bool {
        false
    }
    pub fn npv_step(_: &mut f64, _: f64, _: f64, _: &mut f64) -> f64 {
        unreachable!("the x87 instructions need x86_64")
    }
    pub fn mirr_step(_: f64, _: f64, _: &mut f64, _: &mut f64, _: f64, _: &mut f64, _: f64) -> f64 {
        unreachable!("the x87 instructions need x86_64")
    }
    pub fn div_add(_: f64, _: f64, _: &mut f64) -> f64 {
        unreachable!("the x87 instructions need x86_64")
    }
}

pub struct Scope {
    #[cfg(target_arch = "x86_64")]
    _inner: Option<native::Scope>,
}

impl Scope {
    pub fn enter() -> Scope {
        Scope {
            #[cfg(target_arch = "x86_64")]
            _inner: NATIVE.then(native::Scope::enter),
        }
    }
}

#[derive(Clone, Copy)]
pub struct Arith {
    native: bool,
    _thread: std::marker::PhantomData<*const ()>,
}

impl Arith {
    #[inline]
    pub fn here() -> Arith {
        Arith {
            native: NATIVE && native::cw_is_excel(),
            _thread: std::marker::PhantomData,
        }
    }

    #[inline]
    pub fn emulated() -> Arith {
        Arith {
            native: false,
            _thread: std::marker::PhantomData,
        }
    }

    pub fn is_native(self) -> bool {
        self.native
    }

    #[inline]
    pub fn npv_step(self, arith: &mut MathFlag, d: &mut f64, b: f64, v: f64, acc: &mut f64) {
        if self.native {
            let (d0, acc0) = (*d, *acc);
            let q = native::npv_step(d, b, v, acc);

            if d.is_normal() && quotient_kept(q, v, *d) && acc.is_finite() {
                return;
            }
            (*d, *acc) = (d0, acc0);
        }
        *d = arith.mul(*d, b);
        let q = arith.div(v, *d);
        *acc = arith.add(*acc, q);
    }

    #[inline]
    pub fn mirr_step(self, arith: &mut MathFlag, v: f64, s: &mut MirrSums) {
        let negative = v.to_bits() >> 63 == 1;
        let p = if negative { s.pfr } else { s.prr };
        if self.native && p.is_normal() {
            let before = *s;
            let sum = if negative { &mut s.neg } else { &mut s.pos };
            let t = native::mirr_step(v, p, sum, &mut s.prr, s.rr1, &mut s.pfr, s.fr1);
            let sum = if negative { s.neg } else { s.pos };
            if quotient_kept(t, v, p) && sum.is_finite() && s.prr.is_normal() && s.pfr.is_normal() {
                return;
            }
            *s = before;
        }
        let t = arith.div(v, p);
        if negative {
            s.neg = arith.add(s.neg, t);
        } else {
            s.pos = arith.add(s.pos, t);
        }
        s.prr = arith.mul(s.prr, s.rr1);
        s.pfr = arith.mul(s.pfr, s.fr1);
    }

    #[inline]
    pub fn div_add(self, x: f64, p: f64, acc: &mut f64) {
        if self.native {
            let acc0 = *acc;
            let q = native::div_add(x, p, acc);
            if quotient_kept(q, x, p) && acc.is_finite() {
                return;
            }
            *acc = acc0;
        }
        *acc = add(*acc, div(x, p));
    }
}

#[derive(Clone, Copy, Debug)]
pub struct MirrSums {
    pub pos: f64,
    pub neg: f64,
    pub prr: f64,
    pub pfr: f64,
    pub rr1: f64,
    pub fr1: f64,
}

#[inline]
fn quotient_kept(q: f64, a: f64, b: f64) -> bool {
    q.is_normal() || (q == 0.0 && a == 0.0 && b.is_normal())
}

fn round2(neg: bool, n: u128, mut e: i32, sticky: bool) -> Option<f64> {
    if n == 0 {
        return Some(if neg { -0.0 } else { 0.0 });
    }
    let q = round_to(n, &mut e, sticky, 64);
    let sign = (neg as u64) << 63;
    if e + 63 < -1022 {
        let shift = (-1074 - e) as u32;
        let m = if shift >= 66 {
            0
        } else {
            let drop = q & ((1u128 << shift) - 1);
            let half = 1u128 << (shift - 1);
            let m = q >> shift;
            m + (drop > half || (drop == half && m & 1 == 1)) as u128
        };
        return Some(f64::from_bits(sign | m as u64));
    }
    let q = round_to(q, &mut e, false, 53);
    let biased = e + 52 + 1023;
    if !(1..=2046).contains(&biased) {
        return None;
    }
    let bits = sign | ((biased as u64) << 52) | ((q as u64) & ((1u64 << 52) - 1));
    Some(f64::from_bits(bits))
}

fn round_to(n: u128, e: &mut i32, sticky: bool, width: u32) -> u128 {
    let len = 128 - n.leading_zeros();
    if len <= width {
        *e -= (width - len) as i32;
        return n << (width - len);
    }
    let shift = len - width;
    let drop = n & ((1u128 << shift) - 1);
    let half = 1u128 << (shift - 1);
    let mut q = n >> shift;
    *e += shift as i32;
    if drop > half || (drop == half && (sticky || q & 1 == 1)) {
        q += 1;
        if q >> width != 0 {
            q >>= 1;
            *e += 1;
        }
    }
    q
}

fn parts(x: f64) -> Option<(bool, u128, i32)> {
    let bits = x.to_bits();
    let e = ((bits >> 52) & 0x7ff) as i32;
    if e == 0x7ff || bits << 1 == 0 {
        return None;
    }
    if e == 0 {
        let m = bits & ((1u64 << 52) - 1);
        let shift = m.leading_zeros() as i32 - 11;
        return Some((bits >> 63 == 1, (m << shift) as u128, -1074 - shift));
    }
    Some((
        bits >> 63 == 1,
        ((bits & ((1u64 << 52) - 1)) | (1u64 << 52)) as u128,
        e - 1075,
    ))
}

fn dd_int(v: DD) -> Option<(bool, u128, i32, bool)> {
    let (neg, mh, eh) = parts(v.0)?;
    let base = eh - 64;
    let mut n = mh << 64;
    let mut sticky = false;
    if v.1 != 0.0 {
        let (nl, ml, el) = parts(v.1)?;
        let d = el - base;
        let s = if d >= 0 {
            ml << d
        } else if -d < 128 {
            sticky = ml & ((1u128 << -d) - 1) != 0;
            ml >> -d
        } else {
            sticky = true;
            0
        };
        if nl == neg {
            n += s;
        } else {
            n -= s;
            if sticky {
                n -= 1;
            }
        }
    }
    Some((neg, n, base, sticky))
}

fn round_dd(v: DD) -> Option<f64> {
    let (neg, n, e, sticky) = dd_int(v)?;
    round2(neg, n, e, sticky)
}

#[inline]
pub fn add(a: f64, b: f64) -> f64 {
    let s = a + b;
    if a == 0.0 || b == 0.0 || !s.is_finite() {
        return s;
    }
    let bb = s - a;
    let err = (a - (s - bb)) + (b - bb);
    if err == 0.0 {
        return s;
    }
    let bits = s.to_bits();
    let eb = ((bits >> 52) & 0x7ff) as i64;
    if eb > 60 && bits & ((1u64 << 52) - 1) != 0 {
        let half_ulp = f64::from_bits(((eb - 53) as u64) << 52);
        if err.abs() < half_ulp * (1.0 - 1.0 / 1024.0) {
            return s;
        }
    }

    let eerr = err.to_bits();
    let ee = ((eerr >> 52) & 0x7ff) as i64;
    if eb > 60 && ee != 0 {
        let tz = ((eerr & ((1u64 << 52) - 1)) | (1u64 << 52)).trailing_zeros() as i64;
        if ee + tz + 11 >= eb {
            return s;
        }
    }
    add_slow(s, err)
}

#[inline(never)]
fn add_slow(s: f64, err: f64) -> f64 {
    if s == 0.0 {
        return s;
    }
    round_dd(DD(s, err)).unwrap_or(s)
}

#[inline]
pub fn sub(a: f64, b: f64) -> f64 {
    add(a, -b)
}

#[inline]
fn ftz(v: f64) -> f64 {
    if v != 0.0 && v.abs() < f64::MIN_POSITIVE {
        0.0f64.copysign(v)
    } else {
        v
    }
}

#[inline]
pub fn mul(a: f64, b: f64) -> f64 {
    if moderate(a) && moderate(b) {
        let p = a * b;
        if single_rounding_holds(p, product_error(a, b, p)) {
            return p;
        }
    }
    mul_exact(a, b)
}

#[inline(never)]
fn mul_exact(a: f64, b: f64) -> f64 {
    ftz(match (parts(a), parts(b)) {
        (Some((sa, ma, ea)), Some((sb, mb, eb))) => {
            round2(sa != sb, ma * mb, ea + eb, false).unwrap_or(a * b)
        }
        _ => a * b,
    })
}

#[inline]
pub fn div(a: f64, b: f64) -> f64 {
    if moderate(a) && moderate(b) {
        let q = a / b;

        let ph = q * b;
        let r = (a - ph) - product_error(q, b, ph);
        let ok = if r == 0.0 {
            true
        } else {
            let bits = q.to_bits();
            let eb = ((bits >> 52) & 0x7ff) as i64;
            bits & ((1u64 << 52) - 1) != 0
                && r.abs()
                    < f64::from_bits(((eb - 53) as u64) << 52) * (1.0 - 1.0 / 1024.0) * b.abs()
        };
        if ok {
            return q;
        }
    }
    div_exact(a, b)
}

#[inline(never)]
fn div_exact(a: f64, b: f64) -> f64 {
    ftz(div_raw(a, b))
}

#[inline]
fn moderate(x: f64) -> bool {
    (((x.to_bits() >> 52) & 0x7ff) as i64 - 623) as u64 <= 800
}

#[inline]
fn single_rounding_holds(p: f64, err: f64) -> bool {
    if err == 0.0 {
        return true;
    }
    let bits = p.to_bits();
    if bits & ((1u64 << 52) - 1) == 0 {
        return false;
    }
    let eb = ((bits >> 52) & 0x7ff) as i64;
    let half_ulp = f64::from_bits(((eb - 53) as u64) << 52);
    err.abs() < half_ulp * (1.0 - 1.0 / 1024.0)
}

#[inline]
fn product_error(a: f64, b: f64, p: f64) -> f64 {
    const SPLIT: f64 = 134217729.0;
    let ca = SPLIT * a;
    let ah = ca - (ca - a);
    let al = a - ah;
    let cb = SPLIT * b;
    let bh = cb - (cb - b);
    let bl = b - bh;
    ((ah * bh - p) + ah * bl + al * bh) + al * bl
}

fn div_raw(a: f64, b: f64) -> f64 {
    match (parts(a), parts(b)) {
        (Some((sa, ma, ea)), Some((sb, mb, eb))) => {
            let n = ma << 74;
            let (q, r) = (n / mb, n % mb);
            round2(sa != sb, q, ea - eb - 74, r != 0).unwrap_or(a / b)
        }
        _ => a / b,
    }
}

pub fn sqrt(x: f64) -> f64 {
    let Some((false, m, e)) = parts(x) else {
        return x.sqrt();
    };
    let s = if (e - 74) % 2 == 0 { 74 } else { 75 };
    let n = m << s;
    let q = n.isqrt();
    let r = n - q * q;

    let n = (q << 2) | (((r > q) as u128) << 1) | (r != 0) as u128;
    round2(false, n, (e - s) / 2 - 2, false).unwrap_or(x.sqrt())
}

fn atan_dd(a: DD) -> DD {
    let one = DD::new(1.0);
    let mut b = a;
    for _ in 0..2 {
        let w = one.add(b.mul(b));
        let s0 = w.0.sqrt();
        let s = DD::new(s0).add(w.sub(DD::new(s0).mul_f(s0)).mul_f(0.5 / s0));
        b = b.div(one.add(s));
    }
    let b2 = b.mul(b);
    let mut term = b;
    let mut sum = b;
    for k in 1..40 {
        term = term.mul(b2).neg();
        let t = term.div(DD::new((2 * k + 1) as f64));
        sum = sum.add(t);
        if t.0.abs() < 1e-34 * sum.0 {
            break;
        }
    }
    sum.mul_f(4.0)
}

fn round64_dd(v: DD) -> DD {
    let Some((neg, n, base, sticky)) = dd_int(v) else {
        return v;
    };
    let mut e = base;
    let q = round_to(n, &mut e, sticky, 64);
    let hi = (q >> 11) << 11;
    let sign = if neg { -1.0 } else { 1.0 };
    let f = |m: u128, e: i32| sign * (m as f64) * 2f64.powi(e);
    DD(f(hi, e), f(q - hi, e))
}

pub fn atan(x: f64) -> f64 {
    let a = x.abs();

    if a < f64::MIN_POSITIVE {
        return x;
    }
    if NATIVE && a.is_finite() {
        return native::atan_abs(a).copysign(x);
    }
    atan_emu(x)
}

fn atan_emu(x: f64) -> f64 {
    let a = x.abs();
    if !(f64::MIN_POSITIVE..=f64::MAX).contains(&a) {
        return x.atan();
    }
    let r = if a < 1.0 {
        round_dd(atan_dd(DD::new(a)))
    } else if a == 1.0 {
        Some(std::f64::consts::FRAC_PI_4)
    } else {
        let t = round64_dd(atan_dd(DD::new(1.0).div(DD::new(a))));
        let half_pi = round64_dd(PI_DD.mul_f(0.5));
        round_dd(round64_dd(half_pi.sub(t)))
    };
    let r = r.unwrap_or(a.atan());
    if x < 0.0 {
        -r
    } else {
        r
    }
}

const PI_DD: DD = DD(std::f64::consts::PI, 1.2246467991473532e-16);
const LOG2E_DD: DD = DD(std::f64::consts::LOG2_E, 2.0355273740931033e-17);
const LOG10_2_DD: DD = DD(std::f64::consts::LOG10_2, -2.8037281277851704e-18);

fn expm1_dd(y: DD) -> DD {
    let mut term = y;
    let mut sum = y;
    for k in 2..40 {
        term = term.mul(y).div(DD::new(k as f64));
        sum = sum.add(term);
        if term.0.abs() < 1e-34 * sum.0.abs() {
            break;
        }
    }
    sum
}

fn tan_dd(a: DD) -> DD {
    let a2 = a.mul(a);
    let (mut sn, mut cs) = (a, DD::new(1.0));
    let (mut ts, mut tc) = (a, DD::new(1.0));
    for k in 1..30 {
        ts = ts
            .mul(a2)
            .div(DD::new(((2 * k) * (2 * k + 1)) as f64))
            .neg();
        tc = tc
            .mul(a2)
            .div(DD::new(((2 * k - 1) * (2 * k)) as f64))
            .neg();
        sn = sn.add(ts);
        cs = cs.add(tc);
        if tc.0.abs() < 1e-34 {
            break;
        }
    }
    sn.div(cs)
}

fn sqrt64(v: DD) -> DD {
    let s0 = v.0.sqrt();
    let s = DD::new(s0).add(v.sub(DD::new(s0).mul_f(s0)).mul_f(0.5 / s0));
    round64_dd(s)
}

pub fn exp(x: f64) -> f64 {
    if NATIVE && x.is_finite() {
        return native::exp(x);
    }
    exp_emu(x)
}

fn exp_emu(x: f64) -> f64 {
    if x == 0.0 || !(-750.0..=710.0).contains(&x) {
        return x.exp();
    }
    let t = round64_dd(round64_dd(LOG2E_DD).mul_f(x));
    let mut n = t.0.round_ties_even();
    let frac = t.0 - n;
    if frac.abs() == 0.5 && t.1 != 0.0 {
        n = if t.1 > 0.0 { t.0 + 0.5 } else { t.0 - 0.5 };
    }
    let f = t.add_f(-n);
    let fa = if f.0 < 0.0 { f.neg() } else { f };
    let g = round64_dd(expm1_dd(fa.mul(dd_ln2())));
    let mut h = round64_dd(g.add_f(1.0));
    if f.0 < 0.0 {
        h = round64_dd(DD::new(1.0).div(h));
    }

    dd_int(h)
        .and_then(|(neg, m, e, sticky)| round2(neg, m, e + n as i32, sticky))
        .unwrap_or(x.exp())
}

fn dd_ln2() -> DD {
    crate::dd::LN2
}

fn ln_dd(x: f64) -> DD {
    let d = x - 1.0;
    if d.abs() >= 0.0625 {
        return DD::new(x).ln();
    }
    let u = DD::new(d).div(DD::new(2.0).add_f(d));
    let u2 = u.mul(u);
    let mut term = u;
    let mut sum = u;
    let mut k = 3.0;
    while k < 60.0 {
        term = term.mul(u2);
        let t = term.div(DD::new(k));
        if t.hi().abs() <= sum.hi().abs() * 1e-34 {
            break;
        }
        sum = sum.add(t);
        k += 2.0;
    }
    sum.mul_f(2.0)
}

fn yl2x(x: f64, c: DD) -> f64 {
    let l2 = ln_dd(x).div(dd_ln2());
    round_dd(round64_dd(c).mul(l2)).unwrap_or(f64::NAN)
}

pub fn ln(x: f64) -> f64 {
    if NATIVE && x > 0.0 && x.is_finite() {
        return native::ln(x);
    }
    ln_emu(x)
}

fn ln_emu(x: f64) -> f64 {
    if x == 1.0 {
        return 0.0;
    }
    if parts(x).is_none() || x < 0.0 {
        return x.ln();
    }
    let r = yl2x(x, dd_ln2());
    if r.is_nan() {
        x.ln()
    } else {
        r
    }
}

pub fn log10(x: f64) -> f64 {
    if NATIVE && x > 0.0 && x.is_finite() {
        return native::log10(x);
    }
    log10_emu(x)
}

fn log10_emu(x: f64) -> f64 {
    if x == 1.0 {
        return 0.0;
    }
    if parts(x).is_none() || x < 0.0 {
        return x.log10();
    }
    let r = yl2x(x, LOG10_2_DD);
    if r.is_nan() {
        x.log10()
    } else {
        r
    }
}

fn trig_core(a: f64) -> (DD, DD, u64) {
    let p = round64_dd(PI_DD.mul_f(0.25));
    let mut q = (DD::new(a).div(p)).0.floor();
    let mut r = DD::new(a).sub(p.mul_f(q));
    if r.0 < 0.0 {
        q -= 1.0;
        r = r.add(p);
    } else if r.sub(p).0 >= 0.0 {
        q += 1.0;
        r = r.sub(p);
    }
    let q = q as u64;
    let red = if q & 1 == 1 { round64_dd(p.sub(r)) } else { r };
    let t = round64_dd(tan_dd(red));
    let one = DD::new(1.0);
    let (a_, b_) = if ((q >> 1) ^ q) & 1 == 0 {
        (one, t)
    } else {
        (t, one)
    };
    (a_, b_, q)
}

fn sin_cos(x: f64, cos: bool) -> f64 {
    let a = x.abs();
    if a <= f64::from_bits(0x3E4F_FFFF_FFFF_FFFF) {
        return if cos { 1.0 } else { x };
    }
    if NATIVE && a < TRIG_MAX {
        return if cos {
            native::cos_abs(a)
        } else {
            flip(native::sin_abs(a), x)
        };
    }
    sin_cos_emu(x, cos)
}

fn sin_cos_emu(x: f64, cos: bool) -> f64 {
    let a = x.abs();
    if a <= f64::from_bits(0x3E4F_FFFF_FFFF_FFFF) {
        return if cos { 1.0 } else { x };
    }
    let (ca, cb, q) = trig_core(a);
    let a2 = round64_dd(ca.mul(ca));
    let b2 = round64_dd(cb.mul(cb));
    let sum = round64_dd(a2.add(b2));
    let d = round64_dd(if cos { a2 } else { b2 }.div(sum));
    let v = round_dd(sqrt64(d)).unwrap_or(f64::NAN);
    let neg = if cos {
        ((q >> 2) ^ (q >> 1)) & 1 == 1
    } else {
        ((q >> 2) & 1 == 1) != (x < 0.0)
    };
    if neg {
        -v
    } else {
        v
    }
}

fn flip(v: f64, x: f64) -> f64 {
    if x.is_sign_negative() {
        -v
    } else {
        v
    }
}

pub fn sin(x: f64) -> f64 {
    sin_cos(x, false)
}

pub fn cos(x: f64) -> f64 {
    sin_cos(x, true)
}

pub fn tan(x: f64) -> f64 {
    let a = x.abs();
    if NATIVE && a < TRIG_MAX {
        return flip(native::tan_abs(a), x);
    }
    tan_emu(x)
}

fn tan_emu(x: f64) -> f64 {
    let a = x.abs();
    if !(f64::MIN_POSITIVE..=f64::MAX).contains(&a) {
        return x.tan();
    }
    let (ca, cb, q) = trig_core(a);
    let ca = if (q >> 1) & 1 == 1 { ca.neg() } else { ca };
    let v = round_dd(cb.div(ca)).unwrap_or(x.tan());
    if x < 0.0 {
        -v
    } else {
        v
    }
}

pub fn expm1(x: f64) -> f64 {
    let u = exp(x);
    if u == 1.0 {
        return x;
    }
    let em1 = add(u, -1.0);
    if em1 == -1.0 {
        return -1.0;
    }
    div(mul(x, em1), ln(u))
}

#[derive(Default)]
pub struct MathFlag(pub u8);

impl MathFlag {
    #[inline]
    fn ovf(&mut self, v: f64) -> f64 {
        if v.is_finite() {
            v
        } else {
            self.0 = 1;
            0.0
        }
    }
    #[inline]
    pub fn add(&mut self, a: f64, b: f64) -> f64 {
        let v = add(a, b);
        self.ovf(v)
    }
    #[inline]
    pub fn sub(&mut self, a: f64, b: f64) -> f64 {
        let v = sub(a, b);
        self.ovf(v)
    }

    pub fn exp(&mut self, x: f64) -> f64 {
        let v = exp(x);
        self.ovf(v)
    }
    #[inline]
    pub fn mul(&mut self, a: f64, b: f64) -> f64 {
        let v = mul(a, b);
        self.ovf(v)
    }
    #[inline]
    pub fn div(&mut self, a: f64, b: f64) -> f64 {
        if b == 0.0 || b.abs() < f64::MIN_POSITIVE {
            self.0 = 4;
            return 0.0;
        }
        let v = div(a, b);
        self.ovf(v)
    }
    pub fn sqrt(&mut self, x: f64) -> f64 {
        let v = sqrt(x);
        if !v.is_finite() {
            self.0 = 8;
        }
        v
    }

    pub fn result(&self, v: f64) -> Result<f64, crate::value::XlError> {
        use crate::value::XlError;
        match self.0 {
            0 => Ok(v),
            4 => Err(XlError::DIV0),
            _ => Err(XlError::NUM),
        }
    }
}

pub fn chk(v: f64) -> Result<f64, crate::value::XlError> {
    if v.is_finite() {
        Ok(v)
    } else {
        Err(crate::value::XlError::NUM)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn sqrt_double_rounds() {
        assert_eq!(sqrt(0.9999999999999999), 1.0);
        assert_eq!(sqrt(4.0), 2.0);
        assert_eq!(sqrt(2.0), 2f64.sqrt());
    }

    #[test]
    fn sin_cos_of_pi() {
        let b = |x: f64| x.to_bits();
        assert_eq!(b(sin(std::f64::consts::PI)), 0x3CA1A80000000000);
        assert_eq!(cos(std::f64::consts::PI), -1.0);
    }

    #[test]
    fn subnormals_as_hardware() {
        let b = |x: f64| x.to_bits();
        assert_eq!(b(exp(-711.5296988064689)), 0x0000b27b4e8ea40f);
        assert_eq!(b(exp(-710.2668257538389)), 0x000277089331d2d3);
        assert_eq!(b(exp(-745.1)), 1);
        assert_eq!(exp(-745.2), 0.0);
        let x = f64::from_bits(0x000e7eeb2194d1b9);
        assert_eq!(b(ln(x)), 0xc08623f61134afe6);
        let x = f64::from_bits(0x000df8a14c5dac1f);
        assert_eq!(b(sqrt(x)), 0x1ffde7080fa310a2);
    }

    #[test]
    fn ln_fyl2x_rounding() {
        let r = ln(174347.1506034721).to_bits();
        if NATIVE {
            assert!(r == 0x4028233a3d600375 || r == 0x4028233a3d600376);
        } else {
            assert_eq!(r, 0x4028233a3d600376);
        }
    }

    #[cfg(target_arch = "x86_64")]
    fn rand_dbl(state: &mut u64, lo: i32, hi: i32) -> f64 {
        let mut next = || {
            *state = state.wrapping_add(0x9E37_79B9_7F4A_7C15);
            let mut z = *state;
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        };
        let e = lo + (next() % ((hi - lo + 1) as u64)) as i32;
        f64::from_bits((((e + 1023) as u64) << 52) | (next() & ((1u64 << 52) - 1)))
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn arith_is_native() {
        let mut st = 1u64;
        for _ in 0..200_000 {
            let a = rand_dbl(&mut st, -60, 60);
            let b = rand_dbl(&mut st, -60, 60);
            let b = if st & 1 == 0 { -b } else { b };
            assert_eq!(add(a, b).to_bits(), native::arith(b'+', a, b).to_bits());
            assert_eq!(mul(a, b).to_bits(), native::arith(b'*', a, b).to_bits());
            assert_eq!(div(a, b).to_bits(), native::arith(b'/', a, b).to_bits());
            assert_eq!(sqrt(a).to_bits(), native::arith(b'q', a, 0.0).to_bits());
        }
    }

    #[test]
    fn mul_div_fast_paths_equal_the_exact_emulation() {
        let st = std::cell::Cell::new(99u64);
        let next = || {
            st.set(st.get().wrapping_add(0x9E37_79B9_7F4A_7C15));
            let mut z = st.get();
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        };
        let pick = |kind: u64, lo: i32, hi: i32| -> f64 {
            let e = lo + (next() % ((hi - lo + 1) as u64)) as i32;
            let m = match kind {
                0 => next() & ((1u64 << 52) - 1),

                1 => (next() & ((1u64 << 26) - 1)) << 26,

                2 => (next() & ((1u64 << 40) - 1)) << 12,

                3 => [0, 1, (1u64 << 52) - 1, (1u64 << 52) - 2][(next() % 4) as usize],

                _ => next() & 0x7ff,
            };
            let v = f64::from_bits((((e + 1023) as u64) << 52) | m);
            if next() & 1 == 0 {
                -v
            } else {
                v
            }
        };
        let decimals = [
            0.1,
            0.07,
            1.08,
            1.0 / 3.0,
            100.0,
            1000.0,
            1.05,
            12.0,
            0.9259259259259259,
            3.0,
            7.0,
            0.05 / 12.0,
            1.0 + 0.05 / 12.0,
        ];
        let mut checked = 0u64;
        for i in 0..1_500_000u64 {
            let (ka, kb) = (next() % 5, next() % 5);
            let (lo, hi) = match i % 4 {
                0 => (-30, 30),
                1 => (-420, 420),
                2 => (-1022, 1022),
                _ => (-3, 3),
            };
            let (mut a, mut b) = (pick(ka, lo, hi), pick(kb, lo, hi));
            if i % 7 == 0 {
                a = decimals[(next() % decimals.len() as u64) as usize] * (next() % 2000) as f64;
                b = decimals[(next() % decimals.len() as u64) as usize];
            }
            for (x, y) in [(a, b), (b, a)] {
                assert_eq!(
                    mul(x, y).to_bits(),
                    mul_exact(x, y).to_bits(),
                    "{x:e} * {y:e}"
                );
                assert_eq!(
                    div(x, y).to_bits(),
                    div_exact(x, y).to_bits(),
                    "{x:e} / {y:e}"
                );
                checked += 1;
            }
        }
        assert!(checked >= 3_000_000);
    }

    #[test]
    fn mul_div_fast_paths_near_midpoints() {
        let st = std::cell::Cell::new(4242u64);
        let next = || {
            st.set(st.get().wrapping_add(0x9E37_79B9_7F4A_7C15));
            let mut z = st.get();
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        };
        let check = |x: f64, y: f64| {
            for (x, y) in [(x, y), (-x, y), (x, -y), (-x, -y)] {
                assert_eq!(
                    mul(x, y).to_bits(),
                    mul_exact(x, y).to_bits(),
                    "{x:e} * {y:e}"
                );
                assert_eq!(
                    div(x, y).to_bits(),
                    div_exact(x, y).to_bits(),
                    "{x:e} / {y:e}"
                );
            }
        };
        let two = |k: i32| 2f64.powi(k);
        for i in 0..400_000u64 {
            let ma = (1u64 << 26) | (next() & ((1 << 26) - 1));
            let mb = (1u64 << 26) | (next() & ((1 << 26) - 1));
            let (a, b) = (ma as f64 * two(-26), mb as f64 * two(-26));
            check(a, b);

            for d in [-1i64, 1] {
                check(f64::from_bits((a.to_bits() as i64 + d) as u64), b);
                check(a, f64::from_bits((b.to_bits() as i64 + d) as u64));
            }

            let k = (next() % 26) as i32 + 1;
            let (c, d) = (1.0 + two(-27 + (i % 3) as i32), 1.0 + two(-k) + two(-52));
            check(c, d);
            check(c, 1.0 + two(-k));

            let q = f64::from_bits(0x3FF0_0000_0000_0000 | (next() & ((1 << 52) - 1)));
            let y = f64::from_bits(0x3FF0_0000_0000_0000 | (next() & ((1 << 52) - 1)));
            let half = q + f64::EPSILON / 2.0 * if q < 2.0 { 1.0 } else { 2.0 };
            for t in [q * y, half * y, f64::from_bits((half * y).to_bits() + 1)] {
                check(t, y);
                check(y, t);
            }

            let r = [3.0, 5.0, 7.0, 9.0, 11.0, 13.0, 49.0, 4095.0][(next() % 8) as usize];
            check(1.0, r);
            check(r, 1.0 + two(-52));
            check(two(1) - two(-52), 1.0 + two(-52));
            check(1.0 - two(-53), 1.0 - two(-52));
            check(1.0 - two(-53), 1.0 + two(-52));
            check(two(-1022), 1.0 + two(-26 - (i % 20) as i32));
        }
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn native_agrees_with_emulation() {
        fn cw_sw() -> (u16, u16) {
            let (mut cw, mut sw) = (0u16, 0u16);

            unsafe {
                std::arch::asm!("fnstcw word ptr [{c}]", "fnstsw word ptr [{s}]",
                    c = in(reg) &mut cw, s = in(reg) &mut sw, options(nostack));
            }
            (cw, sw)
        }
        let before = cw_sw();
        let mut st = 7u64;
        let mut diff = 0u32;
        let n = 100_000;
        for _ in 0..n {
            let x = rand_dbl(&mut st, -20, 20);
            let pairs = [
                (native::ln(x), ln_emu(x)),
                (native::log10(x), log10_emu(x)),
                (native::exp(x.min(700.0)), exp_emu(x.min(700.0))),
                (native::atan_abs(x), atan_emu(x)),
                (flip(native::sin_abs(x), x), sin_cos_emu(x, false)),
                (native::cos_abs(x), sin_cos_emu(x, true)),
                (native::tan_abs(x), tan_emu(x)),
            ];
            for (h, e) in pairs {
                assert!((h - e).abs() <= e.abs() * 2.3e-16, "{x:e}: {h:e} vs {e:e}");
                diff += (h != e) as u32;
            }
        }
        assert!(diff < 7 * n / 1000, "{diff}");
        assert_eq!(cw_sw(), before);
    }

    #[cfg(target_arch = "x86_64")]
    #[test]
    fn scope_fast_path_equals_the_switching_path() {
        fn cw_sw() -> (u16, u16) {
            let (mut cw, mut sw) = (0u16, 0u16);

            unsafe {
                std::arch::asm!("fnstcw word ptr [{c}]", "fnstsw word ptr [{s}]",
                    c = in(reg) &mut cw, s = in(reg) &mut sw, options(nostack));
            }
            (cw, sw)
        }
        fn all(x: f64) -> [u64; 9] {
            let e = x.clamp(-745.0, 709.0);
            let t = x.abs().min(TRIG_MAX * 0.999);
            [
                ln(x.abs()).to_bits(),
                log10(x.abs()).to_bits(),
                exp(e).to_bits(),
                exp(x).to_bits(),
                atan(x).to_bits(),
                sin(t).to_bits(),
                cos(t).to_bits(),
                tan(t).to_bits(),
                crate::xmath::pow(x.abs(), 1.0 / 3.0).to_bits(),
            ]
        }
        let before = cw_sw();

        assert_ne!(before.0, 0x137F);
        let mut xs = vec![
            0.0,
            -0.0,
            1.0,
            -1.0,
            f64::MIN_POSITIVE,
            5e-324,
            f64::MAX,
            709.78,
            -745.1,
            1e-300,
            TRIG_MAX,
            TRIG_MAX * 0.999,
            0.5,
            std::f64::consts::PI,
        ];
        let mut st = 11u64;
        for _ in 0..200_000 {
            let x = rand_dbl(&mut st, -60, 60);
            xs.push(if xs.len() % 2 == 0 { x } else { -x });
        }
        for _ in 0..20_000 {
            xs.push(rand_dbl(&mut st, -1022, 1023));
        }
        let outside: Vec<[u64; 9]> = xs.iter().map(|&x| all(x)).collect();
        {
            let _s = Scope::enter();
            let inside_cw = cw_sw().0;
            assert_eq!(inside_cw, 0x137F);
            for (k, &x) in xs.iter().enumerate() {
                assert_eq!(all(x), outside[k], "{x:e}");
                if k % 1000 == 0 {
                    let _nested = Scope::enter();
                    assert_eq!(all(x), outside[k], "{x:e} (nested)");
                }
                assert_eq!(cw_sw().0, inside_cw);
            }
        }
        assert_eq!(cw_sw(), before);
    }

    fn add_ref(a: f64, b: f64) -> f64 {
        let s = a + b;
        if a == 0.0 || b == 0.0 || !s.is_finite() {
            return s;
        }
        let bb = s - a;
        let err = (a - (s - bb)) + (b - bb);
        if s == 0.0 {
            return s;
        }
        round_dd(DD(s, err)).unwrap_or(s)
    }

    fn splitmix(state: &mut u64) -> u64 {
        *state = state.wrapping_add(0x9E37_79B9_7F4A_7C15);
        let mut z = *state;
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
        z ^ (z >> 31)
    }

    #[test]
    fn add_fast_path_matches_reference() {
        let mut st = 42u64;
        let check = |a: f64, b: f64| {
            let (x, y) = (add(a, b), add_ref(a, b));

            assert!(
                x.to_bits() == y.to_bits() || (x.is_nan() && y.is_nan()),
                "{a:e} + {b:e}"
            );
        };
        let special = [
            0.0,
            -0.0,
            1.0,
            -1.0,
            0.1,
            0.2,
            -0.3,
            0.5,
            2.0,
            1e15,
            f64::MIN_POSITIVE,
            f64::from_bits(1),
            f64::from_bits((1 << 52) - 1),
            f64::MAX,
            -f64::MAX,
            1e-300,
            1e300,
            f64::INFINITY,
            f64::NAN,
        ];
        for &a in &special {
            for &b in &special {
                check(a, b);
            }
        }
        for i in 0..3_000_000u64 {
            let r = splitmix(&mut st);
            let any = |st: &mut u64| f64::from_bits(splitmix(st));
            let (a, b) = match i % 8 {
                0 => (any(&mut st), any(&mut st)),

                1 => {
                    let a = any(&mut st);
                    let e = ((r >> 3) % 80) as i64 - 40;
                    let b = f64::from_bits(
                        ((a.to_bits() & (0xfff << 52)) as i64).wrapping_add(e << 52) as u64
                            & (0xfff << 52)
                            | (splitmix(&mut st) & ((1 << 52) - 1)),
                    );
                    (a, b)
                }

                2 => {
                    let a = f64::from_bits(
                        (splitmix(&mut st) & !(0x7ffu64 << 52)) | (((r % 200) + 900) << 52),
                    );
                    let half = a.abs() * f64::EPSILON * 0.5;
                    let k = (splitmix(&mut st) % 5) as f64 + 0.5;
                    let noise = ((splitmix(&mut st) % 9) as f64 - 4.0) * half * 2f64.powi(-11);
                    let b = k * 2.0 * half + noise + half * 2f64.powi(-13) * (r & 1) as f64;
                    (a, if r & 4 == 0 { b } else { -b })
                }

                3 => {
                    let x = (r % 2_000_001) as f64 - 1_000_000.0;
                    let y = (splitmix(&mut st) % 20_001) as f64 / 100.0 - 100.0;
                    (x / 10.0, y)
                }

                4 => {
                    let p = 2f64.powi((r % 120) as i32 - 60);
                    let n = f64::from_bits(p.to_bits() + (splitmix(&mut st) % 3) - 1);
                    (n, any(&mut st) * 2f64.powi(-70))
                }

                5 | 6 => {
                    let ea = ((r >> 8) % 200) as i64 + 900;
                    let mant = if r & 1 == 0 {
                        splitmix(&mut st) & ((1 << 52) - 1)
                    } else {
                        splitmix(&mut st) % 4
                    };
                    let a = f64::from_bits(((ea as u64) << 52) | mant);
                    let j = ((r >> 1) % 8) as i32 + 8;
                    let k = (splitmix(&mut st) % (1 << 20)) as f64;
                    let b = k * 2f64.powi((ea - 1023 - 52) as i32 - j);
                    (a, if r & 2 == 0 { b } else { -b })
                }

                _ => (
                    f64::from_bits(splitmix(&mut st) & ((1 << 53) - 1)),
                    f64::from_bits(splitmix(&mut st) & ((1 << 56) - 1)),
                ),
            };
            check(a, b);
            check(a, -b);
        }
    }

    #[test]
    fn ops_match_ieee_mostly() {
        let mut diff = 0;
        let mut x = 0.1234567f64;
        for _ in 0..10000 {
            x = (x * 3.7 + 0.31).fract() + 0.5;
            let y = (x * 7.1).fract() + 0.25;
            for (a, b) in [(add(x, y), x + y), (mul(x, y), x * y), (div(x, y), x / y)] {
                assert!((a - b).abs() <= b.abs() * 2.3e-16);
                diff += (a != b) as u32;
            }
            assert!((atan(x) - x.atan()).abs() <= x.atan() * 2.3e-16);
        }
        assert!(diff < 100, "{diff}");
    }
}

#[cfg(all(test, target_arch = "x86_64", not(feature = "x87-emulate")))]
mod native_arith_tests {
    use super::*;

    struct Rng(u64);

    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 = self.0.wrapping_add(0x9E37_79B9_7F4A_7C15);
            let mut z = self.0;
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        }

        fn dbl(&mut self, lo: i32, hi: i32) -> f64 {
            let e = lo + (self.next() % ((hi - lo + 1) as u64)) as i32;
            let m = self.next() & ((1u64 << 52) - 1);
            let sign = (self.next() & 1) << 63;
            if e < -1022 {
                let shift = (-1022 - e).min(52) as u32;
                return f64::from_bits(sign | (((1u64 << 52) | m) >> shift));
            }
            f64::from_bits(sign | (((e + 1023) as u64) << 52) | m)
        }

        fn flow(&mut self) -> f64 {
            match self.next() % 40 {
                0 => 0.0,
                1 => -0.0,
                2 => f64::from_bits(self.next() % (1u64 << 52)),
                3 => self.dbl(990, 1023),
                4 => self.dbl(-1022, -990),
                5 => f64::MAX,
                6 => -f64::MIN_POSITIVE,
                7..=12 => self.dbl(-60, 60),
                13..=18 => ((self.next() % 4096) as f64 - 2048.0) / 8.0,
                _ => {
                    let k = self.next();
                    let m = (k % 2_000_000) as f64 / 7.0 - 100_000.0;
                    if k.is_multiple_of(5) {
                        m.round()
                    } else {
                        m
                    }
                }
            }
        }

        fn rate(&mut self) -> f64 {
            match self.next() % 12 {
                0 => -1.0 + self.dbl(-60, -1).abs(),
                1 => -1.0 - self.dbl(-60, -1).abs(),
                2 => self.dbl(-1074, -900),
                3 => self.dbl(100, 1023),
                4 => -1.0,
                5 => 0.0,
                _ => ((self.next() % 400_000) as f64 / 1_000_000.0) - 0.15,
            }
        }

        fn flows(&mut self) -> Vec<f64> {
            let n = match self.next() % 10 {
                0 => (self.next() % 2000) as usize,
                _ => (self.next() % 16) as usize + 1,
            };
            (0..n).map(|_| self.flow()).collect()
        }
    }

    fn same(a: f64, b: f64) -> bool {
        a.to_bits() == b.to_bits() || (a.is_nan() && b.is_nan())
    }

    #[test]
    fn native_steps_match_emulation() {
        let _s = Scope::enter();
        let nx = Arith::here();
        let emu = Arith::emulated();
        assert!(nx.is_native() && !emu.is_native());
        let mut g = Rng(11);
        let (mut steps, mut kept) = (0u64, 0u64);
        for _ in 0..20_000 {
            let vals = g.flows();
            let (r, r2) = (g.rate(), g.rate());

            for b in [div(1.0, add(r, 1.0)), add(r, 1.0)] {
                let (mut arith1, mut arith2) = (MathFlag::default(), MathFlag::default());
                let start = vals.first().copied().unwrap_or(0.0);
                let (mut d1, mut a1, mut d2, mut a2) = (1.0, start, 1.0, start);
                for &v in vals.iter().skip(1) {
                    let (mut dn, mut an) = (d1, a1);
                    let q = native::npv_step(&mut dn, b, v, &mut an);
                    kept += (dn.is_normal() && q.is_normal() && an.is_finite()) as u64;
                    steps += 1;
                    nx.npv_step(&mut arith1, &mut d1, b, v, &mut a1);
                    emu.npv_step(&mut arith2, &mut d2, b, v, &mut a2);
                    assert!(
                        same(d1, d2) && same(a1, a2) && arith1.0 == arith2.0,
                        "npv {vals:?} {b:e}"
                    );
                }
            }

            let mut arith = [MathFlag::default(), MathFlag::default()];
            let s0 = MirrSums {
                pos: 0.0,
                neg: 0.0,
                prr: 1.0,
                pfr: 1.0,
                rr1: arith[0].add(1.0, r),
                fr1: arith[0].add(1.0, r2),
            };
            arith[1].0 = arith[0].0;
            let (mut s1, mut s2) = (s0, s0);
            for &v in &vals {
                let [m1, m2] = &mut arith;
                nx.mirr_step(m1, v, &mut s1);
                emu.mirr_step(m2, v, &mut s2);
                let ok = [
                    (s1.pos, s2.pos),
                    (s1.neg, s2.neg),
                    (s1.prr, s2.prr),
                    (s1.pfr, s2.pfr),
                ]
                .iter()
                .all(|&(x, y)| same(x, y));
                assert!(ok && m1.0 == m2.0, "mirr {vals:?} {r:e} {r2:e}");
            }

            let (mut a1, mut a2) = (0.0, 0.0);
            for (i, &v) in vals.iter().enumerate() {
                let p = crate::xmath::pow(add(1.0, r.abs()), i as f64 / 365.0 * 30.0);
                nx.div_add(v, p, &mut a1);
                emu.div_add(v, p, &mut a2);
                assert!(same(a1, a2), "xnpv {vals:?} {r:e}");
            }
        }

        assert!(kept * 2 > steps, "{kept} of {steps}");
    }
}
