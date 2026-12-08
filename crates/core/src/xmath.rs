use std::f64::consts::{FRAC_PI_2, PI};

pub fn atan2(y: f64, x: f64) -> f64 {
    use crate::x87;

    if x > 0.0 {
        x87::add(x87::atan(x87::div(y, x)), 0.0)
    } else if x < 0.0 {
        x87::add(x87::atan(x87::div(y, x)), if y >= 0.0 { PI } else { -PI })
    } else if y > 0.0 {
        FRAC_PI_2
    } else {
        -FRAC_PI_2
    }
}

pub fn asin(x: f64) -> f64 {
    use crate::x87;
    if x.abs() == 1.0 {
        return x * FRAC_PI_2;
    }
    let t = x87::sub(1.0, x);
    let u = x87::sub(2.0, t);
    x87::atan(x87::div(x, x87::sqrt(x87::mul(u, t))))
}

pub fn acos(x: f64) -> f64 {
    if x == 1.0 {
        return 0.0;
    }
    if x == -1.0 {
        return PI;
    }
    crate::x87::sub(FRAC_PI_2, asin(x))
}

fn expm1(x: f64) -> f64 {
    use crate::x87;
    if x.abs() > 1.0 {
        return x87::sub(x87::exp(x), 1.0);
    }
    if x.abs() <= f64::EPSILON {
        return x;
    }
    let u = x87::exp(x);
    x87::div(x87::mul(x87::sub(u, 1.0), x), x87::ln(u))
}

pub fn sinh(x: f64) -> f64 {
    use crate::x87;
    let d = if x.abs() < 1.0 {
        x87::sub(expm1(x), expm1(-x))
    } else {
        x87::sub(x87::exp(x), x87::exp(-x))
    };
    x87::div(d, 2.0)
}

pub fn cosh(x: f64) -> f64 {
    use crate::x87;
    x87::div(x87::add(x87::exp(-x), x87::exp(x)), 2.0)
}

pub fn tanh(x: f64) -> f64 {
    use crate::x87;
    let (p, m, den) = if x.abs() < 1.0 {
        let (m, p) = (expm1(-x), expm1(x));
        (p, m, x87::add(x87::add(p, m), 2.0))
    } else {
        let (m, p) = (x87::exp(-x), x87::exp(x));
        if !p.is_finite() || !m.is_finite() {
            return 1.0f64.copysign(x);
        }
        (p, m, x87::add(p, m))
    };
    x87::div(x87::sub(p, m), den)
}

pub fn asinh(x: f64) -> f64 {
    use crate::x87;
    let a = x.abs();
    let r = x87::ln(x87::add(x87::sqrt(x87::add(x87::mul(a, a), 1.0)), a));
    if x < 0.0 && r != 0.0 {
        -r
    } else {
        r
    }
}

pub fn acosh(x: f64) -> f64 {
    use crate::x87;
    x87::ln(x87::add(x87::sqrt(x87::sub(x87::mul(x, x), 1.0)), x))
}

pub fn atanh(x: f64) -> f64 {
    use crate::x87;
    if x.abs().to_bits() < 0x3F1A_F82B_729C_1D83 {
        let t = x87::mul(x, 1.0 / 3.0);
        let t = x87::mul(x, t);
        let t = x87::mul(x, t);
        return x87::add(x, t);
    }
    let p = x87::sub(1.0, x);
    x87::mul(x87::ln(x87::div(x87::add(x, 1.0), p)), 0.5)
}

fn powi_squaring(x: f64, n: f64) -> f64 {
    let neg = n < 0.0;
    let mut n = n.abs() as u64;
    let mut r = 1.0f64;
    let mut p = x;
    while n >= 1 {
        if n & 1 == 1 {
            r = crate::x87::mul(r, p);
        }
        n >>= 1;
        if n >= 1 {
            p = crate::x87::mul(p, p);
        }
    }
    if neg {
        crate::x87::div(1.0, r)
    } else {
        r
    }
}

#[cfg(test)]
fn powi_squaring_ref(x: f64, n: f64) -> f64 {
    let neg = n < 0.0;
    let mut n = n.abs();
    let mut r = 1.0f64;
    let mut p = x;
    while n >= 1.0 {
        if n % 2.0 == 1.0 {
            r = crate::x87::mul(r, p);
        }
        n = (n / 2.0).floor();
        if n >= 1.0 {
            p = crate::x87::mul(p, p);
        }
    }
    if neg {
        crate::x87::div(1.0, r)
    } else {
        r
    }
}

pub fn pow(x: f64, y: f64) -> f64 {
    if y.fract() == 0.0 && y.abs() < 4_294_967_295.0 {
        if x == 10.0 && y.abs() <= 400.0 {
            let t = crate::number::tento(y.abs() as u32);
            return if y < 0.0 { crate::x87::div(1.0, t) } else { t };
        }
        return powi_squaring(x, y);
    }

    use crate::x87;
    let p = if y.abs() == 0.5 {
        x87::sqrt(x)
    } else {
        x87::exp(x87::mul(x87::ln(x), y.abs()))
    };
    if y > 0.0 {
        p
    } else {
        x87::div(1.0, p)
    }
}

#[derive(Clone, Copy, Debug)]
pub struct PowBase {
    x: f64,
    ln: Option<f64>,
}

impl PowBase {
    pub fn new(x: f64) -> PowBase {
        PowBase { x, ln: None }
    }

    #[inline]
    pub fn pow(&mut self, y: f64) -> f64 {
        use crate::x87;
        let x = self.x;
        if (y.fract() == 0.0 && y.abs() < 4_294_967_295.0) || y.abs() == 0.5 {
            return pow(x, y);
        }
        let ln = *self.ln.get_or_insert_with(|| x87::ln(x));
        let p = x87::exp(x87::mul(ln, y.abs()));
        if y > 0.0 {
            p
        } else {
            x87::div(1.0, p)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pow_base_equals_pow() {
        let bases = [
            1.08,
            0.5,
            1.0,
            2.0,
            10.0,
            1e-300,
            1e300,
            0.0,
            -1.5,
            f64::NAN,
            f64::INFINITY,
        ];
        let exps = [
            0.0,
            1.0,
            -1.0,
            0.5,
            -0.5,
            0.25,
            1.0 / 3.0,
            -2.5,
            180.0 / 365.0,
            7.123,
            1e10,
            -1e10,
            f64::NAN,
        ];

        let mut g = 0x2545_f491_4f6c_dd1du64;
        for i in 0..20_000u32 {
            g ^= g << 13;
            g ^= g >> 7;
            g ^= g << 17;
            let x = 1.0 + (g % 100_000) as f64 / 1e5 * [1.0, 1e-9, 50.0, -0.999][(i % 4) as usize];
            let mut b = PowBase::new(x);
            let _s = (i % 2 == 0).then(crate::x87::Scope::enter);
            for k in 0..12u64 {
                let y = crate::x87::div(((g >> (k * 4)) % 4000) as f64, 365.0);
                assert_eq!(pow(x, y).to_bits(), b.pow(y).to_bits(), "pow({x}, {y})");
            }
        }
        for &x in &bases {
            let mut b = PowBase::new(x);
            for &y in &exps {
                let (p, q) = (pow(x, y), b.pow(y));
                assert!(
                    p.to_bits() == q.to_bits() || (p.is_nan() && q.is_nan()),
                    "pow({x}, {y}): {p} vs {q}"
                );
            }
        }
    }

    #[test]
    fn hyperbolic_branch_edges() {
        let t = 1.75 * f64::EPSILON / 2.0;
        assert_eq!(expm1(t), t);
        assert_eq!(expm1(-f64::EPSILON), -f64::EPSILON);
        assert_eq!(sinh(t), t);
        assert_eq!(tanh(-t), -t);
        assert_eq!(tanh(1000.0), 1.0);
        assert_eq!(tanh(-1000.0), -1.0);
        assert_eq!(tanh(40.0), 1.0);
        assert_eq!(asinh(-1e-300).to_bits(), 0);
    }

    #[test]
    fn powi_integer_walk_equals_float_walk() {
        let mut st = 3u64;
        let mut next = || {
            st = st.wrapping_add(0x9E37_79B9_7F4A_7C15);
            let mut z = st;
            z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
            z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
            z ^ (z >> 31)
        };
        let mut bases = vec![
            0.0,
            -0.0,
            1.0,
            -1.0,
            2.0,
            0.5,
            1.0000001,
            0.9999999,
            1.05,
            1.0041666666666667,
        ];
        for _ in 0..400 {
            let e = (next() % 80) as i64 - 40;
            let m = (next() & ((1u64 << 52) - 1)) | (1u64 << 52);
            let b = m as f64 * 2f64.powi(e as i32 - 52);
            bases.push(if next() & 1 == 0 { b } else { -b });
        }
        let mut ns: Vec<f64> = (0..=300).map(f64::from).collect();
        for _ in 0..300 {
            ns.push((next() % 4_294_967_294) as f64);
        }
        ns.push(4_294_967_294.0);
        for &x in &bases {
            for &n in &ns {
                for n in [n, -n] {
                    assert_eq!(
                        powi_squaring(x, n).to_bits(),
                        powi_squaring_ref(x, n).to_bits(),
                        "{x:e}^{n}"
                    );
                }
            }
        }
    }

    #[test]
    fn matches_excel_samples() {
        assert_eq!(acos(0.5), 1.0471975511965976);
        assert_eq!(tanh(0.5), 0.4621171572600098);
        assert_eq!(asinh(1.0), 0.8813735870195429);
        assert_eq!(pow(8.0, 1.0 / 3.0), 1.9999999999999998);
        assert_eq!(pow(2.0, 10.0), 1024.0);
        assert_eq!(pow(10.0, -5.0), 1e-5);
        assert_eq!(pow(2.0, 0.5), std::f64::consts::SQRT_2);
        assert_eq!(pow(1.1, 10.0).to_bits(), 0x4004BFFC0C03023D);
        assert_eq!(pow(10.0, 308.0).to_bits(), 0x7FE1CCF385EBC8A0);

        assert_eq!(pow(10.0, 126.0).to_bits(), 1e126f64.to_bits() + 1);
        assert_eq!(pow(10.0, -23.0), 1.0 / 1e23);
        assert_ne!(pow(10.0, -23.0), 1e-23);
    }
}
