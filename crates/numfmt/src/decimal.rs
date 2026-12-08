use std::fmt::Write;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Dec {
    pub digits: Vec<u8>,
    pub exp: i32,
}

fn may_tie(x: f64) -> bool {
    let bits = x.to_bits();
    let (e, m) = ((bits >> 52) & 0x7ff, bits & ((1 << 52) - 1));
    if e == 0 {
        return true;
    }
    let m = m | (1 << 52);
    let p = e as i32 - 1075 + m.trailing_zeros() as i32;
    if p < 0 {
        return p >= -22;
    }
    x >= 1e15
}

fn from_f64_exact_int(x: f64) -> Option<Dec> {
    if !(1e-8..1e15).contains(&x) {
        return None;
    }
    let bits = x.to_bits();
    let m = u128::from((bits & ((1 << 52) - 1)) | (1 << 52));

    let s = 1075 - ((bits >> 52) & 0x7ff) as i32;
    if !(1..=100).contains(&s) {
        return None;
    }
    let mut e10 = x.log10().floor() as i32;
    for _ in 0..3 {
        let k = 14 - e10;
        if !(0..=22).contains(&k) {
            return None;
        }
        let num = m * 10u128.pow(k as u32);
        let mut q = (num >> s) as u64;
        let r = num & ((1u128 << s) - 1);
        if q < 100_000_000_000_000 {
            e10 -= 1;
            continue;
        }
        if q >= 1_000_000_000_000_000 {
            e10 += 1;
            continue;
        }
        let mut exp = e10;
        if r > (1u128 << (s - 1)) {
            q += 1;
            if q == 1_000_000_000_000_000 {
                q = 100_000_000_000_000;
                exp += 1;
            }
        }
        let mut digits = Vec::with_capacity(16);
        let mut n = q;
        while n.is_multiple_of(10) {
            n /= 10;
        }
        while n > 0 {
            digits.push((n % 10) as u8);
            n /= 10;
        }
        digits.reverse();
        return Some(Dec { digits, exp });
    }
    None
}

struct StackStr {
    buf: [u8; 80],
    len: usize,
}

impl StackStr {
    fn new() -> StackStr {
        StackStr {
            buf: [0; 80],
            len: 0,
        }
    }

    fn as_str(&self) -> &str {
        std::str::from_utf8(&self.buf[..self.len]).expect("ASCII")
    }
}

impl std::fmt::Write for StackStr {
    fn write_str(&mut self, s: &str) -> std::fmt::Result {
        let end = self.len + s.len();
        let dst = self.buf.get_mut(self.len..end).ok_or(std::fmt::Error)?;
        dst.copy_from_slice(s.as_bytes());
        self.len = end;
        Ok(())
    }
}

impl Dec {
    pub fn zero() -> Dec {
        Dec {
            digits: Vec::new(),
            exp: 0,
        }
    }

    pub fn is_zero(&self) -> bool {
        self.digits.is_empty()
    }

    pub fn from_f64(x: f64) -> Dec {
        let x = x.abs();
        if x == 0.0 || !x.is_finite() {
            return Dec::zero();
        }
        if let Some(d) = from_f64_exact_int(x) {
            return d;
        }

        let mut short = StackStr::new();
        let mut long = StackStr::new();
        let s: &str = if may_tie(x) {
            write!(long, "{:.40e}", x).unwrap();
            let (lm, le) = long.as_str().split_once('e').unwrap();

            if lm.as_bytes()[16] == b'5' && lm[17..].bytes().all(|b| b == b'0') {
                write!(short, "{}e{le}", &lm[..16]).unwrap();
            } else {
                write!(short, "{:.14e}", x).unwrap();
            }
            short.as_str()
        } else {
            write!(short, "{:.14e}", x).unwrap();
            short.as_str()
        };
        let (m, e) = s.split_once('e').unwrap();
        let exp: i32 = e.parse().unwrap();
        let mut digits: Vec<u8> = m
            .bytes()
            .filter(u8::is_ascii_digit)
            .map(|b| b - b'0')
            .collect();
        while digits.last() == Some(&0) {
            digits.pop();
        }
        Dec { digits, exp }
    }

    pub fn digit_at(&self, p: i32) -> u8 {
        let i = self.exp - p;
        if i < 0 || i as usize >= self.digits.len() {
            0
        } else {
            self.digits[i as usize]
        }
    }

    pub fn shifted(mut self, k: i32) -> Dec {
        if !self.is_zero() {
            self.exp += k;
        }
        self
    }

    pub fn round_to(&self, nd: i32) -> Dec {
        self.clone().rounded(nd)
    }

    pub fn rounded(self, nd: i32) -> Dec {
        if self.is_zero() {
            return self;
        }
        let keep = self.exp + nd + 1;
        if keep >= self.digits.len() as i32 {
            return self;
        }
        if keep < 0 {
            return Dec::zero();
        }
        let keep = keep as usize;
        let up = self.digits[keep] >= 5;
        let mut digits = self.digits;
        digits.truncate(keep);
        let mut exp = self.exp;
        if up {
            let mut i = digits.len();
            loop {
                if i == 0 {
                    digits.insert(0, 1);
                    exp += 1;
                    break;
                }
                i -= 1;
                if digits[i] == 9 {
                    digits[i] = 0;
                } else {
                    digits[i] += 1;
                    break;
                }
            }
        }
        while digits.last() == Some(&0) {
            digits.pop();
        }
        if digits.is_empty() {
            return Dec::zero();
        }
        Dec { digits, exp }
    }

    pub fn int_digits(&self) -> Vec<u8> {
        if self.is_zero() || self.exp < 0 {
            return Vec::new();
        }
        (0..=self.exp).rev().map(|p| self.digit_at(p)).collect()
    }

    pub fn frac_digits(&self, n: usize) -> Vec<u8> {
        (1..=n as i32).map(|p| self.digit_at(-p)).collect()
    }
}

pub fn digits_to_string(d: &[u8]) -> String {
    d.iter().map(|&x| (b'0' + x) as char).collect()
}

pub fn uint_digits(mut n: u64) -> Vec<u8> {
    if n == 0 {
        return vec![0];
    }
    let mut v = Vec::new();
    while n > 0 {
        v.push((n % 10) as u8);
        n /= 10;
    }
    v.reverse();
    v
}

#[cfg(test)]
mod tests {
    use super::*;

    fn from_f64_reference(x: f64) -> Dec {
        let x = x.abs();
        if x == 0.0 || !x.is_finite() {
            return Dec::zero();
        }
        let long = format!("{:.40e}", x);
        let (lm, le) = long.split_once('e').unwrap();
        let s = if lm.as_bytes()[16] == b'5' && lm[17..].bytes().all(|b| b == b'0') {
            format!("{}e{le}", &lm[..16])
        } else {
            format!("{:.14e}", x)
        };
        let (m, e) = s.split_once('e').unwrap();
        let exp: i32 = e.parse().unwrap();
        let mut digits: Vec<u8> = m
            .bytes()
            .filter(u8::is_ascii_digit)
            .map(|b| b - b'0')
            .collect();
        while digits.last() == Some(&0) {
            digits.pop();
        }
        Dec { digits, exp }
    }

    #[test]
    fn tie_filter_matches_the_exact_expansion() {
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        let check = |x: f64| assert_eq!(Dec::from_f64(x), from_f64_reference(x), "{x:e}");
        for i in 0..400_000u64 {
            let r = next();
            check(f64::from_bits(r & 0x7fff_ffff_ffff_ffff));

            let m = (r >> 20) % (1 << (1 + i % 53));
            let p = (next() % 120) as i32 - 80;
            check(m as f64 * 2f64.powi(p));
            check((next() % 10_000_000) as f64 / 1024.0 + (next() % 5) as f64 * 1e15);
            check((next() >> 11) as f64 + 0.5);
            check((next() % 1_000_000_000) as f64 / 3.0);
        }

        for _ in 0..150_000u64 {
            let r = next();
            let e = (r % 60) as i32 - 28;
            check((next() >> 11) as f64 / 9007199254740992.0 * 10f64.powi(e) * 9.0 + 10f64.powi(e));
            check((next() % 1_000_000) as f64 / 7.0);
            check((next() % 100_000_000) as f64 * 1.5 / 3.0);
            check(((next() % 1000) as f64 + 0.5) * 2f64.powi((next() % 40) as i32 - 30));
            check(f64::from_bits(0x3e45_798e_e230_8c3a ^ (next() & 0xff_ffff)));
        }
        for e in -12..18 {
            for d in [
                1.0,
                9.999999999999998,
                9.99999999999999,
                9.999999999999995,
                1.000000000000005,
            ] {
                let x = d * 10f64.powi(e);
                for k in 0..40 {
                    let mut y = x;
                    for _ in 0..k {
                        y = f64::from_bits(y.to_bits() + 1);
                    }
                    check(y);
                    check(f64::from_bits(x.to_bits().wrapping_sub(k)));
                }
            }
        }
        for k in 0..30 {
            check(2.0 - 2f64.powi(-k));
            check(707106781186441.5 + k as f64);
            check(1.999969482421875 * 2f64.powi(k - 15));
        }
    }

    #[test]
    fn rounding_is_decimal() {
        let d = Dec::from_f64(1.005).round_to(2);
        assert_eq!((d.digits.clone(), d.exp), (vec![1, 0, 1], 0));
        let d = Dec::from_f64(999.995).round_to(2);
        assert_eq!((d.digits.clone(), d.exp), (vec![1], 3));
        let d = Dec::from_f64(0.4).round_to(0);
        assert!(d.is_zero());
        let d = Dec::from_f64(0.6).round_to(0);
        assert_eq!((d.digits.clone(), d.exp), (vec![1], 0));
        let d = Dec::from_f64(1234.5).round_to(-2);
        assert_eq!((d.digits.clone(), d.exp), (vec![1, 2], 3));
    }
}
