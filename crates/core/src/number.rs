use std::cmp::Ordering;

#[inline]
pub fn normalize(n: f64) -> f64 {
    if n == 0.0 {
        0.0
    } else {
        n
    }
}

#[inline]
pub fn flush_subnormal(n: f64) -> f64 {
    if n != 0.0 && n.abs() < f64::MIN_POSITIVE {
        0.0
    } else {
        n
    }
}

fn binary_exponent(x: f64) -> i32 {
    ((x.to_bits() >> 52) & 0x7ff) as i32
}

pub fn snap_add(a: f64, b: f64, r: f64) -> f64 {
    if r == 0.0 || !r.is_finite() {
        return r;
    }
    let big = a.abs().max(b.abs());
    if big == 0.0 {
        return r;
    }
    if binary_exponent(big) - binary_exponent(r) >= 50 {
        0.0
    } else {
        r
    }
}

pub fn round15(x: f64) -> f64 {
    if x == 0.0 || !x.is_finite() {
        return x;
    }

    let long = format!("{:.15e}", x);
    let (mant, exp) = long.split_once('e').unwrap_or((&long, "0"));
    if mant.ends_with('5') {
        let exact = format!("{:.60e}", x);
        let (m60, _) = exact.split_once('e').unwrap_or((&exact, "0"));
        if m60[mant.len()..].bytes().all(|b| b == b'0') {
            let digits: String = mant.chars().filter(char::is_ascii_digit).collect();
            let head: u64 = digits[..15].parse().unwrap_or(0);
            let e: i32 = exp.parse().unwrap_or(0);
            let sign = if x < 0.0 { "-" } else { "" };
            return format!("{sign}{}e{}", head + 1, e - 14)
                .parse()
                .unwrap_or(x);
        }
    }
    let short = format!("{:.14e}", x);
    let v: f64 = short.parse().unwrap_or(x);
    if x.abs() >= f64::MIN_POSITIVE && v.abs() < f64::MIN_POSITIVE {
        let (mant, exp) = short.split_once('e').unwrap_or((&short, "0"));
        let digits: u64 = mant
            .bytes()
            .filter(u8::is_ascii_digit)
            .fold(0, |a, b| a * 10 + u64::from(b - b'0'));
        let k = exp.parse::<i64>().unwrap_or(0) - 14;
        return match pack_decimal_parts(digits, k) {
            Ok((0, frac)) => f64::from_bits(frac).copysign(x),
            Ok(_) | Err(_) => 0.0,
        };
    }
    v
}

pub fn cmp_numbers(a: f64, b: f64) -> Ordering {
    if a == b {
        return Ordering::Equal;
    }
    let exp = |x: f64| ((x.to_bits() >> 52) & 0x7ff) as u32;
    let near = ((exp(b) + 2) & 0x7ff).wrapping_sub(exp(a)) < 5;

    if near && (a - b).abs() > 1e-13 * a.abs().max(b.abs()) && a.is_finite() && b.is_finite() {
        return a.partial_cmp(&b).unwrap_or(Ordering::Equal);
    }
    let (a, b) = if near {
        (round15(a), round15(b))
    } else {
        (a, b)
    };
    a.partial_cmp(&b).unwrap_or(Ordering::Equal)
}

pub fn parse_literal(s: &str) -> Option<f64> {
    let b = s.as_bytes();

    if (1..=15).contains(&b.len()) && b.iter().all(u8::is_ascii_digit) {
        let n = b.iter().fold(0u64, |n, &c| n * 10 + u64::from(c - b'0'));
        if n == 0 {
            return Some(0.0);
        }
        let v = pack_decimal(n, 0);
        return v.is_finite().then(|| flush_subnormal(v));
    }
    let mut i = 0;
    let mut digits = String::with_capacity(20);
    let mut point_pos: Option<usize> = None;
    let mut any_digit = false;
    while i < b.len() {
        match b[i] {
            c @ b'0'..=b'9' => {
                any_digit = true;
                digits.push(c as char);
            }
            b'.' if point_pos.is_none() => point_pos = Some(digits.len()),
            _ => break,
        }
        i += 1;
    }
    if !any_digit {
        return None;
    }
    let mut exp: i64 = 0;
    if i < b.len() && (b[i] == b'e' || b[i] == b'E') {
        i += 1;
        let neg = match b.get(i) {
            Some(b'-') => {
                i += 1;
                true
            }
            Some(b'+') => {
                i += 1;
                false
            }
            _ => false,
        };
        let es = i;
        while i < b.len() && b[i].is_ascii_digit() {
            exp = (exp * 10 + (b[i] - b'0') as i64).min(100_000);
            i += 1;
        }
        if es == i {
            return None;
        }
        if neg {
            exp = -exp;
        }
    }
    if i != b.len() {
        return None;
    }
    let int_len = point_pos.unwrap_or(digits.len()) as i64;

    let first_sig = digits.bytes().position(|c| c != b'0');
    let Some(first_sig) = first_sig else {
        return (-308..=308).contains(&exp).then_some(0.0);
    };
    let sig: String = digits[first_sig..].chars().take(15).collect();

    let dec_exp = int_len - first_sig as i64 + exp - sig.len() as i64;

    let sci_exp = dec_exp + sig.len() as i64 - 1;
    if !(-309..=307).contains(&sci_exp) {
        return None;
    }
    let v = pack_decimal(sig.parse().ok()?, dec_exp);
    if !v.is_finite() {
        return None;
    }
    Some(flush_subnormal(v))
}

pub fn tento(n: u32) -> f64 {
    if n >= 309 {
        return f64::INFINITY;
    }
    pack_decimal(1, i64::from(n))
}

pub fn pack_decimal(d: u64, k: i64) -> f64 {
    match pack_decimal_parts(d, k) {
        Ok((biased, frac)) if biased >= 1 => f64::from_bits(((biased as u64) << 52) | frac),
        Ok(_) => 0.0,
        Err(v) => v,
    }
}

fn pack_decimal_parts(d: u64, k: i64) -> Result<(i64, u64), f64> {
    if d == 0 {
        return Err(0.0);
    }
    let lz = d.leading_zeros();
    let (mut m, mut e) = (d << lz, -(lz as i64));
    let a = k.unsigned_abs();
    let (lo, mid) = if k > 0 {
        (&POS_LO, &POS_MID)
    } else {
        (&NEG_LO, &NEG_MID)
    };
    let mut pieces = Vec::with_capacity(3);
    if !a.is_multiple_of(16) {
        pieces.push(lo[(a % 16 - 1) as usize]);
    }
    if !(a / 16).is_multiple_of(16) {
        pieces.push(mid[((a / 16) % 16 - 1) as usize]);
    }
    if a >= 256 {
        if a >= 512 {
            return Err(if k > 0 { f64::INFINITY } else { 0.0 });
        }
        pieces.push(mid[15]);
    }
    for (cm, ce) in pieces {
        let p = (m as u128) * (cm as u128);
        let sh = if p >> 127 != 0 { 64 } else { 63 };
        let mut hi = (p >> sh) as u64;
        let rem = p & ((1u128 << sh) - 1);
        let half = 1u128 << (sh - 1);
        if rem > half || (rem == half && hi & 1 == 1) {
            hi = hi.wrapping_add(1);
            if hi == 0 {
                hi = 1 << 63;
                e += 1;
            }
        }
        m = hi;
        e += ce as i64 + sh as i64;
    }
    let low = m & 0x7FF;
    let mut mm = m >> 11;
    if low > 0x400 || (low == 0x400 && mm & 1 == 1) {
        mm += 1;
        if mm == 1 << 53 {
            mm >>= 1;
            e += 1;
        }
    }

    let biased = e + 11 + 52 + 1023;
    if biased >= 2047 {
        return Err(f64::INFINITY);
    }
    Ok((biased, mm & ((1 << 52) - 1)))
}

const POS_LO: [(u64, i32); 15] = [
    (0xA000000000000000, -60),
    (0xC800000000000000, -57),
    (0xFA00000000000000, -54),
    (0x9C40000000000000, -50),
    (0xC350000000000000, -47),
    (0xF424000000000000, -44),
    (0x9896800000000000, -40),
    (0xBEBC200000000000, -37),
    (0xEE6B280000000000, -34),
    (0x9502F90000000000, -30),
    (0xBA43B74000000000, -27),
    (0xE8D4A51000000000, -24),
    (0x9184E72A00000000, -20),
    (0xB5E620F480000000, -17),
    (0xE35FA931A0000000, -14),
];
const NEG_LO: [(u64, i32); 15] = [
    (0xCCCCCCCCCCCCCCCD, -67),
    (0xA3D70A3D70A3D70A, -70),
    (0x83126E978D4FDF3B, -73),
    (0xD1B71758E219652C, -77),
    (0xA7C5AC471B478423, -80),
    (0x8637BD05AF6C69B6, -83),
    (0xD6BF94D5E57A42BC, -87),
    (0xABCC77118461CEFD, -90),
    (0x89705F4136B4A597, -93),
    (0xDBE6FECEBDEDD5BF, -97),
    (0xAFEBFF0BCB24AAFF, -100),
    (0x8CBCCC096F5088CC, -103),
    (0xE12E13424BB40E13, -107),
    (0xB424DC35095CD80F, -110),
    (0x901D7CF73AB0ACD9, -113),
];

const POS_MID: [(u64, i32); 16] = [
    (0x8E1BC9BF04000000, -10),
    (0x9DC5ADA82B70B59E, 43),
    (0xAF298D050E4395D7, 96),
    (0xC2781F49FFCFA6D5, 149),
    (0xD7E77A8F87DAF7FC, 202),
    (0xEFB3AB16C59B14A3, 255),
    (0x850FADC09923329E, 309),
    (0x93BA47C980E98CE0, 362),
    (0xA402B9C5A8D3A6E7, 415),
    (0xB616A12B7FE617AA, 468),
    (0xCA28A291859BBF93, 521),
    (0xE070F78D3927556B, 574),
    (0xF92E0C3537826146, 627),
    (0x8A5296FFE33CC930, 681),
    (0x9991A6F3D6BF1766, 734),
    (0xAA7EEBFB9DF9DE8E, 787),
];
const NEG_MID: [(u64, i32); 16] = [
    (0xE69594BEC44DE15B, -117),
    (0xCFB11EAD453994BA, -170),
    (0xBB127C53B17EC159, -223),
    (0xA87FEA27A539E9A5, -276),
    (0x97C560BA6B0919A6, -329),
    (0x88B402F7FD75539B, -382),
    (0xF64335BCF065D37D, -436),
    (0xDDD0467C64BCE4A1, -489),
    (0xC7CABA6E7C5382C9, -542),
    (0xB3F4E093DB73A093, -595),
    (0xA21727DB38CB0030, -648),
    (0x91FF83775423CC06, -701),
    (0x8380DEA93DA4BC60, -754),
    (0xECE53CEC4A314EBE, -808),
    (0xD5605FCDCF32E1D7, -861),
    (0xC0314325637A193A, -914),
];

pub fn unpack_digits15(x: f64) -> (String, i32) {
    let (d, exp) = unpack_digits15_ascii(x);
    (String::from_utf8(d.to_vec()).expect("ASCII digits"), exp)
}

pub fn unpack_digits15_ascii(x: f64) -> ([u8; 15], i32) {
    let a = x.abs();
    if let Some(r) = unpack15_exact(a) {
        return r;
    }
    let (s, exp) = unpack_digits15_fmt(a);
    let mut d = [b'0'; 15];
    d.copy_from_slice(&s.as_bytes()[..15]);
    (d, exp)
}

fn unpack15_exact(a: f64) -> Option<([u8; 15], i32)> {
    if !(1e-8..1e15).contains(&a) {
        return None;
    }
    let bits = a.to_bits();
    let m = u128::from((bits & ((1 << 52) - 1)) | (1 << 52));

    let s = 1075 - ((bits >> 52) & 0x7ff) as i32;
    if !(1..=100).contains(&s) {
        return None;
    }

    let e2 = 52 - s;
    let mut e10 = (f64::from(e2) * std::f64::consts::LOG10_2).floor() as i32;
    for _ in 0..3 {
        let k = 14 - e10;
        if !(0..=22).contains(&k) {
            return None;
        }
        let num = m * 10u128.pow(k as u32);
        let mut q = (num >> s) as u64;
        if q < 100_000_000_000_000 {
            e10 -= 1;
            continue;
        }
        if q >= 1_000_000_000_000_000 {
            e10 += 1;
            continue;
        }

        let rem = num & ((1u128 << s) - 1);
        let mut exp = e10;
        if rem > 1u128 << (s - 1) {
            q += 1;
            if q == 1_000_000_000_000_000 {
                q = 100_000_000_000_000;
                exp += 1;
            }
        }
        let mut d = [b'0'; 15];
        for slot in d.iter_mut().rev() {
            *slot = b'0' + (q % 10) as u8;
            q /= 10;
        }
        return Some((d, exp));
    }
    None
}

fn unpack_digits15_fmt(a: f64) -> (String, i32) {
    let s16 = format!("{:.15e}", a);
    if let Some((m16, e16)) = s16.split_once('e') {
        let b = m16.as_bytes();

        if b.len() == 17 && b[16] != b'5' {
            let mut d: [u8; 15] = [0; 15];
            d[0] = b[0];
            d[1..15].copy_from_slice(&b[2..16]);
            let mut exp: i32 = e16.parse().unwrap();
            if b[16] > b'5' {
                let mut i = 15;
                loop {
                    if i == 0 {
                        d = [b'0'; 15];
                        d[0] = b'1';
                        exp += 1;
                        break;
                    }
                    i -= 1;
                    if d[i] == b'9' {
                        d[i] = b'0';
                    } else {
                        d[i] += 1;
                        break;
                    }
                }
            }
            return (String::from_utf8(d.to_vec()).unwrap(), exp);
        }
    }
    unpack_digits15_slow(a)
}

fn unpack_digits15_slow(x: f64) -> (String, i32) {
    let a = x.abs();
    let s = format!("{:.14e}", a);
    let (mant, exp) = s.split_once('e').unwrap();
    let mut exp: i32 = exp.parse().unwrap();
    let mut digits: String = mant.chars().filter(|c| c.is_ascii_digit()).collect();
    let long = format!("{:.15e}", a);
    let (lmant, lexp) = long.split_once('e').unwrap();
    if lmant.ends_with('5') {
        let exact = format!("{:.60e}", a);
        let (m60, _) = exact.split_once('e').unwrap();
        if m60[lmant.len()..].bytes().all(|b| b == b'0') {
            digits = lmant.chars().filter(|c| c.is_ascii_digit()).collect();
            digits.truncate(15);
            exp = lexp.parse().unwrap();
        }
    }
    (digits, exp)
}

fn digits15(x: f64) -> (String, i32) {
    if !x.is_finite() {
        return ("0".into(), 0);
    }
    let (mut digits, exp) = unpack_digits15(x);
    while digits.len() > 1 && digits.ends_with('0') {
        digits.pop();
    }
    (digits, exp)
}

fn round_digits(digits: &str, n: usize) -> (String, bool) {
    let b = digits.as_bytes();
    let mut v: Vec<u8> = b[..n].to_vec();
    let mut carry = false;
    if b[n] >= b'5' {
        let mut i = n;
        loop {
            if i == 0 {
                v.insert(0, b'1');
                v.pop();
                carry = true;
                break;
            }
            i -= 1;
            if v[i] == b'9' {
                v[i] = b'0';
            } else {
                v[i] += 1;
                break;
            }
        }
    }
    let mut s = String::from_utf8(v).unwrap();
    while s.len() > 1 && s.ends_with('0') {
        s.pop();
    }
    (s, carry)
}

fn fixed_from_digits(digits: &str, exp: i32) -> String {
    let n = digits.len() as i32;
    if exp >= 0 {
        if exp + 1 >= n {
            let mut s = digits.to_string();
            s.extend(std::iter::repeat_n('0', (exp + 1 - n) as usize));
            s
        } else {
            let split = (exp + 1) as usize;
            format!("{}.{}", &digits[..split], &digits[split..])
        }
    } else {
        let zeros = (-exp - 1) as usize;
        let mut s = String::with_capacity(2 + zeros + digits.len());
        s.push_str("0.");
        s.extend(std::iter::repeat_n('0', zeros));
        s.push_str(digits);
        s
    }
}

fn scientific_from_digits(digits: &str, exp: i32) -> String {
    let mut s = String::with_capacity(digits.len() + 6);
    s.push_str(&digits[..1]);
    if digits.len() > 1 {
        s.push('.');
        s.push_str(&digits[1..]);
    }
    s.push('E');
    s.push(if exp < 0 { '-' } else { '+' });
    s.push_str(&format!("{:02}", exp.abs()));
    s
}

pub fn format_literal(x: f64) -> String {
    if x == 0.0 {
        return "0".to_string();
    }

    if x.fract() == 0.0 && x.abs() < 1e15 {
        return (x as i64).to_string();
    }
    let (digits, exp) = digits15(x);
    let fixed = fixed_from_digits(&digits, exp);
    let body = if fixed.len() <= 21 {
        fixed
    } else {
        scientific_from_digits(&digits, exp)
    };
    if x < 0.0 {
        format!("-{body}")
    } else {
        body
    }
}

fn short_decimal(x: f64) -> Option<String> {
    const P: [f64; 7] = [1.0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6];
    let a = x.abs();
    if !(1e-6..1e9).contains(&a) {
        return None;
    }
    for (k, &p) in P.iter().enumerate().skip(1) {
        let r = (a * p).round();

        if r / p == a {
            let mut n = r as u64;
            if n.is_multiple_of(10) {
                return None;
            }
            let mut buf = [0u8; 24];
            let mut i = buf.len();
            let mut d = 0;
            while n > 0 || d <= k {
                if d == k {
                    i -= 1;
                    buf[i] = b'.';
                }
                i -= 1;
                buf[i] = b'0' + (n % 10) as u8;
                n /= 10;
                d += 1;
            }
            let body = std::str::from_utf8(&buf[i..]).ok()?;
            let mut s = String::with_capacity(body.len() + 1);
            if x < 0.0 {
                s.push('-');
            }
            s.push_str(body);
            return Some(s);
        }
    }
    None
}

#[inline]
pub fn general_int(x: f64) -> Option<i64> {
    (x.abs() < 1e15 && x == x.trunc()).then_some(x as i64)
}

pub fn format_general(x: f64) -> String {
    if let Some(i) = general_int(x) {
        return i.to_string();
    }
    if let Some(s) = short_decimal(x) {
        return s;
    }
    let (mut digits, mut exp) = digits15(x);
    if exp.abs() >= 99 && digits.len() == 15 {
        let (d, carry) = round_digits(&digits, 14);
        digits = d;
        exp += carry as i32;
    }
    let fixed = fixed_from_digits(&digits, exp);
    let body = if fixed.len() <= 20 {
        fixed
    } else {
        scientific_from_digits(&digits, exp)
    };
    if x < 0.0 {
        format!("-{body}")
    } else {
        body
    }
}

#[inline]
pub fn sfix(x: f64) -> i64 {
    if x.is_nan() {
        return i32::MIN as i64;
    }
    let s = crate::x87::add(x, 2147483648.0);
    if s < 0.0 {
        return i32::MIN as i64;
    }
    let f = s.floor();
    if f >= 4294967296.0 {
        return i32::MAX as i64;
    }
    f as i64 - 2147483648
}

#[inline]
pub fn ffuzz(x: f64) -> f64 {
    sfix(x) as f64
}

#[cfg(test)]
mod tests {

    #[test]
    fn short_decimal_matches_digit_path() {
        let slow = |x: f64| {
            let (d, e) = super::digits15(x);
            let body = super::fixed_from_digits(&d, e);
            if x < 0.0 {
                format!("-{body}")
            } else {
                body
            }
        };
        let mut seed = 99u64;
        let mut hits = 0;
        for i in 0..400_000u64 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let k = (i % 8) as i32;
            let digits = 1 + (seed >> 40) % 15;
            let n = (seed >> 3) % 10u64.pow(digits as u32);
            let mut x = n as f64 / 10f64.powi(k);
            if seed & 1 == 1 {
                x = -x;
            }

            for v in [x, f64::from_bits(x.to_bits() + 1), x * 1.1, x * 0.1 + 0.2] {
                if v == 0.0 || !v.is_finite() || v.fract() == 0.0 {
                    continue;
                }
                if let Some(s) = super::short_decimal(v) {
                    hits += 1;
                    assert_eq!(s, slow(v), "{v:e}");
                }
            }
        }
        assert!(hits > 100_000, "{hits}");
        for v in [
            0.5,
            1234.5,
            0.05,
            0.000001,
            999999999.999999,
            0.1 + 0.2,
            1e-7,
        ] {
            if let Some(s) = super::short_decimal(v) {
                assert_eq!(s, slow(v));
            }
        }
    }

    #[test]
    #[allow(clippy::excessive_precision)]
    fn unpack_fast_path_matches_slow_path() {
        let mut seed = 5u64;
        let mut xs = vec![
            0.5,
            0.1,
            1e-300,
            1e300,
            9.999999999999999e22,
            999999999999999.5,
            1234.5,
            0.99999999999999995,
            9.9999999999999995,
            1e15 + 0.5,
            4.35,
            2.675,
            1.0 / 3.0,
            f64::MIN_POSITIVE,
            5e-324,
            f64::MAX,
        ];
        for _ in 0..200_000 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let bits = f64::from_bits(seed >> 1);
            if bits.is_finite() {
                xs.push(bits);
            }
            let q = ((seed >> 20) % 100_000_000) as f64
                / [8.0, 10.0, 1e3, 1e5, 1e7][(seed % 5) as usize];
            xs.push(q);
            xs.push(q * 1e9 + 0.5);
            xs.push(q * 1e-7);
        }
        for x in xs {
            assert_eq!(
                super::unpack_digits15(x),
                super::unpack_digits15_slow(x),
                "{x:e}"
            );
        }
    }

    #[test]
    fn whole_number_shortcut_matches_digit_path() {
        let slow = |x: f64| {
            let (d, e) = super::digits15(x);
            let body = super::fixed_from_digits(&d, e);
            if x < 0.0 {
                format!("-{body}")
            } else {
                body
            }
        };
        let mut seed = 11u64;
        let mut xs = vec![
            1.0,
            -1.0,
            7.0,
            10.0,
            100.0,
            999_999_999_999_999.0,
            -999_999_999_999_999.0,
            1e15,
            123456789012345.0,
        ];
        for _ in 0..20_000 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let bits = (seed >> 33) % 50;
            let v = ((seed >> 7) & ((1u64 << bits) - 1)) as f64;
            xs.push(v);
            xs.push(-v);
        }
        for x in xs {
            if x != 0.0 && x.abs() < 1e15 {
                assert_eq!(super::format_general(x), slow(x), "{x}");
            }
        }
    }

    #[test]
    fn plain_digits_shortcut_matches_general_path() {
        let mut seed = 7u64;
        let mut texts = vec![
            "0".to_string(),
            "000".into(),
            "007".into(),
            "999999999999999".into(),
        ];
        for _ in 0..20_000 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let len = 1 + (seed >> 59) as usize % 15;
            let mut t = String::new();
            for k in 0..len {
                seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
                t.push(char::from(
                    b'0' + ((seed >> 40) % if k == 0 { 3 } else { 10 }) as u8,
                ));
            }
            texts.push(t);
        }
        for t in texts {
            let fast = super::parse_literal(&t).map(f64::to_bits);
            let slow = super::parse_literal(&format!("{t}E0")).map(f64::to_bits);
            assert_eq!(fast, slow, "{t}");
        }
    }

    #[test]
    fn cmp_numbers_shortcut_matches_rounding() {
        let slow = |a: f64, b: f64| {
            if a == b {
                return Ordering::Equal;
            }
            let exp = |x: f64| ((x.to_bits() >> 52) & 0x7ff) as u32;
            if ((exp(b) + 2) & 0x7ff).wrapping_sub(exp(a)) < 5 {
                round15(a)
                    .partial_cmp(&round15(b))
                    .unwrap_or(Ordering::Equal)
            } else {
                a.partial_cmp(&b).unwrap_or(Ordering::Equal)
            }
        };
        let mut x = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = || {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            x
        };
        for _ in 0..200_000 {
            let a = f64::from_bits((next() & 0x800f_ffff_ffff_ffff) | ((1020 + next() % 8) << 52));
            let k =
                [0.0, 1e-16, 1e-15, 5e-15, 1e-14, 1e-13, 2e-13, 1e-12, 1e-3][(next() % 9) as usize];
            let sign = if next() & 1 == 0 { 1.0 } else { -1.0 };
            let b = a * (1.0 + sign * k * (next() % 1000) as f64 / 500.0);
            assert_eq!(cmp_numbers(a, b), slow(a, b), "{a:e} {b:e}");
        }
    }

    use super::*;

    #[test]
    fn literals_truncate_to_15_digits() {
        assert_eq!(parse_literal("1234567890123456"), Some(1234567890123450.0));
        assert_eq!(
            parse_literal("0.99999999999999999"),
            Some(0.999999999999999)
        );
        assert_eq!(parse_literal("1E-16"), Some(1e-16));
        assert_eq!(parse_literal(".5"), Some(0.5));
        assert_eq!(parse_literal("1E-320"), None);
        assert_eq!(parse_literal("1E-309"), Some(0.0));
        assert_eq!(parse_literal("1E-310"), None);
        assert_eq!(parse_literal("0E308"), Some(0.0));
        assert_eq!(parse_literal("0E309"), None);
        assert_eq!(parse_literal("1E+309"), None);
        assert_eq!(parse_literal("1E+308"), None);
        assert_eq!(
            parse_literal("9.99999999999999E+307"),
            Some(9.99999999999999e307)
        );
        assert_eq!(parse_literal("2.2250738585072E-308"), Some(0.0));
        assert_eq!(parse_literal("1e"), None);
    }

    #[test]
    fn general_matches_excel() {
        let cases: &[(f64, &str)] = &[
            (1.0 / 3.0, "0.333333333333333"),
            (1e15, "1000000000000000"),
            (1e19, "10000000000000000000"),
            (1e20, "1E+20"),
            (1.23456789012345e20, "1.23456789012345E+20"),
            (1e-18, "0.000000000000000001"),
            (1.5e-18, "1.5E-18"),
            (1.5e-17, "0.000000000000000015"),
            (1.23456789012345e-5, "1.23456789012345E-05"),
            (0.000123456789012345, "0.000123456789012345"),
            (2f64.sqrt(), "1.4142135623731"),
            (200.0 / 3.0, "66.6666666666667"),
            (-0.5, "-0.5"),
            (1e100, "1E+100"),
        ];
        for (x, want) in cases {
            assert_eq!(format_general(*x), *want, "for {x:e}");
        }
    }

    #[test]
    fn exact_ties_truncate_in_the_unpack_string() {
        assert_eq!(format_general(1000000000000005.0), "1000000000000000");
        assert_eq!(format_general(-1000000000000005.0), "-1000000000000000");
        assert_eq!(format_general(999999999999999.5), "999999999999999");
        assert_eq!(format_general(-999999999999999.5), "-999999999999999");
        assert_eq!(format_general(5.0 * 222222222222223.0), "1111111111111110");
        assert_eq!(format_general(0.1000213623046875), "0.100021362304687");
        assert_eq!(format_general(0.1000518798828125), "0.100051879882812");
        assert_eq!(format_general(2.0 / 3.0), "0.666666666666667");
    }

    #[test]
    fn snapping_and_comparison() {
        let a = 0.1 + 0.2;
        assert_eq!(snap_add(a, -0.3, a - 0.3), 0.0);
        let b = 1.0 + 2f64.powi(-49);
        assert_ne!(snap_add(b, -1.0, b - 1.0), 0.0);
        assert_eq!(cmp_numbers(1.0, 1.0 + 2f64.powi(-48)), Ordering::Equal);
        assert_eq!(cmp_numbers(1.0, 1.0 + 2f64.powi(-46)), Ordering::Less);
        assert_eq!(cmp_numbers(0.0, 2f64.powi(-1000)), Ordering::Less);
    }

    #[test]
    fn unpack15_exact_matches_rendering() {
        let mut seed = 0x853c_49e6_748f_ea9bu64;
        let mut next = || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        let mut hits = 0u32;
        let mut check = |x: f64| {
            let a = x.abs();
            if !a.is_finite() || a == 0.0 {
                return;
            }
            if let Some((d, e)) = super::unpack15_exact(a) {
                hits += 1;
                let (s, e2) = super::unpack_digits15_fmt(a);
                assert_eq!(
                    (std::str::from_utf8(&d).unwrap(), e),
                    (s.as_str(), e2),
                    "{a:e}"
                );
            }
        };
        for _ in 0..300_000 {
            let e = (next() % 26) as i32 - 9;
            check((next() >> 11) as f64 / 9007199254740992.0 * 10f64.powi(e) * 9.0 + 10f64.powi(e));
            check((next() % 100_000) as f64 * 0.01);
            check((next() % 1_000_000) as f64 / 7.0);
            check(((next() % 316) as f64).sqrt() * ((next() % 1000) as f64 + 1.0).ln());
            check((next() % 1_000_000_000_000_000) as f64);
            check(f64::from_bits(next() & 0x7fff_ffff_ffff_ffff));

            let q = 100_000_000_000_000 + next() % 900_000_000_000_000;
            let t = (next() % 3 + 4) as f64;
            check((q as f64 * 10.0 + t) * 10f64.powi(e - 15));

            check(q as f64 + 0.5);
            check((q as f64 + 0.5) / 1024.0);

            let tie = (q as f64 * 10.0 + 5.0) * 10f64.powi(e - 15);
            for k in 1..4u64 {
                check(f64::from_bits(tie.to_bits() + k));
                check(f64::from_bits(tie.to_bits() - k));
            }
        }
        for e in -9..16 {
            for base in [
                1.0,
                9.999_999_999_999_99,
                9.999_999_999_999_995,
                1.000_000_000_000_005,
            ] {
                let x = base * 10f64.powi(e);
                for k in 0..50u64 {
                    check(f64::from_bits(x.to_bits() + k));
                    check(f64::from_bits(x.to_bits() - k));
                }
            }
        }
        assert!(hits > 3_000_000, "{hits}");
    }
}
