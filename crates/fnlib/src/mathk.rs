use xlcalc_core::number;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum RoundMode {
    HalfAway,
    Up,
    Down,
}

pub fn round_decimal(x: f64, digits: i32, mode: RoundMode) -> f64 {
    if x == 0.0 || !x.is_finite() {
        return x;
    }
    let (mut ds, exp) = number::unpack_digits15_ascii(x);
    for d in &mut ds {
        *d -= b'0';
    }

    let keep = (exp + 1).wrapping_add(digits);
    if keep >= ds.len() as i32 {
        let d = ds.iter().fold(0u64, |a, &b| a * 10 + u64::from(b));
        return number::normalize(x.signum() * number::pack_decimal(d, i64::from(exp) - 14));
    }
    let sign = x.signum();
    if keep < 0 {
        return match mode {
            RoundMode::Up => sign * 10f64.powi(-digits),
            _ => 0.0,
        };
    }
    let keep = keep as usize;
    let rest = &ds[keep..];
    let bump = match mode {
        RoundMode::HalfAway => rest[0] >= 5,
        RoundMode::Up => rest.iter().any(|&d| d != 0),
        RoundMode::Down => false,
    };
    let mut kept: smallvec::SmallVec<[u8; 16]> = smallvec::SmallVec::from_slice(&ds[..keep]);
    let last_weight = exp - keep as i32 + 1;

    let parse = |digits: &[u8], w: i32| -> f64 {
        let d = digits.iter().fold(0u64, |a, &d| a * 10 + u64::from(d));
        number::pack_decimal(d, i64::from(w))
    };
    if bump && mode == RoundMode::Up {
        let v = parse(&kept, last_weight) + parse(&[1], last_weight);
        return number::normalize(sign * v);
    }
    if bump {
        let mut i = kept.len();
        loop {
            if i == 0 {
                kept.insert(0, 1);
                break;
            }
            i -= 1;
            if kept[i] == 9 {
                kept[i] = 0;
            } else {
                kept[i] += 1;
                break;
            }
        }
    }
    if kept.is_empty() {
        return 0.0;
    }

    let v = parse(&kept, last_weight);
    number::normalize(sign * v)
}

pub fn xl_combin(n: f64, k: f64) -> f64 {
    let k = k.min(n - k);
    if k == 0.0 {
        return 1.0;
    }
    let mut acc = 1.0f64;
    let mut j = 2.0;
    while j <= k {
        acc = xlcalc_core::x87::mul(acc, xlcalc_core::x87::div(n - k + j - 1.0, j));
        j += 1.0;
    }
    xlcalc_core::x87::mul(acc, n)
}
