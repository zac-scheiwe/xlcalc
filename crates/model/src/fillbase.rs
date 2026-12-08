use xlcalc_core::datetime::days_in_month;
use xlcalc_core::x87;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum FillType {
    Default,
    Copy,
    Series,
    Formats,
    Values,
    Days,
    Weekdays,
    Months,
    Years,
    Linear,
    Growth,
}

impl FillType {
    pub fn parse(s: &str) -> Option<FillType> {
        Some(match s.to_ascii_lowercase().as_str() {
            "default" | "" => FillType::Default,
            "copy" => FillType::Copy,
            "series" => FillType::Series,
            "formats" => FillType::Formats,
            "values" => FillType::Values,
            "days" => FillType::Days,
            "weekdays" => FillType::Weekdays,
            "months" => FillType::Months,
            "years" => FillType::Years,
            "linear" => FillType::Linear,
            "growth" => FillType::Growth,
            _ => return None,
        })
    }
}

pub fn round15(x: f64) -> f64 {
    if !x.is_finite() || x == 0.0 {
        return x;
    }
    format!("{:.14e}", x).parse().unwrap_or(x)
}

pub fn powi87(r: f64, n: f64) -> f64 {
    let mut e = n as u64;
    let (mut sq, mut acc) = (r, 1.0);
    while e > 0 {
        if e & 1 == 1 {
            acc = x87::mul(acc, sq);
        }
        e >>= 1;
        if e > 0 {
            sq = x87::mul(sq, sq);
        }
    }
    acc
}

pub fn dim(sys: xlcalc_core::datetime::DateSystem, y: i64, m: u32) -> u32 {
    if sys == xlcalc_core::datetime::DateSystem::D1900 && y == 1900 && m == 2 {
        29
    } else {
        days_in_month(y, m)
    }
}
