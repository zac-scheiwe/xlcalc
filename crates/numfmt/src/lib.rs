mod ampm_elapsed;
mod calendars;
mod calendars_cn;
mod calendars_he;
mod codelen;
mod compare;
pub use compare::{compile_for_compare, Compiled};
mod dbnum;
pub mod decimal;
mod displayed;
mod fracden;
pub use displayed::{EditClass, LimPrec};
pub mod fillfmt;
mod general;
mod locales;
mod locales_more;
mod parse;
mod readback;
mod render;

pub use general::{
    format_general_cell, format_general_cell_by, format_general_width, general_best_fit,
    general_display_flag, TEXT_GENERAL_WIDTH,
};
pub use readback::{
    designators, digits_with_date, quote_ampm, readback_spelling, spelled_for_parse,
    typed_elapsed_ok, Designators,
};
pub use render::{FILL_MARK, GENERAL_MARK, SPACE_MARK};

use xlcalc_core::{datetime, locale, number, text, x87};

use crate::datetime::DateSystem;
use crate::locale::Locale;
use xlcalc_core::{Value, XlError};

pub struct FixedDigits {
    digits: [u8; 20],
    len: usize,

    exp: i32,
}

impl FixedDigits {
    pub fn new(x: f64, decimals: i32) -> FixedDigits {
        let a = x.abs();
        let mut f = FixedDigits {
            digits: [0; 20],
            len: 0,
            exp: 0,
        };
        if a < 1e15 && a.fract() == 0.0 {
            let mut n = a as u64;
            if n == 0 {
                return f;
            }
            while n.is_multiple_of(10) {
                n /= 10;
                f.exp += 1;
            }
            let mut tmp = [0u8; 20];
            let mut k = tmp.len();
            while n > 0 {
                k -= 1;
                tmp[k] = (n % 10) as u8;
                n /= 10;
            }
            f.len = tmp.len() - k;
            f.digits[..f.len].copy_from_slice(&tmp[k..]);
            f.exp += f.len as i32 - 1;
        } else {
            let d = decimal::Dec::from_f64(a);
            f.len = d.digits.len();
            f.digits[..f.len].copy_from_slice(&d.digits);
            f.exp = d.exp;
        }
        f.round(decimals);
        f
    }

    fn round(&mut self, nd: i32) {
        if self.len == 0 {
            return;
        }
        let keep = self.exp + nd + 1;
        if keep >= self.len as i32 {
            return;
        }
        if keep < 0 {
            self.len = 0;
            return;
        }
        let keep = keep as usize;
        let up = self.digits[keep] >= 5;
        self.len = keep;
        if up {
            let mut i = self.len;
            loop {
                if i == 0 {
                    self.digits.copy_within(0..self.len, 1);
                    self.digits[0] = 1;
                    self.len += 1;
                    self.exp += 1;
                    break;
                }
                i -= 1;
                if self.digits[i] == 9 {
                    self.digits[i] = 0;
                } else {
                    self.digits[i] += 1;
                    break;
                }
            }
        }
        while self.len > 0 && self.digits[self.len - 1] == 0 {
            self.len -= 1;
        }
    }

    pub fn is_zero(&self) -> bool {
        self.len == 0
    }

    fn digit_at(&self, p: i32) -> u8 {
        let i = self.exp - p;
        if i < 0 || i as usize >= self.len {
            0
        } else {
            self.digits[i as usize]
        }
    }

    pub fn write<A: smallvec::Array<Item = u8>>(
        &self,
        decimals: i32,
        grouping: bool,
        loc: &Locale,
        out: &mut smallvec::SmallVec<A>,
    ) {
        let mut sep = [0u8; 4];
        let sep = loc.thousands_sep.encode_utf8(&mut sep).as_bytes();
        let top = if self.len == 0 || self.exp < 0 {
            0
        } else {
            self.exp
        };
        out.reserve(top as usize * 4 / 3 + decimals.max(0) as usize + 3);
        for p in (0..=top).rev() {
            out.push(b'0' + self.digit_at(p));
            if grouping && p > 0 && p % 3 == 0 {
                out.extend_from_slice(sep);
            }
        }
        if decimals > 0 {
            let mut dsep = [0u8; 4];
            out.extend_from_slice(loc.decimal_sep.encode_utf8(&mut dsep).as_bytes());
            for p in 1..=decimals {
                out.push(b'0' + self.digit_at(-p));
            }
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Color {
    Black,
    Blue,
    Cyan,
    Green,
    Magenta,
    Red,
    White,
    Yellow,

    Indexed(u8),
}

#[derive(Clone, Debug, PartialEq)]
pub struct Rendered {
    pub text: String,

    pub color: Option<Color>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Cmp {
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
    Ne,
}

impl Cmp {
    fn test(self, x: f64, b: f64) -> bool {
        match self {
            Cmp::Lt => x < b,
            Cmp::Le => x <= b,
            Cmp::Gt => x > b,
            Cmp::Ge => x >= b,
            Cmp::Eq => x == b,
            Cmp::Ne => x != b,
        }
    }
}

pub struct NumberHeader {
    pub scientific: bool,

    pub frac_digits: usize,

    pub grouping: bool,

    pub scale: i32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ElapsedUnit {
    Hours,
    Minutes,
    Seconds,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StrictDate {
    Plain,

    Elapsed(ElapsedUnit),
}

#[derive(Clone, Debug)]
pub struct NumberFormat {
    pub sections: Vec<parse::Section>,

    pub text_section: Option<usize>,

    pub numeric: usize,

    pub code_lens: Vec<Option<u32>>,
}

impl NumberFormat {
    pub fn parse(code: &str) -> Result<NumberFormat, XlError> {
        parse::parse_format(code).ok_or(XlError::VALUE)
    }

    pub fn parse_stored(code: &str) -> Result<NumberFormat, XlError> {
        parse::parse_stored(code).ok_or(XlError::VALUE)
    }

    pub fn general() -> NumberFormat {
        NumberFormat::parse("General").expect("General parses")
    }

    pub fn format(&self, v: &Value, loc: &Locale, ds: DateSystem) -> Result<Rendered, XlError> {
        match v {
            Value::Number(n) => self.format_number(*n, loc, ds),
            Value::Blank => self.format_number(0.0, loc, ds),
            Value::Text(s) => self.format_text(s, loc),
            Value::Bool(b) => self.format_text(if *b { "TRUE" } else { "FALSE" }, loc),
            Value::Error(e) => Err(*e),
            Value::Array(_) => Err(XlError::VALUE),
            Value::Lambda(_) => Err(XlError::CALC),
        }
    }

    pub fn number_header(&self) -> Option<NumberHeader> {
        match &self.sections.first()?.body {
            parse::Body::Number(l) if l.n_int + l.n_frac > 0 => Some(NumberHeader {
                scientific: false,
                frac_digits: l.n_frac,
                grouping: l.grouping,
                scale: l.scale,
            }),
            parse::Body::Sci(l) if l.n_int + l.n_frac > 0 => Some(NumberHeader {
                scientific: true,
                frac_digits: l.n_frac,
                grouping: l.grouping,
                scale: 0,
            }),
            _ => None,
        }
    }

    pub fn date_op_classes(&self) -> Option<Vec<u8>> {
        use parse::DateTok as D;
        let section = self.sections.iter().find(|s| match &s.body {
            parse::Body::Literal(items) => !items.is_empty(),
            _ => true,
        })?;
        let parse::Body::Date(layout) = &section.body else {
            return None;
        };
        let marks_at = |k: usize| layout.day_marks.iter().filter(move |&&m| m == k);
        let mut classes = Vec::new();
        for k in 0..=layout.items.len() {
            classes.extend(marks_at(k).map(|_| 13));
            let class = match layout.items.get(k) {
                Some(parse::Item::Date(d)) => match d {
                    D::Day(_) => 13,
                    D::Month(_) => 17,
                    D::Hour(_) | D::Hour12(_) => 21,
                    D::Minute(_) => 23,
                    D::Second(_) => 25,
                    D::Year(_) | D::Buddhist(_) => 27,
                    D::AmPm(_) => 34,
                    D::EYear(_) | D::Era(_) => 53,
                    D::SubSec(_)
                    | D::ElapsedH(_)
                    | D::ElapsedM(_)
                    | D::ElapsedS(_)
                    | D::LeftH(_)
                    | D::LeftM(_)
                    | D::LeftS(_)
                    | D::General(_)
                    | D::AmPmCjk => continue,
                },
                _ => continue,
            };
            classes.push(class);
        }
        classes.truncate(8);
        Some(classes)
    }

    pub fn format_number(&self, x: f64, loc: &Locale, ds: DateSystem) -> Result<Rendered, XlError> {
        render::render_number(self, x, loc, ds, false)
    }

    pub fn digits_of_tag(&self, text: &str) -> String {
        render::digits_of_tag(self, text)
    }

    pub fn format_cell_number(
        &self,
        x: f64,
        loc: &Locale,
        ds: DateSystem,
    ) -> Result<Rendered, XlError> {
        render::render_number(self, x, loc, ds, true)
    }

    pub fn format_cell_text(&self, s: &str, loc: &Locale) -> Result<Rendered, XlError> {
        render::render_text(self, s, loc, true)
    }

    pub fn format_vba(&self, x: f64, loc: &Locale) -> Result<Rendered, XlError> {
        render::render_number(self, x, loc, DateSystem::Vba, false)
    }

    pub fn format_text(&self, s: &str, loc: &Locale) -> Result<Rendered, XlError> {
        render::render_text(self, s, loc, false)
    }

    pub fn is_date(&self) -> bool {
        self.sections
            .first()
            .is_some_and(|s| matches!(s.body, parse::Body::Date(_)))
    }

    pub fn strict_date(&self) -> Option<StrictDate> {
        let mut any = false;
        for s in &self.sections {
            let parse::Body::Date(d) = &s.body else {
                continue;
            };
            any = true;
            for it in &d.items {
                match it {
                    parse::Item::Date(parse::DateTok::ElapsedH(_)) => {
                        return Some(StrictDate::Elapsed(ElapsedUnit::Hours))
                    }
                    parse::Item::Date(parse::DateTok::ElapsedM(_)) => {
                        return Some(StrictDate::Elapsed(ElapsedUnit::Minutes))
                    }
                    parse::Item::Date(parse::DateTok::ElapsedS(_)) => {
                        return Some(StrictDate::Elapsed(ElapsedUnit::Seconds))
                    }
                    _ => {}
                }
            }
        }
        any.then_some(StrictDate::Plain)
    }
}

#[cfg(test)]
mod tests;
