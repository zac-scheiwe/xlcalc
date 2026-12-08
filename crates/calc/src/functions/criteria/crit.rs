use std::cmp::Ordering;
use std::collections::HashMap;
use std::sync::Arc;

use crate::eval::EvalCtx;
use xlcalc_core::number::cmp_numbers;
use xlcalc_core::text::{compare_ci, eq_ci, utf16_len};
use xlcalc_core::{Text, Value, XlError};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Op {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

impl Op {
    fn holds(self, o: Ordering) -> bool {
        match self {
            Op::Eq => o == Ordering::Equal,
            Op::Ne => o != Ordering::Equal,
            Op::Lt => o == Ordering::Less,
            Op::Le => o != Ordering::Greater,
            Op::Gt => o == Ordering::Greater,
            Op::Ge => o != Ordering::Less,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Flavor {
    Ifs,

    Database,
}

#[derive(Clone, Debug)]
enum Target {
    Num(f64),
    Bool(bool),
    Err(XlError),

    ErrOther,
    Text {
        text: Text,
        pattern: Option<Pattern>,

        alnum: bool,
    },

    EmptyBare,

    Empty,
}

#[derive(Clone, Debug)]
pub struct Criterion {
    op: Op,
    target: Target,
}

#[derive(Default)]
pub struct CritMemo {
    stamp: (u32, u8, i64, usize),
    map: HashMap<(bool, Text), Result<Arc<Criterion>, XlError>>,
}

const MEMO_LIMIT: usize = 4096;

const MAX_CRITERION_LEN: usize = 255;

impl Criterion {
    pub fn parse(ctx: &EvalCtx, v: &Value, flavor: Flavor) -> Result<Criterion, XlError> {
        let eq = |target| Ok(Criterion { op: Op::Eq, target });
        match v {
            Value::Number(n) => eq(Target::Num(*n)),
            Value::Blank => eq(Target::Num(0.0)),
            Value::Bool(b) => eq(Target::Bool(*b)),
            Value::Error(e) => eq(Target::Err(*e)),
            Value::Text(s) => Self::parse_text(ctx, s, flavor),
            Value::Array(_) => Err(XlError::VALUE),

            Value::Lambda(_) => Ok(Criterion {
                op: Op::Lt,
                target: Target::Empty,
            }),
        }
    }

    pub fn parse_memo(ctx: &EvalCtx, v: &Value, flavor: Flavor) -> Result<Arc<Criterion>, XlError> {
        let Value::Text(t) = v else {
            return Self::parse(ctx, v, flavor).map(Arc::new);
        };
        let stamp = (
            ctx.wb.calc.state.pass,
            ctx.wb.model.settings.date_system as u8,
            ctx.wb.calc.state.current_year,
            std::ptr::from_ref(ctx.locale) as usize,
        );
        let key = (flavor == Flavor::Database, t.clone());
        let Ok(mut memo) = ctx.wb.calc.state.crit_memo.lock() else {
            return Self::parse(ctx, v, flavor).map(Arc::new);
        };
        if memo.stamp != stamp || memo.map.len() >= MEMO_LIMIT {
            memo.map.clear();
            memo.stamp = stamp;
        }
        if let Some(hit) = memo.map.get(&key) {
            return hit.clone();
        }
        drop(memo);
        let parsed = Self::parse(ctx, v, flavor).map(Arc::new);
        if let Ok(mut memo) = ctx.wb.calc.state.crit_memo.lock() {
            if memo.stamp == stamp {
                memo.map.insert(key, parsed.clone());
            }
        }
        parsed
    }

    fn parse_text(ctx: &EvalCtx, s: &Text, flavor: Flavor) -> Result<Criterion, XlError> {
        let cut;
        let s = if s.len() > MAX_CRITERION_LEN && utf16_len(s) > MAX_CRITERION_LEN {
            if flavor == Flavor::Ifs {
                return Err(XlError::VALUE);
            }

            let mut units = 0;
            let end = s
                .char_indices()
                .find(|&(_, c)| {
                    units += xlcalc_core::text::wide::char_units(c);
                    units > MAX_CRITERION_LEN
                })
                .map_or(s.len(), |(i, _)| i);
            cut = Text::from(&s[..end]);
            &cut
        } else {
            s
        };
        let (op, rest, bare) = if let Some(r) = s.strip_prefix("<=") {
            (Op::Le, r, false)
        } else if let Some(r) = s.strip_prefix(">=") {
            (Op::Ge, r, false)
        } else if let Some(r) = s.strip_prefix("<>") {
            (Op::Ne, r, false)
        } else if let Some(r) = s.strip_prefix('<') {
            (Op::Lt, r, false)
        } else if let Some(r) = s.strip_prefix('>') {
            (Op::Gt, r, false)
        } else if let Some(r) = s.strip_prefix('=') {
            (Op::Eq, r, false)
        } else {
            (Op::Eq, &s[..], true)
        };
        let prefix = bare && flavor == Flavor::Database;
        let target = if rest.is_empty() {
            if prefix {
                Target::Text {
                    text: Text::from(""),
                    pattern: Some(Pattern::new("*")),
                    alnum: false,
                }
            } else if bare {
                Target::EmptyBare
            } else {
                Target::Empty
            }
        } else if let Some(n) = criterion_number(ctx, rest) {
            Target::Num(n)
        } else if rest.eq_ignore_ascii_case("TRUE") {
            Target::Bool(true)
        } else if rest.eq_ignore_ascii_case("FALSE") {
            Target::Bool(false)
        } else if let Some(e) = XlError::parse(rest).filter(|e| *e <= XlError::GETTING_DATA) {
            Target::Err(e)
        } else if XlError::parse(rest).is_some()
            || ["#CIRC!", "#PYTHON!", "#TIMEOUT!"]
                .iter()
                .any(|n| n.eq_ignore_ascii_case(rest))
        {
            Target::ErrOther
        } else {
            let pattern = if prefix {
                let mut p = rest.to_string();
                p.push('*');
                Some(Pattern::new(&p))
            } else if matches!(op, Op::Eq | Op::Ne) && Pattern::has_wildcards(rest) {
                Some(Pattern::new(rest))
            } else {
                None
            };
            Target::Text {
                text: Text::from(rest),
                pattern,
                alnum: !rest.is_empty() && rest.bytes().all(|b| b.is_ascii_alphanumeric()),
            }
        };
        Ok(Criterion { op, target })
    }

    pub fn num_target(&self) -> Option<(Op, f64)> {
        match self.target {
            Target::Num(x) if x.is_finite() => Some((self.op, x)),
            _ => None,
        }
    }

    pub fn text_query(&self) -> Option<(Op, TextQuery<'_>)> {
        let Target::Text { text, pattern, .. } = &self.target else {
            return None;
        };
        Some((
            self.op,
            match (self.op, pattern) {
                (Op::Eq | Op::Ne, Some(p)) => TextQuery::Pattern(p),
                _ => TextQuery::Plain(text),
            },
        ))
    }

    pub fn matches(&self, ctx: &EvalCtx, v: &Value) -> bool {
        match &self.target {
            Target::Num(x) => match self.op {
                Op::Eq => match v {
                    Value::Number(n) => cmp_num(*n, *x) == Ordering::Equal,
                    Value::Text(_) => ctx
                        .to_number(v)
                        .is_ok_and(|n| cmp_numbers(n, *x) == Ordering::Equal),
                    _ => false,
                },
                Op::Ne => !matches!(v, Value::Number(n) if cmp_num(*n, *x) == Ordering::Equal),
                op => matches!(v, Value::Number(n) if op.holds(cmp_num(*n, *x))),
            },
            Target::Bool(b) => match (self.op, v) {
                (Op::Ne, Value::Bool(c)) => c != b,
                (Op::Ne, _) => true,
                (op, Value::Bool(c)) => op.holds(c.cmp(b)),
                _ => false,
            },
            Target::Err(e) => match (self.op, v) {
                (Op::Ne, Value::Error(c)) => c != e,
                (Op::Ne, _) => true,
                (op, Value::Error(c)) => op.holds(c.cmp(e)),
                _ => false,
            },
            Target::ErrOther => matches!(self.op, Op::Ne),
            Target::Text {
                text,
                pattern,
                alnum,
            } => {
                let equal = || match v {
                    Value::Text(t) => match pattern {
                        Some(p) => p.matches(t),
                        None if *alnum => eq_ci_alnum(t, text),
                        None => eq_ci(t, text),
                    },
                    _ => false,
                };
                match self.op {
                    Op::Eq => equal(),
                    Op::Ne => !equal(),
                    op => matches!(v, Value::Text(t) if op.holds(compare_ci(t, text))),
                }
            }
            Target::EmptyBare => match v {
                Value::Blank => true,
                Value::Text(t) => t.is_empty(),
                _ => false,
            },
            Target::Empty => match self.op {
                Op::Eq => v.is_blank(),
                Op::Ne => !v.is_blank(),
                _ => false,
            },
        }
    }
}

pub enum TextQuery<'a> {
    Plain(&'a str),

    Pattern(&'a Pattern),
}

#[inline]
pub fn far(n: f64, x: f64) -> bool {
    n.is_finite() && (n - x).abs() > 3e-13 * x.abs()
}

#[inline]
pub fn cmp_num(n: f64, x: f64) -> Ordering {
    if far(n, x) {
        if n < x {
            Ordering::Less
        } else {
            Ordering::Greater
        }
    } else {
        cmp_numbers(n, x)
    }
}

#[inline]
fn eq_ci_alnum(t: &str, c: &str) -> bool {
    let (tb, cb) = (t.as_bytes(), c.as_bytes());
    if tb.len() == cb.len() {
        if tb.eq_ignore_ascii_case(cb) {
            return true;
        }
        if t.is_ascii() {
            return false;
        }
    } else if tb.iter().all(|&b| (0x20..0x7f).contains(&b)) {
        return false;
    }
    eq_ci(t, c)
}

fn criterion_number(ctx: &EvalCtx, s: &str) -> Option<f64> {
    if s.starts_with('\u{a0}') || s.ends_with('\u{a0}') {
        return None;
    }
    ctx.to_number(&Value::Text(Text::from(s))).ok()
}

#[derive(Clone, Debug)]
pub struct Pattern {
    toks: Vec<Tok>,
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Tok {
    Lit(char),
    One,
    Any,
}

pub fn fold_text(text: &str) -> Vec<char> {
    text.chars().map(fold).collect()
}

fn fold(c: char) -> char {
    if c.is_ascii() {
        return c.to_ascii_lowercase();
    }
    xlcalc_core::text::lower_char(c)
}

impl Pattern {
    pub fn has_wildcards(s: &str) -> bool {
        s.contains(['*', '?'])
    }

    pub fn new(pattern: &str) -> Pattern {
        let mut toks = Vec::new();
        let mut it = pattern.chars();
        while let Some(c) = it.next() {
            match c {
                '~' => {
                    if let Some(n) = it.next() {
                        toks.push(Tok::Lit(fold(n)));
                    }
                }
                '*' => {
                    if toks.last() != Some(&Tok::Any) {
                        toks.push(Tok::Any);
                    }
                }
                '?' => toks.push(Tok::One),
                c => toks.push(Tok::Lit(fold(c))),
            }
        }
        Pattern { toks }
    }

    pub fn matches(&self, text: &str) -> bool {
        if text.is_ascii() {
            return self.run(text.as_bytes(), |b, c| {
                char::from(b.to_ascii_lowercase()) == c
            });
        }
        self.matches_folded(&fold_text(text))
    }

    pub fn literal_shape(&self) -> Option<(String, bool)> {
        let (lits, star) = match self.toks.split_last() {
            Some((Tok::Any, rest)) => (rest, true),
            _ => (&self.toks[..], false),
        };
        let mut s = String::new();
        for t in lits {
            match t {
                Tok::Lit(c) => s.push(*c),
                _ => return None,
            }
        }
        Some((s, star))
    }

    pub fn matches_folded(&self, text: &[char]) -> bool {
        self.run(text, |a, c| a == c)
    }

    fn run<T: Copy>(&self, text: &[T], eq: impl Fn(T, char) -> bool) -> bool {
        let (mut t, mut p) = (0usize, 0usize);
        let mut star: Option<(usize, usize)> = None;
        loop {
            if p == self.toks.len() {
                if t == text.len() {
                    return true;
                }
            } else {
                match self.toks[p] {
                    Tok::Any => {
                        star = Some((p, t));
                        p += 1;
                        continue;
                    }
                    Tok::One if t < text.len() => {
                        t += 1;
                        p += 1;
                        continue;
                    }
                    Tok::Lit(c) if t < text.len() && eq(text[t], c) => {
                        t += 1;
                        p += 1;
                        continue;
                    }
                    _ => {}
                }
            }
            match star {
                Some((sp, st)) if st < text.len() => {
                    star = Some((sp, st + 1));
                    p = sp + 1;
                    t = st + 1;
                }
                _ => return false,
            }
        }
    }
}

pub fn truthy(v: &Value) -> bool {
    match v {
        Value::Bool(b) => *b,
        Value::Number(n) => *n != 0.0,
        Value::Text(s) => s.eq_ignore_ascii_case("TRUE"),
        Value::Array(a) => truthy(&a.data[0]),
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }
    }

    #[test]
    fn cmp_num_matches_cmp_numbers() {
        let mut g = Rng(0x1234_5678_9abc_def1);
        let specials = [
            0.0,
            -0.0,
            0.1 + 0.2,
            0.3,
            1.0,
            -1.0,
            f64::MAX,
            f64::MIN,
            f64::MIN_POSITIVE,
            5e-324,
            -5e-324,
            1e-300,
            1e300,
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::NAN,
            123456789012345.0,
            1234567890123456.0,
        ];
        let ks = [
            0.0,
            1e-17,
            1e-16,
            1e-15,
            5e-15,
            9e-14,
            1e-13,
            1.0000001e-13,
            2e-13,
            2.9e-13,
            3e-13,
            3.1e-13,
            1e-12,
            1e-9,
            1e-3,
            0.5,
            1.0,
            3.0,
        ];
        for i in 0..4_000_000u32 {
            let x = match g.next() % 5 {
                0 => specials[(g.next() % specials.len() as u64) as usize],
                1 => f64::from_bits(g.next()),
                2 => (g.next() % 2000) as f64 / 8.0 - 100.0,
                3 => f64::from_bits(
                    (g.next() & 0x800f_ffff_ffff_ffff) | ((1015 + g.next() % 20) << 52),
                ),
                _ => ((g.next() % 1_000_000) as f64) * 1e-3,
            };
            let k = ks[(g.next() % ks.len() as u64) as usize];
            let sign = if g.next() & 1 == 0 { 1.0 } else { -1.0 };
            let u = (g.next() % 2001) as f64 / 1000.0;
            let n = match g.next() % 6 {
                0 => specials[(g.next() % specials.len() as u64) as usize],
                1 => x * (1.0 + sign * k * u),
                2 => x + sign * k * u * x.abs(),
                3 => f64::from_bits(x.to_bits().wrapping_add(g.next() % 64).wrapping_sub(32)),
                4 => {
                    let r = (x * 1e15).round() / 1e15;
                    r + sign * k * u * r.abs()
                }
                _ => x,
            };
            assert_eq!(
                cmp_num(n, x),
                cmp_numbers(n, x),
                "{i}: n={n:e} x={x:e} ({:#x} {:#x})",
                n.to_bits(),
                x.to_bits()
            );
        }
    }

    #[test]
    fn eq_ci_alnum_matches_eq_ci() {
        let mut g = Rng(0x0fed_cba9_8765_4321);
        let alpha: Vec<char> = "abAB09 -'_.\u{1}\u{7f}\u{ad}\u{df}sS\u{e6}\u{200d}zZ"
            .chars()
            .collect();
        let alnum: Vec<char> = "abAB09zZsS".chars().collect();
        for _ in 0..2_000_000 {
            let c: String = (0..1 + g.next() % 5)
                .map(|_| alnum[(g.next() % alnum.len() as u64) as usize])
                .collect();
            let t: String = if g.next().is_multiple_of(3) {
                c.chars()
                    .map(|ch| {
                        if g.next() & 1 == 0 {
                            ch.to_ascii_uppercase()
                        } else {
                            ch
                        }
                    })
                    .collect()
            } else {
                (0..g.next() % 7)
                    .map(|_| alpha[(g.next() % alpha.len() as u64) as usize])
                    .collect()
            };
            assert_eq!(eq_ci_alnum(&t, &c), eq_ci(&t, &c), "{t:?} {c:?}");
        }
    }

    fn oracle(p: &Pattern, text: &str) -> bool {
        let text = fold_text(text);
        let (mut t, mut i) = (0usize, 0usize);
        let mut star: Option<(usize, usize)> = None;
        loop {
            if i == p.toks.len() {
                if t == text.len() {
                    return true;
                }
            } else {
                match p.toks[i] {
                    Tok::Any => {
                        star = Some((i, t));
                        i += 1;
                        continue;
                    }
                    Tok::One if t < text.len() => {
                        t += 1;
                        i += 1;
                        continue;
                    }
                    Tok::Lit(c) if t < text.len() && text[t] == c => {
                        t += 1;
                        i += 1;
                        continue;
                    }
                    _ => {}
                }
            }
            match star {
                Some((sp, st)) if st < text.len() => {
                    star = Some((sp, st + 1));
                    i = sp + 1;
                    t = st + 1;
                }
                _ => return false,
            }
        }
    }

    #[test]
    fn pattern_matches_the_oracle() {
        let mut g = Rng(0x9e37_79b9_7f4a_7c15);
        let text_alpha: Vec<char> = "abAB kKsS_-\u{c9}\u{e9}\u{c4}\u{e4}\u{df}\u{1e9e}\u{212a}\u{17f}\u{130}\u{131}iI\u{1c5}\u{1c6}\u{1c4}\u{3a3}\u{3c3}\u{3c2}\u{ad}\u{301}\u{a0}*?~\u{1F600}\u{10400}\u{10428}\u{13a0}\u{ab70}"
            .chars()
            .collect();
        let pat_alpha: Vec<char> = {
            let mut v = text_alpha.clone();
            v.extend(['*', '*', '?', '~', '~', 'a', 'b']);
            v
        };
        let pick = |g: &mut Rng, a: &[char], n: u64| -> String {
            (0..g.next() % n)
                .map(|_| a[(g.next() % a.len() as u64) as usize])
                .collect()
        };
        for i in 0..300_000u32 {
            let p = pick(&mut g, &pat_alpha, 8);
            let pat = Pattern::new(&p);
            for _ in 0..4 {
                let t = pick(&mut g, &text_alpha, 9);
                assert_eq!(pat.matches(&t), oracle(&pat, &t), "{i}: {p:?} vs {t:?}");
                assert_eq!(
                    pat.matches(&t),
                    pat.matches_folded(&fold_text(&t)),
                    "{p:?} {t:?}"
                );
            }
        }
    }

    fn m(p: &str, t: &str) -> bool {
        Pattern::new(p).matches(t)
    }

    #[test]
    fn wildcards() {
        assert!(m("a*b", "a*b"));
        assert!(m("a*b", "aXYb"));
        assert!(m("~x*", "x"));
        assert!(!m("~x*", "~x"));
        assert!(m("~~x*", "~x"));
        assert!(m("*~", "anything"));
        assert!(m("a~*", "a*"));
        assert!(!m("a~*", "ab"));
        assert!(m("?~", "z"));
        assert!(m("APPLE*", "apple pie"));
        assert!(m("äöü*", "ÄÖÜ äöü"));
        assert!(m("*", ""));
        assert!(!m("?*", ""));
    }
}
