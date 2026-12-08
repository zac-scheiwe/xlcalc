use smallvec::SmallVec;
use std::sync::Arc;
use xlcalc_core::{Text, Value, XlError, MAX_TEXT_LEN};

type Buf = SmallVec<[u8; 128]>;

fn value_of(b: &[u8]) -> Option<Value> {
    std::str::from_utf8(b)
        .ok()
        .map(|s| Value::Text(Arc::from(s)))
}

fn ascii_slice(s: &Text, a: usize, b: usize) -> Value {
    if a == 0 && b == s.len() && !s.is_empty() {
        Value::Text(s.clone())
    } else {
        Value::Text(Arc::from(&s[a..b]))
    }
}

pub fn left_right(s: &Text, n: usize, left: bool) -> Option<Value> {
    if !s.is_ascii() {
        return None;
    }
    let n = n.min(s.len());
    Some(if left {
        ascii_slice(s, 0, n)
    } else {
        ascii_slice(s, s.len() - n, s.len())
    })
}

pub fn mid(s: &Text, start: usize, n: usize) -> Option<Value> {
    if !s.is_ascii() {
        return None;
    }
    let a = start.min(s.len());
    let b = start.saturating_add(n).min(s.len());
    Some(ascii_slice(s, a, b))
}

pub fn upper_lower(s: &Text, upper: bool) -> Option<Value> {
    if !s.is_ascii() || s.is_empty() {
        return None;
    }
    let changes = s.bytes().any(|b| {
        if upper {
            b.is_ascii_lowercase()
        } else {
            b.is_ascii_uppercase()
        }
    });
    if !changes {
        return Some(Value::Text(s.clone()));
    }
    let mut buf: Buf = s.bytes().collect();
    if upper {
        buf.make_ascii_uppercase();
    } else {
        buf.make_ascii_lowercase();
    }
    value_of(&buf)
}

pub fn trim(s: &Text) -> Option<Value> {
    let b = s.as_bytes();
    if b.is_empty() {
        return None;
    }
    let clean = b[0] != b' ' && b[b.len() - 1] != b' ' && !b.windows(2).any(|w| w == b"  ");
    if clean {
        return Some(Value::Text(s.clone()));
    }
    let mut buf: Buf = SmallVec::with_capacity(b.len());
    for w in s.split(' ').filter(|w| !w.is_empty()) {
        if !buf.is_empty() {
            buf.push(b' ');
        }
        buf.extend_from_slice(w.as_bytes());
    }
    value_of(&buf)
}

pub fn substitute(s: &Text, old: &str, new: &str, k: Option<usize>) -> Option<Value> {
    if old.is_empty()
        || s.is_empty()
        || s.len() > MAX_TEXT_LEN
        || !s.is_ascii()
        || !old.is_ascii()
        || !new.is_ascii()
    {
        return None;
    }
    let mut buf = Buf::new();
    match k {
        None => {
            let Some(first) = s.find(old) else {
                return Some(Value::Text(s.clone()));
            };
            let mut from = 0;
            let mut at = first;
            loop {
                buf.extend_from_slice(s[from..at].as_bytes());
                buf.extend_from_slice(new.as_bytes());
                from = at + old.len();
                match s[from..].find(old) {
                    Some(p) => at = from + p,
                    None => break,
                }
                if buf.len() > MAX_TEXT_LEN {
                    return None;
                }
            }
            buf.extend_from_slice(s[from..].as_bytes());
        }
        Some(k) => {
            let (mut from, mut n) = (0, 0);
            let at = loop {
                let Some(p) = s[from..].find(old) else {
                    return Some(Value::Text(s.clone()));
                };
                n += 1;
                if n == k {
                    break from + p;
                }
                from += p + 1;
            };
            buf.extend_from_slice(s[..at].as_bytes());
            buf.extend_from_slice(new.as_bytes());
            buf.extend_from_slice(s[at + old.len()..].as_bytes());
        }
    }
    if buf.len() > MAX_TEXT_LEN {
        return None;
    }
    value_of(&buf)
}

pub fn find(needle: &str, hay: &str, start: usize, search: bool) -> Option<Result<Value, XlError>> {
    if !needle.is_ascii() || !hay.is_ascii() || needle.is_empty() || start > hay.len() {
        return None;
    }
    let (n, h) = (needle.as_bytes(), hay.as_bytes());
    let at = if search {
        if needle.contains(['*', '?', '~']) {
            return None;
        }
        h[start..]
            .windows(n.len())
            .position(|w| w.eq_ignore_ascii_case(n))
    } else {
        hay[start..].find(needle)
    };
    Some(match at {
        Some(p) => Ok(Value::Number((start + p) as f64 + 1.0)),
        None => Err(XlError::VALUE),
    })
}

#[cfg(test)]
mod tests {
    use super::super::casemap;
    use super::super::text;
    use super::*;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }
        fn below(&mut self, n: usize) -> usize {
            (self.next() % n as u64) as usize
        }
    }

    const ASCII: &[char] = &[
        'a', 'b', 'k', 'K', 'e', 'E', 'z', 'Z', '1', '2', '0', ' ', ' ', ' ', '-', '*', '?', '~',
        '.', 'i', 'I', '\t', '\u{7f}', '\0',
    ];
    const WIDE: &[char] = &[
        '\u{e9}',
        '\u{301}',
        '\u{1f600}',
        '\u{10f000}',
        '\u{10f7ff}',
        '\u{130}',
        '\u{131}',
        '\u{212a}',
        '\u{df}',
        '\u{3a3}',
        '\u{a0}',
        '\u{4e2d}',
    ];

    fn text_of(r: &mut Rng, wide: bool) -> String {
        let n = match r.below(8) {
            0 => 0,
            1 => 1 + r.below(300),
            _ => 1 + r.below(8),
        };
        (0..n)
            .map(|_| {
                if wide && r.below(3) == 0 {
                    WIDE[r.below(WIDE.len())]
                } else {
                    ASCII[r.below(ASCII.len())]
                }
            })
            .collect()
    }

    fn counts(r: &mut Rng) -> usize {
        match r.below(6) {
            0 => 0,
            1 => 1_000_000_000,
            2 => usize::MAX / 2,
            _ => r.below(12),
        }
    }

    fn same(a: &Value, b: &Value) -> bool {
        format!("{a:?}") == format!("{b:?}")
    }

    #[test]
    fn ascii_case_maps_as_std() {
        for u in 0u16..128 {
            let c = u as u8 as char;
            assert_eq!(casemap::upper_unit(u), c.to_ascii_uppercase() as u16, "{u}");
            assert_eq!(
                casemap::lower_plain(u, 0),
                c.to_ascii_lowercase() as u16,
                "{u}"
            );
        }
    }

    #[test]
    fn left_right_mid_match_the_general_path() {
        let mut r = Rng(0x9e37_79b9_7f4a_7c15);
        let mut hits = 0;
        for i in 0..20_000 {
            let s: Text = text_of(&mut r, i % 2 == 0).into();
            let n = counts(&mut r);
            for left in [true, false] {
                let slow = text::left_right_general(&s, n, left);
                if let Some(f) = left_right(&s, n, left) {
                    hits += 1;
                    assert!(same(&f, &slow), "{s:?} {n} {left}: {f:?} {slow:?}");
                } else {
                    assert!(!s.is_ascii());
                }
            }
            let start = counts(&mut r);
            let slow = text::mid_general(&s, start, n);
            if let Some(f) = mid(&s, start, n) {
                assert!(same(&f, &slow), "{s:?} {start} {n}: {f:?} {slow:?}");
            } else {
                assert!(!s.is_ascii());
            }
        }
        assert!(hits > 10_000);
    }

    #[test]
    fn case_and_trim_match_the_general_path() {
        let mut r = Rng(12345);
        let mut hits = 0;
        for i in 0..20_000 {
            let s: Text = text_of(&mut r, i % 2 == 0).into();
            for upper in [true, false] {
                let slow = Value::from(text::map_case(&s, upper));
                if let Some(f) = upper_lower(&s, upper) {
                    hits += 1;
                    assert!(same(&f, &slow), "{s:?} {upper}");
                } else {
                    assert!(!s.is_ascii() || s.is_empty());
                }
            }
            let slow = Value::from(text::trim_general(&s));
            if let Some(f) = trim(&s) {
                hits += 1;
                assert!(same(&f, &slow), "{s:?}: {f:?} {slow:?}");
            } else {
                assert!(s.is_empty());
            }
        }
        assert!(hits > 20_000);
    }

    #[test]
    fn substitute_matches_the_general_path() {
        let mut r = Rng(777);
        let mut hits = 0;
        for i in 0..40_000 {
            let s: Text = text_of(&mut r, i % 4 == 0).into();
            let pick = |r: &mut Rng| -> String {
                match r.below(3) {
                    0 => {
                        let cs: Vec<char> = s.chars().collect();
                        if cs.is_empty() {
                            "k".into()
                        } else {
                            let a = r.below(cs.len());
                            let b = (a + 1 + r.below(3)).min(cs.len());
                            cs[a..b].iter().collect()
                        }
                    }
                    _ => {
                        let n = 1 + r.below(3);
                        (0..n).map(|_| ASCII[r.below(ASCII.len())]).collect()
                    }
                }
            };
            let old = pick(&mut r);
            let new = if r.below(4) == 0 {
                String::new()
            } else {
                pick(&mut r)
            };
            let k = match r.below(3) {
                0 => None,
                _ => Some(1 + r.below(4)),
            };
            let slow = text::substitute_general(&s, &old, &new, k);
            if let Some(f) = substitute(&s, &old, &new, k) {
                hits += 1;
                assert!(
                    same(&f, &slow),
                    "{s:?} {old:?} {new:?} {k:?}: {f:?} {slow:?}"
                );
            }
        }
        assert!(hits > 20_000, "{hits}");

        let s: Text = "a".repeat(30_000).into();
        assert!(substitute(&s, "a", "bb", None).is_none());
        assert!(substitute(&s, "a", "b", None).is_some());
    }

    #[test]
    fn find_matches_the_general_path() {
        let mut r = Rng(4242);
        let mut hits = 0;
        for i in 0..60_000 {
            let hay = text_of(&mut r, i % 4 == 0);
            let needle: String = if r.below(2) == 0 && !hay.is_empty() {
                let cs: Vec<char> = hay.chars().collect();
                let a = r.below(cs.len());
                let b = (a + 1 + r.below(3)).min(cs.len());
                cs[a..b].iter().collect()
            } else {
                text_of(&mut r, false).chars().take(4).collect()
            };
            if needle.is_empty() {
                continue;
            }
            let ulen = xlcalc_core::text::utf16_len(&hay);
            let start = r.below(ulen + 1);
            for search in [false, true] {
                let slow = text::find_tail(&needle, &hay, start, search);
                if let Some(f) = find(&needle, &hay, start, search) {
                    hits += 1;
                    match (&f, &slow) {
                        (Ok(a), Ok(b)) => assert!(same(a, b), "{hay:?} {needle:?} {start}"),
                        (Err(a), Err(b)) => assert_eq!(a, b),
                        _ => panic!("{hay:?} {needle:?} {start} {search}: {f:?} {slow:?}"),
                    }
                }
            }
        }
        assert!(hits > 30_000, "{hits}");
    }
}
