use std::cmp::Ordering;
use std::sync::OnceLock;

static BLOB: &[u8] = include_bytes!("collate_table.bin");

struct Table {
    off: Vec<u32>,
}

fn table() -> &'static Table {
    static T: OnceLock<Table> = OnceLock::new();
    T.get_or_init(|| {
        let mut off = Vec::with_capacity(0x10000);
        let mut pos = 0usize;
        for _ in 0..0x10000 {
            off.push(pos as u32);
            if BLOB[pos] == 0xff {
                pos += 1;
            } else {
                pos += 2 + BLOB[pos + 1] as usize;
                for _ in 0..3 {
                    pos += 1 + BLOB[pos] as usize;
                }
                pos += 1 + BLOB[pos] as usize;
            }
        }
        debug_assert_eq!(pos, BLOB.len());
        Table { off }
    })
}

struct Rec<'a> {
    n: usize,
    p: &'a [u8],
    d: &'a [u8],
    w: &'a [u8],
    x: &'a [u8],
    s: Option<[u8; 2]>,
}

fn rec(cp: u16) -> Option<Rec<'static>> {
    let mut pos = table().off[cp as usize] as usize;
    if BLOB[pos] == 0xff {
        return None;
    }
    let n = BLOB[pos] as usize;
    pos += 1;
    let mut part = || {
        let len = BLOB[pos] as usize;
        let s = &BLOB[pos + 1..pos + 1 + len];
        pos += 1 + len;
        s
    };
    let p = part();
    let d = part();
    let w = part();
    let x = part();
    let s = part();
    Some(Rec {
        n,
        p,
        d,
        w,
        x,
        s: (s.len() == 2).then(|| [s[0], s[1]]),
    })
}

struct Supp {
    p: [u8; 4],
    d: [u8; 2],
    w: [u8; 2],
}

fn supp(cp: u32) -> Supp {
    let (pre, base, d, w) = if cp < 0x20000 {
        (0xb0u8, 0x10000u32, 0x3fu8, 0x27u8)
    } else {
        (0xfe, 0x20000, 0x3e, 0x26)
    };
    let a = 2 + ((cp - base) >> 10) as u8;
    let n = (cp & 0x3ff) + 45458;
    Supp {
        p: [pre, a, (n / 254) as u8 + 2, (n % 254) as u8 + 2],
        d: [d, 0x3f],
        w: [w, 0x27],
    }
}

type Bytes = smallvec::SmallVec<[u8; 24]>;

#[derive(Default)]
struct Key {
    p: Bytes,
    d: Bytes,
    w: Bytes,
    x: Bytes,
    s: Bytes,
    slots: usize,

    lead: bool,
}

impl Key {
    fn clear(&mut self) {
        self.p.clear();
        self.d.clear();
        self.w.clear();
        self.x.clear();
        self.s.clear();
        self.slots = 0;
        self.lead = false;
    }

    fn build(&mut self, s: &str, primary_only: bool) {
        self.clear();
        for ch in s.chars() {
            let cp = ch as u32;

            let digraph: &[u16] = match cp {
                0x309F => &[0x3088, 0x308A],
                0x30FF => &[0x30B3, 0x30C8],
                _ => &[],
            };
            if !digraph.is_empty() {
                for &u in digraph {
                    if let Some(r) = rec(u) {
                        self.add(&r, primary_only);
                    }
                }
            } else if cp < 0x10000 {
                if let Some(r) = rec(cp as u16) {
                    self.add(&r, primary_only);
                }
            } else {
                let sp = supp(cp);
                self.add(
                    &Rec {
                        n: 2,
                        p: &sp.p,
                        d: &sp.d,
                        w: &sp.w,
                        x: &[],
                        s: None,
                    },
                    primary_only,
                );
            }
        }

        if self.p.is_empty() {
            self.lead = false;
        }
    }

    fn add(&mut self, r: &Rec, primary_only: bool) {
        if !r.p.is_empty() {
            self.p.extend_from_slice(r.p);
            if !primary_only {
                for (v, e) in [(&mut self.d, r.d), (&mut self.w, r.w)] {
                    for i in 0..r.n {
                        v.push(*e.get(i).unwrap_or(&2));
                    }
                }
            }
            self.x.extend_from_slice(r.x);
            self.slots += r.n;
        } else if !primary_only {
            self.lead |= self.slots == 0 && !r.d.is_empty();

            for (v, e) in [(&mut self.d, r.d), (&mut self.w, r.w)] {
                if let Some(&b) = e.first() {
                    if v.is_empty() {
                        v.push(0);
                    }
                    let l = v.last_mut().unwrap();
                    *l = l.wrapping_add(b);
                }
            }
        }
        if !primary_only {
            if let Some(sw) = r.s {
                let pos = 0xffffu16.wrapping_sub(self.slots.min(0xffff) as u16);
                self.s.extend_from_slice(&pos.to_be_bytes());
                self.s.extend_from_slice(&sw);
            }
        }
    }

    fn finish(&mut self) -> Vec<u8> {
        for v in [&mut self.d, &mut self.w] {
            while v.last() == Some(&2) {
                v.pop();
            }
        }
        let mut k = self.p.to_vec();
        for part in [&self.d, &self.w, &self.x, &self.s] {
            k.push(1);
            k.extend_from_slice(part);
        }
        k.push(0);
        k
    }
}

#[cfg(test)]
pub fn sort_key(s: &str) -> Vec<u8> {
    let mut k = Key::default();
    k.build(s, false);
    k.finish()
}

fn key_parts(s: &str) -> (Vec<u8>, Vec<u8>, bool) {
    let mut k = Key::default();
    k.build(s, false);
    let full = k.finish();

    let cut = full.len() - 1 - k.s.len() - 1;
    (full[..cut].to_vec(), k.s.to_vec(), k.lead)
}

fn primaries(s: &str) -> Vec<u8> {
    let mut k = Key::default();
    k.build(s, true);
    k.p.into_vec()
}

fn case_levels(s: &str) -> Vec<u8> {
    let mut v = Vec::new();
    for ch in s.chars() {
        let cp = ch as u32;
        let (n, has_p) = if cp < 0x10000 {
            match rec(cp as u16) {
                Some(r) => (r.n, !r.p.is_empty()),
                None => (0, false),
            }
        } else {
            (2, true)
        };
        if has_p {
            v.extend(std::iter::repeat_n(u8::from(ch.is_uppercase()), n));
        }
    }
    v
}

pub fn compare_match_case(a: &str, b: &str) -> Ordering {
    let (pa, sa, la) = key_parts(a);
    let (pb, sb, lb) = key_parts(b);
    let (ppa, ppb) = (primaries(a), primaries(b));
    let lead = if ppa == ppb {
        la.cmp(&lb)
    } else {
        Ordering::Equal
    };
    lead.then_with(|| pa.cmp(&pb))
        .then_with(|| case_levels(a).cmp(&case_levels(b)))
        .then_with(|| sa.cmp(&sb))
}

pub fn key_bytes(s: &str) -> Vec<u8> {
    let mut k = Key::default();
    k.build(s, false);
    let mut bytes = k.finish();
    bytes.push(u8::from(k.lead));
    bytes
}

pub fn trailing_ignorable(s: &str) -> usize {
    s.chars()
        .rev()
        .take_while(|&c| (c as u32) < 0x10000 && rec(c as u16).is_none())
        .count()
}

pub fn equal_ignoring_accents(a: char, b: char) -> bool {
    let (Ok(a), Ok(b)) = (u16::try_from(a as u32), u16::try_from(b as u32)) else {
        return false;
    };
    match (rec(a), rec(b)) {
        (Some(x), Some(y)) => x.n == y.n && x.p == y.p && x.w == y.w && x.x == y.x,
        _ => false,
    }
}

pub fn compare(a: &str, b: &str) -> Ordering {
    if a.len() == b.len() && a.is_ascii() && b.is_ascii() && a.eq_ignore_ascii_case(b) {
        return Ordering::Equal;
    }
    if let Some(o) = compare_ascii_alnum(a, b) {
        return o;
    }
    compare_keys(a, b)
}

#[inline]
fn compare_ascii_alnum(a: &str, b: &str) -> Option<Ordering> {
    let (x, y) = (a.as_bytes(), b.as_bytes());
    if !x.iter().chain(y).all(u8::is_ascii_alphanumeric) {
        return None;
    }
    let m = x.len().min(y.len());
    for i in 0..m {
        let (p, q) = (x[i].to_ascii_lowercase(), y[i].to_ascii_lowercase());
        if p != q {
            return Some(p.cmp(&q));
        }
    }
    Some(x.len().cmp(&y.len()))
}

fn compare_keys(a: &str, b: &str) -> Ordering {
    let (mut ka, mut kb) = (Key::default(), Key::default());

    ka.build(a, true);
    kb.build(b, true);
    let m = ka.p.len().min(kb.p.len());
    if let Some(i) = (0..m).find(|&i| ka.p[i] != kb.p[i]) {
        return ka.p[i].cmp(&kb.p[i]);
    }
    ka.build(a, false);
    kb.build(b, false);
    let lead = if ka.p == kb.p {
        ka.lead.cmp(&kb.lead)
    } else {
        Ordering::Equal
    };
    lead.then_with(|| ka.finish().cmp(&kb.finish()))
}

pub struct Prepared {
    primary: Vec<u8>,

    p: Vec<u8>,
    lead: bool,
    full: Vec<u8>,
}

pub fn prepare(s: &str) -> Prepared {
    let mut k = Key::default();
    k.build(s, true);
    let primary = k.p.to_vec();
    k.build(s, false);
    let full = k.finish();
    Prepared {
        primary,
        p: k.p.into_vec(),
        lead: k.lead,
        full,
    }
}

pub fn compare_prepared(a: &Prepared, b: &Prepared) -> Ordering {
    let m = a.primary.len().min(b.primary.len());
    if let Some(i) = (0..m).find(|&i| a.primary[i] != b.primary[i]) {
        return a.primary[i].cmp(&b.primary[i]);
    }
    let lead = if a.p == b.p {
        a.lead.cmp(&b.lead)
    } else {
        Ordering::Equal
    };
    lead.then_with(|| a.full.cmp(&b.full))
}

#[cfg(all(test, windows))]
mod tests {
    use super::*;

    #[link(name = "kernel32")]
    extern "system" {
        fn LCMapStringEx(
            locale: *const u16,
            flags: u32,
            src: *const u16,
            n: i32,
            dst: *mut u8,
            nd: i32,
            version: *mut u8,
            reserved: *mut u8,
            lparam: isize,
        ) -> i32;
        fn CompareStringEx(
            locale: *const u16,
            flags: u32,
            a: *const u16,
            na: i32,
            b: *const u16,
            nb: i32,
            version: *mut u8,
            reserved: *mut u8,
            lparam: isize,
        ) -> i32;
    }

    const INVARIANT: [u16; 1] = [0];

    fn os_key(x: &[u16]) -> Vec<u8> {
        let mut buf = vec![0u8; 8192];

        let n = unsafe {
            LCMapStringEx(
                INVARIANT.as_ptr(),
                0x400 | 1,
                x.as_ptr(),
                x.len() as i32,
                buf.as_mut_ptr(),
                buf.len() as i32,
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                0,
            )
        };
        buf.truncate(n.max(0) as usize);
        buf
    }

    fn os_compare(a: &str, b: &str) -> Ordering {
        let x: Vec<u16> = crate::text::wide::units(a).collect();
        let y: Vec<u16> = crate::text::wide::units(b).collect();

        let r = unsafe {
            CompareStringEx(
                INVARIANT.as_ptr(),
                1,
                x.as_ptr(),
                x.len() as i32,
                y.as_ptr(),
                y.len() as i32,
                std::ptr::null_mut(),
                std::ptr::null_mut(),
                0,
            )
        };
        match r {
            1 => Ordering::Less,
            2 => Ordering::Equal,
            3 => Ordering::Greater,
            _ => panic!("CompareStringEx failed"),
        }
    }

    fn encode(cp: u32) -> Vec<u8> {
        let k = os_key(&[cp as u16]);
        let pua = (0xe000..0xf900).contains(&cp);
        if k.last() != Some(&0) {
            return vec![0xff];
        }
        let k = &k[..k.len() - 1];

        let mut i = 0;
        while i + 1 < k.len() && !(k[i] == 1 && k[i + 1] != 0) {
            i += 2;
        }
        if pua {
            i = 3;
        }
        if k.get(i) != Some(&1) {
            return vec![0xff];
        }
        let parts: Vec<&[u8]> = k[i + 1..].splitn(4, |b| *b == 1).collect();
        if parts.len() != 4 {
            return vec![0xff];
        }
        let s = parts[3];
        let special = if s.len() == 4 && s[0] == 0xff && s[1] == 0xff {
            vec![s[2], s[3]]
        } else if s.is_empty() {
            vec![]
        } else {
            return vec![0xff];
        };
        let n = if pua { 1 } else { i / 2 };
        if n == 0
            && parts[0].is_empty()
            && parts[1].is_empty()
            && parts[2].is_empty()
            && special.is_empty()
        {
            return vec![0xff];
        }
        let mut out = vec![n as u8, i as u8];
        out.extend_from_slice(&k[..i]);
        for p in [parts[0], parts[1], parts[2], &special[..]] {
            out.push(p.len() as u8);
            out.extend_from_slice(p);
        }
        out
    }

    #[test]
    #[ignore = "writes src/text/collate_table.bin from the Windows sort keys"]
    fn regenerate() {
        let mut blob = Vec::new();
        for cp in 0..0x10000u32 {
            if (0xd800..0xe000).contains(&cp) {
                blob.push(0xff);
            } else {
                blob.extend(encode(cp));
            }
        }
        let path = concat!(env!("CARGO_MANIFEST_DIR"), "/src/text/collate_table.bin");
        std::fs::write(path, &blob).unwrap();
    }

    struct Rng(u64);
    impl Rng {
        fn n(&mut self, m: usize) -> usize {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            (self.0 % m as u64) as usize
        }
        fn string(&mut self, alpha: &[char], maxlen: usize) -> String {
            (0..self.n(maxlen) + 1)
                .map(|_| alpha[self.n(alpha.len())])
                .collect()
        }
    }

    fn range(lo: u32, hi: u32) -> Vec<char> {
        (lo..hi).filter_map(char::from_u32).collect()
    }

    fn anomalous(c: char) -> bool {
        matches!(c as u32, 0xf73 | 0xf75 | 0xf81 | 0x309f | 0x30ff | 0xfb2e..=0xfb30 | 0xfc5e..=0xfc63 | 0xfcf2..=0xfcf4 | 0xfe70..=0xfe7f)
    }

    fn agreement(alpha: &[char], maxlen: usize, pairs: usize, seed: u64) -> (usize, usize) {
        let alpha: Vec<char> = alpha.iter().copied().filter(|c| !anomalous(*c)).collect();
        let mut r = Rng(seed);
        let mut ok = 0;
        for _ in 0..pairs {
            let a = r.string(&alpha, maxlen);
            let b = r.string(&alpha, maxlen);
            if compare(&a, &b) == os_compare(&a, &b) {
                ok += 1;
            }
        }
        (ok, pairs)
    }

    #[test]
    fn keys_match_windows_for_every_bmp_character() {
        let mut bad = vec![];
        for cp in 0..0x10000u32 {
            let Some(c) = char::from_u32(cp) else {
                continue;
            };
            if anomalous(c) {
                continue;
            }
            let s = c.to_string();
            let u: Vec<u16> = crate::text::wide::units(&s).collect();
            if sort_key(&s) != os_key(&u) {
                bad.push(cp);
            }
        }

        assert!(
            bad.len() <= 8,
            "{} characters differ: {:x?}",
            bad.len(),
            bad
        );
    }

    #[test]
    fn exact_on_common_text() {
        let ascii = range(32, 127);
        let small: Vec<char> = "abcABC-' 0129_.,\u{e9}\u{c9}".chars().collect();
        let latin1 = range(32, 256);
        let punct: Vec<char> = " !\"#$%&'()*+,-./:;<=>?@[]^_`{|}~abc".chars().collect();
        let greek_cyr: Vec<char> = range(0x370, 0x530)
            .into_iter()
            .chain(range(32, 127))
            .collect();
        for (name, alpha, len) in [
            ("ascii", ascii, 8),
            ("small", small, 7),
            ("latin1", latin1, 6),
            ("punct", punct, 7),
            ("greek_cyr", greek_cyr, 6),
        ] {
            let (ok, n) = agreement(&alpha, len, 20000, 0x9e37_79b9_7f4a_7c15);
            assert_eq!(
                ok,
                n,
                "{name}: {} of {n} pairs differ from CompareStringEx",
                n - ok
            );
        }
    }

    #[test]
    fn near_exact_on_wide_text() {
        let wide = range(0x20, 0xd000);
        let (ok, n) = agreement(&wide, 4, 30000, 0x1234_5678_9abc_def1);
        assert!(ok * 10000 >= n * 9990, "BMP agreement {ok}/{n}");
        let supp: Vec<char> = range(0x1f300, 0x1f650)
            .into_iter()
            .chain(range(0x10000, 0x10400))
            .chain(range(0x20000, 0x20400))
            .chain(range(32, 127))
            .collect();
        let (ok, n) = agreement(&supp, 4, 20000, 0xdead_beef_1234_5678);
        assert_eq!(ok, n, "supplementary agreement");
    }

    #[test]
    fn word_sort_special_cases() {
        for (a, b) in [
            ("co-op", "coop"),
            ("co-op", "cop"),
            ("a'b", "ab"),
            ("\u{df}", "ss"),
            ("\u{e6}", "ae"),
            ("e\u{301}", "\u{e9}"),
            ("a-b-c", "a-bc-"),
        ] {
            assert_eq!(compare(a, b), os_compare(a, b), "{a:?} vs {b:?}");
        }
        let long_a = "a".repeat(300) + "-" + &"b".repeat(300);
        let long_b = "a".repeat(300) + &"b".repeat(300) + "-";
        assert_eq!(compare(&long_a, &long_b), os_compare(&long_a, &long_b));
    }

    #[test]
    fn leading_marks_rank_above() {
        let alpha = [
            'a', 'n', '\u{2bb}', '\u{2bc}', '\u{2bd}', '\u{301}', '\u{300}', '\u{149}',
        ];
        let mut all: Vec<String> = vec![String::new()];
        let mut frontier = all.clone();
        for _ in 0..4 {
            let mut next = Vec::new();
            for s in &frontier {
                for c in alpha {
                    next.push(format!("{s}{c}"));
                }
            }
            all.extend(next.iter().cloned());
            frontier = next;
        }

        let stacked = |s: &str| {
            let mut run = 0;
            s.replace('\u{149}', "n\u{2bc}").chars().any(|c| {
                run = if "n\u{2bb}\u{2bc}\u{2bd}\u{301}\u{300}".contains(c) && c != 'n' {
                    run + 1
                } else {
                    0
                };
                run > 1
            })
        };
        let flat: Vec<&String> = all.iter().filter(|s| !stacked(s)).collect();
        let mut bad = Vec::new();
        for (i, a) in flat.iter().enumerate() {
            for b in flat.iter().skip(i % 3).step_by(3) {
                if compare(a, b) != os_compare(a, b) {
                    bad.push((a.to_string(), b.to_string()));
                }
            }
        }
        assert!(
            bad.is_empty(),
            "{} of the pairs differ, e.g. {:?}",
            bad.len(),
            &bad[..bad.len().min(8)]
        );
    }
}

#[cfg(test)]
mod ascii_alnum_tests {
    use super::*;

    #[test]
    fn ascii_alnum_shortcut_matches_the_keys() {
        let alpha: Vec<char> = ('0'..='9').chain('a'..='z').chain('A'..='Z').collect();
        let mut texts = vec![String::new()];
        for &c in &alpha {
            texts.push(c.to_string());
            for &d in &alpha {
                texts.push(format!("{c}{d}"));
            }
        }
        for a in &texts {
            for b in &texts {
                assert_eq!(
                    compare_ascii_alnum(a, b),
                    Some(compare_keys(a, b)),
                    "{a:?} vs {b:?}"
                );
            }
        }
        let mut seed = 0x2545_f491_4f6c_dd1du64;
        let mut next = |n: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % n as u64) as usize
        };
        let small = ['k', 'K', '1', '0', 'z', 'Z', '9', 'a'];
        for _ in 0..200_000 {
            let mut gen = || {
                let len = next(9);
                (0..len)
                    .map(|_| {
                        if next(2) == 0 {
                            small[next(small.len())]
                        } else {
                            alpha[next(alpha.len())]
                        }
                    })
                    .collect::<String>()
            };
            let (a, b) = (gen(), gen());
            assert_eq!(compare(&a, &b), compare_keys(&a, &b), "{a:?} vs {b:?}");
        }

        for (a, b) in [
            ("co-op", "coop"),
            ("a b", "ab"),
            ("\u{e9}", "e"),
            ("a_", "a"),
        ] {
            assert_eq!(compare_ascii_alnum(a, b), None);
        }
    }
}
