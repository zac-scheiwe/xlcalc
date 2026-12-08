use xlcalc_core::address::{Rect, SheetId};
use xlcalc_formula::edit_geom::{Axis, Shift};

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Hyperlink {
    pub id: u32,
    pub rect: Rect,

    pub address: String,
    pub sub_address: String,

    pub screen_tip: Option<String>,

    pub name: Option<String>,

    pub shape: Option<u32>,
}
impl Hyperlink {
    pub fn display_name(&self) -> Option<String> {
        if let Some(n) = &self.name {
            return Some(n.clone());
        }
        match (self.address.is_empty(), self.sub_address.is_empty()) {
            (true, true) => None,
            (false, true) => Some(self.address.clone()),
            (true, false) => Some(self.sub_address.clone()),
            (false, false) => Some(format!("{} - {}", self.address, self.sub_address)),
        }
    }
}

pub fn normalize_address(raw: &str) -> (String, bool) {
    let t = raw.trim();
    if let Some(rest) = t.strip_prefix('#') {
        return (rest.to_string(), true);
    }
    let lower = t.to_ascii_lowercase();
    if lower.starts_with("file:///") {
        let path = percent_decode(&t[8..]).replace('/', "\\");
        return (path, false);
    }
    for scheme in ["http://", "https://", "ftp://"] {
        if lower.starts_with(scheme) {
            let rest = &t[scheme.len()..];
            let end = rest.find(['/', '?', '#']).unwrap_or(rest.len());
            let (host, tail) = rest.split_at(end);
            let tail = if tail.starts_with('/') {
                tail.to_string()
            } else {
                format!("/{tail}")
            };
            return (
                format!("{scheme}{}{tail}", host.to_ascii_lowercase()),
                false,
            );
        }
    }
    if lower.starts_with("mailto:") {
        return (t.to_string(), false);
    }

    let owned = if matches!(drive_of(t), Some(('@', _))) {
        t.replace('/', "\\")
    } else {
        t.to_string()
    };
    let t = owned.as_str();
    match drive_of(t) {
        Some((_, n)) if !t.contains('/') && !lower.starts_with("file://") => {
            let mut out: Vec<&str> = Vec::new();
            for c in t[n..].split('\\').skip(1) {
                match c {
                    "." => {}
                    ".." => {
                        out.pop();
                    }
                    c => out.push(c),
                }
            }
            return (format!("{}\\{}", &t[..n], out.join("\\")), false);
        }
        Some(_) if t.contains('/') => {
            return (format!("file://{}", t.replace('/', "\\")), false);
        }
        _ => {}
    }
    (percent_decode(t), false)
}

pub fn drive_of(a: &str) -> Option<(char, usize)> {
    let a = a.strip_prefix("file://").unwrap_or(a);
    let b = a.as_bytes();
    let sep = |c: u8| c == b'\\' || c == b'/';
    if b.len() >= 4 && a[..4].eq_ignore_ascii_case("@out") && b.get(4).is_none_or(|c| sep(*c)) {
        return Some(('@', 4));
    }
    (b.len() >= 3 && b[0].is_ascii_alphabetic() && b[1] == b':' && sep(b[2]))
        .then(|| (b[0] as char, 2))
}

pub fn relative_to_dir(address: &str, dir: &str) -> Option<String> {
    let (d, _) = drive_of(address)?;
    if !drive_of(dir)?.0.eq_ignore_ascii_case(&d) {
        return None;
    }
    let comps = |p: &str| -> Vec<String> {
        let p = p.strip_prefix("file://").unwrap_or(p);
        let mut out: Vec<String> = Vec::new();
        for c in p[drive_of(p).map_or(2, |d| d.1)..]
            .split(['\\', '/'])
            .skip(1)
        {
            match c {
                "." => {}
                ".." => {
                    out.pop();
                }
                c => out.push(c.to_string()),
            }
        }
        out
    };
    let mut base = comps(dir);
    base.retain(|c| !c.is_empty());
    let mut path = comps(address);
    let folder = path.last().is_some_and(String::is_empty);
    if folder {
        path.pop();
    }
    let dirs = if folder {
        path.len()
    } else {
        path.len().saturating_sub(1)
    };
    let common = base
        .iter()
        .zip(&path[..dirs])
        .take_while(|(a, b)| a == b)
        .count();
    let mut parts: Vec<&str> = vec![".."; base.len() - common];
    parts.extend(path[common..].iter().map(String::as_str));
    Some(if parts.is_empty() {
        ".".to_string()
    } else {
        parts.join("/")
    })
}

pub fn split_fragment(address: &str) -> (String, Option<String>) {
    if address.to_ascii_lowercase().starts_with("mailto:") {
        return (address.to_string(), None);
    }
    match address.split_once('#') {
        Some((a, f)) => (a.to_string(), Some(f.to_string())),
        None => (address.to_string(), None),
    }
}

pub fn add_refused(address: &str, sub: &str, tip: &str, display: &str) -> bool {
    let units = |s: &str| s.encode_utf16().count();
    if units(sub) > 0x824 || units(display) > 0x824 || units(tip) > 0xff {
        return true;
    }
    let t = address.trim();
    let lower = t.to_ascii_lowercase();
    ["http://", "https://", "ftp://"]
        .iter()
        .find(|s| lower.starts_with(**s))
        .is_some_and(|s| {
            let rest = &t[s.len()..];
            let host = &rest[..rest.find(['/', '?', '#']).unwrap_or(rest.len())];
            host.contains([' ', '<', '>'])
        })
}
pub fn percent_decode(s: &str) -> String {
    let b = s.as_bytes();
    let mut out: Vec<u8> = Vec::with_capacity(b.len());
    let mut i = 0;
    while i < b.len() {
        if b[i] == b'%' && i + 2 < b.len() {
            if let Ok(v) = u8::from_str_radix(&s[i + 1..i + 3], 16) {
                out.push(v);
                i += 3;
                continue;
            }
        }
        out.push(b[i]);
        i += 1;
    }
    String::from_utf8_lossy(&out).into_owned()
}
impl crate::doc::DocData {
    pub fn hyperlinks(&self, sheet: SheetId) -> &[Hyperlink] {
        self.hyperlinks.get(&sheet).map_or(&[], Vec::as_slice)
    }

    pub fn hyperlink_add(&mut self, sheet: SheetId, mut h: Hyperlink) -> u32 {
        self.hl_next += 1;
        h.id = self.hl_next;
        let id = h.id;

        if let Some(old) = self.hyperlinks.get_mut(&sheet).and_then(|v| {
            v.iter_mut()
                .find(|o| o.shape == h.shape && (h.shape.is_some() || o.rect == h.rect))
        }) {
            *old = h;
            return id;
        }
        self.hyperlinks.entry(sheet).or_default().push(h);
        id
    }
}
impl crate::doc::DocData {
    pub fn hyperlink_addresses(&self) -> Vec<String> {
        self.hyperlinks
            .values()
            .flatten()
            .map(|h| h.address.clone())
            .collect()
    }
}
impl crate::doc::DocData {
    pub fn hyperlinks_save_relative(&mut self, dir: &str, expand: &dyn Fn(&str) -> String) {
        for h in self.hyperlinks.values_mut().flatten() {
            if let Some(r) = relative_to_dir(&expand(&h.address), dir) {
                h.address = r;
            }
        }
    }
}
impl crate::doc::DocData {
    pub fn hyperlink_mut(&mut self, sheet: SheetId, id: u32) -> Option<&mut Hyperlink> {
        self.hyperlinks
            .get_mut(&sheet)
            .and_then(|v| v.iter_mut().find(|h| h.id == id))
    }
}
impl crate::doc::DocData {
    pub fn hyperlink_remove(&mut self, sheet: SheetId, id: u32) -> bool {
        let Some(v) = self.hyperlinks.get_mut(&sheet) else {
            return false;
        };
        let n = v.len();
        v.retain(|h| h.id != id);
        v.len() != n
    }

    pub fn hl_clear(&mut self, sheet: SheetId, r: &Rect) {
        if let Some(v) = self.hyperlinks.get_mut(&sheet) {
            v.retain(|h| {
                h.shape.is_some()
                    || h.rect
                        .intersection(r)
                        .is_none_or(|i| i != h.rect && i != *r)
            });
        }
    }

    pub fn hl_paste(&mut self, ss: SheetId, src: Rect, ds: SheetId, pasted: Rect, cut: bool) {
        let inside: Vec<Hyperlink> = self
            .hyperlinks(ss)
            .iter()
            .filter(|h| h.shape.is_none())
            .filter_map(|h| {
                let i = src.intersection(&h.rect)?;
                (i == h.rect || !cut).then(|| Hyperlink {
                    rect: i,
                    ..h.clone()
                })
            })
            .collect();
        if cut {
            let ids: Vec<u32> = inside.iter().map(|h| h.id).collect();
            if let Some(v) = self.hyperlinks.get_mut(&ss) {
                v.retain(|h| !ids.contains(&h.id));
            }
        }
        if let Some(v) = self.hyperlinks.get_mut(&ds) {
            v.retain(|h| h.shape.is_some() || h.rect.intersection(&pasted).is_none());
        }
        let (rows, cols) = (src.rows(), src.cols());
        let mut r = pasted.r0;
        while r + rows - 1 <= pasted.r1 {
            let mut c = pasted.c0;
            while c + cols - 1 <= pasted.c1 {
                for h in &inside {
                    let mut n = h.clone();
                    n.rect = Rect::new(
                        h.rect.r0 - src.r0 + r,
                        h.rect.c0 - src.c0 + c,
                        h.rect.r1 - src.r0 + r,
                        h.rect.c1 - src.c0 + c,
                    );
                    if !cut {
                        self.hl_next += 1;
                        n.id = self.hl_next;
                    }
                    self.hyperlinks.entry(ds).or_default().push(n);
                }
                c += cols;
            }
            r += rows;
        }
    }

    pub fn hl_sort_pairs(
        &mut self,
        pairs: &[(
            xlcalc_core::address::CellAddr,
            xlcalc_core::address::CellAddr,
        )],
    ) {
        let Some(first) = pairs.first() else {
            return;
        };
        let sheet = first.0.sheet;
        let Some(v) = self.hyperlinks.get_mut(&sheet) else {
            return;
        };
        let map: rustc_hash::FxHashMap<(u32, u32), (u32, u32)> = pairs
            .iter()
            .map(|(f, t)| ((f.row, f.col), (t.row, t.col)))
            .collect();
        for h in v.iter_mut().filter(|h| h.shape.is_none()) {
            let (Some(a), Some(b)) = (
                map.get(&(h.rect.r0, h.rect.c0)),
                map.get(&(h.rect.r1, h.rect.c1)),
            ) else {
                continue;
            };
            let dr = i64::from(a.0) - i64::from(h.rect.r0);
            let dc = i64::from(a.1) - i64::from(h.rect.c0);
            let same = i64::from(b.0) - i64::from(h.rect.r1) == dr
                && i64::from(b.1) - i64::from(h.rect.c1) == dc;
            let whole = (h.rect.r0..=h.rect.r1).all(|r| {
                (h.rect.c0..=h.rect.c1).all(|c| {
                    map.get(&(r, c)).is_some_and(|t| {
                        i64::from(t.0) - i64::from(r) == dr && i64::from(t.1) - i64::from(c) == dc
                    })
                })
            });
            if same && whole {
                h.rect = Rect::new(a.0, a.1, b.0, b.1);
            }
        }
    }

    pub fn hl_shift(&mut self, s: &Shift) {
        let rows = s.axis == Axis::Rows;
        let Some(v) = self.hyperlinks.get_mut(&s.sheet) else {
            return;
        };
        v.retain_mut(|h| {
            if h.shape.is_some() {
                return true;
            }
            if let Some((p0, p1)) = s.limit {
                let (a, b) = if rows {
                    (h.rect.c0, h.rect.c1)
                } else {
                    (h.rect.r0, h.rect.r1)
                };
                if a < p0 || b > p1 {
                    return true;
                }
            }
            let (a, b) = if rows {
                (h.rect.r0, h.rect.r1)
            } else {
                (h.rect.c0, h.rect.c1)
            };
            let Some((na, nb)) = s.map_span(a, b) else {
                return false;
            };
            if rows {
                h.rect.r0 = na;
                h.rect.r1 = nb;
            } else {
                h.rect.c0 = na;
                h.rect.c1 = nb;
            }
            true
        });
    }

    pub fn hl_drop_sheet(&mut self, id: SheetId) {
        self.hyperlinks.remove(&id);
    }

    pub fn hl_copy_sheet(&mut self, src: SheetId, new: SheetId) {
        if let Some(mut v) = self.hyperlinks.get(&src).cloned() {
            for h in &mut v {
                self.hl_next += 1;
                h.id = self.hl_next;
            }
            self.hyperlinks.insert(new, v);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::normalize_address as n;

    #[test]
    fn addresses_follow_excel() {
        assert_eq!(n("http://x.org"), ("http://x.org/".into(), false));
        assert_eq!(n("HTTP://X.ORG"), ("http://x.org/".into(), false));
        assert_eq!(n("http://x.org?q=1"), ("http://x.org/?q=1".into(), false));
        assert_eq!(
            n("http://example.com/a"),
            ("http://example.com/a".into(), false)
        );
        assert_eq!(n("file:///C:/a.txt"), ("C:\\a.txt".into(), false));
        assert_eq!(n("a%20b.txt"), ("a b.txt".into(), false));
        assert_eq!(n("  http://sp/p  "), ("http://sp/p".into(), false));
        assert_eq!(n("#Sheet2!A1"), ("Sheet2!A1".into(), true));
        assert_eq!(n("x.org"), ("x.org".into(), false));
        assert_eq!(
            super::split_fragment("https://x.org/p#top"),
            ("https://x.org/p".into(), Some("top".into()))
        );
        assert_eq!(super::split_fragment("mailto:a@b.c#x").1, None);
    }
}
