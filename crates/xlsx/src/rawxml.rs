use quick_xml::events::Event;
use quick_xml::Reader;

#[derive(Clone, Debug)]
pub struct Kid {
    pub name: String,
    pub raw: String,
}

#[derive(Clone, Debug)]
pub struct Split {
    pub root: Tag,
    pub kids: Vec<Kid>,
}

fn local(s: &str) -> String {
    match s.rsplit_once(':') {
        Some((_, l)) => l.to_string(),
        None => s.to_string(),
    }
}

pub fn split(bytes: &[u8]) -> Result<Split, String> {
    let text = std::str::from_utf8(bytes).map_err(|e| e.to_string())?;
    let r = split_ranges(text)?;
    Ok(Split {
        root: r.root,
        kids: r
            .kids
            .into_iter()
            .map(|(name, at)| Kid {
                name,
                raw: text[at].to_string(),
            })
            .collect(),
    })
}

pub fn split_leaving<'a>(bytes: &'a [u8], name: &str) -> Result<(Split, Option<&'a str>), String> {
    let text = std::str::from_utf8(bytes).map_err(|e| e.to_string())?;
    let r = split_ranges(text)?;
    let mut first = None;
    let kids = r
        .kids
        .into_iter()
        .map(|(n, at)| {
            let raw = if n == name {
                first.get_or_insert(&text[at]);
                String::new()
            } else {
                text[at].to_string()
            };
            Kid { name: n, raw }
        })
        .collect();
    Ok((Split { root: r.root, kids }, first))
}

pub fn contains(hay: &[u8], needle: &[u8]) -> bool {
    use rayon::prelude::*;
    const PIECE: usize = 1 << 20;
    if hay.len() < 4 * PIECE || needle.is_empty() {
        return memchr::memmem::find(hay, needle).is_some();
    }
    let finder = memchr::memmem::Finder::new(needle);
    (0..hay.len().div_ceil(PIECE)).into_par_iter().any(|i| {
        let a = i * PIECE;
        let b = (a + PIECE + needle.len() - 1).min(hay.len());
        finder.find(&hay[a..b]).is_some()
    })
}

#[derive(Clone)]
pub struct Ranges {
    pub root: Tag,
    pub kids: Vec<(String, std::ops::Range<usize>)>,
}

pub fn split_ranges(text: &str) -> Result<Ranges, String> {
    let mut st = SplitState::new(text);
    match split_more(text, 0, &mut st, true, None)? {
        Step::Done => st.into_ranges(),

        Step::More | Step::Stopped(_) => Err("unexpected end of XML".into()),
    }
}

pub(crate) struct SplitState {
    base: usize,
    depth: usize,

    inside: bool,
    root: Option<Tag>,
    pub(crate) kids: Vec<(String, std::ops::Range<usize>)>,

    pub(crate) end: Option<usize>,
}

pub(crate) enum Step {
    Done,

    More,

    Stopped(usize),
}

impl SplitState {
    pub(crate) fn new(text: &str) -> SplitState {
        let bom = text.len() - text.trim_start_matches('\u{feff}').len();
        SplitState::at(bom)
    }

    pub(crate) fn at(at: usize) -> SplitState {
        SplitState {
            base: at,
            depth: 0,
            inside: false,
            root: None,
            kids: Vec::new(),
            end: None,
        }
    }

    pub(crate) fn base(&self) -> usize {
        self.base
    }

    pub(crate) fn ranges(&self) -> Option<Ranges> {
        Some(Ranges {
            root: self.root.clone()?,
            kids: self.kids.clone(),
        })
    }

    pub(crate) fn into_ranges(self) -> Result<Ranges, String> {
        Ok(Ranges {
            root: self.root.ok_or("no root element")?,
            kids: self.kids,
        })
    }
}

pub(crate) fn split_more(
    text: &str,
    off: usize,
    st: &mut SplitState,
    last: bool,
    stop: Option<&str>,
) -> Result<Step, String> {
    let at = |p: usize| p - off;
    let new_reader = |base: usize, inside: bool| {
        let mut rd = Reader::from_str(&text[base - off..]);

        rd.config_mut().allow_unmatched_ends = inside;
        rd
    };

    let mut saved = (
        st.base,
        st.depth,
        st.inside,
        st.root.is_some(),
        st.kids.len(),
    );
    let mut rd = new_reader(st.base, st.inside);
    let more = |st: &mut SplitState, saved: (usize, usize, bool, bool, usize)| {
        (st.base, st.depth, st.inside) = (saved.0, saved.1, saved.2);
        if !saved.3 {
            st.root = None;
        }
        st.kids.truncate(saved.4);
        Ok(Step::More)
    };

    let mut finder: Option<memchr::memmem::Finder<'static>> = None;
    loop {
        let before = st.base + rd.buffer_position() as usize;
        let ev = match rd.read_event() {
            Ok(ev) => ev,
            Err(_) if !last => return more(st, saved),
            Err(e) => return Err(e.to_string()),
        };
        let after = st.base + rd.buffer_position() as usize;
        match ev {
            Event::Start(e) => {
                if st.depth == 0 {
                    st.root = Some(Tag::parse(&text[at(before)..at(after)])?);
                } else if st.depth == 1 {
                    let qname = e.name().as_ref().to_string();
                    let name = local(&qname);
                    if stop == Some(name.as_str()) {
                        return Ok(Step::Stopped(before));
                    }

                    let found = matches!(name.as_str(), "row" | "sheetData")
                        .then(|| {
                            let same = finder.as_ref().is_some_and(|f| {
                                let n = f.needle();
                                n.len() == qname.len() + 3 && &n[2..n.len() - 1] == qname.as_bytes()
                            });
                            if !same {
                                let end = format!("</{qname}>");
                                finder =
                                    Some(memchr::memmem::Finder::new(end.as_bytes()).into_owned());
                            }
                            let f = finder.as_ref()?;
                            f.find(&text.as_bytes()[at(after)..])
                                .map(|i| after + i + f.needle().len())
                        })
                        .flatten();
                    let stop = match found {
                        Some(stop) => stop,

                        None if !last && matches!(name.as_str(), "row" | "sheetData") => {
                            return more(st, saved);
                        }
                        None => {
                            let end = e.to_end().into_owned();
                            match rd.read_to_end(end.name()) {
                                Ok(_) => {}
                                Err(_) if !last => return more(st, saved),
                                Err(e) => return Err(e.to_string()),
                            }
                            st.base + rd.buffer_position() as usize
                        }
                    };
                    st.kids.push((name, before..stop));
                    if found.is_some() {
                        st.base = stop;
                        st.inside = true;
                        rd = new_reader(st.base, true);
                        saved = (st.base, st.depth, true, st.root.is_some(), st.kids.len());
                    }
                    continue;
                }
                st.depth += 1;
            }
            Event::Empty(e) => {
                if st.depth == 0 {
                    let mut t = Tag::parse(&text[at(before)..at(after)])?;
                    t.empty = false;
                    st.root = Some(t);
                    st.kids.clear();
                    st.end = Some(after);
                    return Ok(Step::Done);
                }
                if st.depth == 1 {
                    st.kids.push((local(e.name().as_ref()), before..after));
                }
            }
            Event::End(_) => {
                st.depth = st.depth.checked_sub(1).ok_or("unbalanced XML")?;
                if st.depth == 0 {
                    st.end = Some(after);
                    return Ok(Step::Done);
                }
            }
            Event::Eof if !last => return more(st, saved),
            Event::Eof => return Err("unexpected end of XML".into()),
            _ => {}
        }
    }
}

impl Split {
    pub fn kid(&self, name: &str) -> Option<&Kid> {
        self.kids.iter().find(|k| k.name == name)
    }

    pub fn put(&mut self, name: &str, raw: Option<String>, order: &[&str]) {
        let at = self.kids.iter().position(|k| k.name == name);
        self.kids.retain(|k| k.name != name);
        let Some(raw) = raw else { return };
        let kid = Kid {
            name: name.to_string(),
            raw,
        };
        let idx = match at {
            Some(i) => i,
            None => {
                let rank = order.iter().position(|n| *n == name).unwrap_or(order.len());
                self.kids
                    .iter()
                    .rposition(|k| {
                        order
                            .iter()
                            .position(|n| *n == k.name)
                            .is_some_and(|r| r < rank)
                    })
                    .map_or(0, |i| i + 1)
            }
        };
        self.kids.insert(idx.min(self.kids.len()), kid);
    }

    pub fn write_without_data(&self) -> Vec<u8> {
        let mut s = String::from(DECL);
        s.push_str(&self.root.open());
        for k in self.kids.iter().filter(|k| k.name != "sheetData") {
            s.push_str(&k.raw);
        }
        s.push_str(&format!("</{}>", self.root.name));
        s.into_bytes()
    }

    pub fn write(&self) -> Vec<u8> {
        self.write_without("")
    }

    pub fn write_without(&self, skip: &str) -> Vec<u8> {
        let size = DECL.len()
            + self.root.open().len()
            + self
                .kids
                .iter()
                .filter(|k| k.name != skip)
                .map(|k| k.raw.len())
                .sum::<usize>()
            + self.root.name.len()
            + 3;
        let mut s = String::with_capacity(size);
        s.push_str(DECL);
        s.push_str(&self.root.open());
        for k in self.kids.iter().filter(|k| k.name != skip) {
            s.push_str(&k.raw);
        }
        s.push_str("</");
        s.push_str(&self.root.name);
        s.push('>');
        s.into_bytes()
    }
}

pub const DECL: &str = "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n";

#[derive(Clone, Debug, Default)]
pub struct Tag {
    pub name: String,
    pub attrs: Vec<(String, String)>,
    pub empty: bool,
}

impl Tag {
    pub fn new(name: &str) -> Tag {
        Tag {
            name: name.to_string(),
            ..Tag::default()
        }
    }

    pub fn parse(raw: &str) -> Result<Tag, String> {
        let mut rd = Reader::from_str(raw);
        let (e, empty) = match rd.read_event().map_err(|e| e.to_string())? {
            Event::Start(e) => (e, false),
            Event::Empty(e) => (e, true),
            _ => return Err(format!("not a start tag: {raw}")),
        };
        let mut t = Tag {
            name: e.name().as_ref().to_string(),
            attrs: Vec::new(),
            empty,
        };
        for a in e.attributes() {
            let a = a.map_err(|x| x.to_string())?;
            t.attrs
                .push((a.key.as_ref().to_string(), a.value.to_string()));
        }
        Ok(t)
    }

    pub fn get(&self, key: &str) -> Option<&str> {
        self.attrs
            .iter()
            .find(|(k, _)| k == key)
            .map(|(_, v)| v.as_str())
    }

    pub fn value(&self, key: &str) -> Option<String> {
        self.get(key).map(unescape)
    }

    pub fn set(&mut self, key: &str, value: Option<&str>) -> &mut Tag {
        match value {
            None => self.attrs.retain(|(k, _)| k != key),
            Some(v) => {
                let v = escape_attr(v);
                match self.attrs.iter_mut().find(|(k, _)| k == key) {
                    Some(slot) => slot.1 = v,
                    None => self.attrs.push((key.to_string(), v)),
                }
            }
        }
        self
    }

    pub fn prefix_of(&self, uri: &str) -> Option<String> {
        self.attrs.iter().find_map(|(k, v)| {
            if v != uri {
                return None;
            }
            if k == "xmlns" {
                Some(String::new())
            } else {
                k.strip_prefix("xmlns:").map(str::to_string)
            }
        })
    }

    fn attrs_text(&self) -> String {
        let mut s = String::new();
        for (k, v) in &self.attrs {
            s.push(' ');
            s.push_str(k);
            s.push_str("=\"");
            s.push_str(v);
            s.push('"');
        }
        s
    }

    pub fn open(&self) -> String {
        format!("<{}{}>", self.name, self.attrs_text())
    }

    pub fn empty(&self) -> String {
        format!("<{}{}/>", self.name, self.attrs_text())
    }

    pub fn write(&self) -> String {
        if self.empty {
            self.empty()
        } else {
            self.open()
        }
    }
}

pub const MAIN_NS: &str = "http://schemas.openxmlformats.org/spreadsheetml/2006/main";

pub const APP_NS: &str =
    "http://schemas.openxmlformats.org/officeDocument/2006/extended-properties";

pub fn unprefix(bytes: &[u8], ns: &str) -> Option<Vec<u8>> {
    let text = std::str::from_utf8(bytes).ok()?;

    if !root_prefixed(bytes) {
        return None;
    }
    let sp = split(bytes).ok()?;
    let (prefix, _) = sp.root.name.split_once(':')?;
    if sp.root.prefix_of(ns).as_deref() != Some(prefix) {
        return None;
    }
    let mut out = text
        .replace(&format!("<{prefix}:"), "<")
        .replace(&format!("</{prefix}:"), "</");
    if sp.root.get("xmlns").is_none() {
        let local = &sp.root.name[prefix.len() + 1..];
        let at = out.find(&format!("<{local}"))? + local.len() + 1;
        out.insert_str(at, &format!(" xmlns=\"{ns}\""));
    }
    Some(out.into_bytes())
}

fn root_prefixed(bytes: &[u8]) -> bool {
    let mut rd = Reader::from_reader(bytes);
    let mut buf = Vec::new();
    loop {
        match rd.read_event_into(&mut buf) {
            Ok(Event::Start(e) | Event::Empty(e)) => return e.name().as_ref().contains(':'),
            Ok(Event::Eof) | Err(_) => return false,
            _ => buf.clear(),
        }
    }
}

pub fn head_len(raw: &str) -> Option<usize> {
    let mut rd = Reader::from_str(raw);
    rd.read_event().ok()?;
    Some(rd.buffer_position() as usize)
}

pub fn escape_text(s: &str) -> String {
    let mut o = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '&' => o.push_str("&amp;"),
            '<' => o.push_str("&lt;"),
            '>' => o.push_str("&gt;"),
            c => o.push(c),
        }
    }
    o
}

pub fn escape_attr(s: &str) -> String {
    let mut o = String::with_capacity(s.len());
    for c in s.chars() {
        match c {
            '&' => o.push_str("&amp;"),
            '<' => o.push_str("&lt;"),
            '>' => o.push_str("&gt;"),
            '"' => o.push_str("&quot;"),
            '\t' => o.push_str("&#9;"),
            '\n' => o.push_str("&#10;"),
            '\r' => o.push_str("&#13;"),
            c => o.push(c),
        }
    }
    o
}

pub fn unescape(raw: &str) -> String {
    quick_xml::escape::unescape(raw).map_or_else(|_| raw.to_string(), |c| c.into_owned())
}

pub fn xstring(s: &str) -> String {
    let mut o = String::with_capacity(s.len());
    let b: Vec<char> = s.chars().collect();
    let mut i = 0;
    while i < b.len() {
        let c = b[i];
        let looks_escaped = c == '_'
            && b.len() >= i + 7
            && b[i + 1] == 'x'
            && b[i + 2..i + 6].iter().all(char::is_ascii_hexdigit)
            && b[i + 6] == '_';
        if looks_escaped {
            o.push_str("_x005F_");
        } else if let Some(half) = xlcalc_core::text::wide::lone_unit(c) {
            o.push_str(&format!("_x{half:04X}_"));
        } else if (c < ' ' && !matches!(c, '\t' | '\n' | '\r'))
            || c == '\u{fffe}'
            || c == '\u{ffff}'
        {
            o.push_str(&format!("_x{:04X}_", c as u32));
        } else {
            o.push(c);
        }
        i += 1;
    }
    o
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn unprefixed_main() {
        let x = format!(
            "<?xml version=\"1.0\"?><x:workbook xmlns:x=\"{MAIN_NS}\"><x:sheets><x:sheet name=\"A\"/></x:sheets></x:workbook>"
        );
        let out = String::from_utf8(unprefix(x.as_bytes(), MAIN_NS).unwrap()).unwrap();
        assert_eq!(
            out,
            format!(
                "<?xml version=\"1.0\"?><workbook xmlns=\"{MAIN_NS}\" xmlns:x=\"{MAIN_NS}\"><sheets><sheet name=\"A\"/></sheets></workbook>"
            )
        );
        assert!(unprefix(out.as_bytes(), MAIN_NS).is_none());
    }

    #[test]
    fn split_and_put() {
        let x = b"<?xml version=\"1.0\"?>\n<a xmlns=\"u\" x:k=\"1\"><b/> <c><d>t</d></c><e q=\"&amp;\"/></a>";
        let mut s = split(x).unwrap();
        assert_eq!(s.root.name, "a");
        assert_eq!(s.root.get("x:k"), Some("1"));
        let names: Vec<_> = s.kids.iter().map(|k| k.name.as_str()).collect();
        assert_eq!(names, ["b", "c", "e"]);
        assert_eq!(s.kids[1].raw, "<c><d>t</d></c>");
        assert_eq!(
            Tag::parse(&s.kids[2].raw).unwrap().value("q").as_deref(),
            Some("&")
        );
        s.put("d2", Some("<d2/>".into()), &["b", "c", "d2", "e"]);
        s.put("c", None, &[]);
        let out = String::from_utf8(s.write()).unwrap();
        assert!(out.ends_with("<a xmlns=\"u\" x:k=\"1\"><b/><d2/><e q=\"&amp;\"/></a>"));
    }

    #[test]
    fn xstrings() {
        assert_eq!(xstring("a\u{1}b"), "a_x0001_b");
        assert_eq!(xstring("_x0041_"), "_x005F_x0041_");
        assert_eq!(
            crate::ftext::unescape_xstring(&xstring("_x0041_\u{2}")),
            "_x0041_\u{2}"
        );
    }

    #[test]
    fn contains_finds_a_needle_across_pieces() {
        use super::contains;
        let n = 9 << 20;
        let mut hay = vec![b'a'; n];
        assert!(!contains(&hay, b"xfId=\""));
        for at in [
            0,
            (1 << 20) - 3,
            (1 << 20) - 6,
            1 << 20,
            (5 << 20) - 1,
            n - 6,
        ] {
            hay[at..at + 6].copy_from_slice(b"xfId=\"");
            assert!(contains(&hay, b"xfId=\""), "at {at}");
            assert!(!contains(&hay, b"xfId=\"x"), "at {at}");
            hay[at..at + 6].copy_from_slice(b"aaaaaa");
        }
    }
}
