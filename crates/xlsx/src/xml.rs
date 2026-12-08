use quick_xml::events::Event;
use quick_xml::Reader;

#[derive(Debug, Default, Clone)]
pub struct Node {
    pub name: String,
    pub attrs: Vec<(String, String)>,
    pub kids: Vec<Node>,
    pub text: String,
}

impl Node {
    pub fn attr(&self, key: &str) -> Option<&str> {
        self.attrs
            .iter()
            .find(|(k, _)| k == key)
            .map(|(_, v)| v.as_str())
    }

    pub fn child(&self, name: &str) -> Option<&Node> {
        self.kids.iter().find(|k| k.name == name)
    }

    pub fn children<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a Node> + 'a {
        self.kids.iter().filter(move |k| k.name == name)
    }
}

pub(crate) fn local(name: &str) -> String {
    let s = name;
    match s.rsplit_once(':') {
        Some((_, l)) => l.to_string(),
        None => s.to_string(),
    }
}

pub(crate) fn element(e: &quick_xml::events::BytesStart) -> Result<Node, String> {
    let mut n = Node {
        name: local(e.name().as_ref()),
        ..Node::default()
    };
    for a in e.attributes() {
        let a = a.map_err(|x| x.to_string())?;
        let key = local(a.key.as_ref());

        if key == "xmlns" || a.key.as_ref().starts_with("xmlns:") {
            continue;
        }
        let v = a
            .normalized_value(quick_xml::XmlVersion::Implicit1_0)
            .map_err(|x| x.to_string())?
            .to_string();
        n.attrs.push((key, v));
    }
    Ok(n)
}

pub(crate) fn ref_char(r: &quick_xml::events::BytesRef<'_>) -> Result<char, String> {
    let name = r.xml10_content();
    Ok(match &*name {
        "amp" => '&',
        "lt" => '<',
        "gt" => '>',
        "quot" => '"',
        "apos" => '\'',
        _ => r
            .resolve_char_ref()
            .map_err(|e| e.to_string())?
            .ok_or_else(|| format!("unknown entity &{name};"))?,
    })
}

pub fn parse(bytes: &[u8]) -> Result<Node, String> {
    let mut rd = Reader::from_reader(bytes);
    let mut buf = Vec::new();
    let mut stack: Vec<Node> = vec![Node::default()];
    loop {
        match rd.read_event_into(&mut buf).map_err(|e| e.to_string())? {
            Event::Start(e) => stack.push(element(&e)?),
            Event::Empty(e) => {
                let n = element(&e)?;
                stack.last_mut().unwrap().kids.push(n);
            }
            Event::End(_) => {
                let n = stack.pop().ok_or("unbalanced XML")?;
                stack.last_mut().ok_or("unbalanced XML")?.kids.push(n);
            }
            Event::Text(t) => {
                let s = t.xml10_content();
                stack.last_mut().unwrap().text.push_str(&s);
            }
            Event::CData(t) => {
                let s = t.xml10_content();
                stack.last_mut().unwrap().text.push_str(&s);
            }
            Event::GeneralRef(r) => {
                let ch = ref_char(&r)?;
                stack.last_mut().unwrap().text.push(ch);
            }
            Event::Eof => break,
            _ => {}
        }
        buf.clear();
    }
    let mut root = stack.pop().ok_or("empty XML")?;
    if !stack.is_empty() || root.kids.len() != 1 {
        return Err("malformed XML".into());
    }
    Ok(root.kids.remove(0))
}

pub(crate) const BIG: usize = 1 << 20;

pub fn parse_big(bytes: &[u8]) -> Result<Node, String> {
    parse_big_with(bytes, false).map(|(n, _)| n)
}

pub fn parse_sheet(bytes: &[u8]) -> Result<(Node, Vec<&str>), String> {
    parse_big_with(bytes, true)
}

fn parse_big_with(bytes: &[u8], keep_rows: bool) -> Result<(Node, Vec<&str>), String> {
    if bytes.len() < BIG {
        return Ok((parse(bytes)?, Vec::new()));
    }
    let Ok(text) = std::str::from_utf8(bytes) else {
        return Ok((parse(bytes)?, Vec::new()));
    };
    let Ok(split) = crate::rawxml::split_ranges(text) else {
        return Ok((parse(bytes)?, Vec::new()));
    };
    tree_of_split(text, &split, keep_rows, &|raw| {
        crate::rawxml::split_ranges(raw)
    })
    .map(|(n, rows, _)| (n, rows))
}

type KidTree<'t> = Result<(Node, Vec<&'t str>, bool), String>;

pub(crate) fn tree_of_split<'t>(
    text: &'t str,
    split: &crate::rawxml::Ranges,
    keep_rows: bool,
    inner: &(dyn Fn(&'t str) -> Result<crate::rawxml::Ranges, String> + Sync),
) -> Result<(Node, Vec<&'t str>, bool), String> {
    use rayon::prelude::*;
    let head =
        |tag: &crate::rawxml::Tag| parse(format!("{}</{}>", tag.open(), tag.name).as_bytes());
    let mut root = head(&split.root)?;

    let keep_rows = keep_rows && split.kids.iter().filter(|(n, _)| n == "sheetData").count() == 1;
    let kids: Vec<KidTree<'t>> = split
        .kids
        .par_iter()
        .map(|(name, at)| {
            let raw = &text[at.clone()];
            if raw.len() < BIG {
                return Ok((parse(raw.as_bytes())?, Vec::new(), false));
            }
            let Ok(inner) = inner(raw) else {
                return Ok((parse(raw.as_bytes())?, Vec::new(), false));
            };
            let mut node = head(&inner.root)?;
            let rows_out = keep_rows && name == "sheetData";
            let mut rows = Vec::new();
            if rows_out {
                rows = inner
                    .kids
                    .iter()
                    .filter(|(n, _)| n == "row")
                    .map(|(_, r)| &raw[r.clone()])
                    .collect();
            }
            node.kids = inner
                .kids
                .par_iter()
                .filter(|(n, _)| !rows_out || n != "row")
                .map(|(_, r)| parse(raw[r.clone()].as_bytes()))
                .collect::<Result<_, _>>()?;
            Ok((node, rows, rows_out))
        })
        .collect();
    let mut rows = Vec::new();
    let mut out = false;
    for k in kids {
        let (node, r, o) = k?;
        root.kids.push(node);
        out |= o;
        if !r.is_empty() {
            rows = r;
        }
    }
    Ok((root, rows, out))
}
