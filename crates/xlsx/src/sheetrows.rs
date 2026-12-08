use crate::xml::{self, Node};
use quick_xml::events::attributes::Attributes;
use quick_xml::events::{BytesStart, Event};
use quick_xml::Reader;
use std::borrow::Cow;

pub(crate) type AttrList<'a> = Vec<(&'a str, Cow<'a, str>)>;

pub(crate) fn get<'b>(list: &'b AttrList<'_>, key: &str) -> Option<&'b str> {
    list.iter().find(|(k, _)| *k == key).map(|(_, v)| &**v)
}

fn local_of(q: &str) -> &str {
    q.rsplit_once(':').map_or(q, |(_, l)| l)
}

fn attrs_of<'a>(
    raw: &'a str,
    before: usize,
    e: &BytesStart<'_>,
    out: &mut AttrList<'a>,
) -> Result<(), String> {
    let name_len = e.name().as_ref().len();
    let rest = e.attributes_raw();

    let start = before + 1;
    let content = raw
        .get(start..start + name_len + rest.len())
        .filter(|c| c[name_len..].as_ptr() == rest.as_ptr())
        .ok_or("tag not in place")?;
    for a in Attributes::new(content, name_len) {
        let a = a.map_err(|x| x.to_string())?;
        let q = a.key.into_inner();
        let key = local_of(q);
        if key == "xmlns" || q.starts_with("xmlns:") {
            continue;
        }
        let v = a
            .normalized_value(quick_xml::XmlVersion::Implicit1_0)
            .map_err(|x| x.to_string())?;
        out.push((key, v));
    }
    Ok(())
}

pub(crate) fn row_tag(raw: &str) -> Result<AttrList<'_>, String> {
    let mut rd = Reader::from_str(raw);
    let mut out = Vec::new();
    match rd.read_event().map_err(|e| e.to_string())? {
        Event::Start(e) | Event::Empty(e) => attrs_of(raw, 0, &e, &mut out)?,
        _ => return Err("no row tag".into()),
    }
    Ok(out)
}

#[derive(Default)]
pub(crate) struct RawCell<'a> {
    pub(crate) attrs: AttrList<'a>,
    pub(crate) v: Option<Cow<'a, str>>,
    pub(crate) f: Option<Cow<'a, str>>,
    pub(crate) f_attrs: AttrList<'a>,
    pub(crate) is: Option<Node>,
}

impl RawCell<'_> {
    fn clear(&mut self) {
        self.attrs.clear();
        self.v = None;
        self.f = None;
        self.f_attrs.clear();
        self.is = None;
    }
}

#[derive(PartialEq)]
enum Capture {
    None,
    V,
    F,
}

fn append<'a>(slot: &mut Option<Cow<'a, str>>, s: Cow<'a, str>) {
    match slot {
        Some(c) if c.is_empty() => *c = s,
        Some(c) => c.to_mut().push_str(&s),
        None => {}
    }
}

pub(crate) fn row_cells<'a>(
    raw: &'a str,
    cell: &mut RawCell<'a>,
    mut each: impl FnMut(&RawCell<'a>),
) -> Result<(), String> {
    let mut rd = Reader::from_str(raw);
    let mut scratch: AttrList<'a> = Vec::new();
    let mut depth = 0usize;
    let mut in_cell = false;
    let mut capture = Capture::None;

    let mut tree: Vec<Node> = Vec::new();
    let mut done = false;
    loop {
        let before = rd.buffer_position() as usize;
        let ev = rd.read_event().map_err(|e| e.to_string())?;
        if done {
            return match ev {
                Event::Eof => Ok(()),
                _ => Err("text after the row".into()),
            };
        }
        if !tree.is_empty() {
            match ev {
                Event::Start(e) => tree.push(xml::element(&e)?),
                Event::Empty(e) => {
                    let n = xml::element(&e)?;
                    tree.last_mut().unwrap().kids.push(n);
                }
                Event::End(_) => {
                    let n = tree.pop().unwrap();
                    match tree.last_mut() {
                        Some(p) => p.kids.push(n),
                        None => cell.is = Some(n),
                    }
                }
                Event::Text(t) => tree.last_mut().unwrap().text.push_str(&t.xml10_content()),
                Event::CData(t) => tree.last_mut().unwrap().text.push_str(&t.xml10_content()),
                Event::GeneralRef(r) => tree.last_mut().unwrap().text.push(xml::ref_char(&r)?),
                Event::Eof => return Err("unexpected end of the row".into()),
                _ => {}
            }
            continue;
        }
        match ev {
            Event::Start(e) => {
                let name = local_of(e.name().into_inner());
                if depth == 1 && name == "c" {
                    cell.clear();
                    attrs_of(raw, before, &e, &mut cell.attrs)?;
                    in_cell = true;
                } else if depth == 2 && in_cell && name == "v" && cell.v.is_none() {
                    scratch.clear();
                    attrs_of(raw, before, &e, &mut scratch)?;
                    cell.v = Some(Cow::Borrowed(""));
                    capture = Capture::V;
                } else if depth == 2 && in_cell && name == "f" && cell.f.is_none() {
                    attrs_of(raw, before, &e, &mut cell.f_attrs)?;
                    cell.f = Some(Cow::Borrowed(""));
                    capture = Capture::F;
                } else if depth == 2 && in_cell && name == "is" && cell.is.is_none() {
                    tree.push(xml::element(&e)?);
                    continue;
                } else {
                    scratch.clear();
                    attrs_of(raw, before, &e, &mut scratch)?;
                }
                depth += 1;
            }
            Event::Empty(e) => {
                let name = local_of(e.name().into_inner());
                if depth == 0 {
                    scratch.clear();
                    attrs_of(raw, before, &e, &mut scratch)?;
                    done = true;
                } else if depth == 1 && name == "c" {
                    cell.clear();
                    attrs_of(raw, before, &e, &mut cell.attrs)?;
                    each(cell);
                } else if depth == 2 && in_cell && name == "v" && cell.v.is_none() {
                    scratch.clear();
                    attrs_of(raw, before, &e, &mut scratch)?;
                    cell.v = Some(Cow::Borrowed(""));
                } else if depth == 2 && in_cell && name == "f" && cell.f.is_none() {
                    attrs_of(raw, before, &e, &mut cell.f_attrs)?;
                    cell.f = Some(Cow::Borrowed(""));
                } else if depth == 2 && in_cell && name == "is" && cell.is.is_none() {
                    cell.is = Some(xml::element(&e)?);
                } else {
                    scratch.clear();
                    attrs_of(raw, before, &e, &mut scratch)?;
                }
            }
            Event::End(_) => {
                depth = depth.checked_sub(1).ok_or("unbalanced XML")?;
                match depth {
                    0 => done = true,
                    1 if in_cell => {
                        each(cell);
                        in_cell = false;
                    }
                    2 => capture = Capture::None,
                    _ => {}
                }
            }
            Event::Text(t) => {
                if depth == 3 {
                    match capture {
                        Capture::V => append(&mut cell.v, t.xml10_content()),
                        Capture::F => append(&mut cell.f, t.xml10_content()),
                        Capture::None => {}
                    }
                }
            }
            Event::CData(t) => {
                if depth == 3 {
                    match capture {
                        Capture::V => append(&mut cell.v, t.xml10_content()),
                        Capture::F => append(&mut cell.f, t.xml10_content()),
                        Capture::None => {}
                    }
                }
            }
            Event::GeneralRef(r) => {
                let ch = xml::ref_char(&r)?;
                if depth == 3 {
                    let s = Cow::Owned(ch.to_string());
                    match capture {
                        Capture::V => append(&mut cell.v, s),
                        Capture::F => append(&mut cell.f, s),
                        Capture::None => {}
                    }
                }
            }
            Event::Eof => return Err("unexpected end of the row".into()),
            _ => {}
        }
    }
}
