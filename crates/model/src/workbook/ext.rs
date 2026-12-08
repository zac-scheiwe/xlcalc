use super::ext_lbl::{Bound, SourceName};
use super::{CellStore, DirtyIndex, Entry, Sheet, SheetKind, SheetState, SpillIndex};
use std::sync::Mutex;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_parser::split_path;

use crate::drawing::Part;
use xlcalc_core::Value;
use xlcalc_formula::formula::EXT_BASE;
use xlcalc_formula::formula::{self, Node, SheetRef};
use xlcalc_parser::print::{index_prefix_text, sheet_name_text};

#[derive(Clone, Debug, Default, PartialEq)]
pub struct ExtLink {
    pub path: String,

    pub open: bool,

    pub broken: bool,

    pub fresh: bool,
}
impl ExtLink {
    pub fn name(&self) -> &str {
        split_path(&self.path).1
    }

    pub fn dir(&self) -> &str {
        split_path(&self.path).0
    }
}

#[derive(Default)]
pub struct ExtState {
    pub links: Vec<ExtLink>,

    pub sheets: Vec<(usize, String)>,

    pub names: Vec<(usize, ExtName)>,

    pub file_names: Vec<(usize, String, Option<String>)>,

    pub open: Vec<OpenBook>,

    pub tabs: Vec<(usize, Vec<String>)>,

    pub docs: Vec<String>,
    pub windows: Vec<String>,

    pub slots: Vec<String>,
}

pub fn same_file(a: &str, b: &str) -> bool {
    a.len() == b.len()
        && a.chars().zip(b.chars()).all(|(x, y)| {
            x.to_lowercase().eq(y.to_lowercase())
                || (matches!(x, '/' | '\\') && matches!(y, '/' | '\\'))
        })
}

#[derive(Clone, Debug, Default)]
pub struct OpenBook {
    pub path: String,

    pub sheets: Vec<String>,

    pub names: Vec<(Option<String>, String)>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct ExtEntry {
    pub name: String,

    pub sheet_id: Option<String>,

    pub def: Option<ExtName>,
}
impl ExtState {
    pub fn open_book(&self, key: &str) -> Option<&OpenBook> {
        let (dir, name) = split_path(key);
        self.open.iter().find(|o| {
            let (od, on) = split_path(&o.path);
            on.eq_ignore_ascii_case(name)
                && (dir.is_empty() || od.is_empty() || o.path.eq_ignore_ascii_case(key))
        })
    }

    pub fn link_for(&mut self, key: &str) -> usize {
        let (dir, name) = split_path(key);
        let found = self.links.iter().position(|l| {
            !l.broken
                && if dir.is_empty() || l.dir().is_empty() {
                    l.name().eq_ignore_ascii_case(name)
                } else {
                    l.path.eq_ignore_ascii_case(key)
                }
        });
        if let Some(i) = found {
            if self.links[i].dir().is_empty() && !dir.is_empty() {
                let old = std::mem::replace(&mut self.links[i].path, key.to_string());
                self.rename_slot(&old, key);
            }
            return i;
        }
        self.links.push(ExtLink {
            path: key.to_string(),
            ..Default::default()
        });
        self.slot(key);
        self.links.len() - 1
    }

    pub fn slot(&mut self, path: &str) -> usize {
        match self.slots.iter().position(|s| same_file(s, path)) {
            Some(i) => i,
            None => {
                self.slots.push(path.to_string());
                self.slots.len() - 1
            }
        }
    }

    pub fn rename_slot(&mut self, old: &str, new: &str) {
        if self.slots.iter().any(|s| same_file(s, new)) {
            return;
        }
        match self.slots.iter().position(|s| same_file(s, old)) {
            Some(i) => self.slots[i] = new.to_string(),
            None => self.slots.push(new.to_string()),
        }
    }

    pub fn sheet_for(&mut self, link: usize, sheet: &str) -> usize {
        match self
            .sheets
            .iter()
            .position(|(l, n)| *l == link && xlcalc_core::text::eq_sheet_name(n, sheet))
        {
            Some(i) => i,
            None => {
                self.sheets.push((link, sheet.to_string()));
                self.sheets.len() - 1
            }
        }
    }
}

#[derive(Clone, Debug, Default)]
pub struct ExtSheetData {
    pub name: String,
    pub cells: Vec<(u32, u32, Value)>,
}
pub fn new_ghost(stamps: &super::StampSource, id: SheetId, name: &str) -> Sheet {
    Sheet {
        id,
        name: name.to_string(),
        state: SheetState::Hidden,
        kind: SheetKind::Worksheet,
        cells: CellStore::new(stamps.clone()),
        spills: SpillIndex::default(),
        dirty: DirtyIndex::default(),
    }
}

pub fn link_prefix(l: &ExtLink, sheets: &str) -> String {
    let book = l.name();
    if l.open || l.dir().is_empty() {
        format!("{}!", sheet_name_text(&format!("[{book}]{sheets}")))
    } else {
        let body = format!("{}[{book}]{sheets}", l.dir());
        format!("'{}'!", body.replace('\'', "''"))
    }
}
impl crate::workbook::Model {
    pub fn ext_lock(&self) -> std::sync::MutexGuard<'_, ExtState> {
        self.ext.lock().unwrap_or_else(|e| e.into_inner())
    }

    pub fn ext_resolve(&self, book: &str, sheet: &str) -> Result<SheetId, String> {
        let mut st = self.ext_lock();
        let link = st.link_for(book);
        let mut absent = false;
        if let Some(ob) = st.open_book(book).cloned() {
            st.links[link].open = true;
            if st.links[link].dir().is_empty() {
                let old = std::mem::replace(&mut st.links[link].path, ob.path.clone());
                st.rename_slot(&old, &ob.path);
            }
            absent = !sheet.is_empty()
                && !ob
                    .sheets
                    .iter()
                    .any(|s| xlcalc_core::text::eq_sheet_name(s, sheet));
        }
        if absent {
            return Err(format!("no sheet {sheet} in {book}"));
        }
        let idx = st.sheet_for(link, sheet);
        Ok(SheetId(EXT_BASE + idx as u32))
    }

    pub fn ext_set_open_books(&self, books: Vec<OpenBook>) {
        self.ext_lock().open = books;
    }

    pub fn set_session_books(&self, docs: Vec<String>, windows: Vec<String>) {
        let mut st = self.ext_lock();
        st.docs = docs;
        st.windows = windows;
    }

    pub fn session_books(&self) -> (Vec<String>, Vec<String>) {
        let st = self.ext_lock();
        if st.docs.is_empty() {
            let own = vec![self.doc.book_name().to_string()];
            return (own.clone(), own);
        }
        (st.docs.clone(), st.windows.clone())
    }

    pub fn ext_touch_book(&self, book: &str) -> bool {
        let mut st = self.ext_lock();
        let known = st.open_book(book).cloned();
        let link = st
            .links
            .iter()
            .position(|l| !l.broken && l.name().eq_ignore_ascii_case(split_path(book).1));
        match (known, link) {
            (Some(ob), link) => {
                let li = link.unwrap_or_else(|| st.link_for(book));
                st.links[li].open = true;
                if st.links[li].dir().is_empty() {
                    let old = std::mem::replace(&mut st.links[li].path, ob.path.clone());
                    st.rename_slot(&old, &ob.path);
                }
                true
            }
            (None, Some(_)) => true,
            (None, None) => false,
        }
    }

    pub fn ext_ghost(&self, link: usize, sheet: &str) -> Option<SheetId> {
        let st = self.ext_lock();
        let i = st
            .sheets
            .iter()
            .position(|(l, n)| *l == link && xlcalc_core::text::eq_sheet_name(n, sheet))?;
        Some(SheetId(EXT_BASE + i as u32))
    }
}
impl crate::workbook::Model {
    pub fn ext_sheet_info(&self, id: SheetId) -> Option<(ExtLink, String)> {
        let i = id.0.checked_sub(EXT_BASE)? as usize;
        let st = self.ext_lock();
        let (l, n) = st.sheets.get(i)?;
        Some((st.links[*l].clone(), n.clone()))
    }

    pub fn ext_prefix(&self, id: SheetId) -> Option<String> {
        let (l, sheet) = self.ext_sheet_info(id)?;
        Some(link_prefix(&l, &sheet))
    }

    pub fn ext_links(&self) -> Vec<ExtLink> {
        self.ext_lock().links.clone()
    }

    pub fn ext_link(&mut self, key: &str) -> usize {
        self.ext_lock().link_for(key)
    }
}
impl crate::workbook::Model {
    pub fn ext_used_links(&self) -> Vec<usize> {
        let mut used = std::collections::BTreeSet::new();
        for f in self.formulas.iter().flatten() {
            formula::walk(&f.formula.root, &mut |n| match n {
                Node::Ref(s, _) | Node::DeadRef(s) => self.ext_note(s, &mut used),
                Node::Name { sheet: Some(s), .. } => {
                    if let Some(l) = self.ext_name_link(s) {
                        used.insert(l);
                    }
                }
                _ => {}
            });
        }
        let st = self.ext_lock();
        used.into_iter().filter(|&l| !st.links[l].broken).collect()
    }

    pub fn ext_links_in_cell_order(&self) -> Vec<usize> {
        let tab = |id: SheetId| self.sheets.iter().position(|s| s.id == id);
        let mut hosts: Vec<(usize, u32, u32, usize)> = Vec::new();
        for (fi, f) in self.formulas.iter().enumerate() {
            let Some(f) = f else { continue };
            if let Some(t) = tab(f.addr.sheet) {
                hosts.push((t, f.addr.row, f.addr.col, fi));
            }
        }
        hosts.sort_unstable();
        let mut out: Vec<usize> = Vec::new();
        for (.., fi) in hosts {
            let Some(f) = &self.formulas[fi] else {
                continue;
            };
            formula::walk(&f.formula.root, &mut |n| {
                let l = match n {
                    Node::Ref(SheetRef::Sheet(id), _) | Node::DeadRef(SheetRef::Sheet(id)) => {
                        self.ext_link_of(*id)
                    }
                    Node::Name { sheet: Some(s), .. } => self.ext_name_link(s),
                    _ => None,
                };
                if let Some(l) = l {
                    if !out.contains(&l) {
                        out.push(l);
                    }
                }
            });
        }
        out
    }
}
impl crate::workbook::Model {
    pub fn ext_note(&self, r: &SheetRef, used: &mut std::collections::BTreeSet<usize>) {
        let ids = match r {
            SheetRef::Sheet(id) => [Some(*id), None],
            SheetRef::Span(a, b) => [Some(*a), Some(*b)],
            _ => [None, None],
        };
        for id in ids.into_iter().flatten() {
            if let Some(l) = self.ext_link_of(id) {
                used.insert(l);
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn ext_ref_sheet(&self, r: &SheetRef) -> bool {
        let mut used = std::collections::BTreeSet::new();
        self.ext_note(r, &mut used);
        !used.is_empty()
    }

    pub fn ext_set_link(&mut self, link: usize, path: &str, open: bool) -> bool {
        let mut st = self.ext_lock();
        let Some(l) = st.links.get_mut(link) else {
            return false;
        };
        let changed = l.path != path || l.open != open;
        let old = std::mem::replace(&mut l.path, path.to_string());
        l.open = open;
        if old != path {
            if split_path(&old).0.is_empty() {
                st.rename_slot(&old, path);
            } else {
                st.slot(path);
            }
        }
        changed
    }
}
impl crate::workbook::Model {
    pub fn ext_set_fresh(&mut self, link: usize, fresh: bool) {
        if let Some(l) = self.ext_lock().links.get_mut(link) {
            l.fresh = fresh;
        }
    }
}
impl crate::workbook::Model {
    pub fn ext_data(&self, link: usize) -> Vec<ExtSheetData> {
        let st = self.ext_lock();
        let mut out = Vec::new();
        for (i, (l, name)) in st.sheets.iter().enumerate() {
            if *l != link || name.is_empty() || name == CONST_SHEET {
                continue;
            }
            let id = SheetId(EXT_BASE + i as u32);
            let Some(sh) = self.ext_sheets.iter().find(|s| s.id == id) else {
                continue;
            };
            out.push(ExtSheetData {
                name: sh.name.clone(),
                cells: sheet_cells(sh),
            });
        }
        tab_order(&st, link, &mut out);
        out
    }
}
impl crate::workbook::Model {
    pub fn ext_span(&self, a: SheetId, b: SheetId) -> Vec<SheetId> {
        let st = self.ext_lock();
        let at = |id: SheetId| st.sheets.get(id.0.checked_sub(EXT_BASE)? as usize);
        let (Some((la, na)), Some((lb, nb))) = (at(a), at(b)) else {
            return vec![];
        };
        let Some((_, tabs)) = st.tabs.iter().find(|(l, _)| l == la) else {
            return vec![];
        };
        let pos = |n: &String| {
            tabs.iter()
                .position(|t| xlcalc_core::text::eq_sheet_name(t, n))
        };
        let (Some(p), Some(q)) = (pos(na), pos(nb)) else {
            return vec![];
        };
        if la != lb {
            return vec![];
        }
        (p.min(q)..=p.max(q))
            .filter_map(|i| {
                st.sheets
                    .iter()
                    .position(|(l, n)| l == la && xlcalc_core::text::eq_sheet_name(n, &tabs[i]))
            })
            .map(|i| SheetId(EXT_BASE + i as u32))
            .collect()
    }

    pub fn ext_span_prefix(&self, a: SheetId, b: SheetId) -> Option<String> {
        let ids = self.ext_span(a, b);
        let (first, last) = (*ids.first()?, *ids.last()?);
        let (l, first_name) = self.ext_sheet_info(first)?;
        let (_, last_name) = self.ext_sheet_info(last)?;
        Some(link_prefix(&l, &format!("{first_name}:{last_name}")))
    }

    pub fn ext_link_of(&self, id: SheetId) -> Option<usize> {
        let st = self.ext_lock();
        st.sheets
            .get(id.0.checked_sub(EXT_BASE)? as usize)
            .map(|(l, _)| *l)
    }
}

pub fn tab_order(st: &ExtState, link: usize, out: &mut [ExtSheetData]) {
    let Some((_, tabs)) = st.tabs.iter().find(|(l, _)| *l == link) else {
        return;
    };
    out.sort_by_key(|d| {
        tabs.iter()
            .position(|t| xlcalc_core::text::eq_sheet_name(t, &d.name))
            .unwrap_or(usize::MAX)
    });
}
pub fn sheet_cells(s: &Sheet) -> Vec<(u32, u32, Value)> {
    let mut v = Vec::new();
    if let Some(b) = s.cells.bounds() {
        s.cells.for_each_in(b, |r, c, e| {
            if let Entry::Const(x) = e {
                v.push((r, c, x.clone()));
            }
        });
    }
    v
}

pub type ExtCell = Mutex<ExtState>;
impl crate::workbook::Model {
    pub fn ext_const_closed(&self, id: SheetId) -> bool {
        self.ext_sheet_info(id)
            .is_some_and(|(l, n)| !l.open && n == CONST_SHEET)
    }

    pub fn ext_closed(&self, id: SheetId) -> bool {
        self.ext_sheet_info(id).is_some_and(|(l, _)| !l.open)
    }
}
impl crate::workbook::Model {
    pub fn ext_file_links(&self) -> Vec<(usize, ExtLink)> {
        let links = self.ext_links();

        if links.is_empty() {
            return Vec::new();
        }
        let mut order = self.ext_links_in_cell_order();

        for (i, l) in links.iter().enumerate() {
            if !l.broken && !order.contains(&i) {
                order.push(i);
            }
        }
        order
            .into_iter()
            .filter(|&i| !links[i].broken)
            .map(|i| (i, links[i].clone()))
            .collect()
    }

    pub fn ext_file_indexes(&self, text: &str) -> String {
        let links = if self.ext_lock().links.is_empty() {
            Vec::new()
        } else {
            self.ext_file_links()
        };
        let mut out = String::with_capacity(text.len());
        let mut part = String::new();
        let mut chars = text.chars().peekable();
        let mut quote: Option<char> = None;
        while let Some(c) = chars.next() {
            match quote {
                Some(q) if c == q => {
                    if chars.peek() == Some(&q) {
                        chars.next();
                        if q == '"' {
                            out.push_str("\"\"");
                        } else {
                            part.push_str("''");
                        }
                        continue;
                    }
                    quote = None;
                    if q == '"' {
                        out.push(c);
                    } else {
                        part.push(c);
                    }
                }
                Some('"') => out.push(c),
                Some(_) => part.push(c),
                None if c == '"' => {
                    out.push_str(&self.ext_file_indexes_code(&part, &links));
                    part.clear();
                    out.push(c);
                    quote = Some('"');
                }
                None => {
                    if c == '\'' {
                        quote = Some('\'');
                    }
                    part.push(c);
                }
            }
        }
        out.push_str(&self.ext_file_indexes_code(&part, &links));
        out
    }
}
impl crate::workbook::Model {
    pub fn ext_file_indexes_code(&self, text: &str, links: &[(usize, ExtLink)]) -> String {
        if text.is_empty() {
            return String::new();
        }
        let mut out = text.to_string();
        for (n, (_, l)) in links.iter().enumerate() {
            let idx = format!("[{}]", n + 1);
            if !l.dir().is_empty() {
                let dir = l.dir().replace('\'', "''");
                out = out.replace(&format!("{dir}[{}]", l.name()), &idx);
                out = out.replace(&format!("[{}]", l.path), &idx);
            }
            out = out.replace(&format!("[{}]", l.name()), &idx);
        }

        for (n, (_, l)) in links.iter().enumerate() {
            let idx = format!("[{}]!", n + 1);
            for book in [l.path.as_str(), l.name()] {
                out = out.replace(&format!("'{}'!", book.replace('\x27', "''")), &idx);
            }
            let plain = format!("{}!", l.name());
            let mut res = String::with_capacity(out.len());
            let mut rest = out.as_str();
            while let Some(i) = rest.find(&plain) {
                let prev = rest[..i].chars().next_back();
                let ok = !prev
                    .is_some_and(|p| p.is_alphanumeric() || matches!(p, '_' | '.' | '\x27' | ']'));
                res.push_str(&rest[..i]);
                res.push_str(if ok { &idx } else { &plain });
                rest = &rest[i + plain.len()..];
            }
            res.push_str(rest);
            out = res;
        }

        let mut res = String::with_capacity(out.len());
        let mut rest = out.as_str();
        while let Some(i) = rest.find("'[") {
            res.push_str(&rest[..i]);
            let tail = &rest[i + 1..];
            match tail.find("'!") {
                Some(j)
                    if tail[..j].matches('[').count() == 1
                        && index_prefix_text(&tail[..j]) == tail[..j] =>
                {
                    res.push_str(&tail[..j]);
                    res.push('!');
                    rest = &tail[j + 2..];
                }
                _ => {
                    res.push('\'');
                    rest = tail;
                }
            }
        }
        res.push_str(rest);
        res
    }
}
impl crate::workbook::Model {
    pub fn sheet_names(&self) -> Vec<String> {
        self.sheets
            .iter()
            .filter(|s| s.kind == SheetKind::Worksheet)
            .map(|s| s.name.clone())
            .collect()
    }
}
impl crate::workbook::Model {
    pub fn has_ext_links(&self) -> bool {
        !self.ext_lock().links.is_empty()
    }
}
impl crate::workbook::Model {
    pub fn ext_find_open(&self, text: &str) -> Option<SheetId> {
        let (dir, rest) = text.split_once('[')?;
        let (book, sheet) = rest.split_once(']')?;
        let key = format!("{dir}{book}");
        let (kdir, kname) = split_path(&key);
        let st = self.ext_lock();
        let link = st.links.iter().position(|l| {
            l.open
                && !l.broken
                && if kdir.is_empty() || l.dir().is_empty() {
                    l.name().eq_ignore_ascii_case(kname)
                } else {
                    l.path.eq_ignore_ascii_case(&key)
                }
        })?;
        let idx = st
            .sheets
            .iter()
            .position(|(l, n)| *l == link && xlcalc_core::text::eq_sheet_name(n, sheet))?;
        let id = SheetId(EXT_BASE + idx as u32);
        self.ext_sheets.iter().any(|s| s.id == id).then_some(id)
    }
}

#[derive(Clone, Debug)]
pub struct ExtName {
    pub name: String,
    pub sheet: String,
    pub rect: Rect,

    pub value: Option<Value>,

    pub scope: Option<String>,
}
impl PartialEq for ExtName {
    fn eq(&self, o: &ExtName) -> bool {
        self.name == o.name
            && self.sheet == o.sheet
            && self.scope == o.scope
            && self.rect == o.rect
            && format!("{:?}", self.value) == format!("{:?}", o.value)
    }
}

pub const CONST_SHEET: &str = "\u{1}";
impl ExtName {
    pub fn parse(name: &str, refers_to: &str) -> Option<ExtName> {
        let body = refers_to.strip_prefix('=').unwrap_or(refers_to);
        let none = || ExtName {
            name: name.to_string(),
            sheet: String::new(),
            rect: Rect::new(0, 0, 0, 0),
            value: None,
            scope: None,
        };
        let constant = if let Some(t) = body.strip_prefix('"').and_then(|t| t.strip_suffix('"')) {
            Some(Value::from(t.replace("\"\"", "\"").as_str()))
        } else if body.eq_ignore_ascii_case("TRUE") {
            Some(Value::Bool(true))
        } else if body.eq_ignore_ascii_case("FALSE") {
            Some(Value::Bool(false))
        } else {
            body.parse::<f64>().ok().map(Value::Number)
        };
        if constant.is_some() {
            return Some(ExtName {
                value: constant,
                ..none()
            });
        }
        let Some((sheet, cells)) = body.rsplit_once('!') else {
            return Some(none());
        };
        let sheet = match sheet.strip_prefix('\'').and_then(|s| s.strip_suffix('\'')) {
            Some(q) => q.replace("''", "'"),
            None => sheet.to_string(),
        };
        let Some(rect) = xlcalc_core::address::parse_a1_rect(&cells.replace('$', "")) else {
            return Some(none());
        };
        Some(ExtName {
            name: name.to_string(),
            sheet,
            rect,
            value: None,
            scope: None,
        })
    }

    pub fn refers_to(&self) -> String {
        if self.sheet.is_empty() {
            return "#REF!".into();
        }
        let col = xlcalc_core::address::col_to_letters;
        let r = self.rect;
        let cells = if r.is_cell() {
            format!("${}${}", col(r.c0), r.r0 + 1)
        } else {
            format!("${}${}:${}${}", col(r.c0), r.r0 + 1, col(r.c1), r.r1 + 1)
        };
        format!("={}!{cells}", sheet_name_text(&self.sheet))
    }
}
impl crate::workbook::Model {
    pub fn names_snapshot(&self) -> Vec<ExtName> {
        self.names
            .iter()
            .filter_map(|d| {
                let mut n = ExtName::parse(&d.name, &d.refers_to)?;
                n.scope = match d.scope {
                    None => None,
                    Some(id) => Some(self.sheet(id)?.name.clone()),
                };
                Some(n)
            })
            .collect()
    }
}
impl crate::workbook::Model {
    pub fn ext_link_names(&self) -> Vec<String> {
        let st = self.ext_lock();
        let mut out = Vec::new();
        for (li, n) in st.names.iter().filter(|(_, n)| n.scope.is_none()) {
            let Some(l) = st.links.get(*li) else {
                continue;
            };
            let up = n.name.to_uppercase();
            out.push(format!("{}!{up}", l.name().to_uppercase()));
            out.push(format!("{}!{up}", l.path.to_uppercase()));
        }
        out
    }

    pub fn ext_names(&self, link: usize) -> Vec<ExtName> {
        self.ext_lock()
            .names
            .iter()
            .filter(|(l, _)| *l == link)
            .map(|(_, n)| n.clone())
            .collect()
    }
}
impl crate::workbook::Model {
    pub fn ext_set_names_quiet(&mut self, link: usize, names: Vec<ExtName>) {
        self.ext_store_names(link, names);
    }

    pub fn ext_store_names(&mut self, link: usize, mut names: Vec<ExtName>) -> bool {
        let mut consts = Vec::new();
        for (row, n) in names.iter_mut().filter(|n| n.value.is_some()).enumerate() {
            n.rect = Rect::new(row as u32, 0, row as u32, 0);
            consts.push((row as u32, 0, n.value.clone().unwrap_or(Value::Blank)));
        }
        let id = {
            let mut st = self.ext_lock();
            let old: Vec<&ExtName> = st
                .names
                .iter()
                .filter(|(l, _)| *l == link)
                .map(|(_, n)| n)
                .collect();
            if old.len() == names.len() && old.iter().zip(&names).all(|(a, b)| *a == b) {
                return false;
            }
            st.names.retain(|(l, _)| *l != link);
            st.names.extend(names.into_iter().map(|n| (link, n)));
            SheetId(EXT_BASE + st.sheet_for(link, CONST_SHEET) as u32)
        };
        let mut ghost = new_ghost(self.stamps(), id, CONST_SHEET);
        for (r, c, v) in consts {
            if xlcalc_core::address::in_grid(r, c) {
                ghost.cells.set(r, c, Entry::Const(v));
            }
        }
        self.ext_sheets.retain(|s| s.id != id);
        self.ext_sheets.push(ghost);
        true
    }

    pub fn ext_name_scalar(&self, book: &str, name: &str) -> Option<bool> {
        let link = self.ext_find_link(book)?;
        let st = self.ext_lock();
        st.names
            .iter()
            .find(|(l, n)| *l == link && n.scope.is_none() && n.name.eq_ignore_ascii_case(name))
            .map(|(_, n)| n.value.is_some() || n.rect.is_cell())
    }

    pub fn ext_find_link(&self, key: &str) -> Option<usize> {
        let (dir, name) = split_path(key);
        self.ext_lock().links.iter().position(|l| {
            !l.broken
                && if dir.is_empty() || l.dir().is_empty() {
                    l.name().eq_ignore_ascii_case(name)
                } else {
                    l.path.eq_ignore_ascii_case(key)
                }
        })
    }

    pub fn ext_name_link(&self, sh: &SheetRef) -> Option<usize> {
        match sh {
            SheetRef::Sheet(id) if id.0 >= EXT_BASE => self.ext_link_of(*id),
            SheetRef::Missing(n) => self.ext_find_link(n),
            _ => None,
        }
    }
}
impl crate::workbook::Model {
    pub fn name_scopes(&self) -> Vec<(Option<String>, String)> {
        self.names
            .iter()
            .filter_map(|d| {
                let scope = match d.scope {
                    None => None,
                    Some(id) => Some(self.sheet(id)?.name.clone()),
                };
                Some((scope, d.name.clone()))
            })
            .collect()
    }
}
impl crate::workbook::Model {
    pub fn ext_source_name(
        source: &OpenBook,
        refs: &[(String, Option<String>)],
        key: &str,
    ) -> SourceName {
        let mut name = SourceName::default();
        for (sheet, n) in &source.names {
            if n.to_uppercase() == key {
                name.add(sheet.as_deref(), true);
            }
        }
        for (n, sheet) in refs {
            if n.to_uppercase() == key {
                name.add(sheet.as_deref(), false);
            }
        }
        name
    }
}
impl crate::workbook::Model {
    pub fn ext_bind_name(&self, sheet: SheetRef, key: &str) -> SheetRef {
        let Some(link) = self.ext_name_link(&sheet) else {
            return sheet;
        };
        let (l, source) = {
            let st = self.ext_lock();
            let l = st.links[link].clone();
            let source = st.open_book(&l.path).cloned();
            (l, source)
        };
        let Some(source) = source else {
            return sheet;
        };
        let name = crate::workbook::Model::ext_source_name(&source, &self.ext_name_refs(link), key);
        match self.ext_name_sheet(&sheet) {
            Some(s) => match name.bind_qualified(&s) {
                Bound::Book => SheetRef::Missing(l.name().into()),
                Bound::Sheet => sheet,
            },
            None => {
                let Some(first) = source.sheets.first() else {
                    return sheet;
                };
                match name.bind_unqualified(first) {
                    Bound::Book => sheet,
                    Bound::Sheet => self
                        .ext_resolve(&l.path, first)
                        .map_or(sheet, SheetRef::Sheet),
                }
            }
        }
    }

    pub fn ext_sheet_bound_names(&self) -> Vec<String> {
        let sources: Vec<(String, OpenBook)> = {
            let st = self.ext_lock();
            st.open
                .iter()
                .map(|o| (split_path(&o.path).1.to_string(), o.clone()))
                .collect()
        };
        let mut out = Vec::new();
        for (book, source) in sources {
            let Some(first) = source.sheets.first() else {
                continue;
            };
            let refs = self
                .ext_find_link(&book)
                .map_or_else(Vec::new, |link| self.ext_name_refs(link));

            let on_first = |s: &Option<String>| {
                s.as_deref()
                    .is_some_and(|s| xlcalc_core::text::eq_sheet_name(s, first))
            };
            let own = source.names.iter().filter(|(s, _)| on_first(s));
            let mut names: Vec<String> = own
                .map(|(_, n)| n.to_uppercase())
                .chain(
                    refs.iter()
                        .filter(|(_, s)| on_first(s))
                        .map(|(n, _)| n.to_uppercase()),
                )
                .collect();
            names.sort_unstable();
            names.dedup();
            out.extend(
                names
                    .into_iter()
                    .filter(|n| {
                        crate::workbook::Model::ext_source_name(&source, &refs, n)
                            .bind_unqualified(first)
                            == Bound::Sheet
                    })
                    .map(|n| format!("{}!{n}", book.to_uppercase())),
            );
        }
        out
    }

    pub fn ext_name_refs(&self, link: usize) -> Vec<(String, Option<String>)> {
        let cells = self.formulas.iter().flatten().map(|f| &f.formula.root);
        self.ext_names_in(
            link,
            cells.chain(self.names.iter().map(|d| &d.formula.root)),
        )
    }

    pub fn ext_names_in<'a>(
        &self,
        link: usize,
        roots: impl Iterator<Item = &'a Node>,
    ) -> Vec<(String, Option<String>)> {
        let mut out: Vec<(String, Option<String>)> = Vec::new();
        for root in roots {
            formula::walk(root, &mut |n| {
                if let Node::Name {
                    display,
                    sheet: Some(s),
                    ..
                } = n
                {
                    if self.ext_name_link(s) == Some(link) {
                        out.push((display.to_string(), self.ext_name_sheet(s)));
                    }
                }
            });
        }
        out
    }

    pub fn ext_chart_name_refs(&self, link: usize) -> Vec<(String, Option<String>)> {
        let mut out = Vec::new();
        let shapes = self.doc.drawings.values().flat_map(|d| &d.shapes);
        for mut chart in shapes.filter_map(|s| s.chart.clone()) {
            for part in chart.parts_mut() {
                let Part::External(text, _) = part else {
                    continue;
                };
                let Some((head, name)) = text.rsplit_once('!') else {
                    continue;
                };
                if !xlcalc_parser::is_valid_name(name) {
                    continue;
                }
                let head = head
                    .strip_prefix('\'')
                    .and_then(|h| h.strip_suffix('\''))
                    .map_or_else(|| head.to_string(), |h| h.replace("''", "'"));
                let (book, sheet) = match head.split_once('[') {
                    Some((dir, rest)) => match rest.split_once(']') {
                        Some((file, sheet)) => (format!("{dir}{file}"), sheet),
                        None => continue,
                    },
                    None => (head.clone(), ""),
                };
                if self.ext_find_link(&book) == Some(link) {
                    let sheet = (!sheet.is_empty()).then(|| sheet.to_string());
                    out.push((name.to_string(), sheet));
                }
            }
        }
        out
    }
}
impl crate::workbook::Model {
    pub fn ext_set_file_names(&mut self, link: usize, entries: Vec<(String, Option<String>)>) {
        let mut st = self.ext_lock();
        st.file_names.retain(|(l, ..)| *l != link);
        st.file_names
            .extend(entries.into_iter().map(|(n, s)| (link, n, s)));
    }
}
impl crate::workbook::Model {
    pub fn ext_name_lookup(&self, sh: &SheetRef, key: &str) -> Option<Result<(SheetId, Rect), ()>> {
        let link = self.ext_name_link(sh)?;
        let scope = self.ext_name_sheet(sh);
        let mut st = self.ext_lock();

        let same = |n: &ExtName| n.name.eq_ignore_ascii_case(key);
        let found = st
            .names
            .iter()
            .find(|(l, n)| {
                *l == link
                    && same(n)
                    && match (&n.scope, &scope) {
                        (Some(a), Some(b)) => xlcalc_core::text::eq_sheet_name(a, b),
                        _ => false,
                    }
            })
            .or_else(|| {
                st.names
                    .iter()
                    .find(|(l, n)| *l == link && n.scope.is_none() && same(n))
            })
            .map(|(_, n)| (n.sheet.clone(), n.rect, n.value.is_some()));
        Some(match found {
            Some((sheet, rect, true)) if sheet.is_empty() => {
                let idx = st.sheet_for(link, CONST_SHEET);
                Ok((SheetId(EXT_BASE + idx as u32), rect))
            }
            Some((sheet, _, _)) if sheet.is_empty() => Err(()),
            Some((sheet, rect, _)) => {
                let idx = st.sheet_for(link, &sheet);
                Ok((SheetId(EXT_BASE + idx as u32), rect))
            }
            None => Err(()),
        })
    }

    pub fn ext_name_sheet(&self, sh: &SheetRef) -> Option<String> {
        match sh {
            SheetRef::Sheet(id) if id.0 >= EXT_BASE => self
                .ext_lock()
                .sheets
                .get((id.0 - EXT_BASE) as usize)
                .map(|(_, n)| n.clone()),
            _ => None,
        }
    }
}
impl crate::workbook::Model {
    pub fn ext_name_prefix(&self, sh: &SheetRef) -> Option<String> {
        let link = self.ext_name_link(sh)?;
        let l = self.ext_lock().links.get(link)?.clone();
        let book = if l.open || l.dir().is_empty() {
            l.name().to_string()
        } else {
            l.path.clone()
        };
        Some(match self.ext_name_sheet(sh) {
            Some(s) => {
                xlcalc_parser::print::sheet_spec_text(&xlcalc_parser::ast::SheetSpec::External {
                    book,
                    sheet: Some(s),
                })
            }
            None if l.open || l.dir().is_empty() => format!("{}!", sheet_name_text(l.name())),
            None => format!("'{}'!", l.path.replace('\'', "''")),
        })
    }
}

impl crate::workbook::Model {
    pub fn ext_link_spanned(&self, link: usize) -> bool {
        let mut found = false;
        for f in self.formulas.iter().flatten() {
            formula::walk(&f.formula.root, &mut |n| {
                if let Node::Ref(SheetRef::Span(a, _), _) = n {
                    found |= self.ext_link_of(*a) == Some(link);
                }
            });
            if found {
                return true;
            }
        }
        false
    }

    pub fn ext_store_data(&mut self, link: usize, data: Vec<ExtSheetData>) -> Vec<SheetId> {
        let mut changed: Vec<SheetId> = Vec::new();
        let ids: Vec<SheetId> = {
            let mut st = self.ext_lock();
            let ids: Vec<usize> = data.iter().map(|d| st.sheet_for(link, &d.name)).collect();

            for (i, (l, n)) in st.sheets.iter().enumerate() {
                if *l == link && n != CONST_SHEET && !ids.contains(&i) {
                    changed.push(SheetId(EXT_BASE + i as u32));
                }
            }
            ids.into_iter()
                .map(|i| SheetId(EXT_BASE + i as u32))
                .collect()
        };
        let reordered = {
            let mut st = self.ext_lock();
            let tabs: Vec<String> = data.iter().map(|d| d.name.clone()).collect();
            let old = st
                .tabs
                .iter()
                .find(|(l, _)| *l == link)
                .map(|(_, t)| t.clone());
            st.tabs.retain(|(l, _)| *l != link);
            st.tabs.push((link, tabs.clone()));
            old.is_some_and(|o| o != tabs)
        };
        let had = self.ext_sheets.len();
        let gone = changed.clone();
        self.ext_sheets.retain(|s| !gone.contains(&s.id));
        changed.retain(|g| gone.contains(g) && had > 0);
        for (id, d) in ids.iter().zip(&data) {
            let mut new = new_ghost(self.stamps(), *id, &d.name);
            for (r, c, v) in &d.cells {
                if !matches!(v, Value::Blank) && xlcalc_core::address::in_grid(*r, *c) {
                    new.cells.set(*r, *c, Entry::Const(v.clone()));
                }
            }
            let same = self
                .ext_sheets
                .iter()
                .find(|s| s.id == *id)
                .is_some_and(|old| {
                    old.name == new.name
                        && format!("{:?}", sheet_cells(old)) == format!("{:?}", sheet_cells(&new))
                });
            if same {
                continue;
            }
            self.ext_sheets.retain(|s| s.id != *id);
            self.ext_sheets.push(new);
            changed.push(*id);
        }

        if reordered || (!changed.is_empty() && self.ext_link_spanned(link)) {
            for id in ids {
                if !changed.contains(&id) {
                    changed.push(id);
                }
            }
        }
        changed
    }
}
