use rustc_hash::FxHashMap;
use std::sync::Arc;
use xlcalc_core::address::{parse_a1_cell, CellAddr};
use xlcalc_formula::formula::Formula;

#[derive(Clone, PartialEq, Eq, Default)]
pub struct Fingerprint {
    pub sheets: usize,
    pub tables: usize,
    pub keep_corners: bool,
    pub file_load: bool,
    pub separators: (char, char),

    pub names: u64,

    pub legacy: bool,

    pub function_host: bool,

    pub sheets_sig: u64,
}

#[derive(Default)]
pub struct Templates {
    pub map: FxHashMap<String, Arc<Formula>>,
    pub state: Fingerprint,

    pub hits: u64,

    pub call_hits: u64,

    pub last_key: Option<String>,

    pub memo: FxHashMap<String, String>,
}
impl Templates {
    pub fn drop_shapes(&mut self) {
        self.map.clear();
        self.memo.clear();
    }
}

pub const MAX_SHAPES: usize = 1 << 14;

pub fn call_subset(node: &xlcalc_formula::formula::Node, depth: u32) -> bool {
    use xlcalc_formula::formula::{CRef, Node, SheetRef};
    use xlcalc_parser::ast::{BinOp, UnaryOp};
    if depth > 48 {
        return false;
    }
    match node {
        Node::Lit(_) | Node::Missing => true,
        Node::Ref(
            SheetRef::Current | SheetRef::Own | SheetRef::Sheet(_),
            CRef::Cell { .. } | CRef::Area { .. },
        ) => true,
        Node::Paren(x) | Node::Percent(x) => call_subset(x, depth + 1),
        Node::Ws { node, .. } => call_subset(node, depth + 1),
        Node::Unary(UnaryOp::Neg | UnaryOp::Plus, x) => call_subset(x, depth + 1),
        Node::Binary(op, a, b) => {
            !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                && call_subset(a, depth + 1)
                && call_subset(b, depth + 1)
        }
        Node::Func { args, .. } => args.iter().all(|a| call_subset(a, depth + 1)),

        Node::Local { name, .. } => ident_keyed(name),
        Node::Let {
            names,
            values,
            body,
            ..
        } => {
            names.iter().all(|n| ident_keyed(n))
                && values.iter().all(|v| call_subset(v, depth + 1))
                && call_subset(body, depth + 1)
        }
        Node::Lambda(def) => {
            def.params.iter().all(|n| ident_keyed(n)) && call_subset(&def.body, depth + 1)
        }
        Node::Call { callee, args } => {
            call_subset(callee, depth + 1) && args.iter().all(|a| call_subset(a, depth + 1))
        }
        _ => false,
    }
}

pub fn ident_keyed(w: &str) -> bool {
    let b = w.as_bytes();
    let Some(&first) = b.first() else {
        return false;
    };
    if !(first.is_ascii_alphabetic() || first == b'_') {
        return false;
    }
    if !b
        .iter()
        .all(|c| c.is_ascii_alphanumeric() || matches!(c, b'.' | b'_'))
    {
        return false;
    }
    if first != b'_' && b.iter().any(u8::is_ascii_digit) {
        return false;
    }

    let r1c1 = matches!(first, b'R' | b'r' | b'C' | b'c')
        && b.get(1)
            .is_none_or(|&n| !(n.is_ascii_alphabetic() && !matches!(n, b'C' | b'c') || n == b'_'));
    !r1c1
}

pub fn sheet_pure(node: &xlcalc_formula::formula::Node) -> bool {
    use xlcalc_formula::formula::{Node, SheetRef};
    match node {
        Node::Lit(_) | Node::Missing => true,
        Node::Ref(sheet, _) => matches!(
            sheet,
            SheetRef::Current | SheetRef::Own | SheetRef::Sheet(_)
        ),
        Node::Unary(_, x) | Node::Percent(x) | Node::Spill(x) | Node::Paren(x) => sheet_pure(x),
        Node::Ws { node, .. } => sheet_pure(node),
        Node::Binary(_, a, b) => sheet_pure(a) && sheet_pure(b),
        Node::Func { args, .. } => args.iter().all(sheet_pure),
        Node::Local { .. } => true,
        Node::Let { values, body, .. } => values.iter().all(sheet_pure) && sheet_pure(body),
        Node::Lambda(def) => sheet_pure(&def.body),
        Node::Call { callee, args } => sheet_pure(callee) && args.iter().all(sheet_pure),
        _ => false,
    }
}

pub fn is_plain_number(s: &str) -> bool {
    let (int, frac) = match s.split_once('.') {
        Some((a, b)) => (a, Some(b)),
        None => (s, None),
    };
    let digits = |t: &str| !t.is_empty() && t.len() <= 15 && t.bytes().all(|c| c.is_ascii_digit());
    digits(int) && frac.is_none_or(digits)
}

impl crate::workbook::Model {
    fn sheets_signature(&self) -> u64 {
        use std::hash::{Hash, Hasher};
        let mut h = rustc_hash::FxHasher::default();
        for s in &self.sheets {
            s.id.0.hash(&mut h);
            s.name.hash(&mut h);
            (
                s.kind.is_macro(),
                s.kind == crate::workbook::SheetKind::Chart,
            )
                .hash(&mut h);
        }
        h.finish()
    }

    pub fn template_key(&mut self, body: &str, host: CellAddr) -> Option<String> {
        let (key, sheets_named) = self.template_key_of(body, host)?;
        if sheets_named {
            self.note_template_sheets();
        }
        key
    }

    pub fn note_template_sheets(&mut self) {
        let sig = self.sheets_signature();
        if sig != self.templates.state.sheets_sig {
            self.templates.drop_shapes();
            self.templates.state.sheets_sig = sig;
        }
    }

    pub fn template_key_of(&self, body: &str, host: CellAddr) -> Option<(Option<String>, bool)> {
        if !body.is_ascii() {
            return None;
        }
        let b = body.as_bytes();
        let mut key = String::with_capacity(b.len() + 8);
        let mut host_keyed = false;
        let mut sheets_named = false;
        let mut i = 0;
        while i < b.len() {
            let c = b[i];

            if c == b' ' {
                host_keyed = true;
                key.push(' ');
                i += 1;
                continue;
            }

            if c == b'\'' {
                let mut name = String::new();
                i += 1;
                loop {
                    match b.get(i) {
                        None => return None,
                        Some(b'\'') if b.get(i + 1) == Some(&b'\'') => {
                            name.push('\'');
                            i += 2;
                        }
                        Some(b'\'') => {
                            i += 1;
                            break;
                        }
                        Some(&x) => {
                            name.push(x as char);
                            i += 1;
                        }
                    }
                }
                if b.get(i) != Some(&b'!') {
                    return None;
                }
                i += 1;
                self.template_sheet_key(&mut key, &name, 'q')?;
                host_keyed = true;
                sheets_named = true;
                continue;
            }

            if c == b'"' {
                let start = i;
                i += 1;
                loop {
                    match b.get(i) {
                        None => return None,
                        Some(b'"') if b.get(i + 1) == Some(&b'"') => i += 2,
                        Some(b'"') => {
                            i += 1;
                            break;
                        }
                        Some(&x) if x < 0x20 => return None,
                        Some(_) => i += 1,
                    }
                }
                host_keyed = true;
                key.push('\u{6}');
                key.push_str(&body[start..i]);
                key.push('\u{6}');
                continue;
            }

            if c == b'{' {
                let start = i;
                i += 1;
                loop {
                    match b.get(i) {
                        None => return None,
                        Some(b'}') => {
                            i += 1;
                            break;
                        }
                        Some(b'"') => {
                            i += 1;
                            loop {
                                match b.get(i) {
                                    None => return None,
                                    Some(b'"') if b.get(i + 1) == Some(&b'"') => i += 2,
                                    Some(b'"') => {
                                        i += 1;
                                        break;
                                    }
                                    Some(&x) if x < 0x20 => return None,
                                    Some(_) => i += 1,
                                }
                            }
                        }
                        Some(&x)
                            if x.is_ascii_alphanumeric()
                                || matches!(
                                    x,
                                    b'.' | b','
                                        | b';'
                                        | b'-'
                                        | b'+'
                                        | b'#'
                                        | b'/'
                                        | b'!'
                                        | b'?'
                                        | b' '
                                ) =>
                        {
                            i += 1
                        }
                        Some(_) => return None,
                    }
                }
                host_keyed = true;
                key.push('\u{7}');
                key.push_str(&body[start..i]);
                key.push('\u{7}');
                continue;
            }
            if matches!(
                c,
                b'+' | b'-' | b'*' | b'/' | b'^' | b'&' | b'=' | b'<' | b'>' | b'(' | b')' | b'%'
            ) {
                key.push(c as char);
                i += 1;
                continue;
            }

            if matches!(c, b',' | b':' | b';') {
                host_keyed = true;
                key.push(c as char);
                i += 1;
                continue;
            }
            if !(c.is_ascii_alphanumeric() || c == b'$' || c == b'.') {
                return None;
            }
            let start = i;
            while i < b.len()
                && (b[i].is_ascii_alphanumeric() || matches!(b[i], b'$' | b'.' | b'_'))
            {
                i += 1;
            }
            let run = &body[start..i];

            if b.get(i) == Some(&b'!') {
                let first = run.as_bytes()[0];
                if !(first.is_ascii_alphabetic() || first == b'_') {
                    return None;
                }
                i += 1;
                self.template_sheet_key(&mut key, run, 'u')?;
                host_keyed = true;
                sheets_named = true;
                continue;
            }

            if b.get(i) == Some(&b'(') {
                let first = run.as_bytes()[0];
                if self.templates.state.function_host
                    || !(first.is_ascii_alphabetic() || first == b'_')
                {
                    return None;
                }
                host_keyed = true;
                key.push('\u{3}');
                key.push_str(run);
                continue;
            }
            if let Some((row, col, row_abs, col_abs)) = parse_a1_cell(run) {
                use std::fmt::Write;
                let _ = write!(
                    key,
                    "\u{1}{}{}{}{}",
                    if row_abs { 'a' } else { 'r' },
                    if row_abs {
                        i64::from(row)
                    } else {
                        i64::from(row) - i64::from(host.row)
                    },
                    if col_abs { 'a' } else { 'r' },
                    if col_abs {
                        i64::from(col)
                    } else {
                        i64::from(col) - i64::from(host.col)
                    },
                );
                key.push('\u{2}');
            } else if is_plain_number(run) {
                key.push_str(run);
            } else if ident_keyed(run) {
                let before = body[..start].trim_end_matches(' ').as_bytes().last();
                let after = body[i..].trim_start_matches(' ').as_bytes().first();
                if before == Some(&b':') || after == Some(&b':') {
                    return None;
                }
                host_keyed = true;
                key.push('\u{8}');
                key.push_str(run);
                key.push('\u{8}');
            } else {
                return None;
            }
        }

        let key = if host_keyed {
            self.sheet(host.sheet).map(|s| {
                let kind = s.kind.is_macro();
                let prefix = format!("\u{4}{}{}\u{4}", host.sheet.0, if kind { 'm' } else { 'n' });
                key.insert_str(0, &prefix);
                key
            })
        } else {
            Some(key)
        };
        Some((key, sheets_named))
    }

    fn template_sheet_key(&self, key: &mut String, name: &str, form: char) -> Option<()> {
        use std::fmt::Write;
        let sh = self
            .sheets
            .iter()
            .find(|s| xlcalc_core::text::eq_sheet_name(&s.name, name))?;
        if sh.kind == crate::workbook::SheetKind::Chart {
            return None;
        }
        let _ = write!(key, "\u{5}{form}{}\u{5}", sh.id.0);
        Some(())
    }
}
