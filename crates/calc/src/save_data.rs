use crate::host::BookRef;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::CellColor;
use xlcalc_formula::formula::{self, Node, SheetRef, EXT_BASE};
use xlcalc_model::cfv_edit::{bbox_tl, CfvRoots, RootSlot};
use xlcalc_model::fileform::{FileFormula, FileFormulaKind};
use xlcalc_model::rich::*;
use xlcalc_model::workbook::ext::*;
use xlcalc_model::SaveData;

fn plain_arithmetic(t: &str) -> bool {
    let b = t.as_bytes();
    let mut i = 0usize;
    let mut depth = 0u32;
    loop {
        while b.get(i) == Some(&b'(') {
            depth += 1;
            i += 1;
        }
        let start = i;
        if b.get(i) == Some(&b'$') {
            i += 1;
        }
        let letters = i;
        while b.get(i).is_some_and(u8::is_ascii_uppercase) {
            i += 1;
        }
        let has_letters = i > letters;
        if has_letters {
            if xlcalc_core::address::letters_to_col(&t[letters..i]).is_none() {
                return false;
            }
            if b.get(i) == Some(&b'$') {
                i += 1;
            }
        } else if i > start {
            return false;
        }
        let digits = i;
        while b.get(i).is_some_and(u8::is_ascii_digit) {
            i += 1;
        }
        let n = &t[digits..i];
        if n.is_empty() || n.len() > 15 || (n.len() > 1 && n.starts_with('0')) {
            return false;
        }
        if has_letters && !n.parse::<u32>().is_ok_and(|r| (1..=1_048_576).contains(&r)) {
            return false;
        }
        while b.get(i) == Some(&b')') {
            if depth == 0 {
                return false;
            }
            depth -= 1;
            i += 1;
        }

        let op = match b.get(i) {
            None => return depth == 0,
            Some(b'<') if matches!(b.get(i + 1), Some(b'>' | b'=')) => 2,
            Some(b'>') if b.get(i + 1) == Some(&b'=') => 2,
            Some(b'+' | b'-' | b'*' | b'/' | b'^' | b'&' | b'=' | b'<' | b'>') => 1,
            _ => return false,
        };
        i += op;
    }
}

impl BookRef<'_> {
    pub fn load_pending(&self) -> Option<u32> {
        self.calc.state.load_pending
    }

    pub fn file_formula(&self, addr: CellAddr) -> Option<FileFormula> {
        let fid = self.model.formula_at(addr)?;
        if self
            .model
            .data_tables
            .iter()
            .any(|t| t.sheet == addr.sheet && t.interior().contains(addr.row, addr.col))
        {
            return None;
        }
        let f = self.model.formula(fid);
        let shown = self.formula_text(addr)?;

        if f.array.is_none() && f.spill.is_none() {
            if let Some(body) = shown.strip_prefix('=').filter(|b| plain_arithmetic(b)) {
                let fast = FileFormula {
                    text: body.to_string(),
                    kind: FileFormulaKind::Plain,
                };
                debug_assert_eq!(
                    self.file_formula_slow(addr, shown.clone()).as_ref(),
                    Some(&fast),
                    "the plain form differs"
                );
                return Some(fast);
            }
        }
        self.file_formula_slow(addr, shown)
    }

    fn file_formula_slow(&self, addr: CellAddr, shown: String) -> Option<FileFormula> {
        let f = self.model.formula(self.model.formula_at(addr)?);
        if let Some((rows, cols)) = f.array {
            let rect = Rect::new(addr.row, addr.col, addr.row + rows - 1, addr.col + cols - 1);
            return Some(FileFormula {
                text: xlcalc_model::fileform::to_file(self.model, &shown, Some(addr)),
                kind: FileFormulaKind::Array(rect),
            });
        }
        let legacy = self.legacy_formula_text(addr)?;

        let scalar = !xlcalc_model::legacy::legacy_entry_is_scalar(self.model, &shown)
            || !crate::eval::fdyn::cached(*self, addr);
        if f.spill.is_none()
            && scalar
            && xlcalc_model::legacy::legacy_reads_back(self.model, addr, &legacy, &shown)
        {
            return Some(FileFormula {
                text: xlcalc_model::fileform::to_file(self.model, &legacy, Some(addr)),
                kind: FileFormulaKind::Plain,
            });
        }
        let spill = f
            .spill
            .unwrap_or(Rect::new(addr.row, addr.col, addr.row, addr.col));
        Some(FileFormula {
            text: xlcalc_model::fileform::to_file(self.model, &shown, Some(addr)),
            kind: FileFormulaKind::Dynamic { spill },
        })
    }

    pub fn rich_segments(&self, at: CellAddr) -> Option<Vec<(String, Option<RunFont>)>> {
        let rich = self.rich_text(at)?;
        let cell = self.model.cell_style(at).font.clone();
        let theme = &self.model.doc().style_table().theme;
        let units: Vec<u16> = xlcalc_core::text::wide::units(&rich.text).collect();

        let mut cuts: Vec<usize> = rich
            .runs
            .iter()
            .flat_map(|r| [r.from, r.to])
            .chain([0, units.len()])
            .filter(|&i| i <= units.len())
            .collect();
        cuts.sort_unstable();
        cuts.dedup();
        let mut out: Vec<(String, RunFont)> = Vec::new();
        for w in cuts.windows(2) {
            let (from, to) = (w[0], w[1]);
            let covering = || rich.runs.iter().filter(|r| r.from <= from && to <= r.to);

            let mut font = cell.clone();
            let from_file = covering().filter_map(|r| r.file.as_ref()).next_back();
            let file = from_file.map(|f| &f.font);
            if let Some(f) = file {
                font.scheme = f.scheme;
                font.family = f.family;
            }
            for (name, v) in covering().flat_map(|r| &r.parts) {
                match (*name, v) {
                    ("Name", RunValue::Text(t)) => {
                        if !t.eq_ignore_ascii_case(&font.name) && file.is_none_or(|f| f.name != *t)
                        {
                            font.scheme = Default::default();
                            font.family = 0;
                        }
                        font.name = t.clone();
                    }
                    ("Size", RunValue::Num(n)) => font.size_twips = (n * 20.0).round() as u32,
                    ("Size", RunValue::Int(n)) => font.size_twips = n.unsigned_abs() * 20,
                    ("Bold", RunValue::Bool(b)) => font.bold = *b,
                    ("Italic", RunValue::Bool(b)) => font.italic = *b,
                    ("Underline", RunValue::Int(u)) => font.underline = underline_of(*u),
                    ("Underline", RunValue::Bool(b)) => {
                        font.underline = underline_of(if *b { 2 } else { -4142 });
                    }
                    ("Strikethrough", RunValue::Bool(b)) => font.strikethrough = *b,
                    ("Superscript", RunValue::Bool(b)) => {
                        font.superscript = *b;
                        font.subscript &= !*b;
                    }
                    ("Subscript", RunValue::Bool(b)) => {
                        font.subscript = *b;
                        font.superscript &= !*b;
                    }
                    ("OutlineFont", RunValue::Bool(b)) => font.outline = *b,
                    ("Shadow", RunValue::Bool(b)) => font.shadow = *b,
                    ("Color", RunValue::Num(c)) => {
                        let rgb = bgr(*c as u32);
                        font.color = match file {
                            Some(f) if theme.rgb_cv(f.color, 0) == rgb => f.color,
                            _ => CellColor::Rgb(rgb),
                        };
                    }
                    _ => {}
                }
            }

            let extra = match from_file {
                Some(f) if f.font.name == font.name => f.extra,
                _ => FontExtra::default(),
            };
            let font = RunFont { font, extra };
            let piece = xlcalc_core::text::wide::from_units(&units[from..to]);
            match out.last_mut() {
                Some(last) if last.1 == font => {
                    let joined = std::mem::take(&mut last.0) + &piece;
                    last.0 = xlcalc_core::text::wide::join_halves(joined);
                }
                _ => out.push((piece, font)),
            }
        }
        let cell = RunFont {
            font: cell,
            extra: FontExtra::default(),
        };
        if out.iter().all(|(_, f)| *f == cell) {
            return None;
        }
        Some(
            out.into_iter()
                .enumerate()
                .map(|(i, (t, f))| (t, (i > 0 || f != cell).then_some(f)))
                .collect(),
        )
    }

    pub fn ext_data_read(&self, link: usize) -> Vec<ExtSheetData> {
        let names = self.model.ext_names(link);

        let mut spans: Vec<(SheetId, SheetId)> = Vec::new();
        for f in self.model.formulas.iter().flatten() {
            formula::walk(&f.formula.root, &mut |n| {
                if let Node::Ref(SheetRef::Span(a, b), _) = n {
                    if self.model.ext_link_of(*a) == Some(link) && !spans.contains(&(*a, *b)) {
                        spans.push((*a, *b));
                    }
                }
            });
        }
        let mut between: Vec<(SheetId, Rect)> = Vec::new();
        for (a, b) in spans {
            let rb = self.calc.graph.read_rects(b);
            let common: Vec<Rect> = self
                .calc
                .graph
                .read_rects(a)
                .into_iter()
                .filter(|r| rb.contains(r))
                .collect();
            for id in self.model.ext_span(a, b) {
                between.extend(common.iter().map(|r| (id, *r)));
            }
        }
        let st = self.model.ext_lock();
        let mut out = Vec::new();
        for (i, (l, name)) in st.sheets.iter().enumerate() {
            if *l != link || name.is_empty() || name == CONST_SHEET {
                continue;
            }
            let id = SheetId(EXT_BASE + i as u32);
            let Some(sh) = self.model.ext_sheets.iter().find(|s| s.id == id) else {
                continue;
            };
            let mut rects = self.calc.graph.read_rects(id);
            rects.extend(between.iter().filter(|(i, _)| *i == id).map(|(_, r)| *r));
            rects.extend(
                names
                    .iter()
                    .filter(|n| n.sheet.eq_ignore_ascii_case(&sh.name))
                    .map(|n| n.rect),
            );
            let cells = sheet_cells(sh)
                .into_iter()
                .filter(|(r, c, _)| {
                    rects
                        .iter()
                        .any(|x| *r >= x.r0 && *r <= x.r1 && *c >= x.c0 && *c <= x.c1)
                })
                .collect();
            out.push(ExtSheetData {
                name: sh.name.clone(),
                cells,
            });
        }
        tab_order(&st, link, &mut out);
        out
    }

    pub fn ext_link_table(&self, link: usize) -> Vec<ExtEntry> {
        let upper = |s: &Option<String>| s.as_ref().map(|s| s.to_uppercase());

        let mut keys: Vec<(String, Option<String>, bool)> = self
            .model
            .ext_lock()
            .file_names
            .iter()
            .filter(|(l, ..)| *l == link)
            .map(|(_, n, s)| (n.clone(), s.clone(), true))
            .collect();
        let rules = self.cfv_roots();
        let others = self
            .model
            .ext_names_in(link, rules.nodes())
            .into_iter()
            .chain(self.model.ext_chart_name_refs(link));
        for (name, sheet) in self.model.ext_name_refs(link).into_iter().chain(others) {
            let listed = keys.iter().any(|(n, s, from_file)| {
                n.to_uppercase() == name.to_uppercase()
                    && (upper(s) == upper(&sheet) || (*from_file && s.is_none()))
            });
            if !listed {
                keys.push((name, sheet, false));
            }
        }
        keys.sort_by_cached_key(|(n, s, _)| (n.to_uppercase(), s.is_none(), upper(s)));
        let st = self.model.ext_lock();
        keys.into_iter()
            .map(|(name, sheet, from_file)| {
                let def = st
                    .names
                    .iter()
                    .find(|(l, n)| {
                        *l == link
                            && n.name.to_uppercase() == name.to_uppercase()
                            && upper(&n.scope) == upper(&sheet)
                    })
                    .map(|(_, n)| n.clone());
                ExtEntry {
                    name: def.as_ref().map_or(name, |d| d.name.clone()),
                    sheet_id: sheet.filter(|_| from_file),
                    def,
                }
            })
            .collect()
    }

    pub fn cfv_retired_names(&self) -> Vec<(String, String)> {
        let mut out = Vec::new();
        for (&sheet, sh) in &self.model.doc().cfv {
            let texts = sh.retired.iter().flat_map(|r| [&r.f1, &r.f2]);
            for text in texts.filter_map(|t| t.as_deref()?.strip_prefix('=')) {
                let Ok((f, _)) = self.model.compile_normalized(
                    text,
                    CellAddr::new(sheet, 0, 0),
                    self.compile_env(),
                ) else {
                    continue;
                };
                xlcalc_formula::formula::walk(&f.root, &mut |n| {
                    let (key, on) = match n {
                        Node::Name {
                            key,
                            sheet: Some(SheetRef::Sheet(on)),
                            ..
                        } => (key, *on),
                        Node::Name { key, .. } => (key, sheet),
                        _ => return,
                    };
                    if let Some(s) = self.model.sheet(on) {
                        out.push((s.name.to_string(), key.to_string()));
                    }
                });
            }
        }
        out
    }

    pub fn cfv_roots(&self) -> CfvRoots {
        let mut out = Vec::new();
        for (&sheet, sh) in &self.model.doc().cfv {
            let mut add = |dv: bool, index: usize, applies: &[Rect], f: [&Option<String>; 2]| {
                let (r, c) = bbox_tl(applies);
                let anchor = CellAddr::new(sheet, r, c);
                for (slot, t) in f.into_iter().enumerate() {
                    let Some(t) = t.as_deref().and_then(|t| t.strip_prefix('=')) else {
                        continue;
                    };
                    if let Ok((f, _)) = self.model.compile_normalized(t, anchor, self.compile_env())
                    {
                        out.push(RootSlot {
                            sheet,
                            dv,
                            index,
                            slot,
                            anchor,
                            root: f.root.clone(),
                        });
                    }
                }
            };
            for (i, r) in sh.rules.iter().enumerate() {
                add(false, i, sh.areas(r.id), [&r.f1, &r.f2]);
            }
            for (i, d) in sh.dvs.iter().enumerate() {
                add(true, i, &d.applies, [&d.f1, &d.f2]);
            }
        }
        CfvRoots(out)
    }

    pub fn save_data(&self) -> SaveData {
        use rayon::prelude::*;
        use xlcalc_model::{ExtLinkData, RichCell};
        let md = self.model;

        let mut sites: Vec<CellAddr> = Vec::new();
        for sh in md.sheets() {
            sites.extend(
                sh.entries()
                    .filter(|(_, _, e)| matches!(e, xlcalc_model::workbook::Entry::Formula(_)))
                    .map(|(r, c, _)| CellAddr::new(sh.id, r, c)),
            );
        }
        let file_formulas = sites
            .par_iter()
            .filter_map(|&a| Some((a, self.file_formula(a)?)))
            .collect::<Vec<_>>()
            .into_iter()
            .collect();
        let rich = md
            .doc()
            .rich
            .iter()
            .flat_map(|(&sheet, m)| m.keys().map(move |&(r, c)| CellAddr::new(sheet, r, c)))
            .filter_map(|a| {
                let pieces = self.rich_segments(a);
                let phonetic = self.rich_text(a).and_then(|r| r.phonetic.clone());
                (pieces.is_some() || phonetic.is_some())
                    .then_some((a, RichCell { pieces, phonetic }))
            })
            .collect();
        let ext = md
            .ext_file_links()
            .into_iter()
            .map(|(li, _)| {
                let data = ExtLinkData {
                    data: self.ext_data_read(li),
                    table: self.ext_link_table(li),
                };
                (li, data)
            })
            .collect();
        let table_formulas = md
            .data_tables()
            .iter()
            .filter_map(|t| {
                let i = t.interior();
                let top = CellAddr::new(t.sheet, i.r0, i.c0);
                Some((top, self.formula_text(top)?))
            })
            .collect();
        let mut chart_names = rustc_hash::FxHashMap::default();
        for d in md.doc().drawings.values() {
            for c in d.shapes.iter().filter_map(|s| s.chart.as_ref()) {
                for p in c.parts() {
                    if let xlcalc_model::drawing::Part::Name(n) = p {
                        chart_names
                            .entry((n.scope, n.name.clone()))
                            .or_insert_with(|| self.resolve_part(p).into_owned());
                    }
                }
            }
        }
        SaveData {
            load_pending: self.calc.state.load_pending,
            number_format_table: self.number_format_table(),
            cfv_retired_names: self.cfv_retired_names(),
            file_formulas,
            rich,
            ext,
            table_formulas,
            chart_names,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::plain_arithmetic;

    #[test]
    fn plain_arithmetic_takes_only_cells_numbers_and_binary_operators() {
        for t in [
            "A1*2",
            "B1+C1",
            "($B$1+C1)/100",
            "((A1))",
            "XFD1048576-1",
            "A1<>B1",
            "A1<=B1",
            "A1>=2",
            "A1=B1",
            "A1&B1",
            "A1^2",
            "0",
            "123456789012345",
        ] {
            assert!(plain_arithmetic(t), "{t}");
        }
        for t in [
            "",
            "-A1",
            "A1%",
            "+A1",
            "A1:B2",
            "Sheet1!A1",
            "SUM(A1)",
            "a1",
            "XFE1",
            "A0",
            "A1048577",
            "A01",
            "01",
            "1.5",
            "1E3",
            "\"x\"",
            "TRUE",
            "A1 + B1",
            "(A1",
            "A1)",
            "A1*",
            "A1**2",
            "A1#",
            "R1C1",
            "name",
            "{1,2}",
            "A1=<B1",
            "@A1",
            "A$",
            "$1",
            "1234567890123456",
        ] {
            assert!(!plain_arithmetic(t), "{t}");
        }
    }
}
