use std::collections::BTreeMap;
use std::sync::Arc;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::{Font, Underline};
use xlcalc_formula::edit_geom::{Axis, Shift};

#[derive(Clone, PartialEq, Debug)]
pub enum RunValue {
    Bool(bool),
    Int(i32),
    Num(f64),
    Text(Arc<str>),
}

#[derive(Clone, Copy, Default, PartialEq, Eq, Debug)]
pub struct FontExtra {
    pub charset: Option<u8>,
    pub condense: bool,
    pub extend: bool,
}

#[derive(Clone, PartialEq, Debug)]
pub struct RunFont {
    pub font: Font,
    pub extra: FontExtra,
}

#[derive(Clone, PartialEq, Debug)]
pub struct PhoneticRun {
    pub text: Arc<str>,
    pub from: u32,
    pub to: u32,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Phonetic {
    pub runs: Vec<PhoneticRun>,
    pub font: RunFont,

    pub font_id: u32,

    pub kind: u8,

    pub align: u8,
}

#[derive(Clone, Debug)]
pub struct Run {
    pub from: usize,
    pub to: usize,
    pub parts: Vec<(&'static str, RunValue)>,

    pub file: Option<RunFont>,
}

#[derive(Clone, Debug)]
pub struct RichText {
    pub text: Arc<str>,
    pub runs: Vec<Run>,
    pub phonetic: Option<Arc<Phonetic>>,
}
pub type RichMap = BTreeMap<(u32, u32), RichText>;
pub fn bgr(rgb: u32) -> u32 {
    ((rgb & 0xFF) << 16) | (rgb & 0xFF00) | ((rgb >> 16) & 0xFF)
}

pub fn underline_code(u: Underline) -> i32 {
    match u {
        Underline::None => -4142,
        Underline::Single => 2,
        Underline::Double => -4119,
        Underline::SingleAccounting => 4,
        Underline::DoubleAccounting => 5,
    }
}
pub fn underline_of(code: i32) -> Underline {
    match code {
        2 => Underline::Single,
        -4119 => Underline::Double,
        4 => Underline::SingleAccounting,
        5 => Underline::DoubleAccounting,
        _ => Underline::None,
    }
}
impl crate::doc::DocData {
    pub fn rich_set(&mut self, at: CellAddr, rich: RichText) {
        self.rich
            .entry(at.sheet)
            .or_default()
            .insert((at.row, at.col), rich);
    }

    pub fn rich_unset(&mut self, at: CellAddr, names: &[&str]) {
        let found = self
            .rich
            .get_mut(&at.sheet)
            .and_then(|m| m.get_mut(&(at.row, at.col)));
        if let Some(rich) = found {
            for run in &mut rich.runs {
                run.parts.retain(|(n, _)| !names.contains(n));
            }
        }
    }
}
impl crate::doc::DocData {
    pub fn rich_clear(&mut self, sheet: SheetId, r: &Rect) {
        if let Some(m) = self.rich.get_mut(&sheet) {
            m.retain(|&(row, col), _| !r.contains(row, col));
        }
    }
}
impl crate::doc::DocData {
    pub fn rich_paste(&mut self, ss: SheetId, src: Rect, ds: SheetId, pasted: Rect, cut: bool) {
        let inside: Vec<((u32, u32), RichText)> = self
            .rich
            .get(&ss)
            .into_iter()
            .flatten()
            .filter(|((r, c), _)| src.contains(*r, *c))
            .map(|(k, v)| (*k, v.clone()))
            .collect();
        if cut {
            self.rich_clear(ss, &src);
        }
        self.rich_clear(ds, &pasted);
        if inside.is_empty() {
            return;
        }
        let (rows, cols) = (src.rows(), src.cols());
        let mut r = pasted.r0;
        while r + rows - 1 <= pasted.r1 {
            let mut c = pasted.c0;
            while c + cols - 1 <= pasted.c1 {
                for ((nr, nc), rich) in &inside {
                    let at = CellAddr::new(ds, nr - src.r0 + r, nc - src.c0 + c);
                    self.rich_set(at, rich.clone());
                }
                c += cols;
            }
            r += rows;
        }
    }
}
impl crate::doc::DocData {
    pub fn rich_shift(&mut self, s: &Shift) {
        let rows = s.axis == Axis::Rows;
        let Some(m) = self.rich.get_mut(&s.sheet) else {
            return;
        };
        let old = std::mem::take(m);
        for ((r, c), rich) in old {
            let (along, across) = if rows { (r, c) } else { (c, r) };
            let outside = s.limit.is_some_and(|(p0, p1)| across < p0 || across > p1);
            let to = if outside {
                Some(along)
            } else {
                s.map_span(along, along).map(|(a, _)| a)
            };
            if let Some(a) = to {
                m.insert(if rows { (a, c) } else { (r, a) }, rich);
            }
        }
    }

    pub fn rich_sort_pairs(&mut self, pairs: &[(CellAddr, CellAddr)]) {
        let Some(first) = pairs.first() else {
            return;
        };
        let Some(m) = self.rich.get_mut(&first.0.sheet) else {
            return;
        };
        let moved: Vec<(CellAddr, Option<RichText>)> = pairs
            .iter()
            .map(|(from, to)| (*to, m.get(&(from.row, from.col)).cloned()))
            .collect();
        for (_, to) in pairs {
            m.remove(&(to.row, to.col));
        }
        for (to, rich) in moved {
            if let Some(rich) = rich {
                m.insert((to.row, to.col), rich);
            }
        }
    }

    pub fn rich_copy_sheet(&mut self, src: SheetId, new: SheetId) {
        if let Some(m) = self.rich.get(&src).cloned() {
            self.rich.insert(new, m);
        }
    }
}

impl crate::workbook::Model {
    pub fn rich_constant_text(&self, at: CellAddr) -> Option<Arc<str>> {
        let constant = self.sheet(at.sheet).is_some_and(|s| {
            matches!(
                s.cells.get(at.row, at.col),
                Some(crate::workbook::Entry::Const(_))
            )
        });
        let xlcalc_core::Value::Text(text) = self.value(at) else {
            return None;
        };
        constant.then(|| Arc::from(text.to_string().as_str()))
    }
}
impl crate::doc::DocData {
    pub fn rich_load(
        &mut self,
        text: Option<Arc<str>>,
        at: CellAddr,
        runs: &[(usize, usize, Option<RunFont>)],
        phonetic: Option<Phonetic>,
    ) {
        let Some(text) = text else {
            return;
        };
        let theme = self.style_table().theme.clone();
        let runs: Vec<Run> = runs
            .iter()
            .filter_map(|(from, to, font)| {
                let f = &font.as_ref()?.font;
                let flag = RunValue::Bool;
                let parts = vec![
                    ("Name", RunValue::Text(f.name.clone())),
                    ("Size", RunValue::Num(f64::from(f.size_twips) / 20.0)),
                    ("Bold", flag(f.bold)),
                    ("Italic", flag(f.italic)),
                    ("Underline", RunValue::Int(underline_code(f.underline))),
                    ("Strikethrough", flag(f.strikethrough)),
                    ("Superscript", flag(f.superscript)),
                    ("Subscript", flag(f.subscript)),
                    ("OutlineFont", flag(f.outline)),
                    ("Shadow", flag(f.shadow)),
                    (
                        "Color",
                        RunValue::Num(f64::from(bgr(theme.rgb_cv(f.color, 0)))),
                    ),
                ];
                Some(Run {
                    from: *from,
                    to: *to,
                    parts,
                    file: font.clone(),
                })
            })
            .collect();
        if !runs.is_empty() || phonetic.is_some() {
            let phonetic = phonetic.map(Arc::new);
            self.rich_set(
                at,
                RichText {
                    text,
                    runs,
                    phonetic,
                },
            );
        }
    }
}
