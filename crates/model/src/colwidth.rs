use crate::view::ColWidth;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::fontwidth::FontMeasure;
use xlcalc_core::style::HAlign;
use xlcalc_numfmt::{FILL_MARK, GENERAL_MARK, SPACE_MARK};

pub const STANDARD_PX: u32 = 96;

pub const DIGIT_PX: u32 = 11;
pub const PAD_PX: u32 = 7;

pub const INDENT_PX: u32 = 12;

pub fn indent_px(level: u8, h: HAlign) -> u32 {
    let one = INDENT_PX * u32::from(level);
    if h == HAlign::Distributed {
        2 * one
    } else {
        one
    }
}

pub fn fit_px(s: u32, normal_d: u32) -> u32 {
    s + xlcalc_core::fontwidth::best_fit_growth(s, normal_d) + PAD_PX
}

pub fn digit_px(name: &str, size_twips: u32, bold: bool, italic: bool) -> u32 {
    let ppem = (size_twips + 5) / 10;
    xlcalc_core::gdi_metrics::digit_width(name, bold, italic, ppem)
}

pub fn pad_for(d: u32) -> u32 {
    2 * d.div_ceil(4) + 1
}

pub fn max_px_for(d: u32) -> u32 {
    255 * d + pad_for(d)
}

pub fn standard_px_for(d: u32) -> u32 {
    (8 * d + pad_for(d)).div_ceil(8) * 8
}

pub fn px_to_width_d(px: u32, d: u32) -> f64 {
    let pad = pad_for(d);
    let w = if px >= d + pad {
        f64::from(px - pad) / f64::from(d)
    } else {
        f64::from(px) / f64::from(d + pad)
    };
    (w * 100.0).round() / 100.0
}

pub fn width_to_px_d(cw: f64, d: u32) -> u32 {
    if d == DIGIT_PX {
        return width_to_px(cw);
    }
    let pad = pad_for(d);
    let px = if cw >= 1.0 {
        (cw * f64::from(d) + f64::from(pad) + 0.5).floor()
    } else {
        (cw * f64::from(d + pad) + 0.5).floor()
    };
    (px.max(0.0) as u32).min(255 * d + pad)
}

pub const MAX_PX: u32 = 2812;

pub const ASCII_PX: [u8; 95] = [
    4, 7, 7, 11, 11, 17, 13, 4, 7, 7, 11, 11, 6, 7, 6, 7, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11,
    6, 6, 11, 11, 11, 10, 18, 12, 12, 14, 14, 11, 11, 14, 14, 5, 7, 11, 10, 16, 14, 15, 12, 15, 12,
    11, 10, 14, 12, 18, 11, 11, 10, 6, 7, 6, 11, 9, 11, 11, 11, 11, 11, 11, 6, 10, 11, 5, 5, 10, 5,
    17, 11, 11, 11, 11, 7, 10, 7, 11, 9, 14, 9, 9, 9, 6, 10, 6, 11,
];

pub const BOLD_ASCII_PX: [u8; 95] = [
    4, 7, 8, 11, 11, 17, 13, 5, 7, 7, 11, 11, 6, 7, 6, 8, 11, 11, 11, 11, 11, 11, 11, 11, 11, 11,
    6, 6, 11, 11, 11, 10, 17, 12, 12, 14, 14, 11, 11, 14, 14, 6, 7, 12, 10, 16, 14, 14, 12, 14, 13,
    12, 10, 14, 12, 18, 12, 12, 11, 7, 8, 7, 11, 9, 11, 11, 12, 11, 12, 11, 7, 10, 12, 6, 6, 11, 6,
    18, 12, 11, 12, 12, 7, 10, 7, 12, 10, 15, 10, 10, 9, 7, 10, 7, 11,
];

pub fn bold_char_px(c: char) -> u32 {
    match c as u32 {
        n @ 32..=126 => u32::from(BOLD_ASCII_PX[(n - 32) as usize]),
        _ => DIGIT_PX,
    }
}

pub const FILTER_BUTTON_PX: u32 = 25;

#[derive(Default)]
pub struct FmtMemo(
    std::cell::RefCell<Option<(String, Option<std::rc::Rc<xlcalc_numfmt::NumberFormat>>)>>,
);
impl FmtMemo {
    #[inline]
    pub fn get(
        &self,
        code: &str,
        fmts: &crate::cellfmt::CellFormats,
    ) -> Option<std::rc::Rc<xlcalc_numfmt::NumberFormat>> {
        let mut m = self.0.borrow_mut();
        if let Some((c, f)) = m.as_ref() {
            if c == code {
                return f.clone();
            }
        }
        let f = fmts.parse_stored(code).ok().map(std::rc::Rc::new);
        *m = Some((code.to_string(), f.clone()));
        f
    }
}
pub struct HeaderFit {
    pub row: u32,
    pub c0: u32,
    pub c1: u32,
    pub bold: bool,
    pub button: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PivotFit {
    pub row: u32,
    pub col: u32,
    pub bold: bool,
    pub extra: u32,
}
impl PivotFit {
    pub fn header(row: u32, col: u32, extra: u32) -> PivotFit {
        PivotFit {
            row,
            col,
            bold: true,
            extra,
        }
    }
}

pub struct ColFit {
    pub compact: bool,
    pub left_cols: u32,
    pub levels: Vec<u8>,
}
impl ColFit {
    pub fn groups(
        &self,
        c0: u32,
        c1: u32,
        widest: &std::collections::BTreeMap<u32, u32>,
    ) -> Vec<(u32, u32)> {
        let outline = !self.compact || self.left_cols == 0;
        let lv = |c: u32| self.levels.get((c - c0) as usize).copied().unwrap_or(1);
        let top = (c0..=c1).map(lv).max().unwrap_or(1);
        let flat = (c0..=c1).map(lv).min().unwrap_or(1) == top;
        let mut out = Vec::new();
        let mut c = c0;
        while c <= c1 {
            let own = widest.get(&c).copied();
            if !outline {
                out.extend(own.map(|w| (c, w)));
            } else if c + 1 < c0 + self.left_cols {
            } else if c + 1 == c0 + self.left_cols || flat || lv(c) != top {
                out.extend(own.map(|w| (c, w)));
            } else {
                let mut end = c;
                while end < c1 && lv(end + 1) == top {
                    end += 1;
                }
                let w = (c..=end).filter_map(|k| widest.get(&k).copied()).max();
                out.extend(w.map(|w| (c, w)));
                out.extend((c + 1..=end).filter_map(|k| w.map(|w| (k, w))));
                c = end;
            }
            c += 1;
        }
        out
    }
}

pub fn char_px(c: char) -> u32 {
    match c as u32 {
        n @ 32..=126 => u32::from(ASCII_PX[(n - 32) as usize]),
        _ => DIGIT_PX,
    }
}

pub fn char_run(c: char, m: Option<&FontMeasure>) -> Option<u32> {
    match m {
        Some(m) => m.advance(c),
        None => Some(char_px(c)),
    }
}

pub fn general_run(text: &str, m: Option<&FontMeasure>) -> Option<u32> {
    let digit = m.map_or(DIGIT_PX, |m| m.digit);
    let mut px = m.map_or(0, |m| m.c);
    let body = match text.strip_prefix('-') {
        Some(rest) => {
            px += char_run('-', m)?;
            rest
        }
        None => text,
    };
    let n = body.chars().count() as u32;
    px += n * digit;
    if body.contains('E') {
        px = (px + char_run('E', m)? + char_run('+', m)?).saturating_sub(2 * digit);
    }
    Some(px)
}

pub fn text_run(s: &str, m: Option<&FontMeasure>) -> Option<u32> {
    let mut px = m.map_or(0, |m| m.c);
    for c in s.chars() {
        px += char_run(c, m)?;
    }
    Some(px)
}

pub fn file_width_to_px(w: f64) -> u32 {
    ((w * f64::from(DIGIT_PX) + f64::from(DIGIT_PX * DIGIT_PX) / 256.0)
        .floor()
        .max(0.0) as u32)
        .min(MAX_PX)
}

pub fn px_to_file_width(px: u32) -> f64 {
    f64::from(px_to_coldx(px)) / 256.0
}

pub fn px_to_coldx(px: u32) -> u32 {
    px * 256 / DIGIT_PX
}

pub fn coldx_to_px(coldx: u32) -> u32 {
    coldx_to_dx(coldx, DIGIT_PX).min(MAX_PX)
}

pub fn coldx_to_dx(coldx: u32, d: u32) -> u32 {
    (coldx + 128 / d) * d / 256
}

pub fn width_to_px(cw: f64) -> u32 {
    let px = if cw >= 1.0 {
        (cw * f64::from(DIGIT_PX) + f64::from(PAD_PX) + 0.5).floor()
    } else {
        (cw * 18.0 + 0.5).floor()
    };
    (px.max(0.0) as u32).min(MAX_PX)
}

pub fn px_to_width(px: u32) -> f64 {
    let w = if px >= 18 {
        f64::from(px - PAD_PX) / f64::from(DIGIT_PX)
    } else {
        f64::from(px) / 18.0
    };
    (w * 100.0).round() / 100.0
}

pub enum Part {
    Char(char),

    Space(char),
    Fill(char),
    General,
}
pub fn parts(s: &str) -> Vec<Part> {
    let mut out = Vec::new();
    let mut it = s.chars();
    while let Some(c) = it.next() {
        out.push(match c {
            SPACE_MARK => Part::Space(it.next().unwrap_or(' ')),
            FILL_MARK => Part::Fill(it.next().unwrap_or(' ')),
            GENERAL_MARK => Part::General,
            c => Part::Char(c),
        });
    }
    out
}

pub struct ShownFont<'a>(pub Option<&'a FontMeasure>);
impl ShownFont<'_> {
    pub fn digit(&self) -> u32 {
        self.0.map_or(DIGIT_PX, |m| m.digit)
    }

    pub fn room(&self, px: u32) -> u32 {
        match self.0 {
            Some(m) => px.saturating_sub(2 * m.g + 1 + m.c),
            None => px.saturating_sub(PAD_PX),
        }
    }

    pub fn char_px(&self, c: char) -> u32 {
        char_run(c, self.0).unwrap_or_else(|| self.digit())
    }

    pub fn general_px(&self, s: &str) -> u32 {
        s.chars()
            .map(|c| {
                if c.is_ascii_digit() || c == '.' {
                    self.digit()
                } else {
                    self.char_px(c)
                }
            })
            .sum()
    }

    pub fn hashes(&self, room: u32) -> String {
        let w = self
            .0
            .map_or(DIGIT_PX, |m| m.advance('#').unwrap_or(m.digit));
        "#".repeat((room / w.max(1)) as usize)
    }
}
impl crate::workbook::Model {
    pub fn col_px(&self, sheet: SheetId, col: u32) -> u32 {
        self.doc
            .sheet_doc(sheet)
            .and_then(|v| v.col_px.get(&col))
            .filter(|w| w.px != 0)
            .map_or_else(|| self.sheet_std_px(sheet), |w| w.px)
    }
}
impl crate::doc::DocData {
    pub fn col_record(&self, sheet: SheetId, col: u32) -> Option<ColWidth> {
        self.sheet_doc(sheet)?.col_px.get(&col).copied()
    }

    pub fn col_standard(&self, sheet: SheetId, col: u32) -> bool {
        !self.col_record(sheet, col).is_some_and(|w| w.user)
    }
}
impl crate::workbook::Model {
    pub fn sheet_std_px(&self, sheet: SheetId) -> u32 {
        self.doc.sheet_std_px(sheet, self.digit_px())
    }
}
impl crate::doc::DocData {
    pub fn sheet_std_px(&self, sheet: SheetId, d: u32) -> u32 {
        self.sheet_doc(sheet)
            .and_then(|v| v.std_cw)
            .map_or_else(|| standard_px_for(d), |cw| width_to_px_d(cw, d))
    }
}

impl crate::doc::DocData {
    pub fn set_sheet_standard_width(&mut self, sheet: SheetId, cw: f64, d: u32) {
        let px = width_to_px_d(cw, d);
        let default = standard_px_for(d);

        let kept = px_to_width_d(px, d);
        let v = self.sheet_doc_mut(sheet);
        v.std_cw = (px != default).then_some(kept);
        let hidden = &mut v.hidden_cols;
        v.col_px.retain(|c, w| {
            if !w.user {
                hidden.remove(c);
            }
            w.user
        });
    }

    pub fn set_sheet_base_col_width(&mut self, sheet: SheetId, cch: u32, d: u32) {
        if cch == 0 || cch == 8 || cch > 255 {
            return;
        }
        let px = (cch * d + pad_for(d)).div_ceil(8) * 8;
        self.set_sheet_standard_px(sheet, px.min(max_px_for(d)), d);
    }
}
impl crate::workbook::Model {
    pub fn biff_col_width_px(&self, cch: u16) -> u32 {
        let d = self.digit_px();
        let px = i32::from(cch as i16) * d as i32 + pad_for(d) as i32 + 7;
        (px & 0xfff8) as u32
    }
}
impl crate::doc::DocData {
    pub fn load_default_columns(&mut self, sheet: SheetId, cols: u32, px: u32, user: bool, d: u32) {
        for c in 0..cols {
            let w = ColWidth {
                px,
                user,
                best: false,
            };
            self.put_col_record(sheet, c, w, d);
        }
    }
}
impl crate::doc::DocData {
    pub fn set_sheet_standard_px(&mut self, sheet: SheetId, px: u32, d: u32) {
        let kept = px_to_width_d(px, d);
        self.sheet_doc_mut(sheet).std_cw = (px != standard_px_for(d)).then_some(kept);
    }
}
impl crate::workbook::Model {
    pub fn sheet_standard_width(&self, sheet: SheetId) -> f64 {
        px_to_width_d(self.sheet_std_px(sheet), self.digit_px())
    }
}
impl crate::workbook::Model {
    pub fn digit_px(&self) -> u32 {
        let f = &self.base_style().font;
        digit_px(&f.name, f.size_twips, f.bold, f.italic)
    }

    pub fn window_headers_px(&self, zoom: u32, last_row: u32) -> (u32, u32) {
        let f = &self.base_style().font;
        let ppem = ((((f.size_twips + 5) / 10).max(2) * zoom + 50) / 100).max(2);
        let tm = xlcalc_core::gdi_metrics::tm(&f.name, true, f.italic, ppem);
        let d = tm.digit.max(1) as u32;
        let overhang = xlcalc_core::gdi_metrics::overhang(&f.name, true, f.italic, ppem);
        let digits = match last_row {
            0..999 => 3,
            999..9_999 => 4,
            9_999..99_999 => 5,
            99_999..999_999 => 6,
            _ => 7,
        };
        let (ascent, descent) = xlcalc_core::gdi_metrics::ascent_descent(&tm);
        (digits * d + overhang + pad_for(d), ascent + descent)
    }

    pub fn max_px(&self) -> u32 {
        let d = self.digit_px();
        255 * d + pad_for(d)
    }

    pub fn standard_px(&self) -> u32 {
        standard_px_for(self.digit_px())
    }

    pub fn standard_width(&self) -> f64 {
        px_to_width_d(self.standard_px(), self.digit_px())
    }
}
impl crate::workbook::Model {
    pub fn column_width(&self, sheet: SheetId, col: u32) -> f64 {
        if self.col_hidden(sheet, col) {
            0.0
        } else {
            px_to_width_d(self.col_px(sheet, col), self.digit_px())
        }
    }

    pub fn column_points(&self, sheet: SheetId, col: u32) -> f64 {
        if self.col_hidden(sheet, col) {
            0.0
        } else {
            f64::from(self.col_px(sheet, col)) / 2.0
        }
    }

    pub fn cell_width(&self, sheet: SheetId, col: u32) -> (f64, bool) {
        if self.col_hidden(sheet, col) {
            return (0.0, false);
        }
        (
            (self.column_width(sheet, col) + 0.5).floor(),
            self.doc.col_standard(sheet, col),
        )
    }
}
impl crate::doc::DocData {
    pub fn put_col_record(&mut self, sheet: SheetId, col: u32, w: ColWidth, d: u32) {
        let plain = w.px == self.sheet_std_px(sheet, d) && !w.user && !w.best;
        let v = self.sheet_doc_mut(sheet);
        if plain {
            v.col_px.remove(&col);
        } else {
            v.col_px.insert(col, w);
        }
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn column_state(&self, sheet: SheetId) -> Vec<(u32, ColWidth, bool)> {
        let Some(v) = self.doc.sheet_doc(sheet) else {
            return Vec::new();
        };
        let mut cols: Vec<u32> = v.col_px.keys().chain(&v.hidden_cols).copied().collect();
        cols.sort_unstable();
        cols.dedup();
        cols.into_iter()
            .map(|c| {
                let w = v.col_px.get(&c).copied().unwrap_or_default();
                (c, w, v.hidden_cols.contains(&c))
            })
            .collect()
    }
}
impl crate::doc::DocData {
    pub fn set_column_record(
        &mut self,
        sheet: SheetId,
        c0: u32,
        c1: u32,
        w: ColWidth,
        hidden: bool,
        d: u32,
    ) {
        let w = ColWidth {
            px: w.px.min(max_px_for(d)),
            ..w
        };
        for c in c0..=c1 {
            if w.px != 0 || hidden {
                self.put_col_record(sheet, c, w, d);
            }
            if hidden {
                self.sheet_doc_mut(sheet).hidden_cols.insert(c);
            }
        }
    }
}
impl crate::doc::DocData {
    pub fn put_fit_width(&mut self, sheet: SheetId, col: u32, px: u32, d: u32) {
        let px = px.min(max_px_for(d));
        let user = px != self.sheet_std_px(sheet, d) || !self.col_standard(sheet, col);
        self.put_col_record(
            sheet,
            col,
            ColWidth {
                px,
                user,
                best: true,
            },
            d,
        );
    }
}
impl crate::workbook::Model {
    pub fn filter_headers(&self, sheet: SheetId) -> Vec<HeaderFit> {
        let mut out = Vec::new();
        if let Some(v) = self.views.get(&sheet) {
            for f in v.filters.iter().filter(|f| f.table.is_none()) {
                if let Some(r) = self.filter_rect(sheet, f) {
                    out.push(HeaderFit {
                        row: r.r0,
                        c0: r.c0,
                        c1: r.c1,
                        bold: false,
                        button: FILTER_BUTTON_PX,
                    });
                }
            }
        }
        for t in self
            .tables()
            .iter()
            .filter(|t| t.sheet == sheet && t.headers)
        {
            out.push(HeaderFit {
                row: t.rect.r0,
                c0: t.rect.c0,
                c1: t.rect.c1,
                bold: true,
                button: if t.show_filter { FILTER_BUTTON_PX } else { 0 },
            });
        }
        out
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn cell_measure(&self, addr: CellAddr) -> Option<FontMeasure> {
        let f = &self.cell_style(addr).font;
        let reference = f.name.eq_ignore_ascii_case("Aptos Narrow")
            && f.size_twips == 220
            && !f.bold
            && !f.italic
            && !f.superscript
            && !f.subscript;
        if reference {
            None
        } else {
            FontMeasure::new(f)
        }
    }

    pub fn fit_cell(
        &self,
        addr: CellAddr,
        indent: u32,
        measure: &dyn Fn(Option<&FontMeasure>) -> Option<u32>,
    ) -> Option<u32> {
        if let Some(m) = self.cell_measure(addr) {
            if let Some(run) = measure(Some(&m)) {
                return Some(m.fit(run + indent, self.digit_px()));
            }
        }
        measure(None).map(|run| fit_px(run + indent, self.digit_px()))
    }
}
impl crate::workbook::Model {
    pub fn cell_room(&self, addr: CellAddr) -> u32 {
        self.cell_room_px(addr).saturating_sub(PAD_PX)
    }
}
impl crate::workbook::Model {
    pub fn cell_room_px(&self, addr: CellAddr) -> u32 {
        let (c0, c1) = self
            .merge_at(addr)
            .map_or((addr.col, addr.col), |m| (m.c0, m.c1));
        let px: u32 = (c0..=c1)
            .filter(|&c| !self.col_hidden(addr.sheet, c))
            .map(|c| self.col_px(addr.sheet, c))
            .sum();
        px
    }
}
