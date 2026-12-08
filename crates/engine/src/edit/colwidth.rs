use crate::workbook::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::fontwidth::FontMeasure;
use xlcalc_core::Value;
use xlcalc_model::colwidth::*;
use xlcalc_model::view::ColWidth;
use xlcalc_numfmt::{format_general_cell, general_best_fit, TEXT_GENERAL_WIDTH};

impl Workbook {
    pub fn set_column_width(&mut self, sheet: SheetId, c0: u32, c1: u32, cw: f64) {
        if cw <= 0.0 {
            self.set_cols_hidden(sheet, c0, c1 - c0 + 1, true);
            return;
        }
        let px = width_to_px_d(cw, self.model.digit_px());
        let std = self.model.sheet_std_px(sheet);
        let records: Vec<(u32, ColWidth)> = (c0..=c1)
            .map(|c| {
                let user = px != std || !self.model.doc().col_standard(sheet, c);
                (
                    c,
                    ColWidth {
                        px,
                        user,
                        best: false,
                    },
                )
            })
            .collect();
        self.show_cols_for_width(sheet, c0, c1);
        for (c, w) in records {
            let d = self.model.digit_px();
            self.model.doc_mut().put_col_record(sheet, c, w, d);
        }
    }

    pub fn use_standard_width(&mut self, sheet: SheetId, c0: u32, c1: u32) {
        self.show_cols_for_width(sheet, c0, c1);
        let v = self.model.doc_mut().sheet_doc_mut(sheet);
        v.col_px.retain(|c, _| !(c0..=c1).contains(c));
    }

    fn show_cols_for_width(&mut self, sheet: SheetId, c0: u32, c1: u32) {
        if (c0..=c1).any(|c| self.model.col_hidden(sheet, c)) {
            self.set_cols_hidden(sheet, c0, c1 - c0 + 1, false);
        }
    }

    pub fn paste_column_width(&mut self, from: SheetId, src: u32, sheet: SheetId, col: u32) {
        if self.model.col_hidden(from, src) {
            self.set_column_width(sheet, col, col, 0.0);
            return;
        }
        let std = self.model.sheet_std_px(sheet);
        if self.model.doc().col_standard(from, src) && self.model.sheet_std_px(from) == std {
            self.use_standard_width(sheet, col, col);
            return;
        }
        let record = self.model.doc().col_record(from, src);
        let px = self.model.col_px(from, src);
        let mut w = ColWidth {
            px,
            user: record.is_some_and(|w| w.user),
            best: record.is_some_and(|w| w.best),
        };

        if w.user && px == std {
            w.user = !self.model.doc().col_standard(sheet, col);
        }
        self.show_cols_for_width(sheet, col, col);
        let d = self.model.digit_px();
        self.model.doc_mut().put_col_record(sheet, col, w, d);
    }
}
impl Workbook {
    pub fn widen_for_format(&mut self, sheet: SheetId, rect: Rect) {
        let Some(sh) = self.model.sheet(sheet) else {
            return;
        };
        let cells: Vec<(u32, u32)> = sh.cells.iter_rect(rect).map(|(r, c, _)| (r, c)).collect();
        let mut need: Vec<(u32, u32)> = Vec::new();
        for (r, c) in cells {
            let addr = CellAddr::new(sheet, r, c);
            let al = &self.model.cell_style(addr).alignment;
            let indent = indent_px(al.indent, al.horizontal);
            if let Some(px) = self
                .model
                .fit_cell(addr, indent, &|m| self.text_px_for_widen(addr, m))
            {
                need.push((c, px));
            }
        }

        let mut fitted = Vec::new();
        for (c, px) in need {
            let set = self
                .model
                .doc()
                .sheet_doc(sheet)
                .and_then(|v| v.col_px.get(&c))
                .copied();
            if self.model.col_hidden(sheet, c) || set.is_some_and(|s| s.user && !s.best) {
                continue;
            }
            if px > set.map_or(self.model.sheet_std_px(sheet), |s| s.px) {
                if fitted.is_empty() {
                    fitted = (rect.r0..=rect.r1)
                        .filter(|&r| self.model.row_custom_h8(sheet, r).is_none())
                        .map(|r| (r, self.model.row_fit_tenths(sheet, r)))
                        .collect();
                }
                let max_px = self.model.max_px();
                self.model
                    .doc_mut()
                    .sheet_doc_mut(sheet)
                    .col_px
                    .insert(c, ColWidth::widened(px.min(max_px)));
            }
        }
    }

    pub fn widen_for_font(&mut self, sheet: SheetId, rect: Rect) {
        let Some(sh) = self.model.sheet(sheet) else {
            return;
        };
        let cells: Vec<(u32, u32)> = sh.cells.iter_rect(rect).map(|(r, c, _)| (r, c)).collect();
        let mut flag = self
            .calc
            .general_flag
            .load(std::sync::atomic::Ordering::Relaxed);
        for (r, c) in cells {
            let addr = CellAddr::new(sheet, r, c);
            let Value::Number(x) = self.book().value(addr) else {
                continue;
            };
            if self.model.cell_style(addr).alignment.indent != 0 {
                continue;
            }
            let Ok(f) = self
                .model
                .cellfmt
                .parse_stored(self.model.number_format(addr))
            else {
                continue;
            };
            let Ok(out) =
                f.format_cell_number(x, &self.model.locale, self.model.settings.date_system)
            else {
                continue;
            };
            let (need, px) = if matches!(
                parts(&out.text).as_slice(),
                [Part::General] | [Part::Char('-'), Part::General]
            ) {
                let m = self.model.cell_measure(addr);
                let sf = ShownFont(m.as_ref());

                let px = self.model.cell_room_px(addr);
                let avail = sf.room(px.saturating_sub(xlcalc_core::fontwidth::best_fit_room(
                    px,
                    self.model.digit_px(),
                )));
                let start = if x < 0.0 {
                    avail.saturating_sub(sf.char_px('-')) / sf.digit()
                } else {
                    avail / sf.digit()
                };
                let text = general_best_fit(x, start as i32, &mut flag);

                match self.model.fit_cell(addr, 0, &|m| general_run(&text, m)) {
                    Some(px) => (px - 1, px),
                    None => continue,
                }
            } else {
                match self
                    .model
                    .fit_cell(addr, 0, &|m| self.text_px_for_widen(addr, m))
                {
                    Some(px) => (px, px),
                    None => continue,
                }
            };
            let set = self
                .model
                .doc()
                .sheet_doc(sheet)
                .and_then(|v| v.col_px.get(&c))
                .copied();
            if self.model.col_hidden(sheet, c) || set.is_some_and(|s| s.user && !s.best) {
                continue;
            }
            if need > set.map_or(self.model.sheet_std_px(sheet), |s| s.px) {
                let max_px = self.model.max_px();
                self.model
                    .doc_mut()
                    .sheet_doc_mut(sheet)
                    .col_px
                    .insert(c, ColWidth::widened(px.min(max_px)));
            }
        }
    }

    pub fn widen_for_indent(&mut self, sheet: SheetId, rect: Rect) -> Vec<(u32, u32)> {
        let Some(sh) = self.model.sheet(sheet) else {
            return Vec::new();
        };
        let cells: Vec<(u32, u32)> = sh.cells.iter_rect(rect).map(|(r, c, _)| (r, c)).collect();
        let mut need: Vec<(u32, u32)> = Vec::new();
        for (r, c) in cells {
            let addr = CellAddr::new(sheet, r, c);
            let al = &self.model.cell_style(addr).alignment;
            let n = u32::from(al.indent);

            if n == 0
                || al.shrink
                || al.rotation != 0
                || !matches!(self.book().value(addr), Value::Number(_))
            {
                continue;
            }
            let indent = indent_px(al.indent, al.horizontal);
            if let Some(px) = self
                .model
                .fit_cell(addr, indent, &|m| self.full_text_px(addr, m))
            {
                need.push((c, px));
            }
        }

        let mut fitted = Vec::new();
        for (c, px) in need {
            let set = self
                .model
                .doc()
                .sheet_doc(sheet)
                .and_then(|v| v.col_px.get(&c))
                .copied();
            if self.model.col_hidden(sheet, c) || set.is_some_and(|s| s.user && !s.best) {
                continue;
            }
            if px > set.map_or(self.model.sheet_std_px(sheet), |s| s.px) {
                if fitted.is_empty() {
                    fitted = (rect.r0..=rect.r1)
                        .filter(|&r| self.model.row_custom_h8(sheet, r).is_none())
                        .map(|r| (r, self.model.row_fit_tenths(sheet, r)))
                        .collect();
                }
                let max_px = self.model.max_px();
                self.model
                    .doc_mut()
                    .sheet_doc_mut(sheet)
                    .col_px
                    .insert(c, ColWidth::widened(px.min(max_px)));
            }
        }
        fitted
    }

    pub(crate) fn widen_for_new_table(&mut self, sheet: SheetId, rect: Rect) {
        for c in rect.c0..=rect.c1 {
            let Value::Text(t) = self.book().value(CellAddr::new(sheet, rect.r0, c)) else {
                continue;
            };

            let px = t.chars().map(bold_char_px).sum::<u32>() + FILTER_BUTTON_PX + 6;
            let set = self
                .model
                .doc()
                .sheet_doc(sheet)
                .and_then(|v| v.col_px.get(&c))
                .copied();
            if self.model.col_hidden(sheet, c) || set.is_some_and(|s| s.user && !s.best) {
                continue;
            }
            if px > set.map_or(self.model.sheet_std_px(sheet), |s| s.px) {
                let max_px = self.model.max_px();
                self.model
                    .doc_mut()
                    .sheet_doc_mut(sheet)
                    .col_px
                    .insert(c, ColWidth::widened(px.min(max_px)));
            }
        }
    }
}
impl Workbook {
    pub fn autofit_columns(&mut self, sheet: SheetId, rect: Rect) {
        let Some(sh) = self.model.sheet(sheet) else {
            return;
        };
        let cells: Vec<(u32, u32)> = sh.cells.iter_rect(rect).map(|(r, c, _)| (r, c)).collect();
        let headers = self.model.filter_headers(sheet);
        let mut widest: std::collections::BTreeMap<u32, u32> = Default::default();
        for (r, c) in cells {
            let addr = CellAddr::new(sheet, r, c);
            let hdr = headers
                .iter()
                .find(|h| h.row == r && (h.c0..=h.c1).contains(&c));
            let button = hdr.map_or(0, |h| h.button);
            let px = match (self.book().value(addr), hdr) {
                (Value::Text(t), Some(h)) if h.bold => Some(fit_px(
                    t.chars().map(bold_char_px).sum::<u32>() + button,
                    self.model.digit_px(),
                )),
                _ => {
                    let al = &self.model.cell_style(addr).alignment;
                    let indent = if al.shrink || al.rotation != 0 {
                        0
                    } else {
                        indent_px(al.indent, al.horizontal)
                    };
                    self.model
                        .fit_cell(addr, indent + button, &|m| self.full_text_px(addr, m))
                }
            };
            if let Some(px) = px {
                let w = widest.entry(c).or_default();
                *w = (*w).max(px);
            }
        }
        for (c, px) in widest {
            if self.model.col_hidden(sheet, c) {
                self.set_cols_hidden(sheet, c, 1, false);
            }
            let d = self.model.digit_px();
            self.model.doc_mut().put_fit_width(sheet, c, px, d);
        }
    }
}
impl Workbook {
    pub fn autofit_pivot(&mut self, sheet: SheetId, rect: Rect, attrs: &[PivotFit], plan: &ColFit) {
        let Some(sh) = self.model.sheet(sheet) else {
            return;
        };
        let cells: Vec<(u32, u32)> = sh.cells.iter_rect(rect).map(|(r, c, _)| (r, c)).collect();
        let by_cell: std::collections::HashMap<(u32, u32), &PivotFit> =
            attrs.iter().map(|a| ((a.row, a.col), a)).collect();
        let mut widest: std::collections::BTreeMap<u32, u32> = Default::default();
        for (r, c) in cells {
            let addr = CellAddr::new(sheet, r, c);
            let at = by_cell.get(&(r, c)).copied();
            let px = match (self.book().value(addr), at) {
                (Value::Text(t), Some(a)) if a.bold => Some(t.chars().map(bold_char_px).sum()),
                _ => self.full_text_px(addr, None),
            };
            if let Some(px) = px {
                let w = widest.entry(c).or_default();
                *w = (*w).max(fit_px(px, self.model.digit_px()) + at.map_or(0, |a| a.extra));
            }
        }
        for (c, px) in plan.groups(rect.c0, rect.c1, &widest) {
            if !self.model.col_hidden(sheet, c) {
                let d = self.model.digit_px();
                self.model.doc_mut().put_fit_width(sheet, c, px, d);
            }
        }
    }
}
impl Workbook {
    fn full_text_px(&self, addr: CellAddr, m: Option<&FontMeasure>) -> Option<u32> {
        let x = match self.book().value(addr) {
            Value::Number(x) => x,
            Value::Blank => return None,
            _ => return text_run(&self.book().display_text(addr), m),
        };
        let f = self
            .model
            .cellfmt
            .parse_stored(self.model.number_format(addr))
            .ok()?;
        let out = f
            .format_cell_number(x, &self.model.locale, self.model.settings.date_system)
            .ok()?;
        let mut px = m.map_or(0, |m| m.c);
        for p in parts(&out.text) {
            px += match p {
                Part::Char(c) | Part::Space(c) => char_run(c, m)?,
                Part::Fill(_) => 0,

                Part::General => {
                    let g = format_general_cell(x.abs(), TEXT_GENERAL_WIDTH).unwrap_or_default();
                    let n = g.chars().count() as u32;
                    match m {
                        None => n * DIGIT_PX,
                        Some(m) if g.contains('E') => {
                            (n * m.digit + m.advance('E')? + m.advance('+')?)
                                .saturating_sub(2 * m.digit)
                        }
                        Some(m) => n * m.digit,
                    }
                }
            };
        }
        Some(px)
    }

    fn text_px_for_widen(&self, addr: CellAddr, m: Option<&FontMeasure>) -> Option<u32> {
        let x = match self.book().value(addr) {
            Value::Number(x) => x,
            Value::Bool(_) => return text_run(&self.book().display_text(addr), m),
            _ => return None,
        };
        let f = self
            .model
            .cellfmt
            .parse_stored(self.model.number_format(addr))
            .ok()?;
        let out = f
            .format_cell_number(x, &self.model.locale, self.model.settings.date_system)
            .ok()?;
        let parts = parts(&out.text);
        let mut px = m.map_or(0, |m| m.c);
        let mut general = false;
        for p in &parts {
            match p {
                Part::Char(c) | Part::Space(c) => px += char_run(*c, m)?,
                Part::Fill(_) => {}
                Part::General => general = true,
            }
        }
        if general {
            let bare = matches!(
                parts.as_slice(),
                [Part::General] | [Part::Char('-'), Part::General]
            );
            if bare || !self.book().shown_text(addr).bytes().all(|b| b == b'#') {
                return None;
            }
            let g = (1..=TEXT_GENERAL_WIDTH).find_map(|k| format_general_cell(x.abs(), k))?;
            px += text_run(&g, None)?;
        }
        Some(px)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn widths_round_trip() {
        assert_eq!(width_to_px(8.43), 100);
        assert_eq!(px_to_width(100), 8.45);
        assert_eq!(width_to_px(0.4), 7);
        assert_eq!(px_to_width(7), 0.39);
        assert_eq!(px_to_width(STANDARD_PX), 8.09);
        for px in [1, 17, 18, 96, 111, 2812] {
            assert_eq!(file_width_to_px(px_to_file_width(px)), px);
        }
    }

    #[test]
    fn stored_widths_of_binary_files() {
        for (px, coldx) in [(172, 4002), (62, 1442), (227, 5282)] {
            assert_eq!(px_to_coldx(px), coldx);
            assert_eq!(coldx_to_px(coldx), px);
            assert_eq!(file_width_to_px(px_to_file_width(coldx_to_px(coldx))), px);
        }
        assert_eq!(coldx_to_px(0), 0);
    }

    #[test]
    fn standard_width_put_keeps_the_read_back_value() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let d = wb.model.digit_px();
        wb.model.doc_mut().set_sheet_standard_width(s, 12.5, d);
        assert_eq!(
            wb.model.doc().sheet_doc(s).and_then(|v| v.std_cw),
            Some(12.55)
        );
    }

    #[test]
    fn format_put_widens_and_text_fits() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let a = |r, c| CellAddr::new(s, r, c);
        wb.set_formula(a(0, 4), "=DATE(2024,2,29)").unwrap();
        wb.set_number_format(s, Rect::cell(0, 4), "d-mmm-yy");
        wb.widen_for_format(s, Rect::cell(0, 4));
        assert_eq!(wb.model.column_width(s, 4), 8.45);
        assert_eq!(wb.model.cell_width(s, 4), (8.0, false));
        wb.set_value(a(0, 1), Value::Number(1234.5678));
        assert_eq!(wb.book().shown_text(a(0, 1)), "1234.568");
        wb.set_column_width(s, 1, 1, 2.0);
        assert_eq!(wb.book().shown_text(a(0, 1)), "##");
        wb.set_number_format(s, Rect::cell(0, 1), "* 0");
        wb.set_column_width(s, 1, 1, 8.09);
        assert_eq!(
            wb.book().shown_text(a(0, 1)),
            format!("{}1235", " ".repeat(11))
        );
    }

    #[test]
    fn file_widths_are_truncated() {
        assert_eq!(px_to_file_width(172), 4002.0 / 256.0);
    }

    #[test]
    fn the_user_flag_decides_standard() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let std = wb.model.sheet_std_px(s);

        wb.set_column_width(s, 1, 1, 20.0);
        wb.set_column_width(s, 1, 2, 8.09);
        assert!(!wb.model.doc().col_standard(s, 1));
        assert!(wb.model.doc().col_standard(s, 2));

        wb.set_cols_hidden(s, 3, 1, true);
        assert!(!wb.model.doc().col_standard(s, 3));
        let d = wb.model.digit_px();
        wb.model.doc_mut().set_sheet_standard_width(s, 20.0, d);
        wb.set_cols_hidden(s, 3, 1, false);
        assert_eq!(wb.model.col_px(s, 1), std);
        assert_eq!(wb.model.col_px(s, 2), wb.model.sheet_std_px(s));
        assert_eq!(wb.model.col_px(s, 3), wb.model.sheet_std_px(s));
        assert!(!wb.model.doc().col_standard(s, 3));
        wb.use_standard_width(s, 1, 1);
        assert!(wb.model.doc().col_standard(s, 1));
        assert_eq!(wb.model.col_px(s, 1), wb.model.sheet_std_px(s));
    }

    #[test]
    fn a_standard_width_put_shows_hidden_columns_that_are_not_user_set() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let w = |user| ColWidth {
            px: 227,
            user,
            best: false,
        };
        let d = wb.model.digit_px();
        wb.model
            .doc_mut()
            .set_column_record(s, 3, 3, w(false), true, d);
        let d = wb.model.digit_px();
        wb.model
            .doc_mut()
            .set_column_record(s, 4, 4, w(true), true, d);
        let d = wb.model.digit_px();
        wb.model.doc_mut().set_sheet_standard_width(s, 12.0, d);
        assert!(!wb.model.col_hidden(s, 3));
        assert_eq!(wb.model.col_px(s, 3), wb.model.sheet_std_px(s));
        assert!(wb.model.col_hidden(s, 4));
        wb.set_cols_hidden(s, 4, 1, false);
        assert_eq!(wb.model.col_px(s, 4), 227);
    }

    #[test]
    fn base_column_width_becomes_the_standard_width() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let std = wb.model.sheet_std_px(s);
        for cch in [0, 8, 264] {
            let d = wb.model.digit_px();
            wb.model.doc_mut().set_sheet_base_col_width(s, cch, d);
            assert_eq!(wb.model.sheet_std_px(s), std);
        }

        let d = wb.model.digit_px();
        wb.model.doc_mut().set_sheet_base_col_width(s, 10, d);
        assert_eq!(wb.model.sheet_std_px(s), 120);
    }

    #[test]
    fn a_colinfo_width_at_the_normal_digit() {
        for (coldx, d) in [(2340, 7), (2234, 11)] {
            assert_eq!(coldx_to_dx(coldx, d), standard_px_for(d));
        }
        assert_eq!(coldx_to_dx(300 * 256, 11), 3300);
    }

    #[test]
    fn biff_default_columns_leave_the_standard_width() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;

        assert_eq!(wb.model.biff_col_width_px(10), 120);
        assert_eq!(wb.model.biff_col_width_px(0), 8);
        assert_eq!(wb.model.biff_col_width_px(300), 3312);
        let d = wb.model.digit_px();
        wb.model
            .doc_mut()
            .load_default_columns(s, 256, 3312, true, d);
        assert_eq!(wb.model.sheet_std_px(s), wb.model.standard_px());
        assert_eq!(wb.model.col_px(s, 255), 3312);
        assert_eq!(wb.model.col_px(s, 256), wb.model.standard_px());
        assert!(!wb.model.doc().col_standard(s, 0));
    }
}
