use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_model::colwidth::*;
use xlcalc_numfmt::{format_general_cell, format_general_cell_by, general_display_flag};
impl crate::host::BookRef<'_> {
    pub fn note_text_read(&self, addr: CellAddr) {
        let Value::Number(x) = self.value(addr) else {
            return;
        };
        if self.model.col_hidden(addr.sheet, addr.col) {
            return;
        }
        let Ok(f) = self
            .model
            .cellfmt
            .parse_stored(self.model.number_format(addr))
        else {
            return;
        };
        let Ok(out) = f.format_cell_number(x, &self.model.locale, self.model.settings.date_system)
        else {
            return;
        };
        if !matches!(
            parts(&out.text).as_slice(),
            [Part::General] | [Part::Char('-'), Part::General]
        ) {
            return;
        }
        let m = self.model.cell_measure(addr);
        let sf = ShownFont(m.as_ref());
        let avail = sf.room(self.model.cell_room_px(addr));
        let w = if x < 0.0 {
            avail.checked_sub(sf.char_px('-')).map(|a| a / sf.digit())
        } else {
            Some(avail / sf.digit())
        };
        let Some(w) = w else {
            return;
        };
        let mut flag = self
            .calc
            .general_flag
            .load(std::sync::atomic::Ordering::Relaxed);
        general_display_flag(x, w as i32, &mut flag);
        self.calc
            .general_flag
            .store(flag, std::sync::atomic::Ordering::Relaxed);
    }
}
impl crate::host::BookRef<'_> {
    pub fn filter_text(&self, addr: CellAddr) -> String {
        self.filter_text_memo(addr, &FmtMemo::default())
    }
}
impl crate::host::BookRef<'_> {
    pub fn filter_text_memo(&self, addr: CellAddr, memo: &FmtMemo) -> String {
        let s = self.shown_text_memo(addr, memo);
        if !s.is_empty() && s.bytes().all(|b| b == b'#') {
            self.display_text(addr)
        } else {
            s
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn shown_text(&self, addr: CellAddr) -> String {
        self.shown_text_memo(addr, &FmtMemo::default())
    }
}
impl crate::host::BookRef<'_> {
    fn shown_text_memo(&self, addr: CellAddr, memo: &FmtMemo) -> String {
        let Value::Number(x) = self.value(addr) else {
            return self.filled_text(addr, memo);
        };
        if self.model.col_hidden(addr.sheet, addr.col) {
            return self.display_text(addr);
        }
        let m = self.model.cell_measure(addr);
        let sf = ShownFont(m.as_ref());
        let avail = sf.room(self.model.cell_room_px(addr));
        let Some(f) = memo.get(self.model.number_format(addr), &self.model.cellfmt) else {
            return self.display_text(addr);
        };
        let Ok(out) = f.format_cell_number(x, &self.model.locale, self.model.settings.date_system)
        else {
            return sf.hashes(avail);
        };
        let parts = parts(&out.text);

        match parts.as_slice() {
            [Part::General] | [Part::Char('-'), Part::General] => {
                let neg = parts.len() == 2;
                let g = x.abs() * if neg { -1.0 } else { 1.0 };
                let dash = sf.char_px('-');
                let chars = if neg && avail >= dash {
                    (avail - dash) / sf.digit() + 1
                } else {
                    avail / sf.digit()
                };
                let fits = |s: &str| sf.general_px(s) <= avail;
                return format_general_cell_by(g, chars as usize, Some(&fits))
                    .map(|t| f.digits_of_tag(&t))
                    .unwrap_or_else(|| sf.hashes(avail));
            }
            _ => {}
        }
        let mut used = 0;
        let mut fill = None;
        for p in &parts {
            match p {
                Part::Char(c) => used += sf.char_px(*c),
                Part::Space(_) => used += sf.char_px(' '),
                Part::Fill(c) if fill.is_none() => fill = Some(*c),
                _ => {}
            }
        }
        let general = if parts.iter().any(|p| matches!(p, Part::General)) {
            let room = avail.saturating_sub(used) / sf.digit();
            match format_general_cell(x.abs(), room as usize) {
                Some(g) => {
                    used += sf.general_px(&g);
                    f.digits_of_tag(&g)
                }
                None => return sf.hashes(avail),
            }
        } else {
            String::new()
        };
        if used > avail {
            return sf.hashes(avail);
        }
        let mut s = String::new();
        let mut filled = false;
        for p in parts {
            match p {
                Part::Char(c) => s.push(c),
                Part::Space(_) => s.push(' '),
                Part::General => s.push_str(&general),
                Part::Fill(c) if !filled => {
                    filled = true;
                    let n = (avail - used) / sf.char_px(c).max(1);
                    s.extend(std::iter::repeat_n(c, n as usize));
                }
                Part::Fill(_) => {}
            }
        }
        s
    }
}
impl crate::host::BookRef<'_> {
    fn filled_text(&self, addr: CellAddr, memo: &FmtMemo) -> String {
        if let Value::Text(t) = self.value(addr) {
            if !t.contains(xlcalc_numfmt::FILL_MARK)
                && self
                    .model
                    .number_format(addr)
                    .eq_ignore_ascii_case("general")
            {
                let fast = t.to_string();
                debug_assert_eq!(fast, self.filled_text_full(addr, memo));
                return fast;
            }
        }
        self.filled_text_full(addr, memo)
    }

    fn filled_text_full(&self, addr: CellAddr, memo: &FmtMemo) -> String {
        let shown = self.display_text(addr);
        let Value::Text(t) = self.value(addr) else {
            return shown;
        };
        if self.model.col_hidden(addr.sheet, addr.col) {
            return shown;
        }
        let Some(f) = memo.get(self.model.number_format(addr), &self.model.cellfmt) else {
            return shown;
        };
        let Ok(out) = f.format_cell_text(&t, &self.model.locale) else {
            return shown;
        };
        let parts = parts(&out.text);
        if !parts.iter().any(|p| matches!(p, Part::Fill(_))) {
            return shown;
        }
        let avail = self.model.cell_room(addr);
        let used: u32 = parts
            .iter()
            .map(|p| match p {
                Part::Char(c) => char_px(*c),
                Part::Space(_) => char_px(' '),
                _ => 0,
            })
            .sum();
        let mut s = String::new();
        let mut filled = false;
        for p in parts {
            match p {
                Part::Char(c) => s.push(c),
                Part::Space(_) => s.push(' '),
                Part::Fill(c) if !filled => {
                    filled = true;
                    let n = avail.saturating_sub(used) / char_px(c).max(1);
                    s.extend(std::iter::repeat_n(c, n as usize));
                }
                _ => {}
            }
        }
        s
    }
}
