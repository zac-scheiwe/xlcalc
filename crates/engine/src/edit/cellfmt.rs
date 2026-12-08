use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::Style;
use xlcalc_core::Value;
use xlcalc_formula::formula::{CRef, Node, SheetRef};
use xlcalc_formula::meta;
use xlcalc_model::cellfmt::*;
use xlcalc_model::workbook::LastFormat;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, Entry};
use xlcalc_numfmt::fillfmt::Fm;
use xlcalc_numfmt::LimPrec;
use xlcalc_numfmt::{compile_for_compare, designators, Designators};
use xlcalc_parser::ast::{BinOp, UnaryOp};
impl Workbook {
    pub fn note_number_format(&mut self, fmt: Option<&str>) {
        self.model.session.last_format.set(fmt.map(str::to_string));
    }

    pub fn note_cell_format(&mut self, addr: CellAddr) {
        let f = self.model.number_format(addr);
        if !f.eq_ignore_ascii_case("general") {
            self.model.session.last_format.set(Some(f.to_string()));
        }
    }

    pub fn note_exact_cell_format(&mut self, addr: CellAddr) {
        let f = self.model.number_format(addr).to_string();
        self.model.session.last_format.set(Some(f));
    }

    pub fn share_last_format(&mut self, shared: &LastFormat) {
        self.model.session.last_format = shared.clone();
    }

    pub fn set_directory(&mut self, dir: &str) {
        self.model.session.directory = dir.to_string();
    }

    pub fn adopt_last_format(&mut self, shared: &LastFormat) {
        if !self.model.session.last_format.is(shared) {
            shared.set(self.model.session.last_format.get());
            self.share_last_format(shared);
        }
    }

    pub fn subtotal_label_format(&mut self, addr: CellAddr) {
        let Some(f) = self.model.session.last_format.take() else {
            return;
        };
        let cur = self.model.number_format(addr);
        if self.should_install_format(cur, &f) {
            self.model.store_format(addr, &f);
        }
    }

    pub(crate) fn should_install_format(&self, cur: &str, new: &str) -> bool {
        if cur.eq_ignore_ascii_case(new) || !self.book().is_builtin_format(cur) {
            return false;
        }
        if cur.eq_ignore_ascii_case("general") {
            return true;
        }
        let ty = |f: &str| Fm::of(f, !self.book().is_builtin_format(f)).ty;
        let t_cur = ty(cur);
        if t_cur == 1 {
            return false;
        }
        let t_new = ty(new);
        t_new != 1 && t_new != t_cur
    }
}
impl Workbook {
    pub(crate) fn fraction_first(&mut self, addr: CellAddr) -> bool {
        let Some(f) = self.model.cellfmt.fmt(addr).cloned() else {
            return false;
        };
        matches!(
            Fm::of(&f, !self.book().is_builtin_format(&f)).ty,
            1 | 2 | 5 | 6 | 7 | 10
        )
    }

    pub(crate) fn date_or_text_format(&mut self, addr: CellAddr, or_text: bool) -> bool {
        let Some(f) = self.model.cellfmt.fmt(addr).cloned() else {
            return false;
        };
        (or_text && &*f == "@") || self.model.cellfmt.compile(&f).is_some_and(|c| c.is_date())
    }
}
impl Workbook {
    fn apply_format(&mut self, sheet: SheetId, rect: Rect, fmt: &str, ampm: Designators) -> String {
        let spelled = norm_format(fmt, ampm);

        let implicit = !fmt.contains(';') && spelled.ends_with(";General");
        let loc = self.book().input_env().locale.clone();
        let fmt = self.model.cellfmt.registered(&loc, fmt, spelled);
        self.model
            .apply_style_with(sheet, rect, &|s: &Style| Style {
                implicit_general: implicit,
                ..s.with_number_format(&fmt)
            });
        fmt
    }
}
impl Workbook {
    fn custom_slot(&self, code: &str) -> Option<usize> {
        (code != "General" && !self.book().is_builtin_format(code))
            .then(|| self.book().number_format_table().slot(code))
    }
}
impl Workbook {
    pub fn cfv_formats_loaded<'a>(
        &mut self,
        dxfs: impl Iterator<Item = &'a mut xlcalc_model::cfv::Dxf>,
    ) {
        let mut formatted = Vec::new();
        for d in dxfs {
            self.model.cellfmt.dxf_clock += 1;
            d.made.stamp = self.model.cellfmt.dxf_clock;
            if d.mask.number_format {
                self.model.register_number_format(&d.style.number_format);
                formatted.push(d);
            }
        }
        if formatted.is_empty() {
            return;
        }
        let mut table = self.book().number_format_table();
        for d in formatted {
            let code = stored_format(&d.style.number_format);
            d.made.slot = (code != "General" && !self.book().is_builtin_format(&code))
                .then(|| table.slot(&code));
        }
    }

    pub fn cfv_put_number_format(&mut self, sheet: SheetId, id: u32, code: &str) {
        let spelled = norm_format(code, designators(0));
        let loc = self.book().input_env().locale.clone();
        let fmt = self.model.cellfmt.registered(&loc, code, spelled);
        let slot = self.custom_slot(&fmt);
        let sh = self.model.doc_mut().cfv_sheet_mut(sheet);
        if let Some(i) = sh.index_of(id) {
            let d = &mut sh.rules[i].dxf;
            d.mask.number_format = true;
            d.style.number_format = fmt.as_str().into();
            d.made.slot = slot;
        }

        if let Some(b) = sh.block_of(id) {
            sh.reenter(b);
        }
        self.model.cfv_format_made(sheet, id);
    }

    pub fn delete_number_format(&mut self, code: &str) -> bool {
        let spelled = norm_format(code, None);
        if spelled == "General" || self.book().is_builtin_format(&spelled) {
            self.note_number_format(Some(&spelled));
            return false;
        }
        let key = compile_for_compare(&spelled);
        let held = |f: &str| f != "General" && compile_for_compare(f) == key;
        let Some(slot) = self
            .book()
            .number_format_table()
            .codes()
            .iter()
            .position(|f| held(f))
        else {
            self.note_number_format(None);
            return true;
        };
        let cf = &mut self.model.cellfmt;
        cf.format_order.retain(|f| !held(f));
        cf.format_seen.retain(|f| !held(f));
        cf.registry.remove(&key);
        let normal = cf.base.number_format.clone();
        let to = if held(&normal) {
            Arc::from("General")
        } else {
            normal
        };
        cf.replace_number_format(&held, &to);
        for n in &mut self.model.doc_mut().style_table_mut().named {
            if held(&n.style.number_format) {
                n.style = n.style.with_number_format(&to);
            }
        }
        for sh in self.model.doc_mut().cfv.values_mut() {
            for r in &mut sh.rules {
                if r.dxf.mask.number_format && held(&r.dxf.style.number_format) {
                    r.dxf.style.number_format = to.clone();
                }
            }
        }

        let next = self.book().number_format_table().codes().get(slot).cloned();
        self.note_number_format(next.as_deref());
        true
    }

    pub fn set_number_format_stored(&mut self, sheet: SheetId, rect: Rect, code: &str) {
        let fmt = stored_format(code);
        self.model.cellfmt.register_stored(&fmt);
        self.command(Command::Format, |wb| {
            wb.model
                .apply_style_with(sheet, rect, &|s: &Style| s.with_number_format(&fmt));
            RecalcReport::default()
        });
    }

    pub fn clear_formats(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        self.command(Command::ClearFormats, |wb| {
            wb.note_changed(sheet, &[rect]);
            wb.clear_formats_run(sheet, rect)
        })
    }

    fn clear_formats_run(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        self.model.reset_style(sheet, rect);
        let r = self.unmerge_cells(sheet, rect);

        self.notify_cell_change(sheet);
        r
    }
}
impl Workbook {
    pub fn set_style_with(&mut self, sheet: SheetId, rect: Rect, f: &dyn Fn(&Style) -> Style) {
        self.command(Command::Format, |wb| {
            wb.model.set_style_with_run(sheet, rect, f, true)
        })
    }

    pub fn set_style_with_merged(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        f: &dyn Fn(&Style) -> Style,
    ) {
        self.command(Command::Format, |wb| {
            wb.model.set_style_with_run(sheet, rect, f, false)
        })
    }
}
impl Workbook {
    pub fn set_cell_style(&mut self, sheet: SheetId, rect: Rect, style: &Style) -> RecalcReport {
        self.command(Command::Format, |wb| {
            wb.set_cell_style_run(sheet, rect, style)
        })
    }

    fn set_cell_style_run(&mut self, sheet: SheetId, rect: Rect, style: &Style) -> RecalcReport {
        let fmt = style.number_format.clone();
        let rest = style.clone();
        self.set_style_with(sheet, rect, &|s: &Style| Style {
            number_format: s.number_format.clone(),
            ..rest.clone()
        });
        self.set_number_format_body(sheet, rect, &fmt, None)
    }
}
impl Workbook {
    pub fn reset_number_format(&mut self, sheet: SheetId, rect: Rect) {
        self.command(Command::Format, |wb| {
            wb.reset_number_format_run(sheet, rect)
        })
    }

    fn reset_number_format_run(&mut self, sheet: SheetId, rect: Rect) {
        if let Some(runs) = self.model.view_visible_runs(sheet, rect) {
            for run in runs {
                self.reset_number_format_run(sheet, run);
            }
            return;
        }
        self.model.reset_style(sheet, rect);
        let mode = std::mem::replace(&mut self.model.settings.mode, CalcMode::Manual);
        self.unmerge_cells(sheet, rect);
        self.model.settings.mode = mode;
    }

    pub fn set_number_format_unrounded(&mut self, sheet: SheetId, rect: Rect, fmt: &str) {
        if self.model.sheet(sheet).is_none() {
            return;
        }
        let before = self.model.late_candidates(sheet, rect, false);
        let stored = self.apply_format(sheet, rect, fmt, None);
        self.model.note_late_formats(sheet, before);
        self.model.note_table_col_formats(sheet, rect, &stored);
    }

    pub fn set_number_format(&mut self, sheet: SheetId, rect: Rect, fmt: &str) -> RecalcReport {
        self.set_number_format_lcid(sheet, rect, fmt, 0)
    }

    pub fn set_number_format_lcid(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        fmt: &str,
        lcid: u32,
    ) -> RecalcReport {
        self.command(Command::Format, |wb| {
            wb.set_number_format_run(sheet, rect, fmt, designators(lcid))
        })
    }

    pub fn set_number_format_copy(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        code: &str,
    ) -> RecalcReport {
        self.command(Command::Format, |wb| {
            wb.set_number_format_run(sheet, rect, code, None)
        })
    }

    fn set_number_format_run(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        fmt: &str,
        ampm: Designators,
    ) -> RecalcReport {
        let r = self.set_number_format_body(sheet, rect, fmt, ampm);
        if self.model.sheet(sheet).is_some()
            && !(rect.r0 == 0 && rect.r1 + 1 >= xlcalc_core::address::MAX_ROWS)
        {
            self.model.doc_mut().view_touch_row(sheet, rect.r1);
        }
        r
    }

    pub fn mark_custom_code(&mut self, sheet: SheetId, rect: Rect, fmt: &str, host_spelling: bool) {
        let short = self.book().input_env().locale.short_date_format.clone();
        let is_short = fmt.eq_ignore_ascii_case(&short)
            || fmt
                .strip_suffix(" h:mm")
                .is_some_and(|d| d.eq_ignore_ascii_case(&short));
        if (is_short || host_spelling) && self.model.sheet(sheet).is_some() {
            self.model
                .apply_style_with(sheet, rect, &|s: &Style| Style {
                    custom_code: true,
                    ..s.clone()
                });
        }
    }

    fn set_number_format_body(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        fmt: &str,
        ampm: Designators,
    ) -> RecalcReport {
        if self.model.sheet(sheet).is_none() || format_refused(fmt) {
            return RecalcReport::default();
        }
        let before = self.model.late_candidates(sheet, rect, true);
        let formats = self.model.number_formats_of_constants(sheet, rect);
        let stored = self.apply_format(sheet, rect, fmt, ampm);
        self.model.note_late_formats(sheet, before);
        self.model.note_table_col_formats(sheet, rect, &stored);
        self.round_reformatted(sheet, rect, formats)
    }
}
impl Workbook {
    pub fn round_reformatted(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        before: Vec<(CellAddr, Arc<str>)>,
    ) -> RecalcReport {
        if !self.model.cellfmt.precision {
            return RecalcReport::default();
        }
        let changed = before
            .into_iter()
            .filter(|(a, was)| self.model.cellfmt.style(*a).number_format != *was)
            .map(|(a, _)| a)
            .collect();
        self.round_range(sheet, rect, changed)
    }

    fn round_stored(&mut self, addr: CellAddr) {
        let entry = self
            .model
            .sheet(addr.sheet)
            .and_then(|s| s.cells.get(addr.row, addr.col));
        let Some(Entry::Const(Value::Number(n))) = entry else {
            return;
        };
        let n = *n;
        if self.model.locked_on_protected(addr) {
            return;
        }
        let v = self.model.precision_value(addr, n, LimPrec::Cell);
        if v.to_bits() != n.to_bits() {
            self.set_value_exact(addr, Value::Number(v));
        }
    }
}
impl Workbook {
    fn round_range(&mut self, sheet: SheetId, rect: Rect, changed: Vec<CellAddr>) -> RecalcReport {
        let sh = self.model.sheet(sheet).unwrap();
        let mut formulas = Vec::new();
        for (_, _, e) in sh.cells.iter_rect(rect) {
            if let Entry::Formula(fid) = e {
                formulas.push(*fid);
            }
        }
        for (fid, _) in sh.spills.intersecting(&rect) {
            formulas.push(fid);
        }
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;
        for a in changed {
            self.round_stored(a);
        }
        for fid in formulas {
            calc::mark_dirty(&mut self.book_mut(), fid);
        }
        self.model.settings.mode = mode;
        if mode == CalcMode::Automatic {
            self.recalc_applied()
        } else {
            RecalcReport::default()
        }
    }

    pub fn set_precision_as_displayed(&mut self, on: bool) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_precision_as_displayed_run(on))
    }

    fn set_precision_as_displayed_run(&mut self, on: bool) -> RecalcReport {
        self.model.cellfmt.precision = on;

        let ids: Vec<SheetId> = self.model.sheets().map(|s| s.id).collect();
        let mut consts = Vec::new();
        for s in ids.into_iter().filter(|_| on) {
            let sh = self.model.sheet(s).unwrap();
            for (r, c, e) in sh.cells.iter() {
                if let Entry::Const(Value::Number(_)) = e {
                    consts.push(CellAddr::new(s, r, c));
                }
            }
        }
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;
        for a in consts {
            self.round_stored(a);
        }
        let fids: Vec<_> = self.model.formula_ids().collect();
        for fid in fids {
            if on {
                if let Value::Number(n) = self.model.formula(fid).value {
                    let a = self.model.formula(fid).addr;
                    if !self.model.locked_on_protected(a) {
                        let v = self.model.precision_value(a, n, LimPrec::Cell);
                        self.model.formula_mut(fid).value = Value::Number(v);
                    }
                }
            }
            calc::mark_dirty(&mut self.book_mut(), fid);
        }
        self.model.settings.mode = mode;
        self.recalc_point()
    }

    pub fn set_value_exact(&mut self, addr: CellAddr, v: Value) -> RecalcReport {
        let pad = std::mem::replace(&mut self.model.cellfmt.precision, false);
        let r = self.set_value(addr, v);
        self.model.cellfmt.precision = pad;
        r
    }

    pub(crate) fn precision_const(&mut self, addr: CellAddr, v: Value) -> Value {
        match v {
            Value::Number(n) if self.model.cellfmt.precision => {
                Value::Number(self.model.precision_value(addr, n, LimPrec::Store))
            }
            v => v,
        }
    }

    pub(crate) fn note_typed_format(&mut self, addr: CellAddr, input: &str) {
        let Some(typed) = self.typed_format(input) else {
            return;
        };

        let text_ttc = self.op_on(xlcalc_calc::workbook::Op::TextToColumns)
            && self.model.number_format(addr).eq_ignore_ascii_case("@");
        if self.model.cellfmt_has(addr) && !text_ttc {
            let cur = self.model.number_format(addr).to_string();
            if !self.should_install_format(&cur, &typed) {
                return;
            }
        }
        self.model.store_format(addr, &typed);
    }

    pub(crate) fn wrap_for_line_break(&mut self, addr: CellAddr) {
        let breaks = matches!(self.book().value(addr), Value::Text(t) if t.contains('\n'));
        if !breaks
            || self.book().formula_text(addr).is_some()
            || self.model.cell_style(addr).alignment.wrap
        {
            return;
        }
        let r = Rect::cell(addr.row, addr.col);
        self.model.apply_style_with(addr.sheet, r, &|s: &Style| {
            let mut s = s.clone();
            s.alignment.wrap = true;
            s
        });
    }

    fn ref_format(&self, sr: &SheetRef, cref: &CRef, host: CellAddr) -> Option<Arc<str>> {
        let sheet = match sr {
            SheetRef::Current | SheetRef::Own => host.sheet,
            SheetRef::Sheet(s) => *s,
            _ => return None,
        };
        let (r, c) = match *cref {
            CRef::Cell { row, col } => (pos(row, host.row), pos(col, host.col)),
            CRef::Area { r0, c0, r1, c1 } => (
                pos(r0, host.row).min(pos(r1, host.row)),
                pos(c0, host.col).min(pos(c1, host.col)),
            ),

            CRef::Rows { r0, r1 } => (pos(r0, host.row).min(pos(r1, host.row)), 0),
            CRef::Cols { c0, c1 } => (0, pos(c0, host.col).min(pos(c1, host.col))),
        };
        if r < 0 || c < 0 {
            return None;
        }
        let f = self
            .model
            .cellfmt
            .fmt(CellAddr::new(sheet, r as u32, c as u32))
            .cloned()?;

        if f.eq_ignore_ascii_case("general")
            || (sheet != host.sheet && !self.book().is_builtin_format(&f))
        {
            return None;
        }
        Some(f)
    }
}
impl Workbook {
    pub(crate) fn infer_format(&mut self, n: &Node, host: CellAddr) -> Option<Arc<str>> {
        let mut st = AutoFmt {
            need: true,
            auto: None,
            date: None,
        };
        self.infer_walk(n, host, &mut st);

        self.opr_push(&mut st, true);

        let f = match (st.date, st.auto) {
            (None, a) => a,
            (d, None) => d,
            (Some(_), Some(_)) => None,
        };

        let sum_last = last_closed_function(n).is_some_and(xlcalc_model::ifmt_auto::is_sum);
        match f {
            Some(f) if f.eq_ignore_ascii_case("h:mm:ss") && sum_last => {
                Some(Arc::from("[h]:mm:ss"))
            }
            f => f,
        }
    }

    fn is_date_format(&mut self, f: &Option<Arc<str>>) -> bool {
        f.as_ref().is_some_and(|f| {
            self.model
                .cellfmt
                .compile(f)
                .is_some_and(|c| c.has_calendar_date())
        })
    }

    fn opr_push(&mut self, st: &mut AutoFmt, keeps: bool) {
        if !st.need {
            return;
        }
        if keeps {
            if self.is_date_format(&st.auto) {
                if st.date.is_some() {
                    return;
                }
                st.date = st.auto.clone();
            } else if st.date.is_none() {
                return;
            }
        } else {
            st.date = None;
            st.need = false;
        }
        st.auto = None;
    }

    fn infer_walk(&mut self, n: &Node, host: CellAddr, st: &mut AutoFmt) {
        crate::deep(|| self.infer_walk_inner(n, host, st))
    }

    fn infer_walk_inner(&mut self, n: &Node, host: CellAddr, st: &mut AutoFmt) {
        match n {
            Node::Ref(sr, cref) => {
                if st.need && st.auto.is_none() {
                    st.auto = self.ref_format(sr, cref, host);
                }
            }
            Node::Paren(x) => self.infer_walk(x, host, st),

            Node::Unary(UnaryOp::Implicit, x) => {
                self.opr_push(st, false);
                self.infer_walk(x, host, st);
            }
            Node::Ws { node, .. } => self.infer_walk(node, host, st),
            Node::Unary(UnaryOp::Neg | UnaryOp::Plus, x) => {
                self.opr_push(st, true);
                self.infer_walk(x, host, st);
            }
            Node::Binary(op, a, b) => {
                self.infer_walk(a, host, st);
                self.opr_push(st, matches!(op, BinOp::Add | BinOp::Sub));
                self.infer_walk(b, host, st);
            }
            Node::Percent(x) => {
                self.infer_walk(x, host, st);
                self.opr_push(st, false);
            }
            Node::Func { id, args } => {
                let saved = st.need;
                if st.need && st.auto.is_none() {
                    let name = meta::of(*id).name;
                    match xlcalc_model::ifmt_auto::auto_ifmt(name) {
                        Some(ifmt) => {
                            st.auto = Some(self.auto_ifmt_format(ifmt));
                            st.need = false;
                        }
                        None => st.need = xlcalc_model::ifmt_auto::passes_through(name),
                    }
                }
                for (i, a) in args.iter().enumerate() {
                    if i > 0 {
                        self.opr_push(st, true);
                    }
                    self.infer_walk(a, host, st);
                }
                st.need = saved;
            }
            _ => {}
        }
    }

    fn auto_ifmt_format(&self, ifmt: u8) -> Arc<str> {
        use xlcalc_model::ifmt_auto::{
            IFMT_CURRENCY, IFMT_DATE, IFMT_DATETIME, IFMT_PERCENT, IFMT_TIME,
        };
        let env = self.book().input_env();
        let c = &env.locale.currency;
        let f = match ifmt {
            IFMT_CURRENCY => format!("{c}#,##0.00;[Red]-{c}#,##0.00"),
            IFMT_PERCENT => "0%".to_string(),
            IFMT_DATE => env.locale.short_date_format.clone(),
            IFMT_TIME => "h:mm am/pm".to_string(),
            IFMT_DATETIME => format!("{} h:mm", env.locale.short_date_format),
            _ => String::new(),
        };
        Arc::from(f.as_str())
    }
}

#[cfg(test)]
mod tests {
    use xlcalc_numfmt::compile_for_compare as c;

    #[test]
    fn equal_formats_compare_equal() {
        for (a, b) in [
            ("yyyy", "YYYY"),
            ("0;-0;0", "0;-0"),
            ("0;-0;0;@", "0;-0;@"),
            ("0;0", "0;0;0"),
            ("0;-0;0;General", "0;-0"),
            (r"0\x", "0x"),
            (r"d\-mmm", "D-MMM"),
            ("h:mm AM/PM", "H:MM AM/PM"),
            ("general", "General"),
            ("[RED]0", "[Red]0"),
            ("[>1000]0", "[>1E3]0"),
            ("[>0]0", "[>0]0;General"),
            ("\"$\"#,##0", "$#,##0"),
            ("0.00E+00", "0.00E+00"),
        ] {
            assert_eq!(
                c(&format_code_as_read(a)),
                c(&format_code_as_read(b)),
                "{a} {b}"
            );
        }
    }

    use super::*;

    #[test]
    fn stored_styles_match_a_walk() {
        let mut seed = 0x2545_f491_4f6c_dd1du64;
        let mut next = move |n: u32| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % u64::from(n)) as u32
        };
        let (last_row, last_col) = (
            xlcalc_core::address::MAX_ROWS - 1,
            xlcalc_core::address::MAX_COLS - 1,
        );
        for _ in 0..300 {
            let mut wb = Workbook::new();
            let sheet = wb.model.sheet_at(0).id;
            for _ in 0..next(14) {
                let (r, c) = (next(5), next(5));
                let rect = match next(8) {
                    0 => Rect::new(r, 0, r + next(2), last_col),
                    1 => Rect::new(0, c, last_row, c + next(2)),
                    2 if next(3) == 0 => Rect::new(0, 0, last_row, last_col),
                    _ => Rect::new(r, c, r + next(3), c + next(3)),
                };
                let size = 100 + i32::try_from(next(5)).unwrap() * 20;
                wb.set_style_with(sheet, rect, &|s: &Style| {
                    let mut s = s.clone();
                    s.font.size_twips = size.try_into().unwrap();
                    s
                });
            }
            for _ in 0..6 {
                let (r, c) = (next(6), next(6));
                let rect = Rect::new(r, c, r + next(6), c + next(6));
                let sizes = |v: Vec<&Sty>| {
                    let mut v: Vec<_> = v.into_iter().map(|s| s.font.size_twips).collect();
                    v.sort_unstable();
                    v.dedup();
                    v
                };
                let walked = (rect.r0..=rect.r1)
                    .flat_map(|r| (rect.c0..=rect.c1).map(move |c| CellAddr::new(sheet, r, c)))
                    .map(|a| wb.model.cellfmt.style(a))
                    .collect();
                assert_eq!(
                    sizes(wb.model.cellfmt.stored_styles(sheet, rect)),
                    sizes(walked),
                    "{rect:?}"
                );
            }
        }
    }

    #[test]
    fn a_formula_takes_a_date_unless_a_second_date_cancels_it() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let at = |r: u32, c: u32| CellAddr::new(s, r, c);
        wb.set_input(at(0, 0), "1/02/2024").unwrap();
        wb.set_input(at(1, 0), "3/04/2024").unwrap();
        wb.set_input(at(2, 0), "5").unwrap();
        wb.set_number_format(s, Rect::new(2, 0, 2, 0), "0.00");
        let date = wb.model.number_format(at(0, 0)).to_string();
        let formats: Vec<String> = ["=A1+A3", "=A3+A1", "=A1-A2", "=A1+A3*1"]
            .iter()
            .zip(0..)
            .map(|(f, r)| {
                wb.set_input(at(r, 1), f).unwrap();
                wb.model.number_format(at(r, 1)).to_string()
            })
            .collect();

        assert_eq!(formats, [date.as_str(), "0.00", "General", "General"]);
    }

    #[test]
    fn deleting_a_format_leaves_its_number_in_vifmt() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let shared = LastFormat::default();
        wb.adopt_last_format(&shared);
        for (c, f) in [(0, "0.000\" a\""), (1, "0.000\" b\"")] {
            wb.set_number_format(s, Rect::cell(0, c), f);
        }
        assert!(wb.delete_number_format("0.000\" a\""));
        assert_eq!(shared.get().as_deref(), Some("0.000\" b\""));
        assert!(wb.delete_number_format("0.000\" b\""));
        assert_eq!(shared.get(), None);

        shared.set(Some("0%".into()));
        assert!(wb.delete_number_format("0.000\" z\""));
        assert_eq!(shared.get(), None);
        assert!(!wb.delete_number_format("0%"));
        assert_eq!(shared.get().as_deref(), Some("0%"));
    }
}
