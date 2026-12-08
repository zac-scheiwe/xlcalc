use crate::edit::pipeline as edit;
use crate::op::notice;
use crate::workbook::Workbook;

use std::sync::atomic::Ordering as AtomicOrdering;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::workbook::*;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::{Text, Value, XlError};
use xlcalc_fnlib::input;
use xlcalc_fnlib::input::Entered;
use xlcalc_formula::formula;
use xlcalc_formula::formula::Formula;
use xlcalc_model::workbook::EditError;
use xlcalc_model::workbook::FormulaId;
use xlcalc_model::workbook::FormulaText;
use xlcalc_model::workbook::Hot;
use xlcalc_model::workbook::NameDef;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{FormulaCell, FormulaCold};

impl Workbook {
    pub fn dependents(&self, addr: CellAddr) -> Vec<CellAddr> {
        let mut deps = Vec::new();
        self.calc
            .graph
            .dependents_of_cell(addr.sheet, addr.row, addr.col, &mut deps);
        if let Some(fid) = self.model.formula_at(addr) {
            if let Some(rect) = self.model.formula(fid).spill {
                self.calc
                    .graph
                    .dependents_of_rect(addr.sheet, &rect, &mut deps);
            }
        }
        let mut out: Vec<CellAddr> = deps
            .into_iter()
            .map(|f| self.model.formula(f).addr)
            .collect();
        out.sort();
        out.dedup();
        out.retain(|a| *a != addr);
        out
    }

    pub fn formula_count(&self) -> usize {
        self.model.formulas.len() - self.model.free.len()
    }

    pub fn seed_random(&mut self, seed: u64) {
        self.calc.state.rng.store(seed, AtomicOrdering::Relaxed);
    }

    pub(crate) fn note_placeholders(&mut self, f: &Formula, host: CellAddr) {
        let mut found: Vec<(Text, Text)> = vec![];
        formula::walk(&f.root, &mut |n| match n {
            formula::Node::Name {
                key,
                display,
                sheet: None,
            }
            | formula::Node::NamedCall { key, display, .. }
                if self.model.names.lookup(key, host.sheet).is_none() =>
            {
                found.push((xlcalc_core::text::name_key(display).into(), display.clone()))
            }
            _ => {}
        });
        for (k, d) in found {
            self.model.names.note_placeholder(&k, &d);
        }
    }

    pub(crate) fn note_rejected_names(&mut self, body: &str, pos: usize, host: CellAddr) {
        use xlcalc_parser::ast::SheetSpec;
        use xlcalc_parser::lexer::{Lexer, Tok};
        let exists = |name: &str| {
            self.model
                .sheets
                .iter()
                .any(|s| xlcalc_core::text::eq_sheet_name(&s.name, name))
        };

        let mut pos = pos;
        let toks = loop {
            let prefix: String = body.chars().take(pos).collect();
            match Lexer::new(&prefix, &exists).tokenize() {
                Ok(t) => break t,
                Err(_) if pos == 0 => return,

                Err(e) => pos = e.pos.min(pos - 1),
            }
        };
        let mut found = Vec::new();
        for (i, t) in toks.iter().enumerate() {
            let Tok::Ident(w) = &t.tok else {
                continue;
            };
            let sheet_ok = match i.checked_sub(1).map(|j| &toks[j].tok) {
                Some(Tok::Sheet(SheetSpec::Single(s))) => exists(s),
                Some(Tok::Sheet(_)) => false,
                _ => true,
            };
            if !sheet_ok {
                continue;
            }
            let call = matches!(toks.get(i + 1).map(|n| &n.tok), Some(Tok::Op("(")));
            if call {
                if let Some(h) = xlcalc_model::fileform::hidden_name_for_call(w) {
                    self.model.names.note_hidden(&h);
                }
            }
            let text = if call { format!("{w}()") } else { w.clone() };
            if let Ok(f) = self.book().compile_formula(&text, host) {
                found.push(f);
            }
        }
        for f in found {
            self.note_placeholders(&f, host);
        }
    }

    pub fn typed_text<'a>(&mut self, addr: CellAddr, input: &'a str) -> std::borrow::Cow<'a, str> {
        if !self.op_on(Op::ReplaceEntry) && self.fraction_first(addr) {
            if let Some(t) = xlcalc_fnlib::coerce::bare_fraction_as_mixed(input, &self.model.locale)
            {
                return t.into();
            }
        }
        input.into()
    }

    pub fn set_input(&mut self, addr: CellAddr, input: &str) -> Result<RecalcReport, EditError> {
        self.command(Command::Entry, |wb| {
            wb.note_changed(addr.sheet, &[notice::cell(addr)]);
            wb.set_input_run(addr, input)
        })
    }

    pub fn set_legacy_shared(
        &mut self,
        addr: CellAddr,
        key: &str,
    ) -> Option<Result<RecalcReport, EditError>> {
        if !self.model.tables.is_empty()
            || self.op_on(Op::ReplaceEntry)
            || self.model.sheet(addr.sheet).is_none()
            || self.model.is_text_format(addr)
        {
            return None;
        }
        self.cmd.legacy_entry = true;
        let r = self.template_would_hit(key, addr).then(|| {
            self.command(Command::Entry, |wb| {
                wb.note_changed(addr.sheet, &[notice::cell(addr)]);
                wb.command(Command::Entry, |wb| {
                    wb.note_changed(addr.sheet, &[notice::cell(addr)]);
                    let r = wb.command(Command::Entry, |wb| {
                        wb.note_changed(addr.sheet, &[notice::cell(addr)]);
                        let edit = edit::Edit::shared(wb, addr, key);
                        wb.run_edit(edit)
                    });
                    if r.is_ok() {
                        wb.wrap_for_line_break(addr);
                        wb.view_typed(addr);
                    }
                    r
                })
            })
        });
        self.cmd.legacy_entry = false;
        r
    }

    pub fn set_legacy_input_cached(
        &mut self,
        addr: CellAddr,
        input: &str,
    ) -> Result<RecalcReport, EditError> {
        let Some(body) = input.strip_prefix('=').filter(|b| !b.starts_with('=')) else {
            return self.set_legacy_input(addr, input);
        };
        if !self.model.tables.is_empty() || self.model.sheet(addr.sheet).is_none() {
            return self.set_legacy_input(addr, input);
        }

        self.cmd.legacy_entry = true;
        let raw = self.template_key(body, addr);
        self.cmd.legacy_entry = false;
        let Some(raw) = raw else {
            return self.set_legacy_input(addr, input);
        };
        if let Some(r) = self
            .memo_get(&raw)
            .and_then(|key| self.set_legacy_shared(addr, &key))
        {
            return r;
        }
        let r = self.set_legacy_input(addr, input);
        if r.is_ok() {
            if let Some(key) = self.legacy_template_key(addr) {
                self.memo_put(raw, key);
            }
        }
        r
    }

    fn set_input_run(&mut self, addr: CellAddr, input: &str) -> Result<RecalcReport, EditError> {
        let one = Rect::new(addr.row, addr.col, addr.row, addr.col);
        let pending = self.model.totals_pending(addr.sheet, one);
        let r = self.set_input_raw(addr, input);
        if r.is_ok() && input.starts_with('\'') {
            self.model.apostrophe.insert(addr, Text::from(&input[1..]));
        }
        if pending {
            self.restore_totals(addr.sheet, one, Some(one));
        }
        if r.is_ok() && !input.is_empty() {
            self.view_typed(addr);
        }
        r
    }

    fn set_input_raw(&mut self, addr: CellAddr, input: &str) -> Result<RecalcReport, EditError> {
        let r = self.set_input_raw_body(addr, input);
        if r.is_ok() {
            self.wrap_for_line_break(addr);
        }
        r
    }

    fn set_input_raw_body(
        &mut self,
        addr: CellAddr,
        input: &str,
    ) -> Result<RecalcReport, EditError> {
        if !input.is_empty() && self.model.is_text_format(addr) && !self.op_on(Op::ReplaceEntry) {
            let text = input.strip_prefix('\'').unwrap_or(input);
            return Ok(self.set_value(addr, Value::from(text)));
        }
        let input = &*self.typed_text(addr, input);
        match input::interpret(input, &self.book().input_env()) {
            Entered::Formula(text) if text.starts_with('=') => Err(
                xlcalc_model::workbook::EditError::Parse(xlcalc_parser::ParseError {
                    pos: 0,
                    message: "doubled equals sign".into(),
                }),
            ),
            Entered::Formula(text) => self.set_formula(addr, &text),

            Entered::Value(_) if self.model.in_multi_cell_array(addr) => {
                Err(xlcalc_model::workbook::EditError::Locked)
            }
            Entered::Value(v) => {
                let grown = self.table_expansion(addr, false).and_then(|(ti, _, col)| {
                    (col && self.model.tables[ti].totals
                        && addr.row == self.model.tables[ti].rect.r1)
                        .then_some(())
                });
                let in_totals = grown.is_some() || self.model.in_totals_row(addr);

                let to_text = in_totals && matches!(v, Value::Number(_) | Value::Bool(_));
                let v = if in_totals
                    && !matches!(v, Value::Text(_) | Value::Number(_) | Value::Bool(_))
                {
                    Value::from(input)
                } else {
                    v
                };
                let typed = matches!(v, Value::Number(_))
                    || matches!(&v, Value::Text(t) if self.model.text_date_format(input, &self.book().input_env()).is_some() && t.as_ref() == input)
                    || (matches!(v, Value::Text(_))
                        && input::is_overflow_scientific(input, &self.book().input_env()));

                let in_header = typed
                    && self.model.tables.iter().any(|t| {
                        t.sheet == addr.sheet
                            && t.header_row() == Some(addr.row)
                            && (t.rect.c0..=t.rect.c1).contains(&addr.col)
                    });
                if in_header {
                    self.note_typed_format(addr, input);
                }
                let report = self.set_value(addr, v);
                if typed && !in_header {
                    self.note_typed_format(addr, input);
                }
                if to_text {
                    return Ok(self.totals_display_text(addr));
                }
                Ok(report)
            }
            Entered::Clear => Ok(self.clear(addr)),
        }
    }

    pub fn mark_apostrophe(&mut self, addr: CellAddr) {
        if let Value::Text(t) = self.book().value(addr) {
            self.model.apostrophe.insert(addr, t);
        }
    }

    pub fn set_text_prefixed(
        &mut self,
        addr: CellAddr,
        text: &str,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Entry, |wb| {
            wb.note_changed(addr.sheet, &[notice::cell(addr)]);
            wb.set_text_prefixed_run(addr, text)
        })
    }

    fn set_text_prefixed_run(
        &mut self,
        addr: CellAddr,
        text: &str,
    ) -> Result<RecalcReport, EditError> {
        let r = if text.is_empty() {
            Ok(self.set_value(addr, Value::from("")))
        } else if self.model.is_text_format(addr) {
            let r = self.set_value(addr, Value::from(text));
            self.wrap_for_line_break(addr);
            Ok(r)
        } else {
            self.set_input(addr, &format!("'{text}"))
        };
        if r.is_ok() && !text.is_empty() {
            self.model.apostrophe.insert(addr, Text::from(text));
        }
        r
    }

    pub fn typed_format(&self, input: &str) -> Option<String> {
        let env = self.book().input_env();
        if input::wrapped_exponent(input).is_some() {
            return Some("0.00E+00".to_string());
        }
        match input::interpret(input, &env) {
            Entered::Value(Value::Text(_)) if input::is_overflow_scientific(input, &env) => {
                Some("0.00E+00".to_string())
            }
            Entered::Value(Value::Number(_)) => {
                let p = xlcalc_fnlib::coerce::parse_number_text(input, env)?;
                p.format.or_else(|| input::auto_format(&p.kind, &env))
            }
            Entered::Value(Value::Text(_)) => self.model.text_date_format(input, &env),
            _ => None,
        }
    }

    pub fn set_formula(&mut self, addr: CellAddr, text: &str) -> Result<RecalcReport, EditError> {
        self.command(Command::Entry, |wb| {
            wb.note_changed(addr.sheet, &[notice::cell(addr)]);
            wb.set_formula_run(addr, text)
        })
    }

    fn set_formula_run(&mut self, addr: CellAddr, text: &str) -> Result<RecalcReport, EditError> {
        let edit = edit::Edit::formula(self, addr, text);
        self.run_edit(edit)
    }

    pub(crate) fn refresh_stale_tables(&mut self, fid: FormulaId) {
        let mut tables: Vec<String> = Vec::new();
        let named = |f: &Formula, out: &mut Vec<String>| {
            xlcalc_formula::formula::walk(&f.root, &mut |n| {
                if let xlcalc_formula::formula::Node::StructRef { table, .. } = n {
                    out.push(table.to_string());
                }
            })
        };
        named(&self.model.formula(fid).formula, &mut tables);
        self.refresh_tables_named(tables);
    }

    pub(crate) fn refresh_tables_named(&mut self, tables: Vec<String>) {
        let named = |f: &Formula, out: &mut Vec<String>| {
            xlcalc_formula::formula::walk(&f.root, &mut |n| {
                if let xlcalc_formula::formula::Node::StructRef { table, .. } = n {
                    out.push(table.to_string());
                }
            })
        };
        if tables.is_empty() {
            return;
        }
        self.calc.state.stale_tables = false;
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        for g in ids {
            let mut mine = Vec::new();
            named(&self.model.formula(g).formula, &mut mine);
            if mine.iter().any(|m| {
                tables
                    .iter()
                    .any(|t| xlcalc_core::text::eq_ordinal_ci(m, t))
            }) {
                calc::mark_dirty(&mut self.book_mut(), g);
            }
        }
    }

    pub fn set_value_entered(&mut self, addr: CellAddr, v: Value) -> RecalcReport {
        let to_text =
            matches!(v, Value::Number(_) | Value::Bool(_)) && self.model.in_totals_row(addr);
        let report = self.set_value(addr, v);
        if to_text {
            return self.totals_display_text(addr);
        }
        report
    }

    fn totals_display_text(&mut self, addr: CellAddr) -> RecalcReport {
        let text = match self.book().value(addr) {
            Value::Number(n)
                if self
                    .model
                    .number_format(addr)
                    .eq_ignore_ascii_case("general") =>
            {
                xlcalc_numfmt::format_general_width(n, xlcalc_numfmt::TEXT_GENERAL_WIDTH)
            }
            _ => self.book().display_text(addr),
        };
        self.set_value(addr, Value::from(text.as_str()))
    }

    pub fn load_constants(&mut self, sheet: SheetId, cells: &[(u32, u32, Value)]) {
        let lean = cells.len() > 2
            && self.model.sheet(sheet).is_some()
            && self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual
            && !self.calc.state.defer_entry
            && !self.calc.state.stale_tables
            && !self.model.cellfmt.precision
            && self.model.tables.is_empty()
            && self.model.data_tables.is_empty()
            && self.model.merges(sheet).is_empty()
            && self.model.doc().slicer_caches.is_empty()
            && self.model.formula_ids().next().is_none();
        if !lean {
            for (r, c, v) in cells {
                self.set_value(CellAddr::new(sheet, *r, *c), v.clone());
            }
            return;
        }
        let last = cells.len() - 1;
        for (i, (r, c, v)) in cells.iter().enumerate() {
            let addr = CellAddr::new(sheet, *r, *c);
            let plain = match v {
                Value::Number(x) => x.is_finite(),
                Value::Text(_) | Value::Bool(_) | Value::Error(_) => true,
                _ => false,
            };
            if i == 0 || i == last || !plain {
                self.set_value(addr, v.clone());
                continue;
            }
            let sh = self.model.sheet_mut(sheet).expect("sheet checked above");
            sh.spills.touch();
            sh.cells.remove(*r, *c);
            sh.cells
                .set(*r, *c, xlcalc_model::workbook::Entry::Const(v.clone()));
            self.calc.state.pass += 1;
            self.log_entry_change(sheet, addr);
        }
    }

    pub fn set_value(&mut self, addr: CellAddr, v: Value) -> RecalcReport {
        self.command(Command::Entry, |wb| {
            wb.note_changed(addr.sheet, &[notice::cell(addr)]);
            wb.set_value_run(addr, v)
        })
    }

    pub(crate) fn set_value_run(&mut self, addr: CellAddr, v: Value) -> RecalcReport {
        let edit = edit::Edit::value(self, addr, v);

        self.run_edit(edit).unwrap_or_default()
    }

    pub fn set_value_raw(&mut self, addr: CellAddr, v: Value) -> RecalcReport {
        if self.model.sheet(addr.sheet).is_none() || !addr.in_grid() {
            return xlcalc_model::workbook::RecalcReport::default();
        }
        if v.is_blank() {
            if self.remove_cell(addr) {
                calc::cell_changed(&mut self.book_mut(), addr);
            }
            return self.after_edit(vec![addr]);
        }
        self.remove_cell(addr);
        self.model.sheet_mut(addr.sheet).unwrap().cells.set(
            addr.row,
            addr.col,
            xlcalc_model::workbook::Entry::Const(v),
        );
        calc::cell_changed(&mut self.book_mut(), addr);
        self.after_edit(vec![addr])
    }

    pub fn bulk_entry<R>(&mut self, f: impl FnOnce(&mut Workbook) -> R) -> R {
        let live = |wb: &Workbook, g: &FormulaId| {
            wb.model
                .formulas
                .get(*g as usize)
                .is_some_and(|x| x.is_some())
        };
        let (huge, members) = (
            std::mem::take(&mut self.calc.state.stuck_huge),
            std::mem::take(&mut self.calc.state.stuck_members),
        );
        self.calc.state.stuck_huge = huge.into_iter().filter(|g| live(self, g)).collect();
        self.calc.state.stuck_members = members.into_iter().filter(|g| live(self, g)).collect();
        let outer = (self.calc.state.bulk, self.calc.state.bulk_stuck);
        self.calc.state.bulk = true;
        self.calc.state.bulk_stuck = false;
        let r = f(self);
        (self.calc.state.bulk, self.calc.state.bulk_stuck) = outer;
        r
    }

    pub fn clear(&mut self, addr: CellAddr) -> RecalcReport {
        self.command(Command::ClearContents, |wb| {
            wb.note_changed(addr.sheet, &[notice::cell(addr)]);
            wb.clear_run(addr)
        })
    }

    fn clear_run(&mut self, addr: CellAddr) -> RecalcReport {
        let edit = edit::Edit::clear(self, addr);
        self.run_edit(edit).unwrap_or_default()
    }

    pub(crate) fn after_edit(&mut self, edited: Vec<CellAddr>) -> RecalcReport {
        if self.calc.state.defer_entry {
            return xlcalc_model::workbook::RecalcReport::default();
        }
        let mut report = if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
        {
            self.recalc_applied()
        } else {
            let mut cells: Vec<CellAddr> = Vec::new();
            for a in &edited {
                if let Some(sh) = self.model.sheet(a.sheet) {
                    for fid in sh.spills.anchors_wanting(a.row, a.col) {
                        if sh.spills.is_blocked(fid) {
                            continue;
                        }
                        let addr = self.model.formula(fid).addr;
                        if !cells.contains(&addr) {
                            cells.push(addr);
                        }
                    }
                }
            }
            for a in &edited {
                if !cells.contains(a) {
                    cells.push(*a);
                }
            }
            let r = if self.calc.state.bulk && self.calc.state.bulk_stuck {
                for a in &cells {
                    if let Some(xlcalc_model::workbook::Entry::Formula(fid)) = self
                        .model
                        .sheet(a.sheet)
                        .and_then(|s| s.cells.get(a.row, a.col))
                    {
                        let fid = *fid;
                        if !self.calc.state.stuck_members.contains(&fid) {
                            self.calc.state.stuck_members.push(fid);
                        }
                    }
                }
                xlcalc_model::workbook::RecalcReport::default()
            } else {
                calc::recalc_only(&mut self.book_mut(), &cells)
            };
            r
        };

        let mut front: Vec<CellAddr> = Vec::new();

        if report.changed.len() <= 16 && edited.len() <= 64 {
            for a in edited {
                if !report.changed.contains(&a) && !front.contains(&a) {
                    front.push(a);
                }
            }
        } else if edited.len() <= 8 {
            let mut held = [false; 8];
            for c in &report.changed {
                for (h, a) in held.iter_mut().zip(&edited) {
                    *h |= c == a;
                }
            }
            for (k, &a) in edited.iter().enumerate() {
                if !held[k] && !front.contains(&a) {
                    front.push(a);
                }
            }
        } else {
            let mut seen: rustc_hash::FxHashSet<CellAddr> =
                report.changed.iter().copied().collect();
            for a in edited {
                if seen.insert(a) {
                    front.push(a);
                }
            }
        }
        if !front.is_empty() {
            front.reverse();
            front.append(&mut report.changed);
            report.changed = front;
        }

        if !self.model.doc().slicer_caches.is_empty() {
            for a in &report.changed {
                self.model
                    .slicer_reload_cells(a.sheet, &[Rect::new(a.row, a.col, a.row, a.col)]);
            }
        }
        report
    }

    pub(crate) fn remove_cell(&mut self, addr: CellAddr) -> bool {
        let Some(sh) = self.model.sheet_mut(addr.sheet) else {
            return false;
        };
        match sh.cells.remove(addr.row, addr.col) {
            None => false,
            Some(xlcalc_model::workbook::Entry::Const(_)) => true,
            Some(xlcalc_model::workbook::Entry::Formula(fid)) => {
                if !self.model.tables.is_empty() {
                    self.model.snapshot_calc_formula(addr, fid);
                }
                let sh = self.model.sheet_mut(addr.sheet).unwrap();
                sh.dirty.remove(addr.row, addr.col);
                let old_spill = sh.spills.remove(fid);
                self.unlink_formula(fid);
                if let Some(rect) = old_spill {
                    calc::rect_changed(&mut self.book_mut(), addr.sheet, rect);
                }
                self.fast_leaves(fid);
                self.calc.state.frees += 1;
                self.calc.state.topo += 1;
                let gone = self.model.take_formula(fid);
                if let (Some(v), Some(f)) = (self.calc.state.drop_later.as_mut(), gone) {
                    v.push(f);
                }
                if self.calc.state.hold_free {
                    self.calc.state.held.push(fid);
                } else {
                    self.model.free.push(fid);
                }
                true
            }
        }
    }

    pub fn set_compiled_formula(
        &mut self,
        addr: CellAddr,
        formula: Arc<Formula>,
        text: impl Into<FormulaText>,
    ) {
        self.remove_cell(addr);
        let fid = self.alloc_formula(addr, formula, text.into());
        self.note_hidden_names(fid);
        self.model.sheet_mut(addr.sheet).unwrap().cells.set(
            addr.row,
            addr.col,
            xlcalc_model::workbook::Entry::Formula(fid),
        );
        self.link_formula(fid);
        calc::formula_written(&mut self.book_mut(), addr, fid);
    }

    pub fn release_held_slots(&mut self) {
        self.calc.state.hold_free = false;
        let held = std::mem::take(&mut self.calc.state.held);
        self.model.free.extend(held);
    }

    pub(crate) fn free_formula(&mut self, fid: FormulaId) {
        self.fast_leaves(fid);
        self.calc.state.frees += 1;
        self.calc.state.topo += 1;

        self.model.take_formula(fid);
        self.calc.state.volatile.remove(&fid);
        self.calc.state.host_volatile.remove(&fid);
        if self.calc.state.hold_free {
            self.calc.state.held.push(fid);
        } else {
            self.model.free.push(fid);
        }
    }

    pub fn restore_mem_errors(&mut self, addr: CellAddr, errors: &[(usize, XlError)]) {
        let Some(fid) = self.model.formula_at(addr) else {
            return;
        };
        let mut f = self.model.formula_mut(fid);
        f.formula = Arc::new(xlcalc_formula::formula::Formula {
            root: xlcalc_formula::formula::wrap_mem_errors(&f.formula.root, errors),
            volatile: f.formula.volatile,
            dynamic: f.formula.dynamic.clone(),
            summary: Default::default(),
        });
    }

    pub(crate) fn alloc_formula(
        &mut self,
        addr: CellAddr,
        formula: Arc<Formula>,
        text: FormulaText,
    ) -> FormulaId {
        let text = match text {
            xlcalc_model::workbook::FormulaText::Pure if self.edit_options.text_shadow => {
                xlcalc_model::workbook::FormulaText::Shadow(
                    self.book().print_node(&formula.root, addr),
                )
            }
            t => t,
        };

        if formula.dynamic.get().is_none() {
            formula.dynamic.set(
                !self.cmd.legacy_entry
                    && xlcalc_calc::eval::fdyn::root_flips(self.book(), addr, &formula.root),
            );
        }

        formula.summary();
        let seq = self.chain_top();
        let cell = FormulaCell {
            addr,
            formula,
            value: Value::Number(0.0),
            spill: None,
            precedents: Default::default(),
            array: None,
            partial: None,
            stored: 0,
        };
        self.calc.state.next_born += 1;
        let cold = FormulaCold {
            text,
            born: self.calc.state.next_born,
            share: None,
            legacy_entry: self.cmd.legacy_entry,
        };
        self.calc.state.topo += 1;
        let slot = self.model.free.pop();
        let fid = self.model.put_formula(slot, cell, cold, Hot::at_seq(seq));
        self.chain_insert(fid);
        fid
    }

    pub(crate) fn recompile_all(&mut self) {
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();

        self.with_op(Op::DtBlock, true, |this| {
            for fid in ids {
                let (text, addr, missing) = {
                    let f = this.model.formula(fid);
                    let mut missing = false;
                    formula::walk(&f.formula.root, &mut |n| {
                        missing |= matches!(
                            n,
                            formula::Node::Ref(formula::SheetRef::Missing(_), _)
                                | formula::Node::DeadRef(formula::SheetRef::Missing(_))
                                | formula::Node::Name {
                                    sheet: Some(formula::SheetRef::Missing(_)),
                                    ..
                                }
                        );
                    });
                    (this.book().cell_text(fid).into_owned(), f.addr, missing)
                };

                if !missing {
                    continue;
                }
                if let Ok(formula) = this.book().compile_formula(&text, addr) {
                    this.unlink_formula(fid);
                    this.model.formula_mut(fid).formula = Arc::new(formula);
                    this.link_formula(fid);
                    calc::mark_dirty(&mut this.book_mut(), fid);
                }
            }
        });
        let names: Vec<NameDef> = self.model.names.iter().cloned().collect();
        for mut def in names {
            let mut missing = false;
            formula::walk(&def.formula.root, &mut |n| {
                missing |= matches!(
                    n,
                    formula::Node::Ref(formula::SheetRef::Missing(_), _)
                        | formula::Node::DeadRef(formula::SheetRef::Missing(_))
                        | formula::Node::Name {
                            sheet: Some(formula::SheetRef::Missing(_)),
                            ..
                        }
                );
            });
            if !missing {
                continue;
            }
            let host = def.host();
            if let Ok(f) = self.book().compile_formula(&def.refers_to, host) {
                def.formula = Arc::new(f);
                self.model.names.insert(def);
            }
        }
    }
}
