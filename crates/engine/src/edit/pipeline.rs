use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
use xlcalc_formula::formula::Formula;
use xlcalc_model::workbook::FormulaText;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError, Entry, Model};

pub(crate) struct Edit {
    pub addr: CellAddr,
    pub kind: EditKind,

    pub replace_entry: bool,
}

pub(crate) enum EditKind {
    Value(Value),

    Formula(String),

    Shared(String),

    Clear,
}

pub enum Checked {
    Go,

    Ignore,
}

enum Plan {
    Value(Value),
    Formula(Arc<Formula>, FormulaText),
    Clear,
}
impl Edit {
    pub fn value(wb: &Workbook, addr: CellAddr, v: Value) -> Edit {
        let kind = if v.is_blank() {
            EditKind::Clear
        } else {
            EditKind::Value(v)
        };
        Edit::new(wb, addr, kind)
    }

    pub fn formula(wb: &Workbook, addr: CellAddr, text: &str) -> Edit {
        Edit::new(wb, addr, EditKind::Formula(text.to_string()))
    }

    pub fn shared(wb: &Workbook, addr: CellAddr, key: &str) -> Edit {
        Edit::new(wb, addr, EditKind::Shared(key.to_string()))
    }

    fn is_formula(&self) -> bool {
        matches!(self.kind, EditKind::Formula(_) | EditKind::Shared(_))
    }

    pub fn clear(wb: &Workbook, addr: CellAddr) -> Edit {
        Edit::new(wb, addr, EditKind::Clear)
    }

    fn new(wb: &Workbook, addr: CellAddr, kind: EditKind) -> Edit {
        Edit {
            addr,
            kind,
            replace_entry: wb.op_on(Op::ReplaceEntry),
        }
    }
}
impl Workbook {
    pub(crate) fn run_edit(&mut self, edit: Edit) -> Result<RecalcReport, EditError> {
        if let Checked::Ignore = edit_check(&mut self.model, &edit)? {
            return Ok(RecalcReport::default());
        }
        let plan = self.edit_plan(&edit)?;

        if let Some(sh) = self.model.sheet_mut(edit.addr.sheet) {
            sh.spills.touch();
        }
        let before: Vec<xlcalc_core::address::Rect> =
            self.model.tables.iter().map(|t| t.rect).collect();
        let cleared = matches!(edit.kind, EditKind::Clear);

        if cleared
            && self.model.formula_at(edit.addr).is_none()
            && self.model.sheet(edit.addr.sheet).is_some_and(|sh| {
                sh.spills
                    .active_overlapping(xlcalc_core::address::Rect::new(
                        edit.addr.row,
                        edit.addr.col,
                        edit.addr.row,
                        edit.addr.col,
                    ))
            })
        {
            self.calc.state.spill_resized = true;
        }
        self.edit_apply(edit.addr, plan);
        if cleared {
            self.sbr_unknown();
        } else {
            self.sbr_edit(edit.addr, &before);
        }
        Ok(self.edit_after(&edit))
    }
}
impl Workbook {
    fn edit_plan(&mut self, edit: &Edit) -> Result<Plan, EditError> {
        let addr = edit.addr;
        Ok(match &edit.kind {
            EditKind::Value(v) => {
                let v = match v {
                    Value::Number(x) if !x.is_finite() => Value::Error(xlcalc_core::XlError::NUM),
                    v => v.clone(),
                };
                Plan::Value(self.precision_const(addr, v))
            }
            EditKind::Formula(text) => {
                let (formula, body) = self.plan_formula(addr, text)?;
                Plan::Formula(formula, body)
            }
            EditKind::Shared(key) => {
                let f = self
                    .template_get(key, addr)
                    .ok_or_else(|| EditError::Compile("shared formula template lost".into()))?;
                self.template_note(Some(key));
                let text = self.template_text(&f, addr);
                Plan::Formula(f, text)
            }
            EditKind::Clear => Plan::Clear,
        })
    }

    fn plan_formula(
        &mut self,
        addr: CellAddr,
        text: &str,
    ) -> Result<(Arc<Formula>, FormulaText), EditError> {
        let body = xlcalc_fnlib::input::auto_close_call(text.strip_prefix('=').unwrap_or(text));
        let body = body.as_ref();

        if body.starts_with('=') {
            return Err(EditError::Parse(xlcalc_parser::ParseError {
                pos: 0,
                message: "unexpected '='".into(),
            }));
        }

        let widened = self
            .table_expansion(addr, true)
            .map(|(ti, rect, _)| (ti, std::mem::replace(&mut self.model.tables[ti].rect, rect)));
        self.template_note(None);
        let tkey = self.template_key(body, addr);
        if let Some(f) = tkey.as_deref().and_then(|k| self.template_get(k, addr)) {
            self.template_note(tkey.as_deref());
            if let Some((ti, old)) = widened {
                self.model.tables[ti].rect = old;
            }
            let text = self.template_text(&f, addr);
            return Ok((f, text));
        }
        let compiled = self
            .model
            .compile_normalized(body, addr, self.book().compile_env());
        if let Some((ti, old)) = widened {
            self.model.tables[ti].rect = old;
        }
        match &compiled {
            Err(EditError::Parse(e)) => self.note_rejected_names(body, e.pos, addr),

            Err(EditError::Compile(m)) if m.contains("has no column") => {
                if let Some(pos) = body.find('[') {
                    let pos = body[..pos].chars().count();
                    self.note_rejected_names(body, pos, addr);
                }
            }
            _ => {}
        }
        let (formula, body) = compiled?;

        formula.dynamic.set(
            !self.cmd.legacy_entry
                && xlcalc_calc::eval::fdyn::root_flips(self.book(), addr, &formula.root),
        );
        self.note_placeholders(&formula, addr);
        let formula = Arc::new(formula);
        if let Some(k) = tkey {
            self.template_put(k.clone(), &formula);
            self.template_note(Some(&k));
        }
        Ok((formula, body))
    }

    fn template_text(&self, f: &Formula, addr: CellAddr) -> FormulaText {
        if self.calc.options.eager_text || !xlcalc_formula::formula_print::pure(&f.root) {
            FormulaText::Printed(self.book().print_node(&f.root, addr))
        } else {
            FormulaText::Pure
        }
    }

    fn edit_apply(&mut self, addr: CellAddr, plan: Plan) {
        let refill = self.model.tables.iter().position(|t| {
            t.emptied && t.sheet == addr.sheet && t.rect.contains(addr.row, addr.col)
        });
        if let Some(ti) = refill {
            self.model.tables[ti].emptied = false;
        }

        if self.calc.state.stale_tables && matches!(plan, Plan::Value(_)) {
            let names: Vec<String> = self
                .model
                .tables
                .iter()
                .filter(|t| {
                    t.emptied
                        && t.sheet == addr.sheet
                        && addr.row == t.rect.r1 + 1
                        && (t.rect.c0..=t.rect.c1).contains(&addr.col)
                })
                .map(|t| t.name.clone())
                .collect();
            self.refresh_tables_named(names);
        }
        match plan {
            Plan::Value(v) => {
                self.remove_cell(addr);
                self.model.sheet_mut(addr.sheet).unwrap().cells.set(
                    addr.row,
                    addr.col,
                    Entry::Const(v),
                );
                calc::cell_changed(&mut self.book_mut(), addr);

                if !self.model.tables.is_empty() && self.model.merge_at(addr).is_none() {
                    self.table_auto_expand(addr, false);
                    self.header_edited(addr);
                }

                if let Some(ti) = refill {
                    if addr.row == self.model.tables[ti].data_start() {
                        self.table_fill_new_rows(ti, (addr.row, addr.row), &[], true);
                    }
                }
            }
            Plan::Formula(formula, body) => self.apply_formula(addr, formula, body),
            Plan::Clear => self.apply_clear(addr),
        }
    }

    fn apply_formula(&mut self, addr: CellAddr, formula: Arc<Formula>, body: FormulaText) {
        self.remove_cell(addr);
        let fid = self.alloc_formula(addr, formula, body);
        self.note_hidden_names(fid);
        self.model.sheet_mut(addr.sheet).unwrap().cells.set(
            addr.row,
            addr.col,
            Entry::Formula(fid),
        );
        self.link_formula(fid);
        {
            let kept = self.model.formula(fid).formula.clone();
            if let Some(f) = self.infer_format(&kept.root, addr) {
                if !self.model.cellfmt_has(addr)
                    || self.should_install_format(self.model.number_format(addr), &f)
                {
                    self.model.store_format(addr, &f);
                }
            }
        }
        calc::formula_written(&mut self.book_mut(), addr, fid);
        if self.calc.state.stale_tables {
            self.refresh_stale_tables(fid);
        }
        if !self.model.tables.is_empty() {
            self.table_auto_expand(addr, true);

            let header = self.model.tables.iter().any(|t| {
                t.sheet == addr.sheet
                    && t.header_row() == Some(addr.row)
                    && (t.rect.c0..=t.rect.c1).contains(&addr.col)
            });

            if header && self.model.formula_at(addr).is_some() {
                self.remove_cell(addr);
                self.model.sheet_mut(addr.sheet).unwrap().cells.set(
                    addr.row,
                    addr.col,
                    Entry::Const(Value::Number(0.0)),
                );
            }
            self.header_edited(addr);
            self.table_formula_under(addr);
        }
    }

    fn apply_clear(&mut self, addr: CellAddr) {
        let had = self.remove_cell(addr);
        if !had {
            self.clear_circular_spill(addr);
        }

        if had
            || self
                .model
                .ever_used(addr.sheet)
                .is_some_and(|u| u.contains(addr.row, addr.col))
        {
            calc::cell_changed(&mut self.book_mut(), addr);
        }
        if !had && self.model.settings.mode == CalcMode::Manual {
            calc::block_spill_at(&mut self.book_mut(), addr);
        }
        if !self.model.tables.is_empty() {
            self.header_edited(addr);
        }
    }

    fn clear_circular_spill(&mut self, addr: CellAddr) {
        let owner = self.model.sheet(addr.sheet).and_then(|sh| {
            let g = sh.spills.owner_of(addr.row, addr.col)?;
            let f = self.model.formula(g);
            (f.array.is_none() && f.addr != addr && self.calc.state.circular.contains(&g))
                .then_some(g)
        });
        let Some(g) = owner else {
            return;
        };
        let Some(rect) = self.model.sheet_mut(addr.sheet).unwrap().spills.remove(g) else {
            return;
        };
        self.model.formula_mut(g).spill = None;
        calc::rect_changed(&mut self.book_mut(), addr.sheet, rect);
        calc::mark_dirty(&mut self.book_mut(), g);
    }

    fn edit_after(&mut self, edit: &Edit) -> RecalcReport {
        let report = self.after_edit(vec![edit.addr]);

        if edit.is_formula()
            && self.model.settings.mode == CalcMode::Manual
            && self.calc.state.cmd_manual
        {
            if let Some(fid) = self.model.formula_at(edit.addr) {
                if !self.model.hot(fid).dirty {
                    self.set_dirty(fid, true);
                    self.calc.state.dirty_list.push(fid);
                }
            }
        }

        if edit.is_formula() && !self.model.tables.is_empty() && !edit.replace_entry {
            self.table_calc_fill(edit.addr);
        }
        report
    }

    pub(crate) fn clear_core(&mut self, addr: CellAddr) -> bool {
        if !self.model.clear_allowed(addr) {
            return false;
        }
        self.apply_clear(addr);
        true
    }
}

pub fn edit_check(model: &mut Model, edit: &Edit) -> Result<Checked, EditError> {
    let addr = edit.addr;
    match edit.kind {
        EditKind::Value(_) => {
            if model.sheet(addr.sheet).is_none()
                || !addr.in_grid()
                || model.in_multi_cell_array(addr)
                || model.merged_hidden(addr)
                || model.data_table_ignores(addr)
            {
                return Ok(Checked::Ignore);
            }
        }
        EditKind::Formula(_) | EditKind::Shared(_) => {
            if model.sheet(addr.sheet).is_none() {
                return Err(EditError::NoSuchSheet);
            }
            if !addr.in_grid() {
                return Err(EditError::OffGrid);
            }
            if model.data_table_ignores(addr) {
                return Ok(Checked::Ignore);
            }
            if model.in_multi_cell_array(addr) || model.merged_hidden(addr) {
                return Err(EditError::Locked);
            }
        }
        EditKind::Clear => {
            if !addr.in_grid() || !model.clear_allowed(addr) {
                return Ok(Checked::Ignore);
            }
        }
    }
    Ok(Checked::Go)
}
