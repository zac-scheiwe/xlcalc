use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_formula::formula;
use xlcalc_formula::formula::Formula;
use xlcalc_model::workbook::EditError;
use xlcalc_model::workbook::NameDef;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_parser as parser;
impl Workbook {
    pub fn with_input_locale<R>(
        &mut self,
        locale: &xlcalc_core::locale::Locale,
        f: impl FnOnce(&mut Workbook) -> R,
    ) -> R {
        let own = self.calc.state.input_locale.replace(locale.clone());
        let r = f(self);
        self.calc.state.input_locale = own;
        r
    }
}
impl Workbook {
    pub fn addr(&self, sheet: SheetId, a1: &str) -> Option<CellAddr> {
        crate::parse_cell_ref(self, &a1.replace('$', ""), sheet)
    }
}
impl Workbook {
    pub fn delete_name_active(
        &mut self,
        name: &str,
        scope: Option<SheetId>,
    ) -> Option<RecalcReport> {
        self.command(Command::Name, |wb| wb.delete_name_active_run(name, scope))
    }

    fn delete_name_active_run(
        &mut self,
        name: &str,
        scope: Option<SheetId>,
    ) -> Option<RecalcReport> {
        let key = name.to_uppercase();
        let active = self.model.active_sheet();
        let first = self.model.sheets.first().map(|s| s.id);
        let scope = match scope {
            None if first.is_some_and(|f| self.model.names.get(&key, Some(f)).is_some()) => first,
            None if self.model.names.get(&key, None).is_some()
                && self.model.names.get(&key, Some(active)).is_some() =>
            {
                Some(active)
            }
            s => s,
        };
        self.delete_name(name, scope)
    }

    pub fn delete_name(&mut self, name: &str, scope: Option<SheetId>) -> Option<RecalcReport> {
        self.command(Command::Name, |wb| wb.delete_name_run(name, scope))
    }

    fn delete_name_run(&mut self, name: &str, scope: Option<SheetId>) -> Option<RecalcReport> {
        let key = name.to_uppercase();
        let gone = self.model.names.delete(&key, scope)?;
        self.model
            .doc_mut()
            .drawing_respell_name(&key, scope, &gone.name);
        calc::name_changed(&mut self.book_mut(), &key);
        Some(self.after_edit(vec![]))
    }
}

impl Workbook {
    pub fn define_name_active(
        &mut self,
        name: &str,
        refers_to: &str,
        scope: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Name, |wb| {
            wb.define_name_active_run(name, refers_to, scope)
        })
    }

    fn define_name_active_run(
        &mut self,
        name: &str,
        refers_to: &str,
        scope: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        let active = self.model.session.active;

        let builtin =
            name.eq_ignore_ascii_case("Print_Area") || name.eq_ignore_ascii_case("Print_Titles");
        let scope = match scope {
            None if !name.contains('!')
                && (builtin
                    || self
                        .model
                        .names
                        .get(&xlcalc_core::text::name_key(name), Some(active))
                        .is_some()) =>
            {
                Some(active)
            }
            s => s,
        };
        self.define_name(name, refers_to, scope)
    }

    pub fn define_name_active_r1c1(
        &mut self,
        name: &str,
        refers_to: &str,
        scope: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        self.model.session.keep_corners = true;
        let r = self.define_name_active(name, refers_to, scope);
        self.model.session.keep_corners = false;
        r
    }

    pub fn define_name(
        &mut self,
        name: &str,
        refers_to: &str,
        scope: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Name, |wb| {
            wb.define_name_run(name, refers_to, scope)
        })
    }

    fn define_name_run(
        &mut self,
        name: &str,
        refers_to: &str,
        scope: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        let key = xlcalc_core::text::name_key(name);
        if self
            .model
            .tables
            .iter()
            .any(|t| xlcalc_core::text::name_key(&t.disp) == key)
        {
            return Err(xlcalc_model::workbook::EditError::Compile(
                "A table with that name already exists. Select a different name.".into(),
            ));
        }
        self.define_name_quiet(name, refers_to, scope)?;
        calc::name_changed(&mut self.book_mut(), &xlcalc_core::text::name_key(name));
        Ok(self.after_edit(vec![]))
    }

    pub(crate) fn define_name_quiet(
        &mut self,
        name: &str,
        refers_to: &str,
        scope: Option<SheetId>,
    ) -> Result<(), EditError> {
        let (name, scope) = match name.rsplit_once('!') {
            Some((sheet, rest)) if scope.is_none() => {
                let sheet = sheet.trim_matches('\'');
                let id = self
                    .model
                    .sheet_by_name(sheet)
                    .map(|s| s.id)
                    .ok_or_else(|| xlcalc_model::workbook::EditError::BadName(name.to_string()))?;
                (rest, Some(id))
            }
            _ => (name, scope),
        };
        let bad_name = !parser::is_valid_name(name)
            || scope.is_none() && parser::is_workbook_reserved_name(name);
        let host = CellAddr::new(scope.unwrap_or(SheetId(0)), 0, 0);

        let text;
        let body = match refers_to.strip_prefix('=') {
            Some(b) if !b.is_empty() => b,
            _ => {
                text = format!("\"{}\"", refers_to.replace('"', "\"\""));
                text.as_str()
            }
        };
        if self.model.backward_cellish_span(body) {
            return Err(xlcalc_model::workbook::EditError::Compile(
                "There's a problem with this formula.".into(),
            ));
        }
        let env = xlcalc_model::workbook::CompileEnv {
            mode: formula::CompileMode {
                name_context: true,
                name_bang: self
                    .model
                    .sheet(self.model.session.active)
                    .is_some_and(|s| s.kind.is_macro()),
                ..Default::default()
            },
            ..self.book().compile_env()
        };
        let compiled = self
            .model
            .compile_normalized(body, host, env)
            .map(|(f, _)| f)?;

        let active = self.model.session.active;
        let mut one_column = false;
        formula::walk(&compiled.root, &mut |n| {
            if let formula::Node::StructRef { table, spec, .. } = n {
                let under_cursor = self
                    .model
                    .table_by_name(table)
                    .is_some_and(|t| t.sheet == active && t.rect.contains(0, 0));
                if !under_cursor {
                    return;
                }
                let single = spec.cols.as_ref().is_some_and(|(a, b)| a == b) && !spec.range;
                let implicit =
                    spec.items == xlcalc_formula::tspec::Items::DATA && !spec.explicit_data;
                one_column |= single && (spec.items.this_row || implicit);
            }
        });
        if one_column {
            return Err(xlcalc_model::workbook::EditError::Compile(
                "There's a problem with this formula.".into(),
            ));
        }

        self.note_placeholders(&compiled, host);
        let root = compiled.root.clone();
        self.note_hidden_in(&root, None);
        if bad_name {
            return Err(xlcalc_model::workbook::EditError::BadName(name.to_string()));
        }

        let ctx = scope.unwrap_or(self.model.session.active);
        let compiled = {
            let mut changed = false;
            let root = formula::map_node(&compiled.root, &mut |n| match n {
                formula::Node::Name {
                    key,
                    display,
                    sheet: None,
                } if self.model.names.get(key, Some(ctx)).is_some() => {
                    changed = true;
                    Some(formula::Node::Name {
                        key: key.clone(),
                        display: display.clone(),
                        sheet: Some(formula::SheetRef::Sheet(ctx)),
                    })
                }

                formula::Node::Ref(formula::SheetRef::Current, c) => {
                    changed = true;
                    Some(formula::Node::Ref(formula::SheetRef::Sheet(ctx), *c))
                }

                formula::Node::Lit(xlcalc_core::Value::Error(e))
                    if *e == xlcalc_core::XlError::REF =>
                {
                    changed = true;
                    Some(formula::Node::DeadRef(formula::SheetRef::Sheet(ctx)))
                }
                _ => None,
            });
            if changed {
                Formula {
                    root,
                    volatile: compiled.volatile,
                    dynamic: Default::default(),
                    summary: Default::default(),
                }
            } else {
                compiled
            }
        };
        let formula = Arc::new(compiled);

        if let Some(s) = scope {
            let key = xlcalc_core::text::name_key(name);

            if self.model.names.get(&key, Some(s)).is_none()
                && !self.model.names.was_deleted(&key, s)
                && self.model.names.get(&key, None).is_some()
            {
                self.model.pin_book_level(&key, s);
            }

            self.model.names.mark_copy_stale(s, key.into(), Vec::new());
        }
        self.model
            .names
            .note_definition(&xlcalc_core::text::name_key(name), scope);
        self.model.names.insert(NameDef {
            def_info: None,
            name: name.to_string(),
            scope,
            refers_to: body.to_string(),
            formula,
        });
        if let Some(d) = self
            .model
            .names
            .get(&xlcalc_core::text::name_key(name), scope)
        {
            let root = d.formula.root.clone();
            self.note_hidden_in(&root, None);
        }
        Ok(())
    }
}
