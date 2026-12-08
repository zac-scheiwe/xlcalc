use super::ModelBuilder;
use crate::workbook::{CompileEnv, EditError, NameDef};
use std::sync::Arc;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_formula::formula::{self, Formula};

#[derive(Clone, Debug)]
pub struct NameSpec {
    pub name: String,

    pub refers_to: String,

    pub scope: Option<SheetId>,
    pub hidden: bool,

    pub macro_type: Option<i32>,

    pub workbook_alias: bool,
}

impl NameSpec {
    pub fn new(name: &str, refers_to: &str, scope: Option<SheetId>) -> NameSpec {
        NameSpec {
            name: name.to_string(),
            refers_to: refers_to.to_string(),
            scope,
            hidden: false,
            macro_type: None,
            workbook_alias: false,
        }
    }
}

pub(super) struct PendingName {
    spec: NameSpec,

    active: SheetId,
}

impl ModelBuilder {
    pub fn name(&mut self, spec: NameSpec) {
        self.names.push(PendingName {
            spec,
            active: self.model.session.active,
        });
    }

    pub fn name_alias(&mut self, alias: &str, target: &str) {
        let mut s = NameSpec::new(alias, &format!("={target}"), None);
        s.workbook_alias = true;
        self.name(s);
    }

    pub(super) fn compile_names(&mut self) -> Vec<(String, EditError)> {
        let mut refused = Vec::new();
        for p in std::mem::take(&mut self.names) {
            if let Err(e) = self.define(&p.spec, p.active) {
                refused.push((p.spec.name.clone(), e));
            }
        }
        refused
    }

    fn define(&mut self, spec: &NameSpec, active: SheetId) -> Result<(), EditError> {
        let key = xlcalc_core::text::name_key(&spec.name);
        if self
            .model
            .tables
            .iter()
            .any(|t| xlcalc_core::text::name_key(&t.disp) == key)
        {
            return Err(EditError::Compile(
                "A table with that name already exists. Select a different name.".into(),
            ));
        }

        let (name, scope) = match spec.name.rsplit_once('!') {
            Some((sheet, rest)) if spec.scope.is_none() => {
                let sheet = sheet.trim_matches('\'');
                let id = self
                    .model
                    .sheet_by_name(sheet)
                    .map(|s| s.id)
                    .ok_or_else(|| EditError::BadName(spec.name.clone()))?;
                (rest, Some(id))
            }
            _ => (spec.name.as_str(), spec.scope),
        };
        let bad_name = !xlcalc_parser::is_valid_name(name)
            || scope.is_none() && xlcalc_parser::is_workbook_reserved_name(name);
        let host = CellAddr::new(scope.unwrap_or(SheetId(0)), 0, 0);

        let text;
        let body = match spec.refers_to.strip_prefix('=') {
            Some(b) if !b.is_empty() => b,
            _ => {
                text = format!("\"{}\"", spec.refers_to.replace('"', "\"\""));
                text.as_str()
            }
        };
        if self.model.backward_cellish_span(body) {
            return Err(EditError::Compile(
                "There's a problem with this formula.".into(),
            ));
        }
        let env = CompileEnv {
            mode: formula::CompileMode {
                name_context: true,
                name_bang: self.model.sheet(active).is_some_and(|s| s.kind.is_macro()),
                ..Default::default()
            },
            ..CompileEnv::default()
        };
        let compiled = self.model.compile_normalized(body, host, env)?.0;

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
            return Err(EditError::Compile(
                "There's a problem with this formula.".into(),
            ));
        }
        self.note_placeholders(&compiled, host);
        if bad_name {
            return Err(EditError::BadName(name.to_string()));
        }

        let ctx = scope.unwrap_or(active);
        let bind = !spec.workbook_alias;
        let compiled = {
            let mut changed = false;
            let root = formula::map_node(&compiled.root, &mut |n| match n {
                formula::Node::Name {
                    key,
                    display,
                    sheet: None,
                } if bind && self.model.names.get(key, Some(ctx)).is_some() => {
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
        let key = xlcalc_core::text::name_key(name);
        if let Some(s) = scope {
            let names = &self.model.names;
            if names.get(&key, Some(s)).is_none()
                && !names.was_deleted(&key, s)
                && names.get(&key, None).is_some()
            {
                self.model.pin_book_level(&key, s);
            }

            self.model
                .names
                .mark_copy_stale(s, key.as_str().into(), Vec::new());
        }
        self.model.names.note_definition(&key, scope);
        self.model.names.insert(NameDef {
            def_info: None,
            name: name.to_string(),
            scope,
            refers_to: body.to_string(),
            formula: Arc::new(compiled),
        });
        if spec.hidden {
            self.model
                .set_name_visible(&spec.name.to_uppercase(), scope, false);
        }
        if let Some(t) = spec.macro_type {
            self.model
                .set_name_macro_type(&spec.name.to_uppercase(), scope, Some(t));
        }
        Ok(())
    }
}
