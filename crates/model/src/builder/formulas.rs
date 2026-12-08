use super::{ModelBuilder, Shared};
use crate::workbook::{CompileEnv, EditError, Entry, FormulaCell, FormulaCold, FormulaText, Hot};
use std::sync::Arc;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::{Array, Value};
use xlcalc_formula::formula::{self, Formula};

#[derive(Clone, Debug, PartialEq)]
pub enum FormulaKind {
    Plain,

    Dynamic,

    Array(Rect),

    SharedMember { master: CellAddr },
}

pub(super) struct Pending {
    addr: CellAddr,
    text: String,
    kind: FormulaKind,
    cached: Option<Value>,
}

impl ModelBuilder {
    pub fn formula(
        &mut self,
        addr: CellAddr,
        text: &str,
        kind: FormulaKind,
        cached: Option<Value>,
    ) -> Result<(), EditError> {
        if self.model.sheet(addr.sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if !addr.in_grid() {
            return Err(EditError::OffGrid);
        }
        match &kind {
            FormulaKind::SharedMember { master } => {
                self.masters.insert(*master);
            }
            FormulaKind::Array(r) if cached.is_none() => self
                .plan
                .uncached_arrays
                .push(CellAddr::new(addr.sheet, r.r0, r.c0)),
            _ => {}
        }
        self.pending.push(Pending {
            addr,
            text: text.to_string(),
            kind,
            cached,
        });
        Ok(())
    }

    pub(super) fn compile_formulas(&mut self) -> Vec<(CellAddr, EditError)> {
        let pending = std::mem::take(&mut self.pending);
        let mut shared = Shared::default();

        let share_ok = self.model.tables.is_empty();
        let mut refused = Vec::new();

        self.model.templates.drop_shapes();

        let keys: Vec<Option<(Option<String>, bool)>> = {
            use rayon::prelude::*;
            let (model, mem_errs) = (&self.model, &self.mem_errs);
            let key = |p: &Pending| {
                let legacy = matches!(
                    p.kind,
                    FormulaKind::Plain | FormulaKind::SharedMember { .. }
                );
                (legacy && share_ok && !mem_errs.contains_key(&p.addr))
                    .then(|| model.template_key_of(&p.text, p.addr))
                    .flatten()
            };
            if rayon::current_num_threads() > 1 {
                pending.par_iter().with_min_len(512).map(key).collect()
            } else {
                pending.iter().map(key).collect()
            }
        };
        self.model.formulas.reserve(pending.len());
        self.model.hot.reserve(pending.len());
        for (p, k) in pending.into_iter().zip(keys) {
            let key = k.and_then(|(key, sheets_named)| {
                if sheets_named {
                    self.model.note_template_sheets();
                }
                key
            });
            let hit = key.as_deref().and_then(|k| {
                let f = self.model.templates.map.get(k)?;
                xlcalc_formula::edit_geom::copy_keeps_tree(&f.root, p.addr).then(|| f.clone())
            });
            let from_cache = hit.is_some();
            let made = match hit {
                Some(f) => Ok(self.cached_tree(f, p.addr)),
                None => self.compile_one(&p, &shared, share_ok),
            };
            match made {
                Ok((formula, text)) => {
                    if self.masters.contains(&p.addr) {
                        shared.insert(p.addr, formula.clone());
                    }
                    if !from_cache {
                        self.note_placeholders(&formula, p.addr);
                    }
                    let stored = formula.clone();
                    self.store(p, formula, text);
                    if let (Some(k), false) = (key, from_cache) {
                        self.put_shape(k, &stored);
                    }
                }
                Err(e) => refused.push((p.addr, e)),
            }
        }
        self.model.templates.drop_shapes();
        refused
    }

    fn cached_tree(&self, f: Arc<Formula>, at: CellAddr) -> (Arc<Formula>, FormulaText) {
        let text = if xlcalc_formula::formula_print::pure(&f.root) {
            FormulaText::Pure
        } else {
            FormulaText::Printed(self.model.print_node(None, &f.root, at))
        };
        (f, text)
    }

    fn put_shape(&mut self, key: String, f: &Arc<Formula>) {
        use crate::workbook::template::{call_subset, sheet_pure, MAX_SHAPES};
        let ok = if key.starts_with('\u{4}') {
            call_subset(&f.root, 0) && f.dynamic.get().is_some()
        } else {
            xlcalc_formula::formula::classes::scalar_arithmetic(&f.root, 0)
                && f.dynamic.get() == Some(false)
        };
        if !ok || !sheet_pure(&f.root) || f.volatile {
            return;
        }
        if self.model.templates.map.len() >= MAX_SHAPES {
            self.model.templates.drop_shapes();
        }
        self.model.templates.map.insert(key, f.clone());
    }

    fn compile_one(
        &self,
        p: &Pending,
        shared: &Shared,
        share_ok: bool,
    ) -> Result<(Arc<Formula>, FormulaText), EditError> {
        if let (FormulaKind::SharedMember { master }, true) = (&p.kind, share_ok) {
            if let Some(f) = shared
                .get(master)
                .filter(|f| xlcalc_formula::edit_geom::copy_keeps_tree(&f.root, p.addr))
            {
                let text = if xlcalc_formula::formula_print::pure(&f.root) {
                    FormulaText::Pure
                } else {
                    FormulaText::Printed(self.model.print_node(None, &f.root, p.addr))
                };
                return Ok((f.clone(), text));
            }
        }

        let legacy = matches!(
            p.kind,
            FormulaKind::Plain | FormulaKind::SharedMember { .. }
        );
        let converted;
        let text = if legacy {
            let t = xlcalc_parser::r1c1::rewrite(&p.text, p.addr.row, p.addr.col)
                .unwrap_or_else(|_| p.text.clone());
            let env = crate::legacy::LegacyEnv::at(&self.model, p.addr);
            let da = crate::legacy::legacy_to_dynamic_in(&self.model, env, &t);
            converted = da.strip_prefix('=').map_or(da.clone(), str::to_string);
            converted.as_str()
        } else {
            p.text.as_str()
        };
        let made = self
            .model
            .compile_normalized(text, p.addr, CompileEnv::default());
        let (f, text) = made?;
        Ok((Arc::new(f), text))
    }

    fn store(&mut self, p: Pending, formula: Arc<Formula>, text: FormulaText) {
        let formula = match self.mem_errs.remove(&p.addr) {
            Some(errors) => Arc::new(Formula {
                root: formula::wrap_mem_errors(&formula.root, &errors),
                volatile: formula.volatile,
                dynamic: formula.dynamic.clone(),
                summary: Default::default(),
            }),
            None => formula,
        };

        if formula.dynamic.get().is_none() {
            formula.dynamic.set(p.kind == FormulaKind::Dynamic);
        }

        formula.summary();
        let legacy = matches!(
            p.kind,
            FormulaKind::Plain | FormulaKind::SharedMember { .. }
        );
        self.next_born += 1;
        if p.cached.is_none() {
            self.uncached.push(p.addr);
        }
        let mut cell = FormulaCell {
            addr: p.addr,
            formula,
            value: p.cached.unwrap_or(Value::Number(0.0)),
            spill: None,
            precedents: Default::default(),
            array: None,
            partial: None,
            stored: 0,
        };
        let cold = FormulaCold {
            text,
            born: self.next_born,
            share: None,
            legacy_entry: legacy,
        };
        let mut claim = None;
        if let FormulaKind::Array(rect) = p.kind {
            cell.array = Some((rect.rows(), rect.cols()));
            self.model.arrays_seen |= !rect.is_cell();
            if p.addr == CellAddr::new(p.addr.sheet, rect.r0, rect.c0) && !rect.is_cell() {
                if !matches!(cell.value, Value::Array(_)) {
                    let n = (rect.rows() * rect.cols()) as usize;
                    cell.value = Value::Array(Arc::new(Array::new(
                        rect.rows(),
                        rect.cols(),
                        vec![cell.value.clone(); n],
                    )));
                }
                cell.spill = Some(rect);
                claim = Some(rect);
            }
        }
        let slot = self.model.free.pop();
        let fid = self.model.put_formula(slot, cell, cold, Hot::default());
        let sh = self
            .model
            .sheet_mut(p.addr.sheet)
            .expect("sheet checked at insert");
        sh.cells.set(p.addr.row, p.addr.col, Entry::Formula(fid));
        if let Some(rect) = claim {
            sh.spills.set_active(fid, rect);
        }
    }

    pub(super) fn note_placeholders(&mut self, f: &Formula, host: CellAddr) {
        let mut found = Vec::new();
        formula::walk(&f.root, &mut |n| match n {
            formula::Node::Name {
                key,
                display,
                sheet: None,
            }
            | formula::Node::NamedCall { key, display, .. }
                if self.model.names.lookup(key, host.sheet).is_none() =>
            {
                found.push((xlcalc_core::text::name_key(display), display.clone()))
            }
            _ => {}
        });
        for (k, d) in found {
            self.model.names.note_placeholder(&k, &d);
        }
    }
}
