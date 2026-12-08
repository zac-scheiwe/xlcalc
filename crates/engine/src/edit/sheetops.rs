use crate::op::notice;
use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc_notes::{Command, Notice};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::text;
use xlcalc_formula::formula;
use xlcalc_formula::formula::{remap_sheet, Formula, Node, SheetRef};
use xlcalc_model::workbook::sheetops::*;
use xlcalc_model::workbook::tables::Table;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::SheetKind;
use xlcalc_model::workbook::{
    EditError, Entry, FormulaId, FormulaText, NameDef, Sheet, SheetState,
};
impl Workbook {
    pub fn new() -> Workbook {
        let mut wb = Workbook::empty();
        wb.add_sheet("Sheet1").unwrap();
        wb
    }

    pub(crate) fn names_follow(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        translate: bool,
    ) {
        if src_sheet == dst_sheet || self.model.names.iter().next().is_none() {
            return;
        }
        let mut keys: Vec<xlcalc_core::Text> = Vec::new();
        let fids: Vec<FormulaId> = match self.model.sheet(src_sheet) {
            Some(sh) => sh
                .cells
                .iter_rect(src)
                .filter_map(|(_, _, e)| match e {
                    Entry::Formula(f) => Some(*f),
                    _ => None,
                })
                .collect(),
            None => return,
        };
        for fid in fids {
            formula::walk(&self.model.formula(fid).formula.root, &mut |n| match n {
                Node::Name {
                    key, sheet: None, ..
                }
                | Node::NamedCall { key, .. }
                    if !keys.contains(key) =>
                {
                    keys.push(key.clone());
                }
                _ => {}
            });
        }
        for key in keys {
            let Some(def) = self.model.names.get(&key, Some(src_sheet)).cloned() else {
                continue;
            };
            if self.model.names.get(&key, Some(dst_sheet)).is_some()
                || self.model.names.get(&key, None).is_some()
            {
                continue;
            }
            let global = self.model.names.placeholder(&key).is_some();
            let scope = if global { None } else { Some(dst_sheet) };
            let root = if translate {
                let mut redirect = |sr: &SheetRef| match sr {
                    SheetRef::Sheet(s) if *s == src_sheet => Some(SheetRef::Sheet(dst_sheet)),
                    _ => None,
                };
                formula::map_node(&def.formula.root, &mut |n| remap_sheet(n, &mut redirect))
            } else {
                def.formula.root.clone()
            };
            let mut copy = NameDef {
                def_info: None,
                scope,
                formula: Arc::new(Formula {
                    root,
                    volatile: def.formula.volatile,
                    dynamic: def.formula.dynamic.clone(),
                    summary: Default::default(),
                }),
                ..def
            };
            copy.refers_to = self.book().print_node(&copy.formula.root, copy.host());
            copy.refresh_info();
            self.model.names.insert(copy);
            xlcalc_calc::calc::name_changed(&mut self.book_mut(), &key);
        }
    }
}
impl Workbook {
    fn reprint_all(&mut self) {
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        let texts: Vec<Option<String>> = {
            let book = self.book();
            let hd = book.calc.host_display();
            let hd = hd
                .as_ref()
                .map(|f| f as &xlcalc_formula::formula_print::HostDisplay);
            let names = self.model.sheet_texts();
            ids.iter()
                .map(|&fid| {
                    let f = self.model.formula(fid);
                    (!matches!(
                        self.model.cold(fid).text,
                        xlcalc_model::workbook::FormulaText::Pure
                    ))
                    .then(|| names.print_node(hd, &f.formula.root, f.addr))
                })
                .collect()
        };
        let mut any_changed = false;
        for (&fid, text) in ids.iter().zip(texts) {
            if let Some(text) = text {
                any_changed |= *self.book().cell_text(fid) != *text;
                self.model.formula_mut(fid).set_text(text);
            }
        }
        let cell = xlcalc_formula::meta::lookup("CELL");
        let mut seen: rustc_hash::FxHashMap<*const Formula, (bool, bool)> = Default::default();
        let reads: Vec<(FormulaId, (bool, bool))> = ids
            .iter()
            .map(|&fid| {
                let f = &self.model.formula(fid).formula;
                let hit = *seen.entry(Arc::as_ptr(f)).or_insert_with(|| {
                    let (mut ft, mut c) = (false, false);
                    formula::walk(&f.root, &mut |n| {
                        if let Node::Func { id, .. } = n {
                            ft |= xlcalc_calc::functions::def(*id).name == "FORMULATEXT";
                            c |= Some(*id) == cell;
                        }
                    });
                    (ft, c)
                });
                (fid, hit)
            })
            .collect();

        if any_changed {
            for &(fid, (ft, _)) in &reads {
                if ft {
                    xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
                }
            }
        }
        self.reprint_names();

        for (fid, (_, c)) in reads {
            if c {
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }
}
impl Workbook {
    fn reprint_names(&mut self) {
        let defs: Vec<NameDef> = self.model.names.iter().cloned().collect();
        for mut def in defs {
            let host = def.host();
            def.refers_to = self.book().print_node(&def.formula.root, host);
            def.refresh_info();
            self.model.names.insert(def);
        }
    }
}
impl Workbook {
    fn rewrite_all(&mut self, f: &mut dyn FnMut(&Node) -> Option<Node>) -> RewritePlan {
        self.rewrite_all_if(&|_| true, f)
    }

    fn rewrite_all_if(
        &mut self,
        may: &dyn Fn(&Node) -> bool,
        f: &mut dyn FnMut(&Node) -> Option<Node>,
    ) -> RewritePlan {
        let mut plan = RewritePlan::default();
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        let filter = !self.edit_options.no_retained_relink;

        let mut may_change: rustc_hash::FxHashMap<usize, bool> = Default::default();
        for fid in ids {
            let cell = self.model.formula(fid);
            if filter
                && !*may_change
                    .entry(Arc::as_ptr(&cell.formula) as usize)
                    .or_insert_with(|| {
                        let mut hit = false;
                        formula::walk(&cell.formula.root, &mut |n| hit |= may(n));
                        hit
                    })
            {
                continue;
            }
            let mut changed = false;
            let root = formula::map_node(&cell.formula.root, &mut |n| {
                let r = f(n);
                changed |= r.is_some();
                r
            });
            if changed {
                plan.formulas.push((fid, root, cell.formula.volatile));
            }
        }
        let defs: Vec<NameDef> = self.model.names.iter().cloned().collect();
        for def in defs {
            let mut changed = false;
            let root = formula::map_node(&def.formula.root, &mut |n| {
                let r = f(n);
                changed |= r.is_some();
                r
            });
            if changed {
                plan.names.push((def, root));
            }
        }
        plan
    }

    fn apply_plan(&mut self, plan: RewritePlan) {
        for (fid, root, volatile) in plan.formulas {
            let host = self.model.formula(fid).addr;
            let text = self.book().print_node(&root, host);
            xlcalc_calc::eval::fdyn::cached(self.book(), host);
            let mut c = self.model.formula_mut(fid);
            let dynamic = c.formula.dynamic.clone();
            c.formula = Arc::new(Formula {
                root,
                volatile,
                dynamic,
                summary: Default::default(),
            });
            c.set_text(text);
        }
        for (mut def, root) in plan.names {
            let host = def.host();
            def.refers_to = self.book().print_node(&root, host);
            def.refresh_info();
            def.formula = Arc::new(Formula {
                root,
                volatile: def.formula.volatile,
                dynamic: def.formula.dynamic.clone(),
                summary: Default::default(),
            });
            self.model.names.insert(def);
        }
    }
}
impl Workbook {
    pub fn rename_sheet(&mut self, id: SheetId, new: &str) -> Result<RecalcReport, EditError> {
        self.command(Command::RenameSheet, |wb| {
            wb.note_sheet(Notice::SheetMoved(id));
            wb.rename_sheet_run(id, new)
        })
    }

    fn rename_sheet_run(&mut self, id: SheetId, new: &str) -> Result<RecalcReport, EditError> {
        let pos = self
            .model
            .sheet_position(id)
            .ok_or(EditError::NoSuchSheet)?;

        let new = new.split(' ').next().unwrap_or("");
        self.model.check_sheet_name(new, Some(id))?;
        let roots = self.book().cfv_roots();
        self.calc.state.dead_pending = true;
        self.model.sheets[pos].name = new.to_string();
        self.model.doc_mut().drawing_hide_live();
        self.cfv_apply_roots(roots, &mut |n| n.clone());
        self.reprint_all();
        self.calc.state.skip_position_volatile = true;
        let report = self.after_edit(vec![]);
        self.calc.state.skip_position_volatile = false;
        Ok(report)
    }

    pub(crate) fn dirty_all(&mut self, ids: &[FormulaId]) {
        for &fid in ids {
            if self
                .model
                .formulas
                .get(fid as usize)
                .is_some_and(|f| f.is_some())
            {
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }

    fn release_stale_copies(&mut self) {
        for fid in std::mem::take(&mut self.calc.state.stale_copy) {
            if self
                .model
                .formulas
                .get(fid as usize)
                .is_some_and(|f| f.is_some())
            {
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }

    pub fn delete_sheet(&mut self, id: SheetId) -> Result<RecalcReport, EditError> {
        self.command(Command::DeleteSheet, |wb| {
            notice::note_deleting(wb, id);
            wb.delete_sheet_run(id, None)
        })
    }

    pub fn delete_sheet_moved(
        &mut self,
        id: SheetId,
        to: SheetId,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::MoveSheet, |wb| wb.delete_sheet_run(id, Some(to)))
    }
}
impl Workbook {
    pub(crate) fn delete_sheet_run(
        &mut self,
        id: SheetId,
        moved_to: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        self.release_stale_copies();
        let pos = self
            .model
            .sheet_position(id)
            .ok_or(EditError::NoSuchSheet)?;
        if self.model.sheets.len() <= 1 {
            return Err(EditError::Compile(
                "a workbook must contain at least one visible worksheet".into(),
            ));
        }
        self.slicers_drop_sheet(id);
        if self.model.sheets[pos].state == SheetState::Visible
            && self
                .model
                .sheets
                .iter()
                .all(|s| s.id == id || s.state != SheetState::Visible)
        {
            return Err(EditError::NoVisibleSheet);
        }
        if self.model.session.active == id {
            if let Some(next) = self.model.sheet_after_delete(id) {
                self.model.session.active = next;
            }
        }
        let cfv_roots = self.book().cfv_roots();
        let order = self.model.positions();
        let removed_tables: Vec<String> = self
            .model
            .tables
            .iter()
            .enumerate()
            .filter(|(ti, t)| t.sheet == id && !self.model.table_name_shadowed(*ti))
            .map(|(_, t)| t.name.clone())
            .collect();
        let give_up = |sr: &SheetRef| match (sr, moved_to) {
            (SheetRef::Sheet(s), Some(to)) if *s == id => Some(SheetRef::Sheet(to)),
            _ => span_without(sr, &order, id),
        };

        let mut stamps = self.tree_stamps();
        let rewrite = |n: &Node| match n {
            Node::StructRef { table, .. }
                if removed_tables.iter().any(|r| text::eq_ordinal_ci(r, table)) =>
            {
                Some(Node::DeadRef(SheetRef::Current))
            }
            n => remap_sheet(n, &mut |sr| give_up(sr)),
        };
        let plan = self.rewrite_all_if(&|n| rewrite(n).is_some(), &mut |n| rewrite(n));

        let doomed: Vec<FormulaId> = self
            .model
            .formula_ids()
            .filter(|&f| self.model.formula(f).addr.sheet == id)
            .collect();
        for fid in doomed {
            if stamps.is_some() {
                self.unlink_formula(fid);
            }
            self.free_formula(fid);
        }
        if let Some(st) = &mut stamps {
            st.frees_unlinked(self.calc.state.frees);
        }
        let plan = RewritePlan {
            formulas: plan
                .formulas
                .into_iter()
                .filter(|(f, ..)| self.model.formulas[*f as usize].is_some())
                .collect(),
            names: plan
                .names
                .into_iter()
                .filter(|(d, _)| d.scope != Some(id))
                .collect(),
        };
        self.model.tables.retain(|t| t.sheet != id);
        self.model.drop_sheet_data_tables(id);
        self.model.doc_mut().drop_sheet_scenarios(id);
        let scoped: Vec<String> = self
            .model
            .names
            .iter()
            .filter(|d| d.scope == Some(id))
            .map(|d| d.name.to_uppercase())
            .collect();
        for key in scoped {
            self.model.names.remove(&key, Some(id));
        }
        self.model.sheets.remove(pos);
        self.model.doc_mut().cfv.remove(&id);
        self.cfv_apply_roots(cfv_roots, &mut |root| {
            xlcalc_formula::formula::map_node(root, &mut |n| remap_sheet(n, &mut |sr| give_up(sr)))
        });
        self.model.doc_mut().drawing_drop_sheet(id);
        self.object_formulas_drop_sheet(id, &mut |sr| give_up(sr));
        self.model.doc_mut().spark_drop_sheet(id);
        self.model.doc_mut().hl_drop_sheet(id);
        self.model.doc_mut().notes_drop_sheet(id);
        self.model.doc_mut().track_drop_sheet(id);
        self.calc.state.circular_ref.retain(|a| a.sheet != id);
        self.apply_plan(plan);

        let dangling: Vec<FormulaId> = self
            .model
            .formula_ids()
            .filter(|&f| {
                let mut hit = false;
                formula::walk(&self.model.formula(f).formula.root, &mut |n| {
                    remap_sheet(n, &mut |sr| {
                        hit |= matches!(sr, SheetRef::Sheet(s) if *s == id);
                        None
                    });
                });
                hit
            })
            .collect();
        for fid in dangling {
            let host = self.model.formula(fid).addr;
            let text = self
                .book()
                .print_node(&self.model.formula(fid).formula.root, host);
            self.model.formula_mut(fid).set_text(text);
        }
        self.reprint_names();
        self.calc.state.keep_walk = true;
        Ok(self.relink_and_recalc_unchanged(stamps))
    }

    pub fn move_sheet(
        &mut self,
        id: SheetId,
        before: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::MoveSheet, |wb| {
            wb.note_sheet(Notice::SheetMoved(id));
            wb.move_sheet_run(id, before)
        })
    }

    fn move_sheet_run(
        &mut self,
        id: SheetId,
        before: Option<SheetId>,
    ) -> Result<RecalcReport, EditError> {
        let from = self
            .model
            .sheet_position(id)
            .ok_or(EditError::NoSuchSheet)?;

        if self.model.sheets[from].state == SheetState::Visible {
            self.model.session.active = id;
        }

        let next = self.model.sheets.get(from + 1).map(|s| s.id);

        if before == Some(id) || before == next {
            return Ok(self.recalc_point());
        }
        self.release_stale_copies();
        let old = self.model.positions();
        let mut new = old.clone();
        new.remove(from);
        let to = match before {
            Some(b) => new
                .iter()
                .position(|&s| s == b)
                .ok_or(EditError::NoSuchSheet)?,
            None => new.len(),
        };
        new.insert(to, id);
        let mut cross = |sr: &SheetRef| span_after_move(sr, &old, &new, id);
        let plan = self.rewrite_all(&mut |n| remap_sheet(n, &mut cross));

        let listed: rustc_hash::FxHashSet<FormulaId> =
            plan.formulas.iter().map(|(f, ..)| *f).collect();
        let forced: rustc_hash::FxHashSet<FormulaId> = self.span_users().into_iter().collect();
        let snapshot = self.book().formula_snapshot();
        let sheet = self.model.sheets.remove(from);
        let to = match before {
            Some(b) => self
                .model
                .sheets
                .iter()
                .position(|s| s.id == b)
                .unwrap_or(self.model.sheets.len()),
            None => self.model.sheets.len(),
        };
        self.model.sheets.insert(to, sheet);
        self.apply_plan(plan);

        self.calc.state.dead_pending = !self.calc.state.skip_volatile;
        self.calc.state.relink_scope = Some(xlcalc_calc::calc::DirtyScope {
            listed: true,
            moved: listed,
            forced,
            ..xlcalc_calc::calc::DirtyScope::new(id, snapshot)
        });
        Ok(self.relink_and_recalc())
    }
}
impl Workbook {
    fn span_users(&self) -> Vec<FormulaId> {
        use xlcalc_formula::formula::Node;
        let has_span = |root: &Node| {
            let mut span = false;
            xlcalc_formula::edit_geom::map_refs(root, &mut |sr, _| {
                span |= matches!(sr, SheetRef::Span(a, b) if a != b);
                None
            });
            span
        };
        let name_def = |key: &str, scope: Option<SheetId>, sheet: &Option<SheetRef>| {
            let at = match sheet {
                Some(SheetRef::Sheet(s)) => Some(*s),
                _ => scope,
            };
            match at {
                Some(s) => self.model.names.lookup(key, s),
                None => self.model.names.get(key, None),
            }
            .map(|d| (d.scope, xlcalc_core::text::name_key(&d.name)))
        };

        let mut spanning: rustc_hash::FxHashSet<(Option<SheetId>, String)> = self
            .model
            .names
            .iter()
            .filter(|d| has_span(&d.formula.root))
            .map(|d| (d.scope, xlcalc_core::text::name_key(&d.name)))
            .collect();
        loop {
            let more: Vec<_> = self
                .model
                .names
                .iter()
                .filter(|d| !spanning.contains(&(d.scope, xlcalc_core::text::name_key(&d.name))))
                .filter(|d| {
                    let mut hit = false;
                    xlcalc_formula::formula::walk(&d.formula.root, &mut |n| {
                        if let Node::Name { key, sheet, .. } = n {
                            hit |= name_def(key, d.scope, sheet)
                                .is_some_and(|k| spanning.contains(&k));
                        }
                    });
                    hit
                })
                .map(|d| (d.scope, xlcalc_core::text::name_key(&d.name)))
                .collect();
            if more.is_empty() {
                break;
            }
            spanning.extend(more);
        }

        let memo = !self.edit_options.no_retained_relink;
        let mut kinds: rustc_hash::FxHashMap<usize, (bool, bool)> = Default::default();
        self.model
            .formula_ids()
            .filter(|&f| {
                let c = self.model.formula(f);
                if memo {
                    let (span, named) = *kinds
                        .entry(Arc::as_ptr(&c.formula) as usize)
                        .or_insert_with(|| {
                            let (mut span, mut named) = (false, false);
                            xlcalc_formula::formula::walk(&c.formula.root, &mut |n| match n {
                                Node::Ref(SheetRef::Span(a, b), _) => span |= a != b,
                                Node::Name { .. } => named = true,
                                _ => {}
                            });
                            (span, named)
                        });
                    if span {
                        return true;
                    }
                    if !named || spanning.is_empty() {
                        return false;
                    }
                } else if has_span(&c.formula.root) {
                    return true;
                }
                let mut hit = false;
                xlcalc_formula::formula::walk(&c.formula.root, &mut |n| {
                    if let Node::Name { key, sheet, .. } = n {
                        hit |= name_def(key, Some(c.addr.sheet), sheet)
                            .is_some_and(|k| spanning.contains(&k));
                    }
                });
                hit
            })
            .collect()
    }

    pub fn copy_sheet(
        &mut self,
        src: SheetId,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        self.command(Command::CopySheet, |wb| wb.copy_sheet_run(src, before))
    }

    fn copy_sheet_run(
        &mut self,
        src: SheetId,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        let src_pos = self
            .model
            .sheet_position(src)
            .ok_or(EditError::NoSuchSheet)?;
        self.release_stale_copies();

        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
            && !(self.calc.state.host_volatile.is_empty()
                && xlcalc_calc::calc::dead_host_formulas(self.book()).is_empty())
        {
            self.calc.state.dead_pending = true;

            self.silently(|wb| {
                wb.with_op(xlcalc_calc::workbook::Op::HoldIter, true, |wb| {
                    wb.recalc_point()
                })
            });
        }
        let snapshot = self.book().formula_snapshot();

        let trees = self.tree_stamps();
        let has_tables = self.model.tables.iter().any(|t| t.sheet == src);
        let at = match before {
            Some(b) => self.model.sheet_position(b).ok_or(EditError::NoSuchSheet)?,
            None => self.model.sheets.len(),
        };
        let name = self
            .model
            .copy_name(&self.model.sheets[src_pos].name.clone())?;
        let new = SheetId(self.model.next_sheet);
        self.model.next_sheet += 1;

        let state = self.model.sheets[src_pos].state;
        if state == SheetState::Visible {
            self.model.session.active = new;
        }
        if let Some(sel) = self.model.session.selection.get(&src).cloned() {
            self.model.session.selection.insert(new, sel);
        }

        let mut table_names: Vec<(String, String)> = Vec::new();
        let order = self.model.positions();
        let tables: Vec<Table> = self
            .model
            .tables
            .iter()
            .filter(|t| t.sheet == src)
            .cloned()
            .collect();
        for t in &tables {
            let nn = self.model.copy_table_name(&t.name);
            table_names.push((t.name.clone(), nn.clone()));
            let mut copy = t.clone();
            copy.id = self.model.fresh_table_id();
            copy.rename_in_snapshots(&t.name, &nn);
            copy.disp = self.model.unique_display_name(&nn, None);
            copy.name = nn;
            copy.sheet = new;
            self.model.tables_made += 1;
            self.model.tables.push(copy);
        }

        self.model.copy_sheet_data_tables(src, new);
        self.model.doc_mut().copy_sheet_scenarios(src, new);
        if let Some(mut c) = self.model.doc().cfv.get(&src).cloned() {
            c.retired.clear();
            self.model.doc_mut().cfv.insert(new, c);
        }
        self.model.doc_mut().drawing_copy_sheet(src, new);
        self.model.doc_mut().spark_copy_sheet(src, new);
        self.model.doc_mut().hl_copy_sheet(src, new);
        self.model.doc_mut().notes_copy_sheet(src, new);
        let mut redirect = |sr: &SheetRef| match sr {
            SheetRef::Sheet(s) if *s == src => Some(SheetRef::Sheet(new)),
            SheetRef::Span(a, b) if *a == src || *b == src => Some(SheetRef::Sheet(DEAD)),
            _ => None,
        };
        let mut for_copy = |n: &Node| match n {
            Node::StructRef {
                table,
                implicit,
                spec,
            } => table_names
                .iter()
                .find(|(o, _)| text::eq_ordinal_ci(o, table))
                .map(|(_, nn)| Node::StructRef {
                    table: nn.as_str().into(),
                    implicit: *implicit,
                    spec: spec.clone(),
                }),
            n => remap_sheet(n, &mut redirect),
        };
        let share = !self.edit_options.no_copy_share;
        let self_kind = self.model.sheets[src_pos].kind;
        let stamps = self.model.stamps().clone();
        self.model.sheets.insert(
            at,
            Sheet {
                id: new,
                name,
                state,
                kind: self_kind,
                cells: xlcalc_model::workbook::CellStore::new(stamps),
                spills: Default::default(),
                dirty: Default::default(),
            },
        );
        self.model.fmt_copy_sheet(src, new);

        let mut stale: Vec<(CellAddr, CellAddr)> = Vec::new();
        let entries: Vec<(u32, u32, Entry)> = {
            let sh = self.model.sheet(src).unwrap();
            match sh.cells.bounds() {
                Some(b) => sh
                    .cells
                    .iter_rect(Rect::new(b.r0, b.c0, b.r1, b.c1))
                    .map(|(r, c, e)| (r, c, e.clone()))
                    .collect(),
                None => Vec::new(),
            }
        };
        for (r, c, e) in entries {
            let addr = CellAddr::new(new, r, c);
            match e {
                Entry::Const(v) => {
                    self.model
                        .sheet_mut(new)
                        .unwrap()
                        .cells
                        .set(r, c, Entry::Const(v));
                }
                Entry::Formula(fid) => {
                    let (formula, text, cached, array) = {
                        let f = self.model.formula(fid);
                        xlcalc_calc::eval::fdyn::cached(self.book(), f.addr);
                        let mut broken = false;
                        formula::walk(&f.formula.root, &mut |n| {
                            if let Node::Ref(SheetRef::Span(a, b), _) = n {
                                broken |= *a == src || *b == src;
                            }
                        });
                        if broken && has_tables {
                            stale.push((f.addr, addr));
                        }

                        let mut src_local = false;
                        formula::walk(&f.formula.root, &mut |n| {
                            if let Node::Name {
                                sheet: Some(SheetRef::Sheet(s)),
                                ..
                            } = n
                            {
                                src_local |= *s == src;
                            }
                        });

                        let keep_names =
                            src_local && xlcalc_calc::eval::fdyn::cached(self.book(), f.addr);

                        let mut touched = !share;
                        if share {
                            formula::walk(&f.formula.root, &mut |n| {
                                touched = touched || for_copy(n).is_some();
                            });
                        }
                        if !touched {
                            let text = match &self.model.cold(fid).text {
                                FormulaText::Pure | FormulaText::Shadow(_) => {
                                    Some(FormulaText::Pure)
                                }
                                FormulaText::Printed(t)
                                    if reusable_text(&self.model, &f.formula.root) =>
                                {
                                    Some(FormulaText::Printed(t.clone()))
                                }
                                FormulaText::Printed(_) => None,
                            };
                            (f.formula.clone(), text, f.value.clone(), f.array)
                        } else {
                            let root =
                                formula::map_node(&f.formula.root, &mut |n: &Node| match n {
                                    Node::Name {
                                        sheet: Some(SheetRef::Sheet(s)),
                                        ..
                                    } if keep_names
                                        && *s == src
                                        && matches!(n, Node::Name { key, .. }
                                        if self.model.names.get(key, Some(src)).is_some()) =>
                                    {
                                        Some(n.clone())
                                    }
                                    n => for_copy(n),
                                });
                            let formula = Arc::new(Formula {
                                root,
                                volatile: f.formula.volatile,
                                dynamic: f.formula.dynamic.clone(),
                                summary: Default::default(),
                            });
                            (formula, None, f.value.clone(), f.array)
                        }
                    };
                    if Arc::ptr_eq(&formula, &self.model.formula(fid).formula) {
                        self.edit_stats.copy_shared_trees += 1;
                        self.edit_stats.copy_shared_texts += text.is_some() as u64;
                    }
                    let text = match text {
                        Some(t) => {
                            #[cfg(debug_assertions)]
                            if let FormulaText::Printed(t) = &t {
                                assert_eq!(
                                    *t,
                                    self.book().print_node(&formula.root, addr),
                                    "the source's text is the copy's print"
                                );
                            }
                            t
                        }
                        None => self.book().print_node(&formula.root, addr).into(),
                    };
                    let nf = self.alloc_formula(addr, formula, text);

                    self.model.formula_mut(nf).value = cached;
                    self.model.formula_mut(nf).array = array;
                    self.model.arrays_seen |= array.is_some_and(|(r, c)| r > 1 || c > 1);
                    self.model
                        .sheet_mut(new)
                        .unwrap()
                        .cells
                        .set(r, c, Entry::Formula(nf));
                }
            }
        }
        self.model.copy_merges(src, new);
        xlcalc_calc::cse_eval::reserve_array_blocks(&mut self.model);

        let in_span = |a: SheetId, b: SheetId| {
            let pa = order.iter().position(|&s| s == a);
            let pb = order.iter().position(|&s| s == b);
            let ps = order.iter().position(|&s| s == src);
            match (pa, pb, ps) {
                (Some(x), Some(y), Some(p)) => x.min(y) <= p && p <= x.max(y),
                _ => false,
            }
        };
        let defs: Vec<NameDef> = self.model.names.iter().cloned().collect();
        let key_of = |d: &NameDef| xlcalc_core::Text::from(d.name.to_uppercase());
        let local_keys: Vec<xlcalc_core::Text> = defs
            .iter()
            .filter(|d| d.scope == Some(src))
            .map(key_of)
            .collect();

        let mut copied_globals: Vec<xlcalc_core::Text> = Vec::new();
        loop {
            let mut grew = false;
            for def in defs.iter().filter(|d| d.scope.is_none()) {
                let k = key_of(def);
                if local_keys.contains(&k) || copied_globals.contains(&k) {
                    continue;
                }
                let mut hit = false;
                formula::walk(&def.formula.root, &mut |n| {
                    let sr = match n {
                        Node::Ref(sr, _) | Node::DeadRef(sr) => Some(sr),
                        Node::Name {
                            sheet: Some(sr), ..
                        } => Some(sr),
                        Node::Name {
                            key, sheet: None, ..
                        } => {
                            hit |= copied_globals.contains(key)
                                || self.model.names.get(key, None).is_none();
                            None
                        }

                        Node::StructRef { .. } => {
                            hit = true;
                            None
                        }
                        _ => None,
                    };
                    hit |= match sr {
                        Some(SheetRef::Sheet(s)) => *s == src,
                        Some(SheetRef::Span(a, b)) => in_span(*a, *b),
                        _ => false,
                    };
                });
                if hit {
                    copied_globals.push(k);
                    grew = true;
                }
            }
            if !grew {
                break;
            }
        }
        let gets_copy =
            |k: &xlcalc_core::Text| local_keys.contains(k) || copied_globals.contains(k);

        let mut known: Vec<xlcalc_core::Text> = Vec::new();
        let mut as_is: Vec<xlcalc_core::Text> = Vec::new();
        let mut todo: Vec<xlcalc_core::Text> = Vec::new();
        {
            let sh = self.model.sheet(src).unwrap();
            let mut fids: Vec<FormulaId> = Vec::new();
            if let Some(b) = sh.cells.bounds() {
                for (_, _, e) in sh.cells.iter_rect(Rect::new(b.r0, b.c0, b.r1, b.c1)) {
                    if let Entry::Formula(f) = e {
                        fids.push(*f);
                    }
                }
            }
            for fid in fids {
                formula::walk(&self.model.formula(fid).formula.root, &mut |n| match n {
                    Node::Name { key, sheet, .. } => {
                        if sheet.is_none()
                            || matches!(sheet, Some(SheetRef::Sheet(s)) if *s == src)
                                && !todo.contains(key)
                        {
                            todo.push(key.clone());
                        }
                    }
                    Node::NamedCall { key, .. } if !todo.contains(key) => todo.push(key.clone()),
                    _ => {}
                });
            }
        }
        while let Some(k) = todo.pop() {
            if !known.contains(&k) {
                known.push(k.clone());
            }

            if !gets_copy(&k) || as_is.contains(&k) {
                continue;
            }
            as_is.push(k.clone());
            let def = self
                .model
                .names
                .get(&k, Some(src))
                .or_else(|| self.model.names.get(&k, None));
            if let Some(def) = def {
                formula::walk(&def.formula.root, &mut |n| match n {
                    Node::Name { key, sheet, .. } => {
                        if !known.contains(key) {
                            known.push(key.clone());
                        }

                        let follow = copied_globals.contains(key)
                            || local_keys.contains(key)
                                && self.model.names.get(key, None).is_some();
                        if sheet.is_none() && follow && !as_is.contains(key) {
                            todo.push(key.clone());
                        }
                    }
                    Node::NamedCall { key, .. } if !known.contains(key) => known.push(key.clone()),
                    _ => {}
                });
            }
        }
        let mut from_global = Vec::new();
        for def in defs.clone() {
            let k = key_of(&def);
            let wanted = match def.scope {
                Some(s) => s == src,
                None => copied_globals.contains(&k),
            };
            if !wanted {
                continue;
            }
            if def.scope.is_none() {
                from_global.push(def.name.clone());
            }

            let mut foreign = false;
            formula::walk(&def.formula.root, &mut |n| {
                if let Node::Name {
                    key,
                    sheet: Some(SheetRef::Sheet(s)),
                    ..
                } = n
                {
                    foreign |= *s != src && self.model.names.get(key, Some(*s)).is_some();
                }
            });
            let root = if foreign {
                Node::Lit(xlcalc_core::Value::Error(xlcalc_core::XlError::NA))
            } else {
                formula::map_node(&def.formula.root, &mut for_copy)
            };

            let mut stale: Vec<xlcalc_core::Text> = Vec::new();
            let root = if as_is.contains(&k) {
                root
            } else {
                formula::map_node(&root, &mut |n| match n {
                    Node::Name {
                        key,
                        display,
                        sheet: None,
                    } => {
                        let sheet = if gets_copy(key) {
                            if copied_globals.contains(key) && !stale.contains(key) {
                                stale.push(key.clone());
                            }
                            SheetRef::Sheet(new)
                        } else if self.model.names.get(key, None).is_some() && !known.contains(key)
                        {
                            SheetRef::Sheet(DEAD)
                        } else {
                            return None;
                        };
                        Some(Node::Name {
                            key: key.clone(),
                            display: display.clone(),
                            sheet: Some(sheet),
                        })
                    }
                    _ => None,
                })
            };
            let host = CellAddr::new(new, 0, 0);
            self.model.names.insert(NameDef {
                def_info: None,
                name: def.name.clone(),
                scope: Some(new),
                refers_to: self.book().print_node(&root, host),
                formula: Arc::new(Formula {
                    root,
                    volatile: def.formula.volatile,
                    dynamic: def.formula.dynamic.clone(),
                    summary: Default::default(),
                }),
            });

            if !self.model.names.is_visible(&k, def.scope) {
                self.model.names.set_visible(&k, Some(new), false);
            }
            self.model.names.mark_copy_stale(new, k, stale);
        }

        self.model.names.rebind(new);

        let ids: Vec<_> = self
            .model
            .formula_ids()
            .filter(|&f| self.model.formula(f).addr.sheet == new)
            .collect();
        for fid in ids {
            let (host, formula) = {
                let c = self.model.formula(fid);
                (c.addr, c.formula.clone())
            };
            let mut changed = false;
            let root = formula::map_node(&formula.root, &mut |n| match n {
                Node::Name {
                    key,
                    display,
                    sheet: Some(SheetRef::Sheet(gone)),
                } if (self.model.sheet(*gone).is_none()
                    || self.model.names.get(key, Some(*gone)).is_none())
                    && self
                        .model
                        .names
                        .get(key, Some(new))
                        .is_some_and(|d| from_global.contains(&d.name)) =>
                {
                    changed = true;
                    Some(Node::Name {
                        key: key.clone(),
                        display: display.clone(),
                        sheet: Some(SheetRef::Sheet(new)),
                    })
                }
                _ => None,
            });
            if changed {
                let text = self.book().print_node(&root, host);
                let mut c = self.model.formula_mut(fid);
                c.formula = Arc::new(Formula {
                    root,
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                });
                c.set_text(text);
            }
        }

        let auto = self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic;
        let copied: Vec<FormulaId> = self
            .model
            .formula_ids()
            .filter(|&f| self.model.formula(f).addr.sheet == new)
            .collect();
        if auto {
            let forced = self
                .span_users()
                .into_iter()
                .filter(|f| self.model.formula(*f).addr.sheet != new)
                .collect();
            self.calc.state.relink_scope = Some(xlcalc_calc::calc::DirtyScope {
                listed: true,
                moved: copied.iter().copied().collect(),
                forced,
                ..xlcalc_calc::calc::DirtyScope::new(new, snapshot)
            });
        }

        self.calc.state.skip_host_volatile = true;
        let stores_before = self.calc.state.stores;
        self.calc.state.defer_host = auto;

        self.silently(|wb| {
            wb.relink_and_recalc_unchanged(trees);
            wb.calc.state.defer_host = false;
            if has_tables && auto {
                wb.calc.state.skip_host_volatile = false;
                wb.dirty_all(&copied);
                wb.notify_cell_change(new);
            }
        });
        self.calc.state.skip_host_volatile = false;
        if auto {
            let mut dirty = copied.clone();
            dirty.extend(self.model.formula_ids().filter(|&f| {
                xlcalc_calc::host::calls_host(self.book(), &self.model.formula(f).formula)
            }));
            self.dirty_all(&dirty);
        }

        self.calc.state.no_empty_call = copied.iter().any(|&f| {
            self.model.formulas.get(f as usize).is_some_and(|c| {
                c.as_ref().is_some_and(|c| {
                    c.stored > stores_before
                        && xlcalc_calc::host::calls_host(self.book(), &c.formula)
                })
            })
        });
        self.recalc_point();
        self.calc.state.no_empty_call = false;
        for (from, to) in stale {
            if let (Some(a), Some(b)) = (self.model.formula_at(from), self.model.formula_at(to)) {
                let v = self.model.formula(a).value.clone();
                self.model.formula_mut(b).value = v;
                self.set_dirty(b, false);
                self.calc.state.stale_copy.push(b);
            }
        }
        Ok(new)
    }
}

impl Workbook {
    pub fn add_sheet(&mut self, name: &str) -> Result<SheetId, EditError> {
        self.command(Command::AddSheet, |wb| wb.add_sheet_run(name))
    }

    pub fn add_sheet_before(
        &mut self,
        name: &str,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        self.command(Command::AddSheet, |wb| {
            let id = wb.add_sheet_run(name)?;
            wb.place_added_sheet(id, before)?;
            Ok(id)
        })
    }

    fn place_added_sheet(&mut self, id: SheetId, before: Option<SheetId>) -> Result<(), EditError> {
        if before.is_none() {
            return Ok(());
        }
        self.calc.state.skip_volatile = true;
        let r = self.move_sheet(id, before);
        self.calc.state.skip_volatile = false;
        self.calc.state.dead_pending = true;
        r.map(|_| ())
    }

    pub fn add_chart_sheet_before(
        &mut self,
        name: &str,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        self.command(Command::AddSheet, |wb| {
            let id = wb.add_sheet_kind(name, xlcalc_model::workbook::SheetKind::Chart)?;
            wb.move_sheet(id, before)?;
            Ok(id)
        })
    }

    pub fn add_legacy_sheet_before(
        &mut self,
        name: &str,
        kind: SheetKind,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        self.command(Command::AddSheet, |wb| {
            let id = wb.add_sheet_kind(name, kind)?;
            wb.move_sheet(id, before)?;
            Ok(id)
        })
    }

    pub fn add_macro_sheet_before(
        &mut self,
        name: &str,
        intl: bool,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        let kind = if intl {
            xlcalc_model::workbook::SheetKind::MacroIntl
        } else {
            xlcalc_model::workbook::SheetKind::Macro
        };
        self.command(Command::AddSheet, |wb| {
            let id = wb.add_sheet_kind(name, kind)?;
            wb.move_sheet(id, before)?;
            Ok(id)
        })
    }

    pub fn add_sheet_of_kind(&mut self, name: &str, kind: SheetKind) -> Result<SheetId, EditError> {
        self.command(Command::AddSheet, |wb| wb.add_sheet_kind(name, kind))
    }

    fn add_sheet_run(&mut self, name: &str) -> Result<SheetId, EditError> {
        self.add_sheet_kind(name, xlcalc_model::workbook::SheetKind::Worksheet)
    }

    fn add_sheet_kind(&mut self, name: &str, kind: SheetKind) -> Result<SheetId, EditError> {
        if self.model.sheet_by_name(name).is_some() {
            return Err(EditError::DuplicateSheet(name.to_string()));
        }
        let id = SheetId(self.model.next_sheet);
        self.model.next_sheet += 1;
        self.model.session.active = id;
        let stamps = self.model.stamps().clone();
        self.model.sheets.push(Sheet {
            id,
            name: name.to_string(),
            state: SheetState::Visible,
            kind,
            cells: xlcalc_model::workbook::CellStore::new(stamps),
            spills: xlcalc_model::workbook::SpillIndex::default(),
            dirty: xlcalc_model::workbook::DirtyIndex::default(),
        });

        self.recompile_all();
        self.note_sheet(Notice::SheetAdded(id));
        self.calc.state.dead_pending = true;
        Ok(id)
    }
}

fn reusable_text(model: &xlcalc_model::workbook::Model, root: &Node) -> bool {
    let mut ok = true;
    let sheet =
        |id: &SheetId| id.0 < xlcalc_formula::formula::EXT_BASE && model.sheet(*id).is_some();
    formula::walk(root, &mut |n| {
        ok = ok
            && match n {
                Node::Name { .. } | Node::NamedCall { .. } | Node::StructRef { .. } => false,
                Node::Ref(sr, _) | Node::DeadRef(sr) => match sr {
                    SheetRef::Current | SheetRef::Own => true,
                    SheetRef::Sheet(id) => sheet(id),
                    SheetRef::Span(a, b) => sheet(a) && sheet(b),
                    SheetRef::Missing(_) => false,
                },
                _ => true,
            };
    });
    ok
}
