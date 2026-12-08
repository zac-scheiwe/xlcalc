use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_formula::formula::{map_node, CRef, Formula, Node, SheetRef};
use xlcalc_model::workbook::tables::{Table, TableKey};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError, Entry};

struct ColumnSide {
    always: bool,
    entered: Vec<Rect>,
}
impl Workbook {
    pub fn rename_name(
        &mut self,
        old: &str,
        scope: Option<SheetId>,
        new: &str,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Name, |wb| wb.rename_name_run(old, scope, new))
    }

    fn rename_name_run(
        &mut self,
        old: &str,
        scope: Option<SheetId>,
        new: &str,
    ) -> Result<RecalcReport, EditError> {
        let (old_key, new_key) = (old.to_uppercase(), new.to_uppercase());
        let bad = !xlcalc_parser::is_valid_name(new)
            || scope.is_none() && xlcalc_parser::is_workbook_reserved_name(new);
        let taken = old_key != new_key && self.model.names.get(&new_key, scope).is_some();
        let Some(mut def) = self.model.names.get(&old_key, scope).cloned() else {
            return Err(EditError::BadName(old.to_string()));
        };
        if bad || taken {
            return Err(EditError::BadName(new.to_string()));
        }
        let notes = self.model.names.notes(&old_key, scope).cloned();
        self.model.names.delete(&old_key, scope);
        self.model.names.note_definition(&new_key, scope);
        def.name = new.to_string();
        self.model.names.insert(def);
        self.model
            .doc_mut()
            .drawing_respell_name(&old_key, scope, new);
        if let Some(n) = notes {
            *self.model.names.notes_mut(&new_key, scope) = n;
        }
        let (key_text, display): (xlcalc_core::Text, xlcalc_core::Text) =
            (new_key.as_str().into(), new.into());
        self.rewrite_nodes(&mut |n, _| match n {
            Node::Name { key, sheet, .. }
                if key.as_ref() == old_key.as_str()
                    && match (scope, sheet) {
                        (None, None) => true,
                        (Some(s), Some(SheetRef::Sheet(x))) => s == *x,
                        _ => false,
                    } =>
            {
                Some(Node::Name {
                    key: key_text.clone(),
                    display: display.clone(),
                    sheet: sheet.clone(),
                })
            }
            _ => None,
        });
        for fid in self.model.formula_ids().collect::<Vec<_>>() {
            self.unlink_formula(fid);
            self.link_formula(fid);
        }
        calc::name_changed(&mut self.book_mut(), &old_key);
        calc::name_changed(&mut self.book_mut(), &new_key);
        Ok(self.after_edit(vec![]))
    }

    pub fn unlist_table<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        self.command(Command::Table, |wb| wb.unlist_table_run(key))
    }

    fn unlist_table_run(&mut self, key: TableKey<'_>) -> Result<RecalcReport, EditError> {
        let ti = self.model.table_position(key)?;
        let t = self.model.tables[ti].clone();
        let shadowed = self.model.table_name_shadowed(ti);

        let mut legacy: Vec<(xlcalc_model::workbook::FormulaId, Rect)> = Vec::new();
        let (d0, d1) = t.data_rows();
        let data = Rect::new(d0, t.rect.c0, d1, t.rect.c1);
        for fid in self.model.formula_ids().collect::<Vec<_>>() {
            let mut hit = None;
            let row = self.model.formula(fid).addr.row;
            map_node(&self.model.formula(fid).formula.root, &mut |n| {
                if let Node::StructRef { table, spec, .. } = n {
                    let one = spec.cols.as_ref().is_some_and(|(a, b)| a == b);
                    let cols = spec
                        .cols
                        .as_ref()
                        .and_then(|(a, b)| Some((t.column_index(a)?, t.column_index(b)?)));
                    let miss = !matches!(t.resolve(spec.items, cols, row), Some(Ok(_)));
                    if one && miss && !shadowed && xlcalc_core::text::eq_ordinal_ci(table, &t.name)
                    {
                        hit = Some(if spec.items.this_row { data } else { t.rect });
                    }
                }
                None
            });
            if let Some(span) = hit {
                legacy.push((fid, span));
            }
        }

        self.rewrite_nodes(&mut |n, host| match n {
            Node::StructRef { table, spec, .. }
                if !shadowed && xlcalc_core::text::eq_ordinal_ci(table, &t.name) =>
            {
                Some(t.plain_ref(spec, host))
            }
            _ => None,
        });
        self.view_drop_table(t.sheet, &t.name);
        self.model.tables.remove(ti);

        let mut stale: Vec<(xlcalc_model::workbook::FormulaId, Value)> = Vec::new();
        for (fid, span) in legacy {
            let (host, old, dirty, text, dynamic) = {
                let f = self.model.formula(fid);
                let fh = self.model.hot(fid);
                (
                    f.addr,
                    f.value.clone(),
                    fh.dirty,
                    self.book().cell_text(fid).into_owned(),
                    f.formula.dynamic.clone(),
                )
            };
            let body = text.trim_start_matches('=');
            if body.contains("#REF!") || body.contains("Book1!") || body.contains('[') {
                continue;
            }
            let Ok((mut f, _)) =
                self.model
                    .compile_normalized(body, host, self.book().compile_env())
            else {
                continue;
            };

            f.dynamic = dynamic;

            let classes = xlcalc_formula::formula::classes::body_classes(
                &f.root,
                xlcalc_formula::formula::classes::MASK_OPERATOR,
                false,
            );
            let mut empty = false;
            if f.dynamic.get() != Some(true) {
                map_node(&f.root, &mut |n| {
                    if matches!(n, Node::Ref(_, CRef::Area { .. }))
                        && classes.get(&(n as *const Node as usize))
                            == Some(&xlcalc_formula::formula::classes::Class::Val)
                    {
                        empty |= !span.contains(host.row, host.col);
                    }
                    None
                });
            }
            self.model.formula_mut(fid).formula = Arc::new(f);
            if empty && !dirty && !matches!(old, Value::Array(_)) {
                stale.push((fid, old));
            }
        }
        let report = self.relink_and_recalc();
        for (fid, v) in stale {
            if self
                .model
                .formulas
                .get(fid as usize)
                .is_some_and(|f| f.is_some())
            {
                self.model.formula_mut(fid).value = v;
            }
        }
        Ok(report)
    }

    pub fn delete_table<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        self.command(Command::Table, |wb| wb.delete_table_run(key))
    }

    fn delete_table_run(&mut self, key: TableKey<'_>) -> Result<RecalcReport, EditError> {
        let ti = self.model.table_position(key)?;
        let t = self.model.tables[ti].clone();
        self.model.guard_arrays_rect(t.sheet, t.rect)?;

        let stamps = self.tree_stamps();
        self.kill_table_refs(ti);
        self.view_drop_table(t.sheet, &t.name);
        self.model.tables.remove(ti);
        self.relink_and_recalc_unchanged(stamps);
        self.clear_range(t.sheet, t.rect)
    }

    pub fn drop_table_keep_cells(&mut self, ti: usize) {
        let t = self.model.tables[ti].clone();
        let stamps = self.tree_stamps();
        self.kill_table_refs(ti);
        self.view_drop_table(t.sheet, &t.name);
        self.model.tables.remove(ti);
        self.relink_and_recalc_unchanged(stamps);
    }
}
impl Workbook {
    fn kill_table_refs(&mut self, ti: usize) {
        if self.model.table_name_shadowed(ti) {
            return;
        }
        let name = self.model.tables[ti].name.clone();
        let hit = |n: &Node| matches!(n, Node::StructRef { table, .. } if xlcalc_core::text::eq_ordinal_ci(table, &name));
        self.rewrite_nodes_if(&hit, &mut |n, _| {
            hit(n).then_some(Node::DeadRef(SheetRef::Current))
        });
    }
}
impl Workbook {
    pub fn rename_table<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        new: &str,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        self.command(Command::Table, |wb| wb.rename_table_run(key, new))
    }

    pub fn set_table_display_name<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        new: &str,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        let ti = self.model.table_position(key)?;
        if self.model.display_name_taken(new, Some(ti)) {
            return Err(EditError::BadName(new.to_string()));
        }
        self.rename_table(key, new)
    }

    fn rename_table_run(
        &mut self,
        key: TableKey<'_>,
        new: &str,
    ) -> Result<RecalcReport, EditError> {
        let ti = self.model.table_position(key)?;
        if xlcalc_core::text::eq_ordinal_ci(&self.model.tables[ti].name, new) {
            return Ok(RecalcReport::default());
        }
        let sheet = self.model.tables[ti].sheet;

        if new.is_empty()
            || self
                .model
                .tables
                .iter()
                .any(|o| o.sheet == sheet && xlcalc_core::text::eq_ordinal_ci(&o.name, new))
        {
            return Err(EditError::BadName(new.to_string()));
        }
        let old = self.model.tables[ti].name.clone();
        let shadowed = self.model.table_name_shadowed(ti);
        self.model.tables[ti].name = new.to_string();
        self.model.tables[ti].disp = self.renamed_display_name(new, ti);
        for c in self
            .model
            .doc_mut()
            .slicer_caches
            .iter_mut()
            .filter(|c| !c.pivot)
        {
            if !shadowed && xlcalc_core::text::eq_ordinal_ci(&c.table, &old) {
                c.table = new.to_string();
            }
        }

        self.model.view_rename_table(sheet, &old, new);
        let new_text: xlcalc_core::Text = new.into();
        self.rewrite_nodes(&mut |n, _| match n {
            Node::StructRef {
                table,
                implicit,
                spec,
            } if !shadowed && xlcalc_core::text::eq_ordinal_ci(table, &old) => {
                Some(Node::StructRef {
                    table: new_text.clone(),
                    implicit: *implicit,
                    spec: spec.clone(),
                })
            }
            _ => None,
        });

        for fid in self.model.formula_ids().collect::<Vec<_>>() {
            let circular = self.calc.state.circular.contains(&fid);

            let host_volatile = self.calc.state.host_volatile.contains(&fid);
            self.unlink_formula(fid);
            self.link_formula(fid);
            if circular {
                self.calc.state.circular.insert(fid);
            }
            if host_volatile {
                self.calc.state.host_volatile.insert(fid);
            }
        }
        Ok(RecalcReport::default())
    }

    pub fn set_table_headers<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        show: bool,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        self.command(Command::Table, |wb| wb.set_table_headers_run(key, show))
    }

    fn set_table_headers_run(
        &mut self,
        key: TableKey<'_>,
        show: bool,
    ) -> Result<RecalcReport, EditError> {
        let ti = self.model.table_position(key)?;
        let t = self.model.tables[ti].clone();
        if t.headers == show {
            return Ok(RecalcReport::default());
        }
        let mode = self.model.settings.mode;
        let (c0, c1) = (t.rect.c0, t.rect.c1);
        if !show {
            self.model.settings.mode = CalcMode::Manual;
            self.model.tables[ti].rect.r0 += 1;
            self.model.tables[ti].headers = false;
            for c in c0..=c1 {
                self.clear(CellAddr::new(t.sheet, t.rect.r0, c));
            }

            self.note_changed(t.sheet, &[Rect::new(t.rect.r0, c0, t.rect.r0, c1)]);
        } else {
            let free = t.rect.r0 > 0
                && (c0..=c1).all(|c| {
                    self.model
                        .sheet(t.sheet)
                        .is_some_and(|s| s.cells.get(t.rect.r0 - 1, c).is_none())
                })
                && !self
                    .book()
                    .plain_refs_touch(t.sheet, Rect::new(t.rect.r0 - 1, c0, t.rect.r0 - 1, c1));
            self.model.settings.mode = CalcMode::Manual;
            let row = if free {
                t.rect.r0 - 1
            } else {
                let shift = xlcalc_formula::edit_geom::Shift {
                    sheet: t.sheet,
                    axis: xlcalc_formula::edit_geom::Axis::Rows,
                    at: t.rect.r0,
                    count: 1,
                    insert: true,
                    limit: Some((c0, c1)),
                    cells: false,
                    opts: self.edit_options.shift,
                };
                if let Err(e) = self.model.guard_arrays_shift(&shift) {
                    self.model.settings.mode = mode;
                    return Err(e);
                }
                self.model.tables.remove(ti);
                if !self.model.merge_cut_sideways(&shift) {
                    let _ = self.shift(shift);
                }
                self.model.tables.insert(ti, t.clone());
                self.model.tables[ti].rect.r1 += 1;

                self.note_changed(t.sheet, &[Rect::new(t.rect.r0, c0, t.rect.r0, c1)]);
                t.rect.r0
            };
            self.model.tables[ti].rect.r0 = row;
            self.model.tables[ti].headers = true;
            for (i, n) in t.columns.iter().enumerate() {
                let a = CellAddr::new(t.sheet, row, c0 + i as u32);
                if let Some(sh) = self.model.sheet_mut(t.sheet) {
                    sh.cells
                        .set(a.row, a.col, Entry::Const(Value::from(n.as_str())));
                }
                calc::cell_changed(&mut self.book_mut(), a);
            }

            self.note_changed(t.sheet, &[Rect::new(row, c0, row, c1)]);
        }
        self.model.settings.mode = mode;
        if !show {
            let (ar, ac) = self.model.active_cell_of(self.model.session.active);
            for t in &mut self.model.tables {
                t.list_sel = t.rect.contains(ar, ac);
            }

            if t.rect.r0 == ar && (c0..=c1).contains(&ac) {
                let active = self.model.session.active;
                self.model
                    .session
                    .selection
                    .insert(active, xlcalc_model::workbook::Selection::cell(ar + 1, ac));
            }
        }
        let name = self.model.tables[ti].name.clone();
        Ok(self.table_changed(&name))
    }

    fn new_resized_column(
        &mut self,
        t: &Table,
        col: u32,
        before: &[String],
        old: &[String],
    ) -> (String, u8) {
        let key = |s: &str| {
            s.chars()
                .map(xlcalc_core::text::fold_upper)
                .collect::<String>()
        };
        let used = |n: &str| before.iter().any(|x| key(x) == key(n));
        let used_all = |n: &str| used(n) || old.iter().any(|x| key(x) == key(n));
        let mut generated = false;
        let addr = CellAddr::new(t.sheet, t.rect.r0, col);
        let given = if t.headers {
            match self.book().value(addr) {
                Value::Blank => None,
                v => Some(self.header_text(addr, &v)),
            }
        } else {
            None
        };
        let was_text = t.headers && matches!(self.book().value(addr), Value::Text(_));
        let mut renamed = false;
        let name = match given {
            Some(mut n) => {
                if used(&n) {
                    renamed = true;
                    let mut k = 2;
                    while used(&format!("{n}{k}")) {
                        k += 1;
                    }
                    n = format!("{n}{k}");
                }
                n
            }
            None => {
                generated = true;
                let all: Vec<String> = before.iter().chain(old).cloned().collect();

                match before
                    .last()
                    .filter(|_| t.headers)
                    .and_then(|l| xlcalc_model::workbook::tables::next_header_name(l, &all))
                {
                    Some(n) => n,
                    None => {
                        let mut k = 1;
                        while used_all(&format!("Column{k}")) {
                            k += 1;
                        }
                        format!("Column{k}")
                    }
                }
            }
        };
        if t.headers {
            self.write_header_text(addr, &name);
        }

        let flag = if generated {
            xlcalc_model::workbook::tables::FLAG_BLANK
        } else if was_text && !renamed {
            0
        } else {
            xlcalc_model::workbook::tables::FLAG_TEXT
        };
        (name, flag)
    }

    fn write_header_text(&mut self, addr: CellAddr, name: &str) {
        if !matches!(self.book().value(addr), Value::Text(ref x) if **x == *name) {
            if self.model.formula_at(addr).is_some() {
                self.remove_cell(addr);
            }
            if let Some(sh) = self.model.sheet_mut(addr.sheet) {
                sh.cells
                    .set(addr.row, addr.col, Entry::Const(Value::from(name)));
            }
            calc::cell_changed(&mut self.book_mut(), addr);
        }
    }

    pub fn resize_table<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        rect: Rect,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        self.command(Command::TableResize, |wb| {
            let before = wb.model.table(key).map(|t| t.rect);
            let r = wb.resize_table_run(key, rect);

            if r.is_ok() && before != wb.model.table(key).map(|t| t.rect) {
                if let Ok(i) = wb.model.table_position(key) {
                    let t = &wb.model.tables[i];
                    let (sheet, rect) = (t.sheet, t.rect);
                    wb.note_changed(sheet, &[rect]);
                }
            }
            r
        })
    }

    fn resize_table_run(
        &mut self,
        key: TableKey<'_>,
        rect: Rect,
    ) -> Result<RecalcReport, EditError> {
        let before = self
            .model
            .table(key)
            .map(|t| (t.sheet, t.rect, self.model.table_filtered(t.sheet, &t.name)));
        let r = self.resize_table_inner(key, rect);

        if let (Ok(_), Some((sheet, old, filtered))) = (&r, before) {
            if let Ok(i) = self.model.table_position(key) {
                let now = self.model.tables[i].rect;
                if now != old {
                    let tname = self.model.tables[i].name.clone();
                    self.view_table_rows_changed(sheet, &tname);
                }
                if filtered && now.r1 < old.r1 {
                    self.view_show_rows(sheet, now.r1 + 1, old.r1);
                }
            }
        }
        r
    }

    fn resize_table_inner(
        &mut self,
        key: TableKey<'_>,
        rect: Rect,
    ) -> Result<RecalcReport, EditError> {
        let ti = self.model.table_position(key)?;
        let t = self.model.tables[ti].clone();
        let invalid = || {
            EditError::Compile(
                "the specified range is invalid: the top of the table must remain in the same row, and the result must overlap the original table".into(),
            )
        };
        if rect.r0 != t.rect.r0 || !rect.intersects(&t.rect) || rect.c0 > rect.c1 {
            return Err(invalid());
        }
        let new_end = if t.totals && rect.r1 < t.rect.r1 {
            rect.r1 + 1
        } else {
            rect.r1
        };
        let data_end = new_end - u32::from(t.totals);
        if data_end < t.data_start() {
            return Err(invalid());
        }

        if t.totals && new_end != t.rect.r1 && self.model.table_filtered(t.sheet, &t.name) {
            return Err(EditError::Compile(if new_end > t.rect.r1 {
                "Can't move cells in a filtered range or table.".into()
            } else {
                "You can't rearrange cells within a table this way, because it might affect \n                 other table cells in an unexpected way."
                    .into()
            }));
        }
        let newrect = Rect::new(rect.r0, rect.c0, new_end, rect.c1);
        crate::edit::structure::range_too_large(&newrect)?;

        if self
            .model
            .merges(t.sheet)
            .iter()
            .any(|m| m.intersects(&newrect))
        {
            return Err(EditError::Compile(
                "Cannot complete operation: a table cannot overlap merged cells".into(),
            ));
        }
        let last = xlcalc_core::address::MAX_ROWS - 1;
        if t.totals
            && ((new_end > t.rect.r1 && new_end == last)
                || (new_end < t.rect.r1 && t.rect.r1 == last))
        {
            return Err(EditError::Compile(
                "Cannot resize a table down when total rows are showing, and a feature such as a PivotTable blocks it"
                    .into(),
            ));
        }
        if self
            .model
            .tables
            .iter()
            .enumerate()
            .any(|(i, o)| i != ti && o.sheet == t.sheet && o.rect.intersects(&newrect))
        {
            return Err(EditError::Compile(
                "cannot resize over cells inside and outside a table, or over several tables"
                    .into(),
            ));
        }
        if self
            .model
            .array_blocks(t.sheet)
            .iter()
            .any(|(_, b)| b.intersects(&newrect) && !t.rect.contains(b.r0, b.c0))
        {
            return Err(EditError::Compile(
                "multi-cell array formulas aren't allowed in tables".into(),
            ));
        }
        if newrect == t.rect {
            return Ok(RecalcReport::default());
        }
        self.resync_table_headers(ti);
        let t = self.model.tables[ti].clone();
        let snapshot = self.book().formula_snapshot();
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;

        let old_de = t.data_rows().1;
        let shrunk = data_end < old_de;
        if shrunk {
            let (d0, sheet) = (t.data_start(), t.sheet);

            let (rect_r0, keep_c0, keep_c1) =
                (t.rect.r0, t.rect.c0.max(rect.c0), t.rect.c1.min(rect.c1));
            let cut = move |host: CellAddr, sr: &SheetRef, cref: &CRef| {
                let tsheet = match sr {
                    SheetRef::Current | SheetRef::Own => host.sheet,
                    SheetRef::Sheet(id) => *id,
                    _ => return xlcalc_formula::edit_geom::RefEdit::Keep,
                };
                if tsheet != sheet || !matches!(cref, CRef::Area { .. }) {
                    return xlcalc_formula::edit_geom::RefEdit::Keep;
                }
                match xlcalc_formula::edit_geom::cref_rect(cref, host) {
                    Some(r)
                        if (r.r0 == d0 || r.r0 == rect_r0)
                            && r.r0 <= data_end
                            && r.r1 > data_end
                            && r.r1 == old_de
                            && keep_c0 <= r.c0
                            && r.c1 <= keep_c1 =>
                    {
                        xlcalc_formula::edit_geom::RefEdit::Set(
                            sr.clone(),
                            xlcalc_formula::edit_geom::encode_rect(
                                cref,
                                Rect::new(r.r0, r.c0, data_end, r.c1),
                                host,
                            ),
                        )
                    }
                    _ => xlcalc_formula::edit_geom::RefEdit::Keep,
                }
            };
            let ids: Vec<xlcalc_model::workbook::FormulaId> = self.model.formula_ids().collect();
            for fid in ids {
                let (host, formula) = {
                    let f = self.model.formula(fid);
                    (f.addr, f.formula.clone())
                };
                let mut changed = false;
                let root = xlcalc_formula::edit_geom::edit_refs(&formula.root, &mut |sr, cref| {
                    let e = cut(host, sr, cref);
                    changed |= !matches!(e, xlcalc_formula::edit_geom::RefEdit::Keep);
                    e
                });
                if changed {
                    let text = self.book().print_node(&root, host);
                    let mut f = self.model.formula_mut(fid);
                    f.formula = Arc::new(Formula {
                        root,
                        volatile: formula.volatile,
                        dynamic: formula.dynamic.clone(),
                        summary: Default::default(),
                    });
                    f.set_text(text);
                }
            }
            let defs: Vec<_> = self.model.names.iter().cloned().collect();
            for mut def in defs {
                let host = def.host();
                let mut changed = false;
                let root =
                    xlcalc_formula::edit_geom::edit_refs(&def.formula.root, &mut |sr, cref| {
                        let e = cut(host, sr, cref);
                        changed |= !matches!(e, xlcalc_formula::edit_geom::RefEdit::Keep);
                        e
                    });
                if changed {
                    def.refers_to = self.book().print_node(&root, host);
                    def.refresh_info();
                    def.formula = Arc::new(Formula {
                        root,
                        volatile: def.formula.volatile,
                        dynamic: def.formula.dynamic.clone(),
                        summary: Default::default(),
                    });
                    let key = xlcalc_core::text::name_key(&def.name);
                    self.model.names.insert(def);
                    calc::name_changed(&mut self.book_mut(), &key);
                }
            }
        }

        if shrunk {
            let d0 = t.data_start();
            for (idx, &is_calc) in t.calc.iter().enumerate() {
                if !is_calc {
                    continue;
                }
                let col = t.rect.c0 + idx as u32;
                if (d0..=data_end).any(|r| {
                    self.model
                        .formula_at(CellAddr::new(t.sheet, r, col))
                        .is_some()
                }) {
                    continue;
                }
                let order: Vec<u32> = (data_end + 1..=old_de).collect();
                let Some(r) = self.calc_source_row(&t, idx, &order) else {
                    continue;
                };
                let fid = self
                    .model
                    .formula_at(CellAddr::new(t.sheet, r, col))
                    .unwrap();

                let f = self.model.formula(fid).formula.clone();
                let name = t.columns[idx].to_lowercase();
                let snaps = &mut self.model.tables[ti].calc_snap;
                snaps.retain(|(n, _)| *n != name);
                snaps.push((name, f));
            }
        }

        let mut row_passes = if new_end != t.rect.r1 {
            1 + u32::from(t.totals)
        } else {
            0
        };
        let col_passes;
        if rect.c1 < t.rect.c1 {
            col_passes = self.resize_table_columns(ti, &t, rect, mode == CalcMode::Automatic);
            self.resize_table_rows(ti, &t, new_end);
        } else {
            self.resize_table_rows(ti, &t, new_end);

            if row_passes > 0 && (rect.c0 != t.rect.c0 || rect.c1 != t.rect.c1) {
                let held = std::mem::replace(&mut self.model.settings.mode, mode);
                let kept = self.model.tables[ti].rect;
                self.model.tables[ti].rect = Rect::new(t.rect.r0, t.rect.c0, new_end, t.rect.c1);
                calc::name_changed(
                    &mut self.book_mut(),
                    &xlcalc_model::workbook::tables::table_dep_key(&t.name),
                );
                calc::name_changed(&mut self.book_mut(), &t.name.to_uppercase());
                for _ in 0..row_passes {
                    self.notify_cell_change(t.sheet);
                }
                row_passes = 0;
                self.model.tables[ti].rect = kept;
                self.model.settings.mode = held;
            }
            col_passes = self.resize_table_columns(ti, &t, rect, mode == CalcMode::Automatic);
        }
        self.model.tables[ti].rect = newrect;
        self.model.settings.mode = mode;
        if !col_passes.is_empty() {
            self.dirty_for_column_step(t.sheet);
        }
        let name = self.model.tables[ti].name.clone();

        let early = row_passes > 0;
        let mut first = None;
        let mut quiet_vol = false;
        if early {
            if shrunk {
                let keep = (t.sheet, newrect);
                calc::name_changed_keeping_this_row(
                    &mut self.book_mut(),
                    &xlcalc_model::workbook::tables::table_dep_key(&name),
                    keep,
                );
                calc::name_changed_keeping_this_row(
                    &mut self.book_mut(),
                    &name.to_uppercase(),
                    keep,
                );
            } else {
                let spared = self.sbr_spared();
                calc::name_changed_sparing(
                    &mut self.book_mut(),
                    &xlcalc_model::workbook::tables::table_dep_key(&name),
                    &spared,
                );
                calc::name_changed_sparing(&mut self.book_mut(), &name.to_uppercase(), &spared);
            }
            if shrunk {
                self.calc.state.relink_scope = Some(dropped_rows_scope(&t, new_end, &snapshot));

                quiet_vol = self.calc.state.circular.is_empty()
                    && !(self.calc.state.volatile.is_empty()
                        && self.calc.state.host_volatile.is_empty());
                first = Some(if quiet_vol {
                    self.silently(|wb| wb.relink_and_recalc())
                } else {
                    self.relink_and_recalc()
                });
            } else {
                quiet_vol = self.calc.state.circular.is_empty()
                    && new_end <= t.rect.r1 + 1
                    && !(self.calc.state.volatile.is_empty()
                        && self.calc.state.host_volatile.is_empty());
                if quiet_vol {
                    self.silently(|wb| wb.notify_cell_change(t.sheet));
                } else {
                    self.notify_cell_change(t.sheet);
                }
            }
            row_passes -= 1;
        }
        for _ in 0..row_passes {
            self.notify_cell_change(t.sheet);
        }

        let columns_only = !early && !shrunk && !col_passes.is_empty();
        for (i, side) in col_passes.into_iter().enumerate() {
            if i > 0 {
                self.dirty_for_column_step(t.sheet);
            }
            if columns_only {
                calc::name_changed(
                    &mut self.book_mut(),
                    &xlcalc_model::workbook::tables::table_dep_key(&name),
                );
                calc::name_changed(&mut self.book_mut(), &name.to_uppercase());
            }
            for area in side.entered {
                self.note_changed_early(t.sheet, area);
            }
            self.recalc_point();
            if side.always {
                self.calc.notes.queue_after();
            }
        }
        if early {
            let quiet = quiet_vol
                && self.calc.state.dirty_list.is_empty()
                && self.calc.state.circular.is_empty();
            self.calc.state.skip_host_volatile = quiet;
            self.calc.state.skip_volatile = quiet;
            let last = self.recalc_point();
            self.calc.state.skip_host_volatile = false;
            self.calc.state.skip_volatile = false;
            return Ok(first.unwrap_or(last));
        }
        if shrunk {
            calc::name_changed(
                &mut self.book_mut(),
                &xlcalc_model::workbook::tables::table_dep_key(&name),
            );
            calc::name_changed(&mut self.book_mut(), &name.to_uppercase());
            self.calc.state.relink_scope = Some(dropped_rows_scope(&t, new_end, &snapshot));
            return Ok(self.relink_and_recalc());
        }
        if columns_only {
            return Ok(self.recalc_point());
        }
        Ok(self.table_changed(&name))
    }

    fn dirty_for_column_step(&mut self, sheet: SheetId) {
        let on_sheet: Vec<xlcalc_model::workbook::FormulaId> = self
            .model
            .formula_ids()
            .filter(|&f| self.model.formula(f).addr.sheet == sheet)
            .collect();
        for f in on_sheet {
            calc::mark_dirty(&mut self.book_mut(), f);
        }
    }
}
impl Workbook {
    fn formulas_with_area_end(
        &self,
        sheet: SheetId,
        r1: u32,
    ) -> Vec<xlcalc_model::workbook::FormulaId> {
        self.model
            .formula_ids()
            .filter(|&fid| {
                let f = self.model.formula(fid);
                let host = f.addr;
                let mut hit = false;
                xlcalc_formula::formula::walk(&f.formula.root, &mut |n| {
                    if let xlcalc_formula::formula::Node::Ref(sr, cref @ CRef::Area { .. }) = n {
                        let s = match sr {
                            SheetRef::Current | SheetRef::Own => host.sheet,
                            SheetRef::Sheet(id) => *id,
                            _ => return,
                        };
                        if s == sheet {
                            if let Some(r) = xlcalc_formula::edit_geom::cref_rect(cref, host) {
                                hit |= r.r1 == r1 && r.r0 < r1;
                            }
                        }
                    }
                });
                hit
            })
            .collect()
    }
}
impl Workbook {
    fn set_area_ends(
        &mut self,
        fids: &[xlcalc_model::workbook::FormulaId],
        sheet: SheetId,
        from: u32,
        to: u32,
    ) {
        for &fid in fids {
            let (host, formula) = {
                let f = self.model.formula(fid);
                (f.addr, f.formula.clone())
            };
            let mut changed = false;
            let root = xlcalc_formula::edit_geom::edit_refs(&formula.root, &mut |sr, cref| {
                let s = match sr {
                    SheetRef::Current | SheetRef::Own => host.sheet,
                    SheetRef::Sheet(id) => *id,
                    _ => return xlcalc_formula::edit_geom::RefEdit::Keep,
                };
                if s != sheet || !matches!(cref, CRef::Area { .. }) {
                    return xlcalc_formula::edit_geom::RefEdit::Keep;
                }
                match xlcalc_formula::edit_geom::cref_rect(cref, host) {
                    Some(r) if r.r1 >= from && r.r0 <= to => {
                        changed = true;
                        xlcalc_formula::edit_geom::RefEdit::Set(
                            sr.clone(),
                            xlcalc_formula::edit_geom::encode_rect(
                                cref,
                                Rect::new(r.r0, r.c0, to, r.c1),
                                host,
                            ),
                        )
                    }
                    _ => xlcalc_formula::edit_geom::RefEdit::Keep,
                }
            });
            if changed {
                let text = self.book().print_node(&root, host);
                let mut f = self.model.formula_mut(fid);
                f.formula = Arc::new(Formula {
                    root,
                    volatile: formula.volatile,
                    dynamic: formula.dynamic.clone(),
                    summary: Default::default(),
                });
                f.set_text(text);
            }
        }
    }
}
impl Workbook {
    fn resize_table_rows(&mut self, ti: usize, t: &Table, new_end: u32) {
        let tn = self.model.tables[ti].clone();
        let (oc0, kc1) = (tn.rect.c0, tn.rect.c1);
        let old_t = t.rect.r1;
        let mut rows_grew = None;
        let mut own_fmts: Vec<Option<Arc<str>>> = Vec::new();
        let mut sums: Vec<u32> = Vec::new();
        if t.totals && new_end != old_t {
            self.model.tables.remove(ti);
            let sheet = t.sheet;
            let tmp = xlcalc_core::address::MAX_ROWS - 1;
            let opts = self.edit_options.shift;
            let row_shift = |at: u32, count: u32, insert: bool| xlcalc_formula::edit_geom::Shift {
                sheet,
                axis: xlcalc_formula::edit_geom::Axis::Rows,
                at,
                count,
                insert,
                limit: Some((oc0, kc1)),
                cells: false,
                opts,
            };

            for c in oc0..=kc1 {
                let own = self
                    .model
                    .cellfmt
                    .fmt(CellAddr::new(sheet, old_t, c))
                    .cloned();
                own_fmts.push(own.filter(|f| !f.eq_ignore_ascii_case("general")));
                self.model
                    .store_format(CellAddr::new(sheet, old_t, c), "General");
            }
            if new_end > old_t {
                let d = new_end - old_t;
                let cut = Rect::new(old_t + 1 + d, oc0, old_t + 2 * d, kc1);
                let _ = self.shift(row_shift(old_t, d, true));
                let _ = self.move_range_for_resize(sheet, cut, CellAddr::new(sheet, old_t, oc0));
                let _ = self.shift(row_shift(old_t + 1 + d, d, false));
            } else {
                let ending = self.formulas_with_area_end(sheet, old_t);
                let _ = self.move_range_for_resize(
                    sheet,
                    Rect::new(old_t, oc0, old_t, kc1),
                    CellAddr::new(sheet, tmp, oc0),
                );
                let _ = self.shift(row_shift(old_t, 1, false));
                let _ = self.shift(row_shift(new_end, 1, true));
                let _ = self.move_range_for_resize(
                    sheet,
                    Rect::new(tmp, oc0, tmp, kc1),
                    CellAddr::new(sheet, new_end, oc0),
                );
                self.set_area_ends(&ending, sheet, tmp.saturating_sub(2), new_end);
            }

            for (i, c) in (oc0..=kc1).enumerate() {
                let a = CellAddr::new(sheet, new_end, c);
                let subtotal = self.model.formula_at(a).is_some_and(|f| {
                    let t = self.book().cell_text(f).to_ascii_uppercase();
                    let t = t.trim_start_matches('=');

                    t.starts_with("SUBTOTAL(")
                        && !t.starts_with("SUBTOTAL(102,")
                        && !t.starts_with("SUBTOTAL(103,")
                });
                self.model.store_format(a, "General");
                if subtotal {
                    sums.push(i as u32);
                }
            }
            self.model.tables.insert(ti, tn.clone());
            if new_end > old_t {
                rows_grew = Some((old_t, new_end - 1));
            }
        } else if !t.totals && new_end > old_t {
            rows_grew = Some((old_t + 1, new_end));
        }

        if let Some((_, last)) = rows_grew {
            let mut r = tn.rect;
            r.r1 = if t.totals { old_t - 1 } else { old_t };
            self.model.tables[ti].rect = r;
            self.model.tables[ti].totals = false;
            let mut grown = r;
            grown.r1 = last;
            self.grow_table(ti, grown, true, true, None);
            self.model.tables[ti].totals = t.totals;

            self.model.apply_col_dxf(ti, r.r1 + 1, last);
        }
        for i in sums {
            let c = oc0 + i;
            let f = own_fmts[i as usize].clone().or_else(|| {
                self.model
                    .cellfmt
                    .fmt(CellAddr::new(t.sheet, new_end - 1, c))
                    .cloned()
            });
            if let Some(f) = f {
                self.model
                    .store_format(CellAddr::new(t.sheet, new_end, c), &f);
            }
        }
        self.model.tables[ti].rect.r1 = new_end;
    }

    fn resize_table_columns(
        &mut self,
        ti: usize,
        t: &Table,
        rect: Rect,
        auto: bool,
    ) -> Vec<ColumnSide> {
        self.calc.notes.change_late = rect.c0 != t.rect.c0
            || rect.c1 != t.rect.c1
            || rect.r1 < t.rect.r1
            || (rect.r1 > t.rect.r1
                && (!self.calc.state.circular.is_empty() || rect.r1 > t.rect.r1 + 1));
        let (oc0, oc1) = (t.rect.c0, t.rect.c1);
        let mut columns: Vec<String> = Vec::new();
        let mut column_ids = Vec::new();
        let mut calc: Vec<bool> = Vec::new();
        let mut flags: Vec<u8> = Vec::new();
        for c in rect.c0..=rect.c1 {
            if c >= oc0 && c <= oc1 {
                let i = (c - oc0) as usize;
                columns.push(t.columns[i].clone());
                column_ids.push(t.column_ids[i]);
                calc.push(t.calc[i]);
                flags.push(t.flags.get(i).copied().unwrap_or(0));
            } else {
                columns.push(String::new());
                column_ids.push(self.model.fresh_column_id());
                calc.push(false);
                flags.push(0);
            }
        }

        let gone: Vec<String> = t
            .columns
            .iter()
            .enumerate()
            .filter(|(j, _)| {
                let c = oc0 + *j as u32;
                c < rect.c0 || c > rect.c1
            })
            .map(|(_, c)| c.clone())
            .collect();
        if !gone.is_empty() {
            self.rewrite_nodes(&mut |n, _| match n {
                Node::StructRef { table, spec, .. }
                    if xlcalc_core::text::eq_ordinal_ci(table, &t.name) =>
                {
                    let (a, b) = spec.cols.as_ref()?;
                    let dead = gone.iter().any(|g| {
                        xlcalc_core::text::eq_ordinal_ci(g, a)
                            || xlcalc_core::text::eq_ordinal_ci(g, b)
                    });
                    dead.then_some(Node::DeadRef(SheetRef::Current))
                }
                _ => None,
            });
        }
        if t.headers && auto && !self.model.settings.iteration {
            let hdr: Vec<CellAddr> = (rect.c0..=rect.c1)
                .filter(|&c| c < oc0 || c > oc1)
                .map(|c| CellAddr::new(t.sheet, t.rect.r0, c))
                .filter(|&a| self.model.formula_at(a).is_some())
                .collect();
            for &a in &hdr {
                let fid = self.model.formula_at(a).unwrap();
                self.unlink_formula(fid);
                self.link_formula(fid);
                calc::mark_dirty(&mut self.book_mut(), fid);
            }
            if !hdr.is_empty() {
                calc::recalc_only(&mut self.book_mut(), &hdr);
            }
        }

        let mut assigned: Vec<String> = Vec::new();
        let mut shown = self.model.tables[ti].clone();
        shown.rect.c0 = rect.c0;
        shown.rect.c1 = rect.c1;

        let mut entered: [Vec<Rect>; 2] = Default::default();
        for (i, c) in (rect.c0..=rect.c1).enumerate() {
            if columns[i].is_empty() {
                let (n, flag) = self.new_resized_column(&shown, c, &columns[..i], &t.columns);
                if t.headers && flag != 0 {
                    let header = crate::op::notice::cell(CellAddr::new(t.sheet, t.rect.r0, c));
                    entered[usize::from(c > oc1)].push(header);
                }
                assigned.push(n.clone());
                columns[i] = n;
                flags[i] = flag;
            }
        }
        let mut olds = t.columns.clone();
        let mut renamed = false;
        if !assigned.is_empty() {
            let key = |s: &str| {
                s.chars()
                    .map(xlcalc_core::text::fold_upper)
                    .collect::<String>()
            };
            for j in 0..olds.len() {
                let n = olds[j].clone();
                if !assigned.iter().any(|a| key(a) == key(&n)) {
                    continue;
                }
                let used = |x: &str, olds: &[String]| {
                    assigned.iter().chain(olds.iter()).any(|a| key(a) == key(x))
                };
                let mut k = 2;
                while used(&format!("{n}{k}"), &olds) {
                    k += 1;
                }
                let nn = format!("{n}{k}");
                olds[j] = nn.clone();
                let c = oc0 + j as u32;
                if t.headers {
                    self.write_header_text(CellAddr::new(t.sheet, t.rect.r0, c), &nn);
                    renamed = true;
                }
                for (n2, _) in self.model.tables[ti].calc_snap.iter_mut() {
                    if *n2 == n.to_lowercase() {
                        *n2 = nn.to_lowercase();
                    }
                }
                for (n2, _) in self.model.tables[ti].calc_key.iter_mut() {
                    if *n2 == n.to_lowercase() {
                        *n2 = nn.to_lowercase();
                    }
                }
                self.rename_table_column(ti, &n, &nn);
                if c >= rect.c0 && c <= rect.c1 {
                    columns[(c - rect.c0) as usize] = nn;
                }
            }
        }

        if t.headers {
            for j in 0..t.columns.len() {
                let c = oc0 + j as u32;
                if (c < rect.c0 || c > rect.c1) && self.model.tables[ti].drop_blanks_header(j) {
                    let a = CellAddr::new(t.sheet, t.rect.r0, c);
                    self.remove_cell(a);
                    calc::cell_changed(&mut self.book_mut(), a);
                }
            }
        }

        if t.totals {
            let row = self.model.tables[ti].rect.r1;
            for c in rect.c0..=rect.c1 {
                if c >= oc0 && c <= oc1 {
                    continue;
                }
                let a = CellAddr::new(t.sheet, row, c);
                if self.model.formula_at(a).is_none()
                    && matches!(self.book().value(a), Value::Number(_))
                {
                    let text = self.book().display_text(a);
                    if let Some(sh) = self.model.sheet_mut(t.sheet) {
                        sh.cells
                            .set(a.row, a.col, Entry::Const(Value::from(text.as_str())));
                    }
                    self.model.store_format(a, "General");
                    calc::cell_changed(&mut self.book_mut(), a);
                }
            }
        }
        let live: Vec<String> = columns.iter().map(|c| c.to_lowercase()).collect();
        let tb = &mut self.model.tables[ti];
        tb.rect.c0 = rect.c0;
        tb.rect.c1 = rect.c1;
        tb.columns = columns;
        tb.column_ids = column_ids;
        tb.calc = calc;
        tb.flags = flags;
        tb.calc_key.retain(|(k, _)| live.contains(k));
        tb.calc_snap.retain(|(k, _)| live.contains(k));
        for c in rect.c0..=rect.c1 {
            if c < oc0 || c > oc1 {
                self.model.init_col_dxf(ti, c);
            }
        }

        let side = |changed: bool, removes: bool, entered: Vec<Rect>| {
            changed.then_some(ColumnSide {
                always: removes || renamed || !entered.is_empty(),
                entered,
            })
        };
        let [left, right] = entered;
        [
            side(rect.c0 != oc0, rect.c0 > oc0, left),
            side(rect.c1 != oc1, rect.c1 < oc1, right),
        ]
        .into_iter()
        .flatten()
        .collect()
    }
}

pub fn dropped_rows_scope(
    t: &xlcalc_model::workbook::tables::Table,
    new_end: u32,
    snapshot: &xlcalc_calc::calc::Snapshot,
) -> xlcalc_calc::calc::DirtyScope {
    xlcalc_calc::calc::DirtyScope {
        rects: vec![(
            t.sheet,
            Rect::new(
                new_end + 1,
                t.rect.c0,
                t.rect.r1.max(new_end + 1),
                t.rect.c1,
            ),
        )],
        ..xlcalc_calc::calc::DirtyScope::new(t.sheet, snapshot.clone())
    }
}
