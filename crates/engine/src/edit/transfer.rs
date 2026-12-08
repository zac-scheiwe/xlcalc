use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::text;
use xlcalc_formula::formula;
use xlcalc_formula::formula::remap_sheet;
use xlcalc_formula::formula::{Formula, Node, SheetRef};
use xlcalc_model::workbook::sheetops::DEAD;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{EditError, Entry, NameDef, Sheet};
impl Workbook {
    pub fn import_sheet(
        &mut self,
        src: &Workbook,
        id: SheetId,
        src_book: &str,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        self.command(Command::CopySheet, |wb| {
            wb.import_sheet_run(src, id, src_book, before)
        })
    }
}
impl Workbook {
    fn import_sheet_run(
        &mut self,
        src: &Workbook,
        sid: SheetId,
        src_book: &str,
        before: Option<SheetId>,
    ) -> Result<SheetId, EditError> {
        let from = src.model.sheet(sid).ok_or(EditError::NoSuchSheet)?;
        let at = match before {
            Some(b) => self.model.sheet_position(b).ok_or(EditError::NoSuchSheet)?,
            None => self.model.sheets.len(),
        };
        let name = if self.model.sheet_by_name(&from.name).is_none() {
            from.name.clone()
        } else {
            self.model.copy_name(&from.name)?
        };
        let kind = from.kind;
        let new = SheetId(self.model.next_sheet);
        self.model.next_sheet += 1;
        if let Some(sel) = src.model.session.selection.get(&sid).cloned() {
            self.model.session.selection.insert(new, sel);
        }
        let stamps = self.model.stamps().clone();
        self.model.sheets.insert(
            at,
            Sheet {
                id: new,
                name,

                state: from.state,
                kind,
                cells: xlcalc_model::workbook::CellStore::new(stamps),
                spills: Default::default(),
                dirty: Default::default(),
            },
        );
        self.model.session.active = self.model.shown_sheet(new);

        let mut fresh_ids = (0..src.model.tables.iter().filter(|t| t.sheet == sid).count())
            .map(|_| self.model.fresh_table_id())
            .collect::<Vec<_>>()
            .into_iter();
        let this = &*self;
        let mut redirect = |sr: &SheetRef| match sr {
            SheetRef::Sheet(s) if *s == sid => Some(SheetRef::Sheet(new)),
            SheetRef::Sheet(s) if s.0 >= xlcalc_formula::formula::EXT_BASE => {
                let (link, sheet) = src.model.ext_sheet_info(*s)?;
                Some(SheetRef::Sheet(
                    this.model.external_sheet(&link.path, &sheet),
                ))
            }
            SheetRef::Sheet(s) => {
                let name = src.model.sheet(*s).map(|x| x.name.clone());
                Some(SheetRef::Sheet(
                    name.map_or(DEAD, |n| this.model.external_sheet(src_book, &n)),
                ))
            }
            SheetRef::Span(..) => Some(SheetRef::Sheet(DEAD)),
            _ => None,
        };

        let mut table_names: Vec<(String, String)> = Vec::new();
        let mut tables = Vec::new();
        for t in src.model.tables.iter().filter(|t| t.sheet == sid) {
            let nn = if self.model.table_by_name(&t.name).is_none() {
                t.name.clone()
            } else {
                self.model.copy_table_name(&t.name)
            };
            table_names.push((t.name.clone(), nn.clone()));
            let mut copy = t.clone();
            copy.id = fresh_ids.next().expect("an id for each table");
            copy.rename_in_snapshots(&t.name, &nn);
            copy.disp = self.model.unique_display_name(&nn, None);
            copy.name = nn;
            copy.sheet = new;
            tables.push(copy);
        }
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

        let entries: Vec<(u32, u32, Entry)> = match from.cells.bounds() {
            Some(b) => from
                .cells
                .iter_rect(Rect::new(b.r0, b.c0, b.r1, b.c1))
                .map(|(r, c, e)| (r, c, e.clone()))
                .collect(),
            None => Vec::new(),
        };
        let mut mapped = Vec::new();
        for (r, c, e) in entries {
            match e {
                Entry::Const(v) => mapped.push((r, c, Some(v), None)),
                Entry::Formula(fid) => {
                    let f = src.model.formula(fid);
                    let root = formula::map_node(&f.formula.root, &mut for_copy);
                    mapped.push((
                        r,
                        c,
                        None,
                        Some((root, f.formula.volatile, f.value.clone(), f.array)),
                    ));
                }
            }
        }

        let mut names = Vec::new();
        for d in src.model.names.iter().filter(|d| d.scope == Some(sid)) {
            names.push((d.clone(), formula::map_node(&d.formula.root, &mut for_copy)));
        }

        let key_of = |d: &NameDef| xlcalc_core::Text::from(d.name.to_uppercase());
        let local_keys: Vec<xlcalc_core::Text> = src
            .model
            .names
            .iter()
            .filter(|d| d.scope == Some(sid))
            .map(key_of)
            .collect();
        let mut wanted: Vec<xlcalc_core::Text> = Vec::new();
        let mut used: Vec<xlcalc_core::Text> = Vec::new();
        let note = |n: &Node, used: &mut Vec<xlcalc_core::Text>| match n {
            Node::Name {
                key, sheet: None, ..
            }
            | Node::NamedCall { key, .. }
                if !used.contains(key) =>
            {
                used.push(key.clone());
            }
            _ => {}
        };
        if let Some(b) = from.cells.bounds() {
            for (_, _, e) in from.cells.iter_rect(Rect::new(b.r0, b.c0, b.r1, b.c1)) {
                if let Entry::Formula(f) = e {
                    formula::walk(&src.model.formula(*f).formula.root, &mut |n| {
                        note(n, &mut used)
                    });
                }
            }
        }
        for d in src.model.names.iter().filter(|d| d.scope == Some(sid)) {
            formula::walk(&d.formula.root, &mut |n| note(n, &mut used));
        }
        loop {
            let mut grew = false;
            for d in src.model.names.iter().filter(|d| d.scope.is_none()) {
                let k = key_of(d);
                if wanted.contains(&k) || local_keys.contains(&k) {
                    continue;
                }
                let mut hit = used.contains(&k);
                formula::walk(&d.formula.root, &mut |n| match n {
                    Node::Ref(SheetRef::Sheet(x), _) | Node::DeadRef(SheetRef::Sheet(x)) => {
                        hit |= *x == sid;
                    }
                    Node::Name {
                        key, sheet: None, ..
                    } => hit |= wanted.contains(key),
                    _ => {}
                });
                if hit {
                    wanted.push(k);

                    formula::walk(&d.formula.root, &mut |n| note(n, &mut used));
                    grew = true;
                }
            }
            if !grew {
                break;
            }
        }
        let mut globals = Vec::new();
        for d in src.model.names.iter().filter(|d| d.scope.is_none()) {
            if wanted.contains(&key_of(d)) {
                let here = self.model.names.get(&key_of(d), None).is_some();
                let root = formula::map_node(&d.formula.root, &mut for_copy);
                let text = self.book().print_node(&root, CellAddr::new(new, 0, 0));
                globals.push((d.clone(), root, here, text));
            }
        }

        let own: Vec<xlcalc_core::Text> = local_keys
            .iter()
            .cloned()
            .chain(globals.iter().filter(|g| g.2).map(|g| key_of(&g.0)))
            .collect();
        for g in &mut globals {
            g.1 = formula::map_node(&g.1, &mut |n| match n {
                Node::Name {
                    key,
                    display,
                    sheet: None,
                } if own.contains(key) => Some(Node::Name {
                    key: key.clone(),
                    display: display.clone(),
                    sheet: Some(SheetRef::Sheet(new)),
                }),
                _ => None,
            });
        }
        let mut copied = Vec::new();
        for (r, c, v, f) in mapped {
            let addr = CellAddr::new(new, r, c);
            if let Some(v) = v {
                self.model
                    .sheet_mut(new)
                    .unwrap()
                    .cells
                    .set(r, c, Entry::Const(v));
            }
            if let Some((root, volatile, cached, array)) = f {
                let text = self.book().print_node(&root, addr);
                let nf = self.alloc_formula(
                    addr,
                    Arc::new(Formula {
                        root,
                        volatile,
                        dynamic: Default::default(),
                        summary: Default::default(),
                    }),
                    text.into(),
                );
                self.note_hidden_names(nf);
                self.model.formula_mut(nf).value = cached;
                self.calc.state.topo += 1;
                self.model.formula_mut(nf).array = array;
                self.model.arrays_seen |= array.is_some_and(|(r, c)| r > 1 || c > 1);
                self.model
                    .sheet_mut(new)
                    .unwrap()
                    .cells
                    .set(r, c, Entry::Formula(nf));
                copied.push(nf);
            }
        }
        for (d, root) in names {
            let host = CellAddr::new(new, 0, 0);
            self.note_hidden_in(&root, None);
            self.model.names.insert(NameDef {
                def_info: None,
                name: d.name.clone(),
                scope: Some(new),
                refers_to: self.book().print_node(&root, host),
                formula: Arc::new(Formula {
                    root,
                    volatile: d.formula.volatile,
                    dynamic: d.formula.dynamic.clone(),
                    summary: Default::default(),
                }),
            });
        }
        for (d, root, here, text) in globals {
            let scope = here.then_some(new);
            self.note_hidden_in(&root, None);
            self.model.names.insert(NameDef {
                def_info: None,
                name: d.name.clone(),
                scope,
                refers_to: text,
                formula: Arc::new(Formula {
                    root,
                    volatile: d.formula.volatile,
                    dynamic: d.formula.dynamic.clone(),
                    summary: Default::default(),
                }),
            });
        }
        self.model.names.rebind(new);
        self.model.tables_made += tables.len();
        self.model.tables.extend(tables);
        self.model
            .cellfmt
            .import_sheet(&src.model.cellfmt, sid, new);
        self.model.import_merges(&src.model, sid, new);
        if let Some(v) = src.model.views.get(&sid).cloned() {
            self.model.views.insert(new, v);
        }
        if let Some(d) = src.model.doc().sheet_doc(sid).cloned() {
            self.model.doc_mut().sheets.insert(new, d);
        }
        if let Some(mut c) = src.model.doc().cfv.get(&sid).cloned() {
            c.retired.clear();
            c.reindex();
            self.model.doc_mut().cfv.insert(new, c);
        }
        for (k, t) in src.model.apostrophe.iter().filter(|(k, _)| k.sheet == sid) {
            self.model
                .apostrophe
                .insert(CellAddr::new(new, k.row, k.col), t.clone());
        }
        xlcalc_calc::cse_eval::reserve_array_blocks(&mut self.model);
        let auto = self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic;
        self.silently(|wb| wb.relink_and_recalc());
        if auto {
            self.dirty_all(&copied);
        }
        self.recalc_point();
        Ok(new)
    }

    pub fn leave_sheet(&mut self, id: SheetId, to: SheetId) -> Result<RecalcReport, EditError> {
        self.delete_sheet_moved(id, to)
    }
}
