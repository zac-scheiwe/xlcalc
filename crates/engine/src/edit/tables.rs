use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::CellAddr;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_formula::formula::Formula;
use xlcalc_formula::tspec::{escape_column, Spec};
use xlcalc_model::workbook::tables::*;
use xlcalc_model::workbook::FormulaId;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{EditError, Entry};
impl Workbook {
    fn fill_memo_on(&self) -> bool {
        !self.edit_options.no_fill_memo && self.model.file_load
    }

    pub(crate) fn renamed_display_name(&self, name: &str, ti: usize) -> String {
        const MAX: usize = 256;
        let is_table = |s: &str| {
            let k = xlcalc_core::text::name_key(s);
            self.model
                .tables
                .iter()
                .any(|t| xlcalc_core::text::name_key(&t.disp) == k)
        };
        let base =
            xlcalc_parser::cch_legal_name_with(name, &is_table).unwrap_or_else(|| "_".to_string());
        if !self.model.display_name_taken(&base, Some(ti)) {
            return base;
        }
        let chars: Vec<char> = base.chars().collect();
        let numbered = chars
            .iter()
            .enumerate()
            .skip(1)
            .find(|(_, &c)| c == '_')
            .map(|(i, _)| i)
            .or_else(|| (chars.first() == Some(&'_')).then_some(0))
            .and_then(|i| {
                let tail: String = chars[i + 1..].iter().collect();
                let digits = !tail.is_empty() && tail.bytes().all(|b| b.is_ascii_digit());
                let n = tail.parse::<u32>().ok().filter(|_| digits)?;
                Some((chars[..=i].iter().collect::<String>(), n))
            });
        let (stem, from) = numbered.unwrap_or_else(|| {
            let kept: String = chars.iter().take(MAX - 12).collect();
            (format!("{kept}_"), 0)
        });
        (from.saturating_add(1)..=u32::MAX)
            .map(|n| format!("{stem}{n}"))
            .find(|c| !self.model.display_name_taken(c, Some(ti)))
            .unwrap_or(base)
    }
}
impl Workbook {
    pub(crate) fn header_text(&mut self, addr: CellAddr, v: &Value) -> String {
        if let Value::Number(n) = v {
            if self.model.cellfmt.fmt(addr).is_some() {
                if let Some(nf) = self.model.compiled_format(addr) {
                    if let Ok(r) =
                        nf.format_number(*n, &self.model.locale, self.model.settings.date_system)
                    {
                        return r.text;
                    }
                }
            }

            return xlcalc_numfmt::format_general_width(*n, xlcalc_numfmt::TEXT_GENERAL_WIDTH);
        }
        xlcalc_fnlib::coerce::to_text(v)
            .map(|s| s.to_string())
            .unwrap_or_else(|e| e.to_string())
    }

    pub fn add_table(
        &mut self,
        name: &str,
        sheet: SheetId,
        rect: Rect,
    ) -> Result<RecalcReport, EditError> {
        let r = self.command(Command::TableAdd, |wb| wb.add_table_run(name, sheet, rect));

        let (sr, sc) = self.book().sheet_sel(sheet);
        if r.is_ok() || sheet != self.model.session.active {
            self.model.view_notify_sel(sheet, sr, sc);
        }
        if sheet != self.model.session.active {
            self.model.view_leave_tables(sheet);
        }
        r
    }

    pub fn table_create_off_sheet(&mut self, sheet: SheetId) {
        if sheet != self.model.session.active {
            let (sr, sc) = self.book().sheet_sel(sheet);
            self.model.view_notify_sel(sheet, sr, sc);
            self.model.view_leave_tables(sheet);
        }
    }

    fn add_table_run(
        &mut self,
        name: &str,
        sheet: SheetId,
        rect: Rect,
    ) -> Result<RecalcReport, EditError> {
        crate::edit::structure::range_too_large(&rect)?;

        let mut rect = rect;
        loop {
            let grown = self
                .model
                .merges(sheet)
                .iter()
                .filter(|m| m.intersects(&rect))
                .fold(rect, |a, m| {
                    Rect::new(
                        a.r0.min(m.r0),
                        a.c0.min(m.c0),
                        a.r1.max(m.r1),
                        a.c1.max(m.c1),
                    )
                });
            if grown == rect {
                break;
            }
            rect = grown;
        }

        if self
            .model
            .array_blocks(sheet)
            .iter()
            .any(|(_, b)| b.intersects(&rect))
        {
            return Err(EditError::Compile(
                "multi-cell array formulas aren't allowed in tables".into(),
            ));
        }

        if self.model.merges(sheet).iter().any(|m| m.intersects(&rect)) {
            self.model
                .apply_style_with(sheet, rect, &|s: &xlcalc_core::style::Style| {
                    let mut n = s.clone();
                    if n.alignment.horizontal == xlcalc_core::style::HAlign::CenterAcrossSelection {
                        n.alignment.horizontal = xlcalc_core::style::HAlign::Center;
                    }
                    n
                });
        }
        self.model.unmerge_for_table(sheet, rect);
        if name.is_empty() || self.model.table_by_name(name).is_some() {
            return Err(EditError::BadName(name.to_string()));
        }
        if rect.rows() < 2
            || self
                .model
                .tables
                .iter()
                .any(|t| t.sheet == sheet && t.rect.intersects(&rect))
        {
            return Err(EditError::Compile(
                "tables need a header row and a data row, and cannot overlap".into(),
            ));
        }
        let mut columns: Vec<String> = Vec::new();

        let named: Vec<Option<String>> = (rect.c0..=rect.c1)
            .map(|c| {
                let a = CellAddr::new(sheet, rect.r0, c);

                let member = self
                    .model
                    .sheet(sheet)
                    .is_some_and(|sh| sh.cells.get(a.row, a.col).is_none())
                    && self.model.spill_anchor(a).is_some();

                let blocked = self.model.formula_at(a).is_some_and(|f| {
                    self.model
                        .formula(f)
                        .spill
                        .is_some_and(|r| r.rows() * r.cols() > 1)
                });
                match self.book().value(a) {
                    Value::Blank => None,
                    _ if member => None,
                    _ if blocked => Some("#SPILL!".to_string()),
                    v => Some(self.header_text(a, &v)),
                }
            })
            .collect();

        let key = |s: &str| {
            s.chars()
                .map(xlcalc_core::text::fold_upper)
                .collect::<String>()
        };
        let named_keys: std::collections::HashSet<String> =
            named.iter().flatten().map(|s| key(s)).collect();
        let mut seen: std::collections::HashSet<String> = std::collections::HashSet::new();

        let mut counter = 0u32;
        let mut flags: Vec<u8> = Vec::new();
        for (j, given) in named.iter().enumerate() {
            let mut n = match given {
                None => {
                    let cand = loop {
                        counter += 1;
                        let cand = format!("Column{counter}");
                        let k = key(&cand);
                        if !named_keys.contains(&k) && !seen.contains(&k) {
                            break cand;
                        }
                    };
                    flags.push(FLAG_BLANK);
                    cand
                }
                Some(s) => {
                    let text = matches!(
                        self.book()
                            .value(CellAddr::new(sheet, rect.r0, rect.c0 + j as u32)),
                        Value::Text(_)
                    );
                    flags.push(if text { 0 } else { FLAG_TEXT });
                    s.clone()
                }
            };
            if seen.contains(&key(&n)) {
                flags[j] |= FLAG_TEXT;
                loop {
                    counter = (counter + 1).max(2);
                    let cand = format!("{n}{counter}");
                    let k = key(&cand);
                    if !seen.contains(&k) && !named_keys.contains(&k) {
                        n = cand;
                        break;
                    }
                }
            }
            seen.insert(key(&n));
            columns.push(n);
        }

        for (i, name) in columns.iter().enumerate() {
            let a = CellAddr::new(sheet, rect.r0, rect.c0 + i as u32);
            let fid = self.model.formula_at(a);
            if fid.is_some() || !matches!(self.book().value(a), Value::Text(ref t) if **t == **name)
            {
                if fid.is_some() {
                    self.remove_cell(a);
                }
                if let Some(sh) = self.model.sheet_mut(sheet) {
                    sh.cells
                        .set(a.row, a.col, Entry::Const(Value::from(name.as_str())));
                }
                calc::cell_changed(&mut self.book_mut(), a);
            }
        }
        self.grow_cell_table_for_new_table(sheet, rect);
        self.model.tables_made += 1;
        let disp = self.model.unique_display_name(name, None);
        let id = self.model.fresh_table_id();
        let column_ids = (0..columns.len())
            .map(|_| self.model.fresh_column_id())
            .collect();
        self.model.tables.push(Table {
            id,
            name: name.to_string(),
            disp,
            sheet,
            rect,
            totals: false,
            calc: vec![false; columns.len()],
            calc_key: Vec::new(),
            calc_snap: Vec::new(),
            column_ids,
            columns,
            headers: true,
            tot_put: Vec::new(),
            flags,
            dxf: Vec::new(),
            tot_snap: None,
            tot_hidden: None,
            tot_fmts: None,
            show_filter: true,
            sort_state: false,
            list_sel: false,
            ins_rows: Vec::new(),
            emptied: false,
            fmt_snap: Vec::new(),
            hdr_fmt: None,
            style: Some("TableStyleMedium2".to_string()),
            stripes: [true, false, false, false],
            comment: String::new(),
            sbr_lists: None,
        });
        let ti = self.model.tables.len() - 1;
        let (ar, ac) = self.model.active_cell_of(sheet);
        self.model.tables[ti].list_sel =
            sheet == self.model.session.active && rect.contains(ar, ac);
        self.sbr_table_added(ti);
        self.widen_for_new_table(sheet, rect);
        let d_first = rect.r0 + 1;
        let snap: Vec<Option<Arc<str>>> = (rect.c0..=rect.c1)
            .map(|c| {
                self.model
                    .counted_row_format(sheet, c, d_first, rect.r1 + 1)
            })
            .collect();
        self.model.tables[ti].fmt_snap = snap;
        for c in rect.c0..=rect.c1 {
            self.model.init_col_dxf(ti, c);
        }
        self.infer_calc_columns(ti);
        self.create_filters_on_list(sheet, name, rect);

        let mut anchors: Vec<FormulaId> = Vec::new();
        if let Some(sh) = self.model.sheet(sheet) {
            sh.cells.for_each_in(rect, |_, _, e| {
                if let Entry::Formula(f) = e {
                    if self.model.formula(*f).spill.is_some_and(|s| !s.is_cell()) {
                        anchors.push(*f);
                    }
                }
            });
        }
        for f in anchors {
            calc::mark_dirty(&mut self.book_mut(), f);
        }

        calc::name_changed(&mut self.book_mut(), &table_dep_key(name));
        calc::name_changed(&mut self.book_mut(), &name.to_uppercase());
        if self.calc.state.dirty_list.is_empty() {
            self.calc.state.skip_host_volatile = true;
            let r = self.recalc_point();
            self.calc.state.skip_host_volatile = false;
            return Ok(r);
        }
        Ok(self.table_changed(name))
    }

    fn grow_cell_table_for_new_table(&mut self, sheet: SheetId, rect: Rect) {
        let n = rect.cols();
        let base = self.model.cellfmt.base().clone();
        let mut i = 0;
        while i + 1 < n {
            let a = CellAddr::new(sheet, rect.r0, rect.c0 + i);
            let default_xf = !self.book().has_apostrophe(a) && *self.model.cell_style(a) == *base;
            let linked = self
                .model
                .doc()
                .hyperlinks(sheet)
                .iter()
                .any(|h| h.rect.contains(a.row, a.col));
            if !default_xf && !linked {
                break;
            }
            i += 1;
        }
        if let Some(sh) = self.model.sheet_mut(sheet) {
            sh.cells.extend_sticky(rect);
            sh.cells.extend_sticky(Rect::new(rect.r0, i, rect.r0, i));
        }
    }

    fn infer_calc_columns(&mut self, ti: usize) {
        let (d0, d1) = self.model.tables[ti].data_rows();
        let (sheet, c0) = (self.model.tables[ti].sheet, self.model.tables[ti].rect.c0);
        let w0 = if d1 >= d0 + 4 { d1 - 4 } else { d0 };
        for idx in 0..self.model.tables[ti].columns.len() {
            let col = c0 + idx as u32;

            let key = |r: u32| -> Option<(bool, String)> {
                let f = self.model.formula_at(CellAddr::new(sheet, r, col))?;
                let fc = self.model.formula(f);
                if fc.array.is_some_and(|(h, w)| h * w > 1) {
                    return None;
                }
                Some((
                    fc.array.is_some(),
                    self.formula_key_of(&fc.formula).to_string(),
                ))
            };
            let Some(last) = key(d1) else {
                continue;
            };
            let exceptions = (w0..=d1)
                .filter(|&r| key(r).as_ref() != Some(&last))
                .count();
            if exceptions > 1 {
                continue;
            }
            if d1 != d0 {
                let Some(fid) = self.model.formula_at(CellAddr::new(sheet, d1, col)) else {
                    continue;
                };
                let mut off_sheet = false;
                let mut row_off = |rc: &xlcalc_formula::formula::Rc| {
                    if !rc.abs {
                        let row = d0 as i64 + rc.v as i64;
                        off_sheet |= !(0..xlcalc_core::address::MAX_ROWS as i64).contains(&row);
                    }
                };
                xlcalc_formula::edit_geom::map_refs(
                    &self.model.formula(fid).formula.root,
                    &mut |_, c| {
                        use xlcalc_formula::formula::CRef;
                        match c {
                            CRef::Cell { row, .. } => row_off(row),
                            CRef::Area { r0, r1, .. } | CRef::Rows { r0, r1 } => {
                                row_off(r0);
                                row_off(r1);
                            }
                            CRef::Cols { .. } => {}
                        }
                        None
                    },
                );
                if off_sheet {
                    continue;
                }
            }
            let name = self.model.tables[ti].columns[idx].to_lowercase();
            let t = &mut self.model.tables[ti];
            t.calc[idx] = true;
            t.calc_key.retain(|(n, _)| *n != name);
            t.calc_key.push((name, last.1));
        }
    }
}
impl Workbook {
    pub(crate) fn paste_ends_calc(&mut self, sheet: SheetId, dest: Rect) {
        if self.op_on(xlcalc_calc::workbook::Op::NoAutoExpand) {
            return;
        }
        for ti in 0..self.model.tables.len() {
            let t = &self.model.tables[ti];
            if t.sheet != sheet || !t.calc.iter().any(|&c| c) {
                continue;
            }
            let (d0, d1) = t.data_rows();
            if dest.r0 > d0 || dest.r1 < d1 {
                continue;
            }
            for idx in 0..t.calc.len() {
                let col = self.model.tables[ti].rect.c0 + idx as u32;
                if !self.model.tables[ti].calc[idx] || col < dest.c0 || col > dest.c1 {
                    continue;
                }
                let all_const = (d0..=d1).all(|r| {
                    matches!(
                        self.model.sheet(sheet).and_then(|s| s.cells.get(r, col)),
                        Some(Entry::Const(v)) if !matches!(v, Value::Blank)
                    )
                });
                if all_const {
                    let name = self.model.tables[ti].columns[idx].to_lowercase();
                    let t = &mut self.model.tables[ti];
                    t.calc[idx] = false;
                    t.calc_key.retain(|(n, _)| *n != name);
                    t.calc_snap.retain(|(n, _)| *n != name);
                }
            }
        }
    }

    pub(crate) fn paste_copies_table(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dest: Rect,
    ) {
        let Some(ti) = self.model.tables.iter().position(|t| {
            t.sheet == src_sheet
                && t.headers
                && src.r0 <= t.rect.r0
                && t.rect.r1 <= src.r1
                && src.c0 <= t.rect.c0
                && t.rect.c1 <= src.c1
        }) else {
            return;
        };
        if (dest.rows(), dest.cols()) != (src.rows(), src.cols()) {
            return;
        }
        let tr = self.model.tables[ti].rect;
        let (dr, dc) = (
            dest.r0 as i64 - src.r0 as i64,
            dest.c0 as i64 - src.c0 as i64,
        );
        let dest = Rect::new(
            (tr.r0 as i64 + dr) as u32,
            (tr.c0 as i64 + dc) as u32,
            (tr.r1 as i64 + dr) as u32,
            (tr.c1 as i64 + dc) as u32,
        );
        if self
            .model
            .tables
            .iter()
            .any(|t| t.sheet == dst_sheet && t.rect.intersects(&dest))
        {
            return;
        }
        let old_name = self.model.tables[ti].name.clone();
        let name = self.model.copy_table_name(&old_name);
        let mut copy = self.model.tables[ti].clone();
        copy.id = self.model.fresh_table_id();
        copy.disp = self.model.unique_display_name(&name, None);
        copy.name = name.clone();
        copy.sheet = dst_sheet;
        copy.rect = dest;
        copy.rename_in_snapshots(&old_name, &name);
        self.model.tables_made += 1;
        self.model.tables.push(copy);
        let nti = self.model.tables.len() - 1;

        let ids: Vec<FormulaId> = self
            .model
            .sheet(dst_sheet)
            .map(|sh| {
                sh.cells
                    .iter_rect(dest)
                    .filter_map(|(r, c, _)| self.model.formula_at(CellAddr::new(dst_sheet, r, c)))
                    .collect()
            })
            .unwrap_or_default();
        for fid in ids {
            let (addr, f) = {
                let x = self.model.formula(fid);
                (x.addr, x.formula.clone())
            };
            let mut hit = false;
            let root = xlcalc_formula::formula::map_node(&f.root, &mut |n| match n {
                xlcalc_formula::formula::Node::StructRef {
                    table,
                    implicit,
                    spec,
                } if xlcalc_core::text::eq_ordinal_ci(table, &old_name) => {
                    hit = true;
                    Some(xlcalc_formula::formula::Node::StructRef {
                        table: name.as_str().into(),
                        implicit: *implicit,
                        spec: spec.clone(),
                    })
                }
                _ => None,
            });
            if hit {
                let text = self.book().print_node(&root, addr);
                let nf = Arc::new(Formula {
                    root,
                    volatile: f.volatile,
                    dynamic: f.dynamic.clone(),
                    summary: Default::default(),
                });
                self.set_compiled_formula(addr, nf, text);
            }
        }
        let _ = nti;
        let _ = self.table_changed(&name);
    }

    pub fn restore_table_totals(&mut self, name: &str, rect: xlcalc_core::address::Rect) {
        self.command(Command::Table, |wb| {
            wb.model.restore_table_totals_run(name, rect)
        })
    }
}
impl Workbook {
    pub fn set_table_totals<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        show: bool,
    ) -> Result<RecalcReport, EditError> {
        let key = key.into();
        self.command(Command::Table, |wb| wb.set_table_totals_run(key, show))
    }

    fn set_table_totals_run(
        &mut self,
        key: TableKey<'_>,
        show: bool,
    ) -> Result<RecalcReport, EditError> {
        let i = self.model.table_index(key).ok_or(EditError::NoSuchSheet)?;
        let t = self.model.tables[i].clone();
        if t.totals == show {
            return Ok(RecalcReport::default());
        }

        if !show
            && self.book().plain_refs_touch(
                t.sheet,
                Rect::new(t.rect.r1, t.rect.c0, t.rect.r1, t.rect.c1),
            )
        {
            return Ok(RecalcReport::default());
        }

        let row = if show { t.rect.r1 + 1 } else { t.rect.r1 };
        let band = xlcalc_formula::edit_geom::Shift {
            sheet: t.sheet,
            axis: xlcalc_formula::edit_geom::Axis::Rows,
            at: row,
            count: 1,
            insert: show,
            limit: Some((t.rect.c0, t.rect.c1)),
            cells: false,
            opts: self.edit_options.shift,
        };
        self.model.guard_arrays_shift(&band)?;

        if show
            && self.model.merges(t.sheet).iter().any(|m| {
                m.r0 <= row
                    && row <= m.r1
                    && (m.c0 < t.rect.c0 || m.c1 > t.rect.c1)
                    && m.c0 <= t.rect.c1
                    && m.c1 >= t.rect.c0
            })
        {
            return Err(EditError::Compile(
                "Cannot complete operation: A table cannot overlap with a PivotTable report, query results, a table, merged cells, or an XML mapping."
                    .into(),
            ));
        }
        let mode = self.model.settings.mode;
        self.model.settings.mode = xlcalc_model::workbook::CalcMode::Manual;

        let opts = self.edit_options.shift;
        let shift = |wb: &mut Workbook, at: u32, insert: bool| {
            let s = xlcalc_formula::edit_geom::Shift {
                sheet: t.sheet,
                axis: xlcalc_formula::edit_geom::Axis::Rows,
                at,
                count: 1,
                insert,
                limit: Some((t.rect.c0, t.rect.c1)),
                cells: false,
                opts,
            };
            if !wb.model.merge_cut_sideways(&s) {
                let _ = wb.shift(s);
            } else if !insert {
                for c in t.rect.c0..=t.rect.c1 {
                    wb.clear(CellAddr::new(t.sheet, at, c));
                }
            }
        };
        if show {
            let row = t.rect.r1 + 1;
            shift(self, row, true);

            self.note_changed(t.sheet, &[Rect::new(row, t.rect.c0, row, t.rect.c1)]);

            for c in t.rect.c0..=t.rect.c1 {
                self.model
                    .store_format(CellAddr::new(t.sheet, row, c), "General");
            }
            self.model.tables[i].rect.r1 = row;
            self.model.tables[i].totals = true;
            self.model
                .extend_row_formats(t.sheet, self.model.tables[i].rect);
            let hidden = self.model.tables[i].tot_hidden.take();
            let fmts = self.model.tables[i].tot_fmts.take();
            let def = |j: usize| -> Option<String> {
                let h = hidden.as_ref()?;
                let k = Table::auto_key(&t.columns[j]);
                h.iter().find(|(n, _)| *n == k).and_then(|(_, x)| x.clone())
            };
            for c in t.rect.c0..=t.rect.c1 {
                let a = CellAddr::new(t.sheet, row, c);

                let sub = match &hidden {
                    Some(_) => {
                        def((c - t.rect.c0) as usize).is_some_and(|x| x.starts_with('\u{1}'))
                    }
                    None => c == t.rect.c1,
                };
                if !sub || self.date_or_text_format(a, true) {
                    self.model.store_format(a, "General");
                }
                let k = Table::auto_key(&t.columns[(c - t.rect.c0) as usize]);
                if let Some(Some(f)) = fmts
                    .as_ref()
                    .and_then(|v| v.iter().find(|(n, _)| *n == k).map(|(_, f)| f.clone()))
                {
                    self.model.store_format(a, &f);
                }
            }

            let outer = self.calc.state.defer_entry;
            self.calc.state.defer_entry = mode == xlcalc_model::workbook::CalcMode::Automatic;
            if hidden.is_some() {
                let entered = self.creating_formulas(|wb| {
                    (0..t.columns.len()).try_for_each(|j| {
                        let a = CellAddr::new(t.sheet, row, t.rect.c0 + j as u32);
                        wb.write_totals_cell(a, &t.columns[j], def(j).as_deref())
                    })
                });
                self.calc.state.defer_entry = outer;
                entered?;
                self.note_totals_entries(t.sheet, row, t.rect);
                self.model.settings.mode = mode;
                self.redirty_totals_row(i, mode);
                return Ok(self.table_changed(&t.name));
            }
            let entered = self.creating_formulas(|wb| wb.enter_default_totals(i, &t, row));
            self.calc.state.defer_entry = outer;
            entered?;
            self.note_totals_entries(t.sheet, row, t.rect);
        } else {
            let row = t.rect.r1;

            let snap = match self.model.tables[i].tot_snap.take() {
                Some(s) => s,
                None => (0..t.columns.len())
                    .map(|j| {
                        let a = CellAddr::new(t.sheet, row, t.rect.c0 + j as u32);
                        let txt = self.book().formula_text(a).or(match self.book().value(a) {
                            Value::Blank => None,
                            v => Some(self.header_text(a, &v)),
                        });
                        (Table::auto_key(&t.columns[j]), txt)
                    })
                    .collect(),
            };
            let own = |j: usize, x: &str| -> Option<String> {
                let rest = x.strip_prefix("=SUBTOTAL(")?;
                let (code, tail) = rest.split_once(',')?;
                code.parse::<u32>().ok()?;
                (tail == format!("[{}])", escape_column(&t.columns[j])))
                    .then(|| format!("\u{1}{code}"))
            };
            let snap = snap
                .into_iter()
                .map(|(k, x)| {
                    let j = t.columns.iter().position(|c| Table::auto_key(c) == k);
                    let x = x.map(|x| j.and_then(|j| own(j, &x)).unwrap_or(x));
                    (k, x)
                })
                .collect();
            self.model.tables[i].tot_hidden = Some(snap);
            let fmts = (0..t.columns.len())
                .map(|j| {
                    let a = CellAddr::new(t.sheet, row, t.rect.c0 + j as u32);
                    let f = self.model.cellfmt.fmt(a).cloned();
                    (
                        Table::auto_key(&t.columns[j]),
                        f.filter(|f| !f.eq_ignore_ascii_case("general")),
                    )
                })
                .collect();
            self.model.tables[i].tot_fmts = Some(fmts);
            self.model.tables[i].rect.r1 = row - 1;
            self.model.tables[i].totals = false;
            shift(self, row, false);

            self.note_changed(t.sheet, &[Rect::new(row, t.rect.c0, row, t.rect.c1)]);
        }
        self.model.settings.mode = mode;
        if show {
            self.redirty_totals_row(i, mode);
        }
        Ok(self.table_changed(&t.name))
    }

    fn note_totals_entries(&mut self, sheet: SheetId, row: u32, rect: Rect) {
        for c in rect.c0..=rect.c1 {
            let a = CellAddr::new(sheet, row, c);
            if c == rect.c0
                || self.model.formula_at(a).is_some()
                || !matches!(self.book().value(a), Value::Blank)
            {
                self.note_changed(sheet, &[Rect::new(row, c, row, c)]);
            }
        }
    }

    fn enter_default_totals(&mut self, i: usize, t: &Table, row: u32) -> Result<(), EditError> {
        let first = CellAddr::new(t.sheet, row, t.rect.c0);
        let last = CellAddr::new(t.sheet, row, t.rect.c1);
        self.set_value(first, Value::from("Total"));
        let (d0, d1) = t.data_rows();

        let kinds: Vec<Value> = (d0..=d1)
            .map(|r| self.book().value(CellAddr::new(t.sheet, r, t.rect.c1)))
            .filter(|v| !matches!(v, Value::Blank))
            .collect();

        let mut dated = false;
        for r in d0..=d1 {
            dated |= self.date_or_text_format(CellAddr::new(t.sheet, r, t.rect.c1), false);
        }
        let numeric =
            !dated && !kinds.is_empty() && kinds.iter().all(|v| matches!(v, Value::Number(_)));
        let code = if numeric { 109 } else { 103 };
        let col = escape_column(t.columns.last().unwrap());
        self.set_formula(last, &format!("=SUBTOTAL({code},[{col}])"))?;

        if code == 102 || code == 103 {
            self.model.store_format(last, "General");
        }

        let put = std::mem::take(&mut self.model.tables[i].tot_put);
        for (j, name) in t.columns.iter().enumerate() {
            let Some((_, x)) = put.iter().find(|(k, _)| *k == Table::auto_key(name)) else {
                continue;
            };
            let a = CellAddr::new(t.sheet, row, t.rect.c0 + j as u32);
            self.write_totals_cell(a, name, x.as_deref())?;
        }
        Ok(())
    }
}
impl Workbook {
    fn write_totals_cell(
        &mut self,
        a: CellAddr,
        column: &str,
        entry: Option<&str>,
    ) -> Result<(), EditError> {
        match entry {
            Some(x) if x.starts_with('\u{1}') => {
                let col = escape_column(column);
                self.set_formula(a, &format!("=SUBTOTAL({},[{col}])", &x[1..]))?;
            }
            Some(x) if x.starts_with('=') => {
                let _ = self.set_formula(a, x);
            }
            Some(x) => {
                self.set_value(a, Value::from(x));
            }
            None => {
                self.clear(a);
            }
        }
        Ok(())
    }
}
impl Workbook {
    pub fn set_table_totals_calc<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        j: usize,
        code: i32,
    ) -> Result<(), EditError> {
        let key = key.into();
        self.command(Command::Table, |wb| {
            wb.set_table_totals_calc_run(key, j, code)
        })
    }

    fn set_table_totals_calc_run(
        &mut self,
        key: TableKey<'_>,
        j: usize,
        code: i32,
    ) -> Result<(), EditError> {
        let ti = self.model.table_index(key).ok_or(EditError::NoSuchSheet)?;
        let t = self.model.tables[ti].clone();
        let Some(name) = t.columns.get(j) else {
            return Ok(());
        };
        let entry = match code {
            0 => None,
            1..=8 => Some(format!("\u{1}{}", TOTALS_CODES[code as usize - 1])),
            _ => return Ok(()),
        };
        if t.totals {
            let a = CellAddr::new(t.sheet, t.rect.r1, t.rect.c0 + j as u32);
            let held = self
                .book()
                .formula_text(a)
                .or_else(|| match self.book().value(a) {
                    Value::Blank => None,
                    v => Some(self.header_text(a, &v)),
                });

            let same = match &entry {
                Some(x) => {
                    let col = escape_column(name);
                    let f = format!("=SUBTOTAL({},[{col}])", &x[1..]);
                    held.is_some_and(|h| h.eq_ignore_ascii_case(&f))
                }
                None => j > 0 && held.is_none(),
            };
            if !same {
                self.recalc_if_dirtied(|wb| wb.write_totals_cell(a, name, entry.as_deref()))?;
                self.note_changed(t.sheet, &[Rect::new(a.row, a.col, a.row, a.col)]);
            }
            return Ok(());
        }
        let k = Table::auto_key(name);
        let tab = &mut self.model.tables[ti];
        let list = tab.tot_hidden.as_mut().unwrap_or(&mut tab.tot_put);
        list.retain(|(n, _)| *n != k);
        list.push((k, entry));
        Ok(())
    }

    fn redirty_totals_row(&mut self, ti: usize, mode: xlcalc_model::workbook::CalcMode) {
        if mode == xlcalc_model::workbook::CalcMode::Manual {
            return;
        }
        let t = &self.model.tables[ti];
        let (sheet, row, c0, c1) = (t.sheet, t.rect.r1, t.rect.c0, t.rect.c1);
        for c in c0..=c1 {
            if let Some(fid) = self.model.formula_at(CellAddr::new(sheet, row, c)) {
                self.model.formula_mut(fid).value = Value::Number(0.0);
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }
}
impl Workbook {
    fn fill_memo_hit(&self, addr: CellAddr, d0: u32, d1: u32) -> bool {
        if !self.fill_memo_on() {
            return false;
        }
        let Some(m) = self
            .model
            .fill_memo
            .iter()
            .find(|m| m.sheet == addr.sheet && m.col == addr.col)
        else {
            return false;
        };
        let Some(sh) = self.model.sheet(addr.sheet) else {
            return false;
        };
        m.d0 == d0
            && m.d1 == d1
            && sh.cells.only_row_written_since(addr.col, m.stamp, addr.row)
            && self
                .model
                .formula_at(addr)
                .is_some_and(|f| *self.formula_key(f) == *m.key)
    }

    pub(crate) fn table_calc_fill(&mut self, addr: CellAddr) -> bool {
        if self.op_on(xlcalc_calc::workbook::Op::RangeEntry) || !self.model.doc().auto_fill_lists {
            return false;
        }
        let Some(ti) = self.model.tables.iter().position(|t| {
            let (d0, d1) = t.data_rows();
            t.sheet == addr.sheet
                && (d0..=d1).contains(&addr.row)
                && (t.rect.c0..=t.rect.c1).contains(&addr.col)
                && !(t.totals && addr.row == t.rect.r1)
        }) else {
            return false;
        };
        let t = &self.model.tables[ti];
        let (d0, d1) = t.data_rows();
        let idx = (addr.col - t.rect.c0) as usize;
        let calc = t.calc.get(idx).copied().unwrap_or(false);
        let uniform = calc && self.fill_memo_hit(addr, d0, d1);
        if uniform {
            self.edit_stats.fill_memo_hits += 1;
        }
        let sheet = addr.sheet;

        let other = |r: u32| match self
            .model
            .sheet(sheet)
            .and_then(|s| s.cells.get(r, addr.col))
        {
            None => None,
            Some(Entry::Const(_)) => Some(false),
            Some(_) => Some(true),
        };
        let ok = if uniform {
            true
        } else if calc {
            let mut first: Option<Arc<str>> = None;
            let mut agree = true;
            for r in (d0..=d1).filter(|&r| r != addr.row) {
                if other(r) == Some(false) {
                    agree = false;
                    break;
                }
                if let Some(f) = self.model.formula_at(CellAddr::new(sheet, r, addr.col)) {
                    let k = self.formula_key(f);
                    match &first {
                        None => first = Some(k),
                        Some(k0) if **k0 != *k => {
                            agree = false;
                            break;
                        }
                        _ => {}
                    }
                }
            }
            agree
        } else {
            (d0..=d1)
                .filter(|&r| r != addr.row)
                .all(|r| other(r).is_none())
        };
        if !ok {
            return false;
        }
        self.calc_fill_column_in(ti, addr, uniform)
    }

    pub fn calc_fill_column(&mut self, ti: usize, addr: CellAddr) -> bool {
        self.calc_fill_column_in(ti, addr, false)
    }

    fn calc_fill_column_in(&mut self, ti: usize, addr: CellAddr, uniform: bool) -> bool {
        let (d0, d1) = self.model.tables[ti].data_rows();
        let idx = (addr.col - self.model.tables[ti].rect.c0) as usize;

        if let Some(fid) = self.model.formula_at(addr) {
            if !self.model.fill_fits(fid, addr.sheet, addr.col, d0..=d1) {
                return false;
            }
        }
        if self.model.tables[ti].calc.len() <= idx {
            let n = self.model.tables[ti].columns.len();
            self.model.tables[ti].calc.resize(n, false);
        }
        self.model.tables[ti].calc[idx] = true;
        if let Some(fid) = self.model.formula_at(addr) {
            let key = self.formula_key(fid).to_string();
            let name = self.model.tables[ti].columns[idx].to_lowercase();
            let keys = &mut self.model.tables[ti].calc_key;
            keys.retain(|(n, _)| *n != name);
            keys.push((name.clone(), key));

            let f = self.model.formula(fid).formula.clone();
            let mut has_ref = false;
            xlcalc_formula::edit_geom::map_refs(&f.root, &mut |_, _| {
                has_ref = true;
                None
            });
            let snaps = &mut self.model.tables[ti].calc_snap;
            snaps.retain(|(n, _)| *n != name);
            if !has_ref {
                snaps.push((name, f));
            }
        }
        let src = Rect::new(addr.row, addr.col, addr.row, addr.col);
        let mode = self.model.settings.mode;
        self.model.settings.mode = xlcalc_model::workbook::CalcMode::Manual;
        let src_fmt: Arc<str> = Arc::from(self.model.number_format(addr));
        let src_general = src_fmt.eq_ignore_ascii_case("general");
        let mut filled: Vec<CellAddr> = Vec::new();
        let src_key = self.model.formula_at(addr).map(|f| self.formula_key(f));
        let mut skipped = false;
        let mut copied = false;
        for r in d0..=d1 {
            if r != addr.row && uniform {
                if let Some(fid) = self
                    .model
                    .formula_at(CellAddr::new(addr.sheet, r, addr.col))
                {
                    self.chain_to_top(fid);
                }
                skipped = true;
                continue;
            }
            if r != addr.row {
                let here = self
                    .model
                    .formula_at(CellAddr::new(addr.sheet, r, addr.col));
                if let (Some(sk), Some(fid)) = (&src_key, here) {
                    if self.formula_key(fid) == *sk {
                        self.chain_to_top(fid);
                        skipped = true;
                        continue;
                    }
                }

                let to = CellAddr::new(addr.sheet, r, addr.col);
                let cur: Arc<str> = Arc::from(self.model.number_format(to));
                let own = self.model.own_format(to);
                let _ = self.copy_range(addr.sheet, src, to);
                copied = true;
                filled.push(to);

                if let Some(fid) = self.model.formula_at(to) {
                    self.model.formula_mut(fid).value = Value::Number(0.0);
                }
                self.model.restore_own_format(to, own);
                if cur.eq_ignore_ascii_case("general") {
                    self.model.store_format(to, &src_fmt);
                } else if src_general && self.should_install_format(&cur, "General") {
                    self.model.store_format(to, "General");
                }
            } else {
                if let Some(fid) = self.model.formula_at(addr) {
                    self.chain_to_top(fid);
                }
                filled.push(addr);
            }
        }
        self.model.settings.mode = mode;
        if self.fill_memo_on() {
            self.model
                .fill_memo
                .retain(|m| !(m.sheet == addr.sheet && m.col == addr.col));
            if let (false, Some(key), Some(sh)) = (copied, &src_key, self.model.sheet(addr.sheet)) {
                let stamp = sh.cells.column_stamp(addr.col);
                let m = FillMemo {
                    sheet: addr.sheet,
                    col: addr.col,
                    d0,
                    d1,
                    stamp,
                    key: key.clone(),
                };
                if self.model.fill_memo.len() >= 64 {
                    self.model.fill_memo.remove(0);
                }
                self.model.fill_memo.push(m);
            }
        }
        self.sbr_fill(addr.sheet, addr.col, d0..=d1, !skipped);
        if mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.recalc_applied();
        } else if filled.len() > 1 {
            if let Some(fid) = self.model.formula_at(addr) {
                let mut f = self.model.formula_mut(fid);
                f.value = Value::Number(0.0);
                f.hot().dirty = true;
                drop(f);
                if self.calc.state.walk.tracking() {
                    self.calc.state.walk.dirtied.push(fid);
                }
            }
            calc::recalc_only(&mut self.book_mut(), &filled);
        }
        true
    }
}
impl Workbook {
    #[cfg(test)]
    pub(crate) fn fill_fits_ref(
        &self,
        fid: xlcalc_model::workbook::FormulaId,
        sheet: SheetId,
        col: u32,
        rows: std::ops::RangeInclusive<u32>,
    ) -> bool {
        let root = &self.model.formula(fid).formula.root;
        rows.into_iter().all(|r| {
            let to = CellAddr::new(sheet, r, col);
            let mut ok = true;
            xlcalc_formula::edit_geom::map_refs(root, &mut |_, cref| {
                if xlcalc_formula::formula_print::cref_text(cref, to).is_none() {
                    ok = false;
                }
                None
            });
            ok
        })
    }

    pub(crate) fn table_fill_new_rows(
        &mut self,
        ti: usize,
        rows: (u32, u32),
        sources: &[(u32, FormulaId, Arc<Formula>)],
        typed: bool,
    ) {
        let mut filled: Vec<CellAddr> = Vec::new();
        let t = self.model.tables[ti].clone();

        let mut fill = |wb: &mut Workbook| {
            for (idx, &is_calc) in t.calc.iter().enumerate() {
                if is_calc {
                    wb.table_fill_new_rows_col(&t, idx, rows, sources, typed, &mut filled);
                }
            }
        };
        self.creating_formulas(&mut fill);
        if self.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic
            && !filled.is_empty()
        {
            if typed {
                calc::recalc_only(&mut self.book_mut(), &filled);
            } else {
                for &a in &filled {
                    if let Some(fid) = self.model.formula_at(a) {
                        self.model.formula_mut(fid).value = Value::Number(0.0);
                    }
                }
            }
        }
    }

    fn table_fill_new_rows_col(
        &mut self,
        t: &Table,
        idx: usize,
        rows: (u32, u32),
        sources: &[(u32, FormulaId, Arc<Formula>)],
        typed: bool,
        filled: &mut Vec<CellAddr>,
    ) {
        let (d0, d1) = t.data_rows();
        let col = t.rect.c0 + idx as u32;
        let sheet = t.sheet;
        let snap = sources.iter().find(|s| s.0 == col).cloned();
        let found = match snap {
            Some((_, fid, arc)) => Some((self.model.formula(fid).addr.row, Some((fid, arc)))),
            None => {
                let order: Vec<u32> = (d0..rows.0).rev().chain(rows.1 + 1..=d1).collect();
                self.calc_source_row(t, idx, &order).map(|r| (r, None))
            }
        };
        let Some((sr, swap)) = found else {
            if let Some(snap) = self.model.calc_snapshot(t, idx) {
                for r in rows.0..=rows.1 {
                    let to = CellAddr::new(sheet, r, col);
                    if self
                        .model
                        .sheet(sheet)
                        .is_some_and(|s| s.cells.get(r, col).is_some())
                    {
                        continue;
                    }
                    let text = self.book().print_node(&snap.root, to);
                    self.set_compiled_formula(to, snap.clone(), text);
                    filled.push(to);
                    if typed {
                        let f = t.col_dxf(&t.columns[idx]);
                        self.model
                            .store_format(to, f.as_deref().unwrap_or("General"));
                    }
                }
            }
            return;
        };
        let sf = self
            .model
            .formula_at(CellAddr::new(sheet, sr, col))
            .unwrap();

        for r in rows.0..=rows.1 {
            if self
                .model
                .sheet(sheet)
                .is_some_and(|s| s.cells.get(r, col).is_some())
            {
                self.model.fmt_copy_pairs(&[(
                    CellAddr::new(sheet, sr, col),
                    CellAddr::new(sheet, r, col),
                )]);
            }
        }
        if !self.model.fill_fits(sf, sheet, col, rows.0..=rows.1) {
            return;
        }

        let swapped = swap.is_some();
        let kept = swap.map(|(fid, arc)| {
            let old = std::mem::replace(&mut self.model.formula_mut(fid).formula, arc);
            (fid, old)
        });
        let from = Rect::new(sr, col, sr, col);
        let order: Vec<u32> = (d0..rows.0).rev().chain(rows.1 + 1..=d1).collect();
        let def = if swapped {
            None
        } else {
            self.calc_definition_over(t, idx, &order)
        };
        for r in rows.0..=rows.1 {
            if self
                .model
                .sheet(sheet)
                .is_some_and(|s| s.cells.get(r, col).is_some())
            {
                continue;
            }
            let _ = self.copy_range(sheet, from, CellAddr::new(sheet, r, col));
            if let Some(def) = &def {
                let to = CellAddr::new(sheet, r, col);
                let text = self.book().print_node(&def.root, to);
                self.set_compiled_formula(to, def.clone(), text);
            }
            filled.push(CellAddr::new(sheet, r, col));
            if typed {
                if let Some(f) = t.col_dxf(&t.columns[idx]) {
                    self.model.store_format(CellAddr::new(sheet, r, col), &f);
                } else if sr + 1 != r {
                    self.model
                        .store_format(CellAddr::new(sheet, r, col), "General");
                }
            }
        }
        if let Some((fid, old)) = kept {
            self.model.formula_mut(fid).formula = old;
        }
    }
}
impl Workbook {
    pub(crate) fn calc_source_row(&self, t: &Table, idx: usize, order: &[u32]) -> Option<u32> {
        let col = t.rect.c0 + idx as u32;
        let formula = |r: u32| self.model.formula_at(CellAddr::new(t.sheet, r, col));
        let name = t.columns[idx].to_lowercase();
        let key = t.calc_key.iter().find(|(n, _)| *n == name).map(|(_, k)| k);
        if let Some(key) = key {
            let own = order
                .iter()
                .copied()
                .find(|&r| formula(r).is_some_and(|f| *self.formula_key(f) == **key));
            if own.is_some() {
                return own;
            }
        }
        order.iter().copied().find(|&r| formula(r).is_some())
    }

    pub(crate) fn calc_definition_over(
        &self,
        t: &Table,
        idx: usize,
        order: &[u32],
    ) -> Option<Arc<Formula>> {
        let col = t.rect.c0 + idx as u32;
        let name = t.columns[idx].to_lowercase();
        let key = t
            .calc_key
            .iter()
            .find(|(n, _)| *n == name)
            .map(|(_, k)| k)?;
        let own = order.iter().any(|&r| {
            self.model
                .formula_at(CellAddr::new(t.sheet, r, col))
                .is_some_and(|f| *self.formula_key(f) == **key)
        });
        if own {
            return None;
        }
        self.model.calc_snapshot(t, idx)
    }

    pub(crate) fn calc_column_sources(
        &self,
        t: &Table,
        at: u32,
    ) -> Vec<(u32, FormulaId, Arc<Formula>)> {
        let (d0, d1) = t.data_rows();
        let mut out = Vec::new();
        for (idx, &is_calc) in t.calc.iter().enumerate() {
            if !is_calc {
                continue;
            }
            let col = t.rect.c0 + idx as u32;
            let order: Vec<u32> = (d0..at.max(d0)).rev().chain(at..=d1).collect();

            let hit = self
                .model
                .formula_at(CellAddr::new(t.sheet, d0, col))
                .or_else(|| {
                    self.calc_source_row(t, idx, &order)
                        .and_then(|r| self.model.formula_at(CellAddr::new(t.sheet, r, col)))
                });
            if let Some(fid) = hit {
                out.push((col, fid, self.model.formula(fid).formula.clone()));
            }
        }
        out
    }

    pub(crate) fn table_expansion(
        &self,
        addr: CellAddr,
        is_formula: bool,
    ) -> Option<(usize, Rect, bool)> {
        if self.op_on(xlcalc_calc::workbook::Op::ReplaceEntry)
            && !self.op_on(xlcalc_calc::workbook::Op::TextToColumns)
        {
            return None;
        }
        let ti = self.model.tables.iter().position(|t| {
            t.sheet == addr.sheet
                && !t.rect.contains(addr.row, addr.col)
                && ((!t.totals
                    && !t.emptied
                    && !is_formula
                    && addr.row == t.rect.r1 + 1
                    && (t.rect.c0..=t.rect.c1).contains(&addr.col))
                    || (addr.col == t.rect.c1 + 1 && (t.rect.r0..=t.rect.r1).contains(&addr.row)))
        })?;
        let mut rect = self.model.tables[ti].rect;
        let grow_col = addr.col == rect.c1 + 1 && addr.row <= rect.r1;
        if grow_col {
            rect.c1 += 1;
        } else {
            rect.r1 += 1;
        }
        if self
            .model
            .tables
            .iter()
            .enumerate()
            .any(|(i, o)| i != ti && o.sheet == addr.sheet && o.rect.intersects(&rect))
        {
            return None;
        }

        if let (true, true, Some((s, area, pieces))) = (
            grow_col,
            self.op_on(xlcalc_calc::workbook::Op::TextToColumns),
            &self.cmd.ttc_block,
        ) {
            if *s == addr.sheet {
                let c = rect.c1;
                let outside = pieces
                    .iter()
                    .any(|&(r, pc)| pc == c && !(rect.r0..=rect.r1).contains(&r));
                let others = (rect.r0..=rect.r1).any(|r| {
                    let a = CellAddr::new(addr.sheet, r, c);
                    a != addr
                        && !area.contains(r, c)
                        && !matches!(self.book().value(a), Value::Blank)
                });
                return (!outside && !others).then_some((ti, rect, grow_col));
            }
        }
        let (r0, c0) = if grow_col {
            (rect.r0, rect.c1)
        } else {
            (rect.r1, rect.c0)
        };
        for r in r0..=rect.r1 {
            for c in c0..=rect.c1 {
                let a = CellAddr::new(addr.sheet, r, c);
                if a != addr && !matches!(self.book().value(a), Value::Blank) {
                    return None;
                }
            }
        }
        Some((ti, rect, grow_col))
    }

    pub(crate) fn table_formula_under(&mut self, addr: CellAddr) {
        let Some(ti) = self.model.tables.iter().position(|t| {
            t.sheet == addr.sheet
                && !t.totals
                && addr.row == t.rect.r1 + 1
                && (t.rect.c0..=t.rect.c1).contains(&addr.col)
        }) else {
            return;
        };
        let mut rect = self.model.tables[ti].rect;
        rect.r1 += 1;
        if self
            .model
            .tables
            .iter()
            .enumerate()
            .any(|(i, o)| i != ti && o.sheet == addr.sheet && o.rect.intersects(&rect))
        {
            return;
        }

        let busy = (rect.c0..=rect.c1).any(|c| {
            c != addr.col
                && self
                    .model
                    .sheet(addr.sheet)
                    .is_some_and(|s| s.cells.get(rect.r1, c).is_some())
        });
        if busy {
            return;
        }
        self.model.tables[ti].rect = rect;
        self.model.tables[ti].totals = true;
        self.model.extend_row_formats(addr.sheet, rect);
        let name = self.model.tables[ti].name.clone();
        let _ = self.table_changed(&name);
    }
}
impl Workbook {
    pub(crate) fn extend_col_formats(&mut self, ti: usize) {
        if !self.model.cellfmt.any() {
            return;
        }
        let t = &self.model.tables[ti];
        let (sheet, rect) = (t.sheet, t.rect);
        let (d0, d1) = t.data_rows();
        if rect.c1 == rect.c0 {
            return;
        }
        let n = rect.c1 - rect.c0;
        let need = n.min(3) as usize;
        let majority = |wb: &Self, row: u32| {
            let mut seen: Vec<(Arc<str>, usize)> = Vec::new();
            for c in rect.c1.saturating_sub(5).max(rect.c0)..rect.c1 {
                if let Some(f) = wb.model.cellfmt.fmt(CellAddr::new(sheet, row, c)) {
                    if f.eq_ignore_ascii_case("general") {
                        continue;
                    }
                    match seen.iter_mut().find(|(g, _)| g == f) {
                        Some(e) => e.1 += 1,
                        None => seen.push((f.clone(), 1)),
                    }
                }
            }
            seen.into_iter().find(|(_, k)| *k >= need).map(|(f, _)| f)
        };
        if t.headers {
            let hf = t.hdr_fmt.clone().unwrap_or_else(|| {
                self.model
                    .header_row_format(sheet, rect.c0, rect.c1 - 1, rect.r0)
            });
            if let Some(f) = hf {
                self.model
                    .store_format(CellAddr::new(sheet, rect.r0, rect.c1), &f);
            }
        }
        if d1 <= rect.r0 {
            return;
        }
        if let Some(f) = majority(self, d1) {
            for r in d0..=d1 {
                self.model
                    .store_format(CellAddr::new(sheet, r, rect.c1), &f);
            }
        }
    }
}
impl Workbook {
    pub(crate) fn table_auto_expand(&mut self, addr: CellAddr, is_formula: bool) {
        if self.op_on(xlcalc_calc::workbook::Op::PivotWrite) {
            return;
        }
        let Some((ti, rect, grow_col)) = self.table_expansion(addr, is_formula) else {
            return;
        };

        if self.op_on(xlcalc_calc::workbook::Op::NoAutoExpand) && !grow_col {
            return;
        }

        if grow_col
            && self
                .paste_block()
                .is_some_and(|(s, d)| s == addr.sheet && d.r0 < self.model.tables[ti].rect.r0)
        {
            return;
        }

        if grow_col
            && self.paste_block().is_some_and(|(s, d)| {
                let t = self.model.tables[ti].rect;
                s == addr.sheet && d.c0 <= t.c1 && d.c1 > t.c1 && d.r0 >= t.r0 && d.r0 <= t.r1
            })
        {
            return;
        }

        if grow_col
            && self
                .paste_block()
                .is_some_and(|(s, d)| s == addr.sheet && d.r1 > self.model.tables[ti].rect.r1)
        {
            return;
        }
        let name = self.model.tables[ti].name.clone();
        let old = self.model.tables[ti].rect;
        self.model.tables[ti].rect = rect;
        if rect.r1 > old.r1 {
            self.model.tables[ti].list_sel = true;
        }
        let (refs_grew, firsts) = if grow_col {
            (false, Vec::new())
        } else {
            self.grow_exact_refs_typed(ti, old, rect.r1 - old.r1)
        };
        if grow_col {
            self.extend_col_formats(ti);
        } else {
            self.model.extend_row_formats(addr.sheet, rect);
            if rect.r1 > old.r1 {
                self.model
                    .doc_mut()
                    .pivots_grow(addr.sheet, old, rect.r1 - old.r1);
            }
        }
        if grow_col && !self.model.tables[ti].headers {
            let t = &mut self.model.tables[ti];
            let mut k = 1u64;
            while t
                .columns
                .iter()
                .any(|c| c.eq_ignore_ascii_case(&format!("Column{k}")))
            {
                k += 1;
            }
            let name = format!("Column{k}");
            t.columns.push(name);
            t.column_ids
                .push(ColumnId::take(&mut self.model.next_column_id));
            t.calc.push(false);

            t.flags.resize(t.columns.len() - 1, 0);
            t.flags.push(FLAG_BLANK);
        } else if grow_col {
            let hdr = CellAddr::new(addr.sheet, rect.r0, rect.c1);

            let next = match self.book().value(hdr) {
                Value::Blank => self.model.tables[ti]
                    .columns
                    .last()
                    .and_then(|prev| next_header_name(prev, &self.model.tables[ti].columns)),
                _ => None,
            };
            self.model.tables[ti].columns.push(String::new());
            let cid = self.model.fresh_column_id();
            self.model.tables[ti].column_ids.push(cid);
            self.model.tables[ti].calc.push(false);
            let n = self.model.tables[ti].columns.len() - 1;
            self.model.tables[ti].flags.resize(n, 0);
            self.model.tables[ti].flags.push(0);
            if let Some(n) = next {
                if let Some(sh) = self.model.sheet_mut(addr.sheet) {
                    sh.cells.set(
                        hdr.row,
                        hdr.col,
                        xlcalc_model::workbook::Entry::Const(Value::from(n.as_str())),
                    );
                }
                calc::cell_changed(&mut self.book_mut(), hdr);
            }
            self.header_edited(hdr);
        }
        if refs_grew {
            let _ = self.relink_and_recalc();
        }

        calc::name_changed(&mut self.book_mut(), &table_dep_key(&name));
        calc::name_changed(&mut self.book_mut(), &name.to_uppercase());
        if !grow_col {
            let mode = std::mem::replace(
                &mut self.model.settings.mode,
                xlcalc_model::workbook::CalcMode::Manual,
            );
            self.table_fill_new_rows(ti, (rect.r1, rect.r1), &firsts, true);
            self.model.settings.mode = mode;
        }
    }

    pub(crate) fn header_edited(&mut self, addr: CellAddr) {
        let Some(ti) = self.model.tables.iter().position(|t| {
            t.sheet == addr.sheet
                && t.header_row() == Some(addr.row)
                && (t.rect.c0..=t.rect.c1).contains(&addr.col)
        }) else {
            return;
        };

        if self
            .paste_block()
            .is_some_and(|(s, b)| s == addr.sheet && b.contains(addr.row, addr.col))
        {
            return;
        }

        let paste = self.op_on(xlcalc_calc::workbook::Op::PasteHeader);
        self.validate_headers(ti, Some(addr.col), &|c| c == addr.col && !paste);
    }

    pub(crate) fn paste_headers_pass(&mut self, sheet: SheetId, block: Rect) {
        let mut ran = false;
        for ti in 0..self.model.tables.len() {
            let t = &self.model.tables[ti];
            let Some(row) = t.header_row() else { continue };
            if t.sheet == sheet && block.r0 <= row && row <= block.r1 && block.intersects(&t.rect) {
                let cells: Vec<CellAddr> = (t.rect.c0..=t.rect.c1)
                    .map(|c| CellAddr::new(sheet, row, c))
                    .collect();
                let before: Vec<String> = cells
                    .iter()
                    .map(|&a| format!("{:?}", self.book().value(a)))
                    .collect();
                self.validate_headers(ti, None, &|_| false);
                for (a, b) in cells.into_iter().zip(before) {
                    if format!("{:?}", self.book().value(a)) != b {
                        calc::cell_changed(&mut self.book_mut(), a);
                        ran = true;
                    }
                }
            }
        }

        if ran
            && self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic
            && !self.op_on(xlcalc_calc::workbook::Op::DeferPasteRecalc)
        {
            self.recalc_applied();
        }
    }

    pub fn snap_totals_before_sort(&mut self, sheet: SheetId, rect: Rect) {
        for ti in 0..self.model.tables.len() {
            let t = &self.model.tables[ti];
            if t.sheet != sheet || !t.totals || t.tot_snap.is_some() {
                continue;
            }
            let r = t.rect.r1;
            if !rect.intersects(&Rect::new(r, t.rect.c0, r, t.rect.c1)) {
                continue;
            }
            let c0 = t.rect.c0;
            let cols = t.columns.clone();
            let snap = cols
                .iter()
                .enumerate()
                .map(|(j, n)| {
                    let a = CellAddr::new(sheet, r, c0 + j as u32);
                    let v = self.book().value(a);
                    let txt = self.book().formula_text(a).or(match v {
                        Value::Blank => None,
                        v => Some(self.header_text(a, &v)),
                    });
                    (Table::auto_key(n), txt)
                })
                .collect();
            self.model.tables[ti].tot_snap = Some(snap);
        }
    }
}
impl Workbook {
    pub(crate) fn restore_totals(&mut self, sheet: SheetId, rect: Rect, keep: Option<Rect>) {
        for ti in 0..self.model.tables.len() {
            let t = &self.model.tables[ti];
            if t.sheet != sheet || t.tot_snap.is_none() || !t.rect.intersects(&rect) {
                continue;
            }

            self.resync_table_headers(ti);
            let snap = self.model.tables[ti].tot_snap.take().unwrap();
            let t = self.model.tables[ti].clone();
            if !t.totals {
                continue;
            }
            for (j, n) in t.columns.iter().enumerate() {
                let Some((_, txt)) = snap.iter().find(|(k, _)| *k == Table::auto_key(n)) else {
                    continue;
                };
                let a = CellAddr::new(sheet, t.rect.r1, t.rect.c0 + j as u32);
                if keep.is_some_and(|k| k.contains(a.row, a.col)) {
                    continue;
                }
                match txt {
                    Some(f) if f.starts_with('=') => {
                        if self.book().formula_text(a).as_deref() != Some(f.as_str()) {
                            let _ = self.set_formula(a, f);
                        }
                    }
                    Some(x) => {
                        if !matches!(self.book().value(a), Value::Text(ref s) if **s == **x)
                            || self.model.formula_at(a).is_some()
                        {
                            self.set_value(a, Value::from(x.as_str()));
                        }
                    }
                    None => {
                        if !matches!(self.book().value(a), Value::Blank) {
                            self.clear(a);
                            self.model.store_format(a, "General");
                        }
                    }
                }
            }
        }
    }

    pub(crate) fn resync_table_headers(&mut self, ti: usize) {
        self.validate_headers(ti, None, &|_| false);
    }

    pub(crate) fn resync_headers_after_cut(&mut self, ti: usize, dest: Option<Rect>) {
        let row = self.model.tables[ti].header_row().unwrap_or(0);
        self.validate_headers(ti, None, &|c| !dest.is_some_and(|d| d.contains(row, c)));
    }

    fn validate_headers(&mut self, ti: usize, edited: Option<u32>, entry: &dyn Fn(u32) -> bool) {
        let Some(row) = self.model.tables[ti].header_row() else {
            return;
        };
        let totals = self.model.tables[ti].totals;
        let cont = |c: u32| totals || !entry(c);
        if let (Some(col), true) = (edited, self.op_on(xlcalc_calc::workbook::Op::HeaderSession)) {
            if self.validate_header_edit(ti, col, &cont) {
                return;
            }
        }

        self.calc.op.hdr_cache = None;
        let (sheet, c0) = (self.model.tables[ti].sheet, self.model.tables[ti].rect.c0);
        let n = self.model.tables[ti].columns.len();

        let mut pass = Pass {
            shown: Shown::default(),

            earlier: Earlier::Set(std::collections::HashSet::new()),
            counter: 1,
        };
        for j in 0..n {
            let col = c0 + j as u32;
            if let Value::Text(t) = self.book().value(CellAddr::new(sheet, row, col)) {
                pass.shown.add(fold_key(&t), col);
            }
        }

        let mut renames: Vec<(String, String)> = Vec::new();
        for j in 0..n {
            renames.extend(self.header_step(ti, j, edited, &cont, &mut pass));
        }
        self.apply_column_renames(ti, renames);
    }

    pub(crate) fn drop_header_cache(&mut self) {
        self.calc.op.hdr_cache = None;
    }

    fn validate_header_edit(&mut self, ti: usize, col: u32, cont: &dyn Fn(u32) -> bool) -> bool {
        let Some(row) = self.model.tables[ti].header_row() else {
            return false;
        };
        let (sheet, c0) = (self.model.tables[ti].sheet, self.model.tables[ti].rect.c0);
        let n = self.model.tables[ti].columns.len();
        let j = (col - c0) as usize;
        let mut cache = self.calc.op.hdr_cache.take();
        let logged = self
            .model
            .sheet_mut(sheet)
            .and_then(|sh| sh.cells.take_watch_log(row));
        if !cache
            .as_ref()
            .is_some_and(|c| c.is_for(ti, sheet, row, c0, n))
            || !logged.is_some_and(|l| l.iter().all(|&c| c == col))
        {
            cache = self.model.build_hdr_cache(ti);
        }
        let Some(mut cache) = cache else {
            return false;
        };
        cache.forget(j);
        if cache.bad != 0
            || cache.shown.dups != 0
            || !self.model.record_header(&mut cache, ti, j, true)
        {
            return false;
        }
        let mut pass = Pass {
            shown: std::mem::take(&mut cache.shown),
            earlier: Earlier::Single(col),
            counter: 1,
        };
        let rename = self.header_step(ti, j, Some(col), cont, &mut pass);
        cache.shown = pass.shown;
        self.apply_column_renames(ti, rename.into_iter().collect());

        cache.unrecord(j);
        let rest = self
            .model
            .sheet_mut(sheet)
            .and_then(|sh| sh.cells.take_watch_log(row));
        if rest.is_some_and(|l| l.iter().all(|&c| c == col))
            && self.model.record_header(&mut cache, ti, j, false)
        {
            self.calc.op.hdr_cache = Some(cache);
        }
        true
    }
}
impl Workbook {
    fn header_step(
        &mut self,
        ti: usize,
        j: usize,
        edited: Option<u32>,
        cont: &dyn Fn(u32) -> bool,
        pass: &mut Pass,
    ) -> Option<(String, String)> {
        let Pass {
            shown,
            earlier,
            counter,
        } = pass;
        let row = self.model.tables[ti].header_row()?;
        let (sheet, c0) = (self.model.tables[ti].sheet, self.model.tables[ti].rect.c0);
        let col = c0 + j as u32;
        let addr = CellAddr::new(sheet, row, col);
        let v = self.book().value(addr);
        let old = self.model.tables[ti].columns[j].clone();
        let drift = match &v {
            Value::Blank => !old.is_empty(),
            Value::Text(t) => **t != *old,
            _ => true,
        };
        let dup = matches!(&v, Value::Text(t) if !t.is_empty() && earlier.has(shown, &fold_key(t)));
        if !(drift || dup || edited == Some(col)) {
            earlier.insert(fold_key(&old));
            return None;
        }
        let was_blank = matches!(v, Value::Blank);

        if was_blank && !old.is_empty() && self.op_on(xlcalc_calc::workbook::Op::TextToColumns) {
            self.model.tables[ti].columns[j] = String::new();
            return None;
        }

        let numbered = |shown: &mut Shown, counter: &mut u32, base: &str, from: u32| {
            let mut k = (*counter).max(from);

            let by_hint = fold_key(base) == "COLUMN";
            let start = k;
            if by_hint {
                k = k.max(shown.hint);
            }
            loop {
                let cand = format!("{base}{k}");
                if !shown.has(&fold_key(&cand)) {
                    if by_hint && start <= shown.hint {
                        shown.hint = k;
                    }
                    *counter = k + 1;
                    return cand;
                }
                k += 1;
            }
        };
        let cut = |s: &str| s.chars().take(252).collect::<String>();
        let blank = was_blank || matches!(&v, Value::Text(t) if t.is_empty());
        let mut notify = false;
        let new = if blank {
            let prev = if j > 0 {
                self.model.tables[ti].columns[j - 1].clone()
            } else {
                String::new()
            };
            let smart = (j > 0 && cont(col))
                .then(|| xlcalc_model::autofill_smart::smart_fill_next(&prev))
                .flatten()
                .filter(|c| !xlcalc_core::text::eq_ordinal_ci(c, &prev));
            match smart {
                Some(c) if !shown.has(&fold_key(&c)) => {
                    notify = true;
                    c
                }
                Some(_) => {
                    notify = true;
                    *counter = 2;
                    numbered(shown, counter, &prev, 2)
                }
                None => numbered(shown, counter, "Column", 1),
            }
        } else {
            let cand = match &v {
                Value::Text(t) => t.to_string(),
                other => self.header_text(addr, other),
            };
            if (matches!(&v, Value::Text(_)) && !dup) || !shown.has(&fold_key(&cand)) {
                cand
            } else {
                notify = !drift && edited != Some(col);
                numbered(shown, counter, &cut(&cand), 2)
            }
        };
        if !matches!(self.book().value(addr), Value::Text(ref s) if **s == *new) {
            if let Value::Text(t) = &v {
                shown.sub(&fold_key(t), col);
            }
            if self.model.formula_at(addr).is_some() {
                self.remove_cell(addr);
            }
            if let Some(sh) = self.model.sheet_mut(sheet) {
                sh.cells
                    .set(row, col, Entry::Const(Value::from(new.as_str())));
            }
            shown.add(fold_key(&new), col);
            if notify {
                calc::cell_changed(&mut self.book_mut(), addr);
            }
        }
        earlier.insert(fold_key(&new));
        self.model.tables[ti].columns[j] = new.clone();

        if blank {
            self.model.tables[ti].add_flag(j, FLAG_BLANK);
        } else if !matches!(&v, Value::Text(t) if **t == *old && !dup) {
            self.model.tables[ti].add_flag(j, FLAG_TEXT);
        }
        (old != new).then_some((old, new))
    }

    fn apply_column_renames(&mut self, ti: usize, mut renames: Vec<(String, String)>) {
        while !renames.is_empty() {
            let i = (0..renames.len())
                .find(|&i| {
                    !renames.iter().enumerate().any(|(k, r)| {
                        k != i && xlcalc_core::text::eq_ordinal_ci(&r.0, &renames[i].1)
                    })
                })
                .unwrap_or(0);
            let (old, new) = renames.remove(i);
            for (n, _) in self.model.tables[ti].calc_snap.iter_mut() {
                if *n == old.to_lowercase() {
                    *n = new.to_lowercase();
                }
            }
            self.rename_table_column(ti, &old, &new);
        }
    }

    pub(crate) fn rename_table_column(&mut self, ti: usize, old: &str, new: &str) {
        if self.model.table_name_shadowed(ti) {
            return;
        }
        let tname = self.model.tables[ti].name.clone();
        for c in self
            .model
            .doc_mut()
            .slicer_caches
            .iter_mut()
            .filter(|c| !c.pivot)
        {
            if xlcalc_core::text::eq_ordinal_ci(&c.table, &tname)
                && xlcalc_core::text::eq_ordinal_ci(&c.field, old)
            {
                c.field = new.to_string();
            }
        }
        let (ko, kn) = (Table::auto_key(old), Table::auto_key(new));
        if ko != kn {
            let t = &mut self.model.tables[ti];
            if let Some(h) = t.tot_fmts.as_mut() {
                if h.iter().any(|(n, _)| *n == ko) {
                    h.retain(|(n, _)| *n != kn);
                    for (n, _) in h.iter_mut() {
                        if *n == ko {
                            *n = kn.clone();
                        }
                    }
                }
            }
            if let Some(h) = t.tot_hidden.as_mut() {
                if h.iter().any(|(n, _)| *n == ko) {
                    h.retain(|(n, _)| *n != kn);
                    for (n, _) in h.iter_mut() {
                        if *n == ko {
                            *n = kn.clone();
                        }
                    }
                }
            }
            if t.tot_put.iter().any(|(n, _)| *n == ko) {
                t.tot_put.retain(|(n, _)| *n != kn);
                for (n, _) in t.tot_put.iter_mut() {
                    if *n == ko {
                        *n = kn.clone();
                    }
                }
            }
            if let Some(snap) = t.tot_snap.as_mut() {
                if snap.iter().any(|(n, _)| *n == ko) {
                    snap.retain(|(n, _)| *n != kn);
                    for (n, _) in snap.iter_mut() {
                        if *n == ko {
                            *n = kn.clone();
                        }
                    }
                }
            }
            if let Some(i) = t.dxf.iter().position(|(n, _)| *n == ko) {
                t.dxf.retain(|(n, _)| *n != kn);
                let i = t.dxf.iter().position(|(n, _)| *n == ko).unwrap_or(i);
                t.dxf[i].0 = kn;
            }
        }
        let (old, new) = (old.to_string(), new.to_string());
        let table_name = self.model.tables[ti].name.clone();
        let rename = |spec: &Spec| -> Option<Spec> {
            let (a, b) = spec.cols.as_ref()?;
            if !xlcalc_core::text::eq_ordinal_ci(a, &old)
                && !xlcalc_core::text::eq_ordinal_ci(b, &old)
            {
                return None;
            }
            let fix = |c: &String| {
                if xlcalc_core::text::eq_ordinal_ci(c, &old) {
                    new.clone()
                } else {
                    c.clone()
                }
            };
            Some(Spec {
                cols: Some((fix(a), fix(b))),
                ..spec.clone()
            })
        };
        let ids: Vec<xlcalc_model::workbook::FormulaId> = self.model.formula_ids().collect();
        for fid in ids {
            let formula = self.model.formula(fid).formula.clone();
            let mut changed = false;
            let root = map_struct_refs(&formula.root, &mut |table, spec| {
                if !xlcalc_core::text::eq_ordinal_ci(table, &table_name) {
                    return None;
                }
                let r = rename(spec);
                changed |= r.is_some();
                r
            });
            if changed {
                self.model.formula_mut(fid).formula =
                    std::sync::Arc::new(xlcalc_formula::formula::Formula {
                        root,
                        volatile: formula.volatile,
                        dynamic: formula.dynamic.clone(),
                        summary: Default::default(),
                    });
            }
        }
        for ti2 in 0..self.model.tables.len() {
            for k in 0..self.model.tables[ti2].calc_snap.len() {
                let formula = self.model.tables[ti2].calc_snap[k].1.clone();
                let mut changed = false;
                let root = map_struct_refs(&formula.root, &mut |table, spec| {
                    if !xlcalc_core::text::eq_ordinal_ci(table, &table_name) {
                        return None;
                    }
                    let r = rename(spec);
                    changed |= r.is_some();
                    r
                });
                if changed {
                    self.model.tables[ti2].calc_snap[k].1 = Arc::new(Formula {
                        root,
                        volatile: formula.volatile,
                        dynamic: formula.dynamic.clone(),
                        summary: Default::default(),
                    });
                }
            }
        }

        let names: Vec<_> = self.model.names.iter().cloned().collect();
        for mut def in names {
            let host = def.host();
            let mut changed = false;
            let root = map_struct_refs(&def.formula.root, &mut |table, spec| {
                if !xlcalc_core::text::eq_ordinal_ci(table, &table_name) {
                    return None;
                }
                let r = rename(spec);
                changed |= r.is_some();
                r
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
                self.model.names.insert(def);
            }
        }
        let _ = self.table_changed(&table_name);
    }

    pub fn table_changed(&mut self, name: &str) -> RecalcReport {
        calc::name_changed(&mut self.book_mut(), &table_dep_key(name));
        calc::name_changed(&mut self.book_mut(), &name.to_uppercase());
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.recalc_applied()
        } else {
            RecalcReport::default()
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_formula::tspec::{parse_spec, spec_text};

    #[test]
    fn specs() {
        let t = |x: &str| spec_text(Some("Sales"), &parse_spec(x).unwrap());
        assert_eq!(t("Qty"), "Sales[Qty]");
        assert_eq!(t("[#This Row],[Qty]"), "Sales[@Qty]");
        assert_eq!(t("@[Unit Price]"), "Sales[@[Unit Price]]");
        assert_eq!(t("[#All],[Qty]"), "Sales[[#All],[Qty]]");
        assert_eq!(t("#Headers"), "Sales[#Headers]");
        assert_eq!(
            t("[#Headers],[Item]:[Qty]"),
            "Sales[[#Headers],[Item]:[Qty]]"
        );
        assert_eq!(t("[Qty]:[Unit Price]"), "Sales[[Qty]:[Unit Price]]");
        assert_eq!(t("Unit Price"), "Sales[Unit Price]");
        assert_eq!(t("#Data"), "Sales[#Data]");
        assert_eq!(t(""), "Sales");
    }

    #[test]
    fn big_clear_names_headers_as_single_clears_do() {
        use xlcalc_core::address::CellAddr;
        type Name = dyn Fn(u32) -> Option<&'static str>;
        let n = 700u32;
        let scenarios: [(&str, bool, (u32, u32), &Name); 4] = [
            ("plain", false, (0, n - 1), &|_| None),
            ("part", false, (100, 650), &|_| None),
            ("totals", true, (0, n - 1), &|_| None),
            ("clash", false, (0, n - 1), &|k| match k % 11 {
                0 => Some("Column3"),
                1 => Some("COLUMN5"),
                2 => Some("column1"),
                3 => Some("x"),
                4 => Some("X"),
                5 => Some("7"),
                _ => None,
            }),
        ];
        for (label, totals, (c0, c1), special) in scenarios {
            let build = || {
                let mut wb = crate::workbook::Workbook::new();
                let s = wb.model.sheet_at(0).id;
                for k in 0..n {
                    let name = special(k).map_or_else(|| format!("h{k}"), str::to_string);
                    wb.set_input(CellAddr::new(s, 0, k), &name).unwrap();
                    wb.set_input(CellAddr::new(s, 1, k), "1").unwrap();
                    wb.set_input(CellAddr::new(s, 2, k), "2").unwrap();
                }
                wb.add_table("T", s, Rect::new(0, 0, 2, n - 1)).unwrap();
                if totals {
                    wb.set_table_totals("T", true).unwrap();
                }
                (wb, s)
            };
            let (mut big, s) = build();
            let rect = Rect::new(0, c0, 2, c1);
            big.clear_range(s, rect).unwrap();
            let (mut one, s) = build();
            for r in 0..=2 {
                for c in c0..=c1 {
                    one.clear(CellAddr::new(s, r, c));
                }
            }
            assert_eq!(
                big.model.tables()[0].columns,
                one.model.tables()[0].columns,
                "{label}"
            );
            for k in 0..n {
                let a = CellAddr::new(s, 0, k);
                assert_eq!(
                    format!("{:?}", big.book().value(a)),
                    format!("{:?}", one.book().value(a)),
                    "{label} header {k}"
                );
            }
        }
    }

    #[test]
    fn totals_calculation_is_the_stored_function() {
        use xlcalc_core::address::CellAddr;
        let mut wb = crate::workbook::Workbook::new();
        let s = wb.model.sheet_at(0).id;
        for (c, h) in ["X", "Y"].iter().enumerate() {
            wb.set_input(CellAddr::new(s, 0, c as u32), h).unwrap();
            wb.set_input(CellAddr::new(s, 1, c as u32), "1").unwrap();
        }
        wb.add_table("T", s, Rect::new(0, 0, 1, 1)).unwrap();

        wb.set_table_totals_calc("T", 0, 2).unwrap();
        assert_eq!(wb.book().table_totals_calc("T", 0), 2);
        assert_eq!(wb.book().table_totals_calc("T", 1), 0);
        wb.set_table_totals("T", true).unwrap();
        assert_eq!(wb.book().table_totals_calc("T", 0), 2);
        assert_eq!(wb.book().table_totals_calc("T", 1), 1);
        wb.set_input(CellAddr::new(s, 2, 0), "=SUBTOTAL(109,[X])+0")
            .unwrap();
        assert_eq!(wb.book().table_totals_calc("T", 0), 9);
        wb.set_input(CellAddr::new(s, 2, 0), "=SUBTOTAL(104,[X])")
            .unwrap();
        assert_eq!(wb.book().table_totals_calc("T", 0), 6);
        wb.set_input(CellAddr::new(s, 2, 0), "text").unwrap();
        assert_eq!(wb.book().table_totals_calc("T", 0), 0);
        wb.set_table_totals_calc("T", 1, 0).unwrap();
        assert!(wb.book().formula_text(CellAddr::new(s, 2, 1)).is_none());
    }

    #[test]
    fn display_name_avoids_defined_names_and_tables() {
        use xlcalc_core::address::CellAddr;
        let mut wb = crate::workbook::Workbook::new();
        let s = wb.model.sheet_at(0).id;
        wb.set_input(CellAddr::new(s, 0, 0), "X").unwrap();
        wb.set_input(CellAddr::new(s, 1, 0), "1").unwrap();
        wb.define_name("nm", "=Sheet1!$H$1", None).unwrap();
        wb.add_table("T", s, Rect::new(0, 0, 1, 0)).unwrap();
        wb.rename_table("T", "nm").unwrap();
        assert_eq!(wb.model.table_by_name("nm").unwrap().disp, "nm_1");
        assert!(wb.set_table_display_name("nm", "nm").is_err());
        assert!(wb.define_name("NM_1", "=Sheet1!$H$2", None).is_err());
        wb.set_table_display_name("nm", "Sales").unwrap();
        assert_eq!(wb.model.table_by_name("Sales").unwrap().disp, "Sales");
    }

    #[test]
    fn renamed_display_name_skips_names_read_as_tables() {
        let mut wb = crate::workbook::Workbook::new();
        let s = wb.model.sheet_at(0).id;
        for (c, name) in ["P", "Q", "R", "S"].iter().enumerate() {
            let c = c as u32 * 2;
            wb.add_table(name, s, Rect::new(0, c, 1, c)).unwrap();
        }
        let mut disp = |old: &str, new: &str| {
            wb.rename_table(old, new).unwrap();
            wb.model.table_by_name(new).unwrap().disp.clone()
        };
        assert_eq!(disp("P", "ab1"), "ab1_");
        assert_eq!(disp("Q", " "), "_");
        assert_eq!(disp("R", "_"), "__");

        wb.add_sheet("Other").unwrap();
        let o = wb.model.sheet_at(1).id;
        wb.add_table("T", o, Rect::new(0, 0, 1, 0)).unwrap();
        wb.rename_table("T", "AB1").unwrap();
        assert_eq!(wb.model.table_on(o, "AB1").unwrap().disp, "_AB1");

        wb.rename_table("S", "Tbl").unwrap();
        wb.add_table("U", o, Rect::new(0, 2, 1, 2)).unwrap();
        wb.rename_table("U", "Tbl").unwrap();
        assert_eq!(wb.model.table_on(o, "Tbl").unwrap().disp, "Tbl_1");
    }

    #[test]
    fn creation_infers_calc_columns_from_the_last_five_rows() {
        use xlcalc_core::address::CellAddr;

        let calc = |pat: &str, top: u32, f: &dyn Fn(u32) -> String| -> bool {
            let mut wb = crate::workbook::Workbook::new();
            let s = wb.model.sheet_at(0).id;
            for c in 0..3u32 {
                let a = CellAddr::new(s, top - 1, c);
                wb.set_input(a, ["X", "Y", "Z"][c as usize]).unwrap();
            }
            for (i, ch) in pat.chars().enumerate() {
                let r = top + 1 + i as u32;
                wb.set_input(CellAddr::new(s, r - 1, 0), &r.to_string())
                    .unwrap();
                wb.set_input(CellAddr::new(s, r - 1, 1), "1").unwrap();
                let input = match ch {
                    'F' => f(r),
                    'G' => format!("=A{r}*B{r}"),
                    'K' => "5".to_string(),
                    _ => continue,
                };
                wb.set_input(CellAddr::new(s, r - 1, 2), &input).unwrap();
            }
            let last = top - 1 + pat.len() as u32;
            wb.add_table("T", s, Rect::new(top - 1, 0, last, 2))
                .unwrap();
            wb.model.table_by_name("T").unwrap().calc[2]
        };
        let plain = |r: u32| format!("=A{r}+B{r}");
        assert!(calc("FFFFFFFFFF", 1, &plain));

        assert!(calc("KKKKKFFFFF", 1, &plain));
        assert!(calc("KKKKKKFFFF", 1, &plain));
        assert!(!calc("KKKKKKKFFF", 1, &plain));

        assert!(calc("FFFFFFFFKF", 1, &plain));
        assert!(!calc("FFFFFFFKKF", 1, &plain));
        assert!(!calc("FFFFFFFFFK", 1, &plain));
        assert!(!calc("FFFFFFFFFB", 1, &plain));
        assert!(calc("FFFFFFFF_F", 1, &plain));
        assert!(calc("GGGGGGFFFF", 1, &plain));
        assert!(!calc("FFFFFFFFFG", 1, &plain));

        assert!(calc("F", 1, &plain));
        assert!(calc("KF", 1, &plain));
        assert!(!calc("FK", 1, &plain));
        assert!(!calc("KKF", 1, &plain));

        assert!(calc("KKKKKFFFFF", 4, &|r| format!("=A{}+B{r}", r - 4)));
        assert!(!calc("KKKKKFFFFF", 4, &|r| format!("=A{}+B{r}", r - 5)));

        assert!(!calc("KKKKKFFFFF", 4, &|r| format!("=A${}+B{r}", r - 4)));
        assert!(calc("KKKKKFFFFF", 4, &|r| format!("=$A$2+B{r}")));
    }
}

#[cfg(test)]
mod fill_diff_tests {
    use super::*;
    use crate::workbook::Workbook;

    use xlcalc_model::workbook::CalcMode;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }
        fn below(&mut self, n: u64) -> u64 {
            self.next() % n
        }
    }

    const ROWS: u32 = 8;
    const COLS: u32 = 4;

    fn text(t: u64, r: u32, c: u32) -> String {
        let n = r + 1;
        match t {
            0 => format!("=$F$1*{}", c + 2),
            1 => format!("=F{n}+{c}"),
            2 => format!("=F{n}*2"),
            3 => format!("=F{}+1", n.saturating_sub(1).max(1)),
            4 => format!("=SUM(F{n}:G{n})"),
            5 => format!("=F{n}&\"x\""),
            6 => format!("=F{}+F{}", n + 1, n + 2),
            7 => "7".to_string(),
            _ => format!("=F{n}-1"),
        }
    }

    fn snapshot(wb: &Workbook) -> String {
        let mut out = String::new();
        let s = wb.model.sheet_at(0).id;
        for r in 0..ROWS + 4 {
            for c in 0..COLS + 3 {
                let a = CellAddr::new(s, r, c);
                match (wb.book().formula_text(a), wb.book().value(a)) {
                    (Some(f), v) => out += &format!("[{r},{c}] {f} = {v:?}\n"),
                    (None, v) => out += &format!("[{r},{c}] {v:?}\n"),
                }
            }
        }
        for t in wb.model.tables() {
            out += &format!(
                "table {} {:?} calc={:?} key={:?}\n",
                t.name, t.rect, t.calc, t.calc_key
            );
            out += &format!(
                "snap {:?}\n",
                t.calc_snap.iter().map(|(n, _)| n).collect::<Vec<_>>()
            );
        }
        let mut chain: Vec<(i64, CellAddr)> = wb
            .model
            .formula_ids()
            .map(|g| (wb.model.hot(g).seq, wb.model.formula(g).addr))
            .collect();
        chain.sort();
        out += &format!(
            "chain {:?}\n",
            chain.iter().map(|x| x.1).collect::<Vec<_>>()
        );
        out
    }

    fn run(seed: u64, memo_off: bool) -> (String, u64) {
        let mut rng = Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1);
        let mut wb = Workbook::new();
        wb.edit_options.no_fill_memo = memo_off;
        let s = wb.model.sheet_at(0).id;
        for c in 0..COLS {
            wb.set_input(CellAddr::new(s, 0, c), &format!("h{c}"))
                .unwrap();
        }
        for r in 0..ROWS + 2 {
            wb.set_input(CellAddr::new(s, r, 5), &format!("{}", r + 1))
                .unwrap();
        }
        wb.add_table("T", s, Rect::new(0, 0, ROWS, COLS - 1))
            .unwrap();
        wb.set_mode(if rng.below(2) == 0 {
            CalcMode::Manual
        } else {
            CalcMode::Automatic
        });
        let mut log = String::new();
        let load = rng.below(4) != 0;
        wb.model.file_load = load;
        let mut tmpl = [0u64; COLS as usize];
        for t in tmpl.iter_mut() {
            *t = rng.below(9);
        }
        let ops = 10 + rng.below(50);
        for _ in 0..ops {
            let r = 1 + rng.below(ROWS as u64) as u32;
            let c = rng.below(COLS as u64) as u32;
            match rng.below(12) {
                0..=3 => {
                    let cols: Vec<u32> = (0..COLS).filter(|_| rng.below(3) != 0).collect();
                    for rr in 1..=ROWS {
                        for &cc in &cols {
                            let t = if rng.below(15) == 0 {
                                rng.below(9)
                            } else {
                                tmpl[cc as usize]
                            };
                            let e = wb.set_input(CellAddr::new(s, rr, cc), &text(t, rr, cc));
                            log += &format!("{}", e.is_ok());
                        }
                    }
                }
                4..=6 => {
                    let t = if rng.below(3) == 0 {
                        rng.below(9)
                    } else {
                        tmpl[c as usize]
                    };
                    let e = wb.set_input(CellAddr::new(s, r, c), &text(t, r, c));
                    log += &format!("{}", e.is_ok());
                }
                7 => {
                    let t = text(tmpl[c as usize], r, c);
                    wb.with_range_entry(|wb| {
                        let _ = wb.set_input(CellAddr::new(s, r, c), &t);
                        let _ = wb.set_input(CellAddr::new(s, r + 1, c), &t);
                    });
                }
                8 => {
                    wb.clear(CellAddr::new(s, r, c));
                }
                9 => {
                    let _ = wb.insert_rows(s, r, 1);
                }
                10 => {
                    let _ = wb.delete_rows(s, r, 1);
                }
                _ => {
                    if rng.below(2) == 0 {
                        let _ = wb.insert_cols(s, c, 1);
                    } else {
                        let _ = wb.delete_cols(s, c, 1);
                    }
                }
            }
            if rng.below(8) == 0 {
                wb.model.file_load = !load;
            }
            log += &snapshot(&wb);
        }
        (log, wb.edit_stats.fill_memo_hits)
    }

    #[test]
    fn memo_and_scan_agree_over_random_edits() {
        let mut hits = 0;
        for seed in 1..=400u64 {
            let (a, _) = run(seed, true);
            let (b, h) = run(seed, false);
            hits += h;
            assert!(a == b, "seed {seed} differs");
        }
        assert!(hits > 100, "the memo is not exercised");
    }

    #[test]
    fn keys_are_debug_text() {
        for seed in 1..=100u64 {
            let mut rng = Rng(seed * 7919 + 1);
            let mut wb = Workbook::new();
            let s = wb.model.sheet_at(0).id;
            wb.add_table("T", s, Rect::new(0, 0, ROWS, 1)).ok();
            for _ in 0..20 {
                let (r, c) = (rng.below(ROWS as u64 + 2) as u32, rng.below(3) as u32);
                let _ = wb.set_input(CellAddr::new(s, r, c), &text(rng.below(9), r, c));
                if rng.below(5) == 0 {
                    let _ = wb.insert_rows(s, r, 1);
                }
            }
            for f in wb.model.formulas.iter().flatten() {
                assert_eq!(
                    &*wb.formula_key_of(&f.formula),
                    &format!("{:?}", f.formula.root)
                );
            }
        }
    }

    #[test]
    fn fill_fits_ends_equal_every_row() {
        let mut wb = Workbook::new();
        let s = wb.model.sheet_at(0).id;
        let texts = [
            "=A1",
            "=A5",
            "=A$3",
            "=A1:A2",
            "=B1048576",
            "=B1048575+B1048574",
            "=A2:A1048576",
            "=$A$1+B3",
            "=C:C",
            "=B1048570",
            "=A1+B7",
        ];
        let spans = [
            (0u32, 0u32),
            (0, 3),
            (1, 8),
            (3, 9),
            (1048560, 1048575),
            (1048570, 1048575),
            (0, 1048575),
        ];
        for t in texts {
            for &(a, b) in &spans {
                wb.clear(CellAddr::new(s, 40, 2));
                if wb.set_formula(CellAddr::new(s, 40, 2), t).is_err() {
                    continue;
                }
                let Some(fid) = wb.model.formula_at(CellAddr::new(s, 40, 2)) else {
                    continue;
                };
                for col in [2u32, 16383] {
                    assert_eq!(
                        wb.model.fill_fits(fid, s, col, a..=b),
                        wb.fill_fits_ref(fid, s, col, a..=b),
                        "{t} {a}..={b} col {col}"
                    );
                }
            }
        }
    }
}
