use crate::workbook::FormulaId;
use std::sync::Arc;
use xlcalc_core::address::CellAddr;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_formula::formula::Formula;

use crate::workbook::Entry;
use xlcalc_core::Value;
use xlcalc_formula::tspec::Items;
use xlcalc_formula::tspec::Spec;

pub fn fold_key(s: &str) -> String {
    s.chars().map(xlcalc_core::text::fold_upper).collect()
}

pub fn column_number(key: &str) -> Option<u32> {
    let d = key.strip_prefix("COLUMN")?;
    if d.is_empty() || d.starts_with('0') || !d.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    d.parse().ok()
}

pub struct Shown {
    pub m: std::collections::HashMap<String, (u32, u64)>,

    pub dups: usize,

    pub hint: u32,
}
impl Default for Shown {
    fn default() -> Shown {
        Shown {
            m: Default::default(),
            dups: 0,
            hint: 1,
        }
    }
}
impl Shown {
    pub fn has(&self, key: &str) -> bool {
        self.m.get(key).is_some_and(|e| e.0 > 0)
    }

    pub fn add(&mut self, key: String, col: u32) {
        let e = self.m.entry(key).or_insert((0, 0));
        e.0 += 1;
        e.1 += u64::from(col);
        if e.0 == 2 {
            self.dups += 1;
        }
    }

    pub fn sub(&mut self, key: &str, col: u32) {
        let Some(e) = self.m.get_mut(key) else {
            return;
        };
        e.0 -= 1;
        e.1 -= u64::from(col);
        match e.0 {
            1 => self.dups -= 1,
            0 => {
                self.m.remove(key);
                if let Some(k) = column_number(key) {
                    self.hint = self.hint.min(k);
                }
            }
            _ => {}
        }
    }
}

pub enum Earlier {
    Set(std::collections::HashSet<String>),

    Single(u32),
}
impl Earlier {
    pub fn has(&self, shown: &Shown, key: &str) -> bool {
        match self {
            Earlier::Set(s) => s.contains(key),
            Earlier::Single(col) => shown
                .m
                .get(key)
                .is_some_and(|&(n, sum)| n >= 2 && sum - u64::from(*col) < u64::from(*col)),
        }
    }

    pub fn insert(&mut self, key: String) {
        if let Earlier::Set(s) = self {
            s.insert(key);
        }
    }
}

pub struct Pass {
    pub shown: Shown,
    pub earlier: Earlier,
    pub counter: u32,
}

pub struct HdrCache {
    pub ti: usize,
    pub sheet: SheetId,
    pub row: u32,
    pub c0: u32,
    pub shown: Shown,
    pub keys: Vec<Option<String>>,
    pub ok: Vec<bool>,

    pub bad: usize,
}
impl HdrCache {
    pub fn is_for(&self, ti: usize, sheet: SheetId, row: u32, c0: u32, n: usize) -> bool {
        (self.ti, self.sheet, self.row, self.c0, self.keys.len()) == (ti, sheet, row, c0, n)
    }

    pub fn forget(&mut self, j: usize) {
        let col = self.c0 + j as u32;
        if let Some(k) = self.keys[j].take() {
            self.shown.sub(&k, col);
        }
        self.unrecord(j);
    }

    pub fn unrecord(&mut self, j: usize) {
        self.keys[j] = None;
        if !self.ok[j] {
            self.bad -= 1;
            self.ok[j] = true;
        }
    }
}

pub const TOTALS_CODES: [u32; 8] = [109, 101, 103, 102, 105, 104, 107, 110];

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct TableId(pub u64);
impl TableId {
    pub fn take(counter: &mut u64) -> TableId {
        *counter += 1;
        TableId(*counter - 1)
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct ColumnId(pub u64);
impl ColumnId {
    pub fn take(counter: &mut u64) -> ColumnId {
        *counter += 1;
        ColumnId(*counter - 1)
    }
}

#[derive(Clone, Copy, Debug)]
pub enum TableKey<'a> {
    Name(&'a str),

    Id(TableId),
}
impl<'a> From<&'a str> for TableKey<'a> {
    fn from(name: &'a str) -> Self {
        TableKey::Name(name)
    }
}
impl<'a> From<&'a String> for TableKey<'a> {
    fn from(name: &'a String) -> Self {
        TableKey::Name(name)
    }
}
impl From<TableId> for TableKey<'_> {
    fn from(id: TableId) -> Self {
        TableKey::Id(id)
    }
}

#[derive(Clone, Debug)]
pub struct Table {
    pub id: TableId,

    pub name: String,

    pub disp: String,

    pub sheet: SheetId,

    pub rect: Rect,

    pub totals: bool,

    pub columns: Vec<String>,

    pub column_ids: Vec<ColumnId>,

    pub calc: Vec<bool>,

    pub calc_key: Vec<(String, String)>,

    pub calc_snap: Vec<(String, Arc<Formula>)>,

    pub headers: bool,

    pub tot_put: Vec<(String, Option<String>)>,

    pub flags: Vec<u8>,

    pub dxf: Vec<(String, Arc<str>)>,

    pub tot_snap: Option<Vec<(String, Option<String>)>>,

    pub tot_hidden: Option<Vec<(String, Option<String>)>>,

    pub tot_fmts: Option<Vec<(String, Option<Arc<str>>)>>,

    pub show_filter: bool,

    pub sort_state: bool,

    pub list_sel: bool,

    pub ins_rows: Vec<u32>,

    pub emptied: bool,

    pub fmt_snap: Vec<Option<Arc<str>>>,

    pub hdr_fmt: Option<Option<Arc<str>>>,

    pub style: Option<String>,

    pub stripes: [bool; 4],

    pub comment: String,

    pub sbr_lists: Option<std::collections::BTreeSet<u16>>,
}

pub const FLAG_BLANK: u8 = 1;

pub const FLAG_TEXT: u8 = 4;
impl Table {
    pub fn rename_in_snapshots(&mut self, old: &str, new: &str) {
        for (cname, snap) in self.calc_snap.iter_mut() {
            let root = xlcalc_formula::formula::map_node(&snap.root, &mut |n| match n {
                xlcalc_formula::formula::Node::StructRef {
                    table,
                    implicit,
                    spec,
                } if xlcalc_core::text::eq_ordinal_ci(table, old) => {
                    Some(xlcalc_formula::formula::Node::StructRef {
                        table: new.into(),
                        implicit: *implicit,
                        spec: spec.clone(),
                    })
                }
                _ => None,
            });
            if let Some(k) = self.calc_key.iter_mut().find(|(n, _)| n == cname) {
                k.1 = format!("{root:?}");
            }
            *snap = Arc::new(Formula {
                root,
                volatile: snap.volatile,
                dynamic: snap.dynamic.clone(),
                summary: Default::default(),
            });
        }
    }
}
impl Table {
    pub fn calc_snap_columns(&self) -> Vec<&str> {
        self.calc_snap.iter().map(|(n, _)| n.as_str()).collect()
    }

    pub fn auto_key(name: &str) -> String {
        name.chars().map(xlcalc_core::text::fold_upper).collect()
    }

    pub fn add_flag(&mut self, j: usize, bit: u8) {
        if self.flags.len() <= j {
            self.flags.resize(j + 1, 0);
        }
        self.flags[j] |= bit;
    }

    pub fn drop_blanks_header(&self, j: usize) -> bool {
        let f = self.flags.get(j).copied().unwrap_or(0);
        f & 3 != 0 && f & FLAG_TEXT == 0
    }

    pub fn col_dxf(&self, name: &str) -> Option<Arc<str>> {
        let k = Self::auto_key(name);
        self.dxf
            .iter()
            .find(|(n, _)| *n == k)
            .map(|(_, f)| f.clone())
    }

    pub fn header_row(&self) -> Option<u32> {
        self.headers.then_some(self.rect.r0)
    }

    pub fn data_start(&self) -> u32 {
        self.rect.r0 + u32::from(self.headers)
    }

    pub fn data_rows(&self) -> (u32, u32) {
        let r1 = if self.totals {
            self.rect.r1 - 1
        } else {
            self.rect.r1
        };
        let d0 = self.data_start();
        (d0, r1.max(d0))
    }

    pub fn totals_row(&self) -> Option<u32> {
        self.totals.then_some(self.rect.r1)
    }

    pub fn column_index(&self, name: &str) -> Option<usize> {
        self.columns
            .iter()
            .position(|c| xlcalc_core::text::eq_ordinal_ci(c, name))
    }

    pub fn contains(&self, sheet: SheetId, row: u32, col: u32) -> bool {
        self.sheet == sheet && self.rect.contains(row, col)
    }

    pub fn resolve(
        &self,
        items: Items,
        cols: Option<(usize, usize)>,
        host_row: u32,
    ) -> Option<Result<Rect, ()>> {
        let (c0, c1) = match cols {
            Some((a, b)) => (
                self.rect.c0 + a.min(b) as u32,
                self.rect.c0 + a.max(b) as u32,
            ),
            None => (self.rect.c0, self.rect.c1),
        };
        let (d0, d1) = self.data_rows();
        if items.this_row {
            return Some(if (d0..=d1).contains(&host_row) {
                Ok(Rect::new(host_row, c0, host_row, c1))
            } else {
                Err(())
            });
        }
        let mut rows: Vec<(u32, u32)> = Vec::new();
        if items.headers {
            match self.header_row() {
                Some(h) => rows.push((h, h)),
                None if !items.data && !items.totals => return None,
                None => {}
            }
        }
        if items.data {
            rows.push((d0, d1));
        }
        if items.totals {
            match self.totals_row() {
                Some(t) => rows.push((t, t)),
                None if !items.data && !items.headers => return None,
                None => {}
            }
        }
        let r0 = rows.iter().map(|r| r.0).min()?;
        let r1 = rows.iter().map(|r| r.1).max()?;
        Some(Ok(Rect::new(r0, c0, r1, c1)))
    }
}

pub fn map_struct_refs(
    node: &xlcalc_formula::formula::Node,
    f: &mut dyn FnMut(&str, &Spec) -> Option<Spec>,
) -> xlcalc_formula::formula::Node {
    use xlcalc_formula::formula::Node;
    xlcalc_formula::formula::map_node(node, &mut |n| match n {
        Node::StructRef {
            table,
            implicit,
            spec,
        } => f(table, spec).map(|s| Node::StructRef {
            table: table.clone(),
            implicit: *implicit,
            spec: s,
        }),
        _ => None,
    })
}

pub fn table_dep_key(name: &str) -> xlcalc_core::Text {
    format!("\u{1}TABLE:{}", name.to_uppercase()).into()
}

pub fn table_display_name(name: &str) -> String {
    xlcalc_parser::cch_legal_name(name).unwrap_or_else(|| "_".to_string())
}

#[derive(Clone, Debug)]
pub struct FillMemo {
    pub sheet: SheetId,
    pub col: u32,
    pub d0: u32,
    pub d1: u32,
    pub stamp: u64,
    pub key: Arc<str>,
}

impl crate::workbook::Model {
    pub fn fresh_table_id(&mut self) -> TableId {
        TableId::take(&mut self.next_table_id)
    }

    pub fn fresh_column_id(&mut self) -> ColumnId {
        ColumnId::take(&mut self.next_column_id)
    }
}
impl crate::workbook::Model {
    pub fn table_by_name(&self, name: &str) -> Option<&Table> {
        self.tables
            .iter()
            .find(|t| xlcalc_core::text::eq_ordinal_ci(&t.name, name))
            .or_else(|| {
                self.tables
                    .iter()
                    .find(|t| xlcalc_core::text::eq_ordinal_ci(&t.disp, name))
            })
    }
}
impl crate::workbook::Model {
    pub fn table<'a>(&self, key: impl Into<TableKey<'a>>) -> Option<&Table> {
        self.table_index(key.into()).map(|ti| &self.tables[ti])
    }
}
impl crate::workbook::Model {
    pub fn table_on(&self, sheet: SheetId, name: &str) -> Option<&Table> {
        self.table_index_on(sheet, name).map(|ti| &self.tables[ti])
    }
}
impl crate::workbook::Model {
    pub fn table_index_on(&self, sheet: SheetId, name: &str) -> Option<usize> {
        let find = |text: fn(&Table) -> &str| {
            self.tables
                .iter()
                .position(|t| t.sheet == sheet && xlcalc_core::text::eq_ordinal_ci(text(t), name))
        };
        find(|t| &t.name).or_else(|| find(|t| &t.disp))
    }
}
impl crate::workbook::Model {
    pub fn table_name_shadowed(&self, ti: usize) -> bool {
        self.table_index(TableKey::Name(&self.tables[ti].name)) != Some(ti)
    }
}
impl crate::workbook::Model {
    pub fn display_name_taken(&self, text: &str, except: Option<usize>) -> bool {
        let k = xlcalc_core::text::name_key(text);
        self.names
            .iter()
            .any(|d| xlcalc_core::text::name_key(&d.name) == k)
            || self
                .tables
                .iter()
                .enumerate()
                .any(|(i, t)| Some(i) != except && xlcalc_core::text::name_key(&t.disp) == k)
    }
}
impl crate::workbook::Model {
    pub fn display_name_in_use(&self, text: &str) -> bool {
        self.display_name_taken(text, None)
    }

    pub fn unique_display_name(&self, name: &str, except: Option<usize>) -> String {
        let base = table_display_name(name);
        if !self.display_name_taken(&base, except) {
            return base;
        }
        (1u32..)
            .map(|n| format!("{base}_{n}"))
            .find(|c| !self.display_name_taken(c, except))
            .unwrap_or(base)
    }
}
impl crate::workbook::Model {
    pub fn tables_made(&self) -> usize {
        self.tables_made
    }

    pub fn set_table_look<'a>(
        &mut self,
        key: impl Into<TableKey<'a>>,
        f: impl FnOnce(&mut Table),
    ) -> bool {
        match self.table_index(key.into()) {
            Some(ti) => {
                f(&mut self.tables[ti]);
                true
            }
            None => false,
        }
    }

    pub fn table_filter_on<'a>(&mut self, key: impl Into<TableKey<'a>>) -> bool {
        self.set_table_look(key, |t| t.show_filter = true)
    }
}
impl crate::workbook::Model {
    pub fn table_at(&self, addr: CellAddr) -> Option<&Table> {
        self.tables
            .iter()
            .find(|t| t.contains(addr.sheet, addr.row, addr.col))
    }
}
impl crate::workbook::Model {
    pub fn calc_columns_covered(&self, sheet: SheetId, rect: Rect) -> Vec<(TableId, String)> {
        let mut out = Vec::new();
        for t in self.tables.iter().filter(|t| t.sheet == sheet) {
            let (d0, d1) = t.data_rows();
            if rect.r0 > d0 || rect.r1 < d1 {
                continue;
            }
            for (idx, &is_calc) in t.calc.iter().enumerate() {
                let col = t.rect.c0 + idx as u32;
                if is_calc && (rect.c0..=rect.c1).contains(&col) {
                    out.push((t.id, t.columns[idx].to_lowercase()));
                }
            }
        }
        out
    }

    pub fn end_calc_columns(&mut self, cols: &[(TableId, String)]) {
        for (id, name) in cols {
            let Some(t) = self.tables.iter_mut().find(|t| t.id == *id) else {
                continue;
            };
            if let Some(idx) = t.columns.iter().position(|c| c.to_lowercase() == *name) {
                t.calc[idx] = false;
            }
            t.calc_key.retain(|(n, _)| n != name);
            t.calc_snap.retain(|(n, _)| n != name);
        }
    }
}
impl crate::workbook::Model {
    pub fn restore_table_totals_run(&mut self, name: &str, rect: xlcalc_core::address::Rect) {
        if let Some(t) = self
            .tables
            .iter_mut()
            .find(|t| xlcalc_core::text::eq_ordinal_ci(&t.name, name))
        {
            t.rect = rect;
            t.totals = true;
        }
    }
}
impl crate::workbook::Model {
    pub fn table_index(&self, key: TableKey<'_>) -> Option<usize> {
        self.tables.iter().position(|t| match key {
            TableKey::Name(name) => xlcalc_core::text::eq_ordinal_ci(&t.name, name),
            TableKey::Id(id) => t.id == id,
        })
    }
}
impl crate::workbook::Model {
    pub fn fill_fits(
        &self,
        fid: crate::workbook::FormulaId,
        sheet: SheetId,
        col: u32,
        rows: std::ops::RangeInclusive<u32>,
    ) -> bool {
        let root = &self.formula(fid).formula.root;

        if rows.is_empty() {
            return true;
        }
        let (r0, r1) = (*rows.start(), *rows.end());
        let ends: &[u32] = if r0 == r1 { &[r0] } else { &[r0, r1] };
        ends.iter().all(|&r| {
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
}
impl crate::workbook::Model {
    pub fn calc_snapshot(&self, t: &Table, idx: usize) -> Option<Arc<Formula>> {
        let name = t.columns.get(idx)?.to_lowercase();
        t.calc_snap
            .iter()
            .find(|(n, _)| *n == name)
            .map(|(_, f)| f.clone())
    }

    pub fn snapshot_calc_formula(&mut self, addr: CellAddr, fid: FormulaId) {
        let Some(ti) = self.tables.iter().position(|t| {
            let (d0, d1) = t.data_rows();
            t.sheet == addr.sheet
                && (d0..=d1).contains(&addr.row)
                && (t.rect.c0..=t.rect.c1).contains(&addr.col)
                && !(t.totals && addr.row == t.rect.r1)
        }) else {
            return;
        };
        let t = &self.tables[ti];
        let idx = (addr.col - t.rect.c0) as usize;
        if !t.calc.get(idx).copied().unwrap_or(false) {
            return;
        }
        let (d0, d1) = t.data_rows();
        let others = (d0..=d1).filter(|&r| r != addr.row).any(|r| {
            self.formula_at(CellAddr::new(addr.sheet, r, addr.col))
                .is_some()
        });
        if others {
            return;
        }
        let f = self.formula(fid).formula.clone();
        let mut has_ref = false;
        xlcalc_formula::edit_geom::map_refs(&f.root, &mut |_, _| {
            has_ref = true;
            None
        });
        if has_ref {
            return;
        }
        let name = t.columns[idx].to_lowercase();
        let snaps = &mut self.tables[ti].calc_snap;
        snaps.retain(|(n, _)| *n != name);
        snaps.push((name, f));
    }
}
impl crate::workbook::Model {
    pub fn table_headers_at(&self, sheet: SheetId, r0: u32) -> bool {
        self.tables
            .iter()
            .find(|t| t.sheet == sheet && t.rect.r0 == r0)
            .is_none_or(|t| t.headers)
    }
}
impl crate::workbook::Model {
    pub fn counted_row_format(
        &self,
        sheet: SheetId,
        c: u32,
        d0: u32,
        row: u32,
    ) -> Option<Arc<str>> {
        if row <= d0 {
            return None;
        }
        let need = (row - d0).min(3) as usize;
        let mut seen: Vec<(Arc<str>, usize)> = Vec::new();
        for r in row.saturating_sub(5).max(d0)..row {
            if let Some(f) = self.cellfmt.counted(CellAddr::new(sheet, r, c)) {
                if f.eq_ignore_ascii_case("general") {
                    continue;
                }
                match seen.iter_mut().find(|(g, _)| *g == f) {
                    Some(e) => e.1 += 1,
                    None => seen.push((f, 1)),
                }
            }
        }
        seen.into_iter().find(|(_, k)| *k >= need).map(|(f, _)| f)
    }

    pub fn header_row_format(
        &self,
        sheet: SheetId,
        c0: u32,
        c1: u32,
        row: u32,
    ) -> Option<Arc<str>> {
        let n = c1 - c0 + 1;
        let need = n.min(3) as usize;
        let mut seen: Vec<(Arc<str>, usize)> = Vec::new();
        for c in (c1 + 1).saturating_sub(5).max(c0)..=c1 {
            if let Some(f) = self.cellfmt.counted(CellAddr::new(sheet, row, c)) {
                if f.eq_ignore_ascii_case("general") {
                    continue;
                }
                match seen.iter_mut().find(|(g, _)| *g == f) {
                    Some(e) => e.1 += 1,
                    None => seen.push((f.clone(), 1)),
                }
            }
        }
        let found = seen.into_iter().find(|(_, k)| *k >= need).map(|(f, _)| f);
        if found.is_some() {
            return found;
        }

        let mut all: Option<Arc<str>> = None;
        for c in (c1 + 1).saturating_sub(5).max(c0)..=c1 {
            let f = self.cellfmt.fmt(CellAddr::new(sheet, row, c))?;
            if f.eq_ignore_ascii_case("general") || all.as_ref().is_some_and(|a| a != f) {
                return None;
            }
            all = Some(f.clone());
        }
        all
    }

    pub fn freeze_header_formats(&mut self, sheet: SheetId, at: u32, count: u32) {
        if !self.cellfmt.any() {
            return;
        }
        for ti in 0..self.tables.len() {
            let t = &self.tables[ti];
            let r = t.rect;
            if t.sheet != sheet || !t.headers || t.hdr_fmt.is_some() {
                continue;
            }
            if at > r.c1 || at + count <= r.c0 {
                continue;
            }
            let f = self.header_row_format(sheet, r.c0, r.c1, r.r0);
            self.tables[ti].hdr_fmt = Some(f);
        }
    }
}
impl crate::workbook::Model {
    pub fn extend_row_formats(&mut self, sheet: SheetId, rect: Rect) {
        if !self.cellfmt.any() {
            return;
        }
        let row = rect.r1;
        let d0 = rect.r0 + u32::from(self.table_headers_at(sheet, rect.r0));
        if row <= d0 {
            return;
        }
        let snap = self
            .tables
            .iter()
            .find(|t| t.sheet == sheet && t.rect.r0 == rect.r0 && t.rect.c0 == rect.c0)
            .map(|t| t.fmt_snap.clone())
            .unwrap_or_default();
        for c in rect.c0..=rect.c1 {
            let f = match snap.get((c - rect.c0) as usize) {
                Some(f) => f.clone(),
                None => self.counted_row_format(sheet, c, d0, row),
            };
            if let Some(f) = f {
                self.store_format(CellAddr::new(sheet, row, c), &f);
            }
        }
        if let Some(ti) = self
            .tables
            .iter()
            .position(|t| t.sheet == sheet && t.rect.r0 == rect.r0 && t.rect.c0 == rect.c0)
        {
            if !(self.tables[ti].totals && self.tables[ti].rect.r1 == row) {
                self.apply_col_dxf(ti, row, row);
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn init_col_dxf(&mut self, ti: usize, c: u32) {
        let t = &self.tables[ti];
        let (d0, d1) = t.data_rows();
        let sheet = t.sheet;
        let Some(name) = t.columns.get((c - t.rect.c0) as usize).cloned() else {
            return;
        };
        let first = self.number_format(CellAddr::new(sheet, d0, c)).to_string();

        if first.eq_ignore_ascii_case("general") {
            return;
        }
        if (d0 + 1..=d1).any(|r| self.number_format(CellAddr::new(sheet, r, c)) != first) {
            return;
        }
        let k = Table::auto_key(&name);
        let t = &mut self.tables[ti];
        t.dxf.retain(|(n, _)| *n != k);
        t.dxf.push((k, Arc::from(first.as_str())));
    }
}
impl crate::workbook::Model {
    pub fn apply_col_dxf(&mut self, ti: usize, r0: u32, r1: u32) {
        let t = &self.tables[ti];
        if t.dxf.is_empty() {
            return;
        }
        let sheet = t.sheet;
        let set: Vec<(u32, Arc<str>)> = (t.rect.c0..=t.rect.c1)
            .zip(t.columns.iter())
            .filter_map(|(c, n)| t.col_dxf(n).map(|f| (c, f)))
            .collect();
        for (c, f) in set {
            for r in r0..=r1 {
                self.store_format(CellAddr::new(sheet, r, c), &f);
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn note_pasted_col_formats(&mut self, sheet: SheetId, rect: Rect) {
        let mut set: Vec<(usize, String, Arc<str>)> = Vec::new();
        for (ti, t) in self.tables.iter().enumerate() {
            let (d0, d1) = t.data_rows();
            if t.sheet != sheet
                || rect.r0 > d0
                || rect.r1 < d1
                || rect.c1 < t.rect.c0
                || rect.c0 > t.rect.c1
            {
                continue;
            }
            for c in rect.c0.max(t.rect.c0)..=rect.c1.min(t.rect.c1) {
                let first = self.number_format(CellAddr::new(sheet, d0, c)).to_string();
                if first.eq_ignore_ascii_case("general")
                    || (d0 + 1..=d1)
                        .any(|r| self.number_format(CellAddr::new(sheet, r, c)) != first)
                {
                    continue;
                }
                let k = Table::auto_key(&t.columns[(c - t.rect.c0) as usize]);
                set.push((ti, k, Arc::from(first.as_str())));
            }
        }
        for (ti, k, f) in set {
            let t = &mut self.tables[ti];
            t.dxf.retain(|(n, _)| *n != k);
            t.dxf.push((k, f));
        }
    }

    pub fn note_table_col_formats(&mut self, sheet: SheetId, rect: Rect, fmt: &str) {
        let fmt: Arc<str> = Arc::from(if fmt.eq_ignore_ascii_case("general") {
            "General"
        } else {
            fmt
        });
        for t in self.tables.iter_mut().filter(|t| t.sheet == sheet) {
            let (d0, d1) = t.data_rows();
            if rect.r0 > d0 || rect.r1 < d1 || rect.c1 < t.rect.c0 || rect.c0 > t.rect.c1 {
                continue;
            }
            for c in rect.c0.max(t.rect.c0)..=rect.c1.min(t.rect.c1) {
                let k = Table::auto_key(&t.columns[(c - t.rect.c0) as usize]);
                t.dxf.retain(|(n, _)| *n != k);
                t.dxf.push((k, fmt.clone()));
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn insert_row_formats(&mut self, ti: usize, new: (u32, u32)) {
        if !self.cellfmt.any() {
            return;
        }
        let t = &self.tables[ti];
        let (sheet, rect) = (t.sheet, t.rect);
        let (d0, d1) = t.data_rows();
        let old: Vec<u32> = (d0..=d1).filter(|r| *r < new.0 || *r > new.1).collect();
        let n = old.len();
        if n == 0 {
            return;
        }
        let need = n.min(3);

        let first = new.0 == d0;
        for c in rect.c0..=rect.c1 {
            if first {
                break;
            }
            let mut seen: Vec<(Arc<str>, usize)> = Vec::new();

            for &r in &old[n.saturating_sub(5)..] {
                if let Some(f) = self.cellfmt.counted(CellAddr::new(sheet, r, c)) {
                    if f.eq_ignore_ascii_case("general") {
                        continue;
                    }
                    match seen.iter_mut().find(|(g, _)| *g == f) {
                        Some(e) => e.1 += 1,
                        None => seen.push((f, 1)),
                    }
                }
            }
            if let Some((f, _)) = seen.into_iter().find(|(_, k)| *k >= need) {
                for r in new.0..=new.1 {
                    self.store_format(CellAddr::new(sheet, r, c), &f);
                }
            }
        }
        self.apply_col_dxf(ti, new.0, new.1);
    }
}
impl crate::workbook::Model {
    pub fn totals_pending(&self, sheet: SheetId, rect: Rect) -> bool {
        self.tables
            .iter()
            .any(|t| t.sheet == sheet && t.tot_snap.is_some() && t.rect.intersects(&rect))
    }
}
impl crate::workbook::Model {
    pub fn record_header(&self, cache: &mut HdrCache, ti: usize, j: usize, count: bool) -> bool {
        let col = cache.c0 + j as u32;
        let Some(sh) = self.sheet(cache.sheet) else {
            return false;
        };
        let name = &self.tables[ti].columns[j];
        let (key, ok) = match sh.cells.get(cache.row, col) {
            Some(Entry::Const(Value::Text(t))) => {
                (Some(fold_key(t)), !t.is_empty() && **t == **name)
            }
            Some(Entry::Const(_)) => (None, false),
            Some(Entry::Formula(_)) => return false,
            None if sh.spills.owner_of(cache.row, col).is_some() => return false,
            None => (None, false),
        };
        if let (Some(k), true) = (&key, count) {
            cache.shown.add(k.clone(), col);
        }
        cache.keys[j] = key;
        cache.ok[j] = ok;
        if !ok {
            cache.bad += 1;
        }
        true
    }

    pub fn build_hdr_cache(&mut self, ti: usize) -> Option<Box<HdrCache>> {
        let row = self.tables[ti].header_row()?;
        let (sheet, c0) = (self.tables[ti].sheet, self.tables[ti].rect.c0);
        let n = self.tables[ti].columns.len();
        if self.ext_const_closed(sheet) {
            return None;
        }
        let mut cache = Box::new(HdrCache {
            ti,
            sheet,
            row,
            c0,
            shown: Shown::default(),
            keys: vec![None; n],
            ok: vec![false; n],
            bad: 0,
        });
        for j in 0..n {
            if !self.record_header(&mut cache, ti, j, true) {
                return None;
            }
        }
        self.sheet_mut(sheet)?.cells.watch_row(row);
        Some(cache)
    }
}

pub fn next_header_name(prev: &str, columns: &[String]) -> Option<String> {
    let cand = crate::autofill_smart::smart_fill_next(prev)
        .filter(|c| !xlcalc_core::text::eq_ordinal_ci(c, prev))?;
    let taken = |c: &str| {
        columns
            .iter()
            .any(|o| xlcalc_core::text::eq_ordinal_ci(o, c))
    };
    if !taken(&cand) {
        return Some(cand);
    }
    (2..).map(|k| format!("{prev}{k}")).find(|c| !taken(c))
}
