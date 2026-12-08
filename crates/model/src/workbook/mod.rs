pub use dirty::{DirtyIndex, Page, PAGE_ROWS};
use rustc_hash::FxHashMap;
use std::fmt;
use std::sync::{Arc, Mutex};
use xlcalc_core::address::{CellAddr, Rect, SheetId};

use xlcalc_core::datetime::DateSystem;
use xlcalc_formula::formula::{self, CompileCtx, Formula, SheetResolver};

use xlcalc_core::locale::Locale;
use xlcalc_core::{Text, Value};
use xlcalc_fnlib::input;

pub use names::{NameDef, Names};
use precs::Prec;

pub use spill::{SpillIndex, SpillSource};
pub use store::{CellStore, Entry, StampSource, BLOCK, BLOCK_BITS};
pub use track::TrackId;
pub mod api;
pub(crate) mod dirty;
pub mod ext;
pub mod ext_lbl;
pub(crate) mod names;
pub mod pivot_build;
pub mod pivot_data;
pub mod pivot_query;
pub mod precs;
pub mod sheetops;
pub mod slicer_data;
pub mod slicer_model;
pub(crate) mod spill;
pub(crate) mod store;
pub mod store_cache;
pub mod tables;
pub mod tables_plain;
pub mod template;
pub(crate) mod track;

pub type FormulaId = u32;

#[derive(Clone, Default, Debug)]
pub struct FidSet(pub Vec<u64>);
impl FidSet {
    #[inline]
    pub fn contains(&self, fid: &FormulaId) -> bool {
        self.0
            .get((*fid >> 6) as usize)
            .is_some_and(|w| w & (1 << (*fid & 63)) != 0)
    }

    pub fn insert(&mut self, fid: FormulaId) {
        let i = (fid >> 6) as usize;
        if i >= self.0.len() {
            self.0.resize(i + 1, 0);
        }
        self.0[i] |= 1 << (fid & 63);
    }

    pub fn clear(&mut self) {
        self.0.clear();
    }
}
impl FromIterator<FormulaId> for FidSet {
    fn from_iter<I: IntoIterator<Item = FormulaId>>(iter: I) -> Self {
        let mut s = FidSet::default();
        for f in iter {
            s.insert(f);
        }
        s
    }
}

pub const MAX_ARRAY_CELLS: u64 = 536_870_912 / 10;

pub const ABANDON_CELLS: u64 = 536_870_912 / 10;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CalcMode {
    Automatic,

    Manual,
}

#[derive(Clone, Debug)]
pub struct Settings {
    pub mode: CalcMode,

    pub iteration: bool,

    pub max_iterations: u32,

    pub max_change: f64,

    pub date_system: DateSystem,

    pub date_compat: bool,

    pub threads: usize,

    pub except_tables: bool,

    pub multi_threaded: bool,

    pub force_full: bool,

    pub force_full_seen: bool,
}
impl Default for Settings {
    fn default() -> Self {
        Settings {
            mode: CalcMode::Automatic,
            iteration: false,
            max_iterations: 100,
            max_change: 0.001,
            date_system: DateSystem::D1900,
            date_compat: true,
            threads: 0,
            except_tables: false,
            multi_threaded: true,
            force_full: false,
            force_full_seen: false,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum SheetState {
    #[default]
    Visible,

    Hidden,

    VeryHidden,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum SheetKind {
    #[default]
    Worksheet,

    Chart,

    Macro,

    MacroIntl,

    Module,

    Dialog,
}
impl SheetKind {
    pub fn is_macro(self) -> bool {
        matches!(self, SheetKind::Macro | SheetKind::MacroIntl)
    }
}

pub struct Sheet {
    pub id: SheetId,

    pub name: String,

    pub state: SheetState,

    pub kind: SheetKind,

    pub cells: CellStore,

    pub spills: SpillIndex,

    pub dirty: DirtyIndex,
}
impl Sheet {
    pub fn used_bounds(&self) -> Option<Rect> {
        match (self.cells.bounds(), self.spills.bounds()) {
            (Some(a), Some(b)) => Some(a.union_bounds(&b)),
            (Some(a), None) | (None, Some(a)) => Some(a),
            (None, None) => None,
        }
    }

    pub fn entries(&self) -> impl Iterator<Item = (u32, u32, &Entry)> + '_ {
        self.cells.iter()
    }

    pub fn entries_in(&self, rect: Rect) -> impl Iterator<Item = (u32, u32, &Entry)> + '_ {
        self.cells.iter_rect(rect)
    }

    pub fn cell_count(&self) -> usize {
        self.cells.len()
    }

    #[inline]
    pub fn bounded(&self, rect: &Rect) -> Option<Rect> {
        let used = match (self.cells.bounds(), self.spills.bounds()) {
            (Some(a), Some(b)) => a.union_bounds(&b),
            (Some(a), None) | (None, Some(a)) => a,
            (None, None) => return None,
        };
        rect.intersection(&used)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
#[repr(C)]
pub struct Hot {
    pub seq: i64,

    pub circular_pass: u32,

    sheet: u32,
    row: u32,

    col: u16,

    pub live: bool,

    pub dirty: bool,

    pub on_stack: bool,

    pub active: bool,

    pub spill_kept: bool,

    pub spill_src: bool,

    pub member_retry: bool,

    shape: u8,

    volatile: bool,

    class: u8,
}

impl Hot {
    pub const SHAPE_VALUE_ARRAY: u8 = 1;

    pub const SHAPE_SPILL: u8 = 2;

    pub const SHAPE_ARRAY: u8 = 4;

    pub const SHAPE_PARTIAL: u8 = 8;

    #[inline]
    pub fn shape(&self) -> u8 {
        self.shape
    }

    #[inline]
    pub fn shaped(&self) -> bool {
        self.shape != 0
    }

    #[inline]
    pub fn spills(&self) -> bool {
        self.shape & Self::SHAPE_SPILL != 0
    }

    #[inline]
    pub fn legacy_array(&self) -> bool {
        self.shape & Self::SHAPE_ARRAY != 0
    }

    #[inline]
    pub fn volatile(&self) -> bool {
        self.volatile
    }

    #[inline]
    pub fn class(&self) -> u8 {
        self.class
    }

    #[inline]
    pub fn addr(&self) -> CellAddr {
        CellAddr::new(SheetId(self.sheet), self.row, self.col as u32)
    }

    pub fn at_seq(seq: i64) -> Hot {
        Hot {
            seq,
            ..Hot::default()
        }
    }

    #[inline]
    fn sync(&mut self, cell: &FormulaCell) {
        let a = cell.addr;
        debug_assert!(
            a.col < xlcalc_core::address::MAX_COLS,
            "column {} in range",
            a.col
        );
        self.sheet = a.sheet.0;
        self.row = a.row;
        self.col = a.col as u16;
        self.shape = cell.shape();
    }
}

#[cfg(debug_assertions)]
pub struct FusedGuard {
    owner: Box<[std::sync::atomic::AtomicU64]>,
}

#[cfg(debug_assertions)]
impl FusedGuard {
    pub fn new(slots: usize, level: impl IntoIterator<Item = FormulaId>) -> FusedGuard {
        let owner: Box<[std::sync::atomic::AtomicU64]> = (0..slots)
            .map(|_| std::sync::atomic::AtomicU64::new(0))
            .collect();
        for f in level {
            owner[f as usize].store(1, std::sync::atomic::Ordering::Relaxed);
        }
        FusedGuard { owner }
    }

    fn tag() -> u64 {
        use std::hash::{Hash, Hasher};
        let mut h = std::collections::hash_map::DefaultHasher::new();
        std::thread::current().id().hash(&mut h);
        h.finish() | 2
    }

    pub fn claim(&self, fid: FormulaId) -> u64 {
        let o = &self.owner[fid as usize];
        let was = o.swap(Self::tag(), std::sync::atomic::Ordering::Relaxed);
        assert_eq!(was, 1, "formula {fid} of the level is taken once");
        was
    }

    pub fn release(&self, fid: FormulaId, was: u64) {
        self.owner[fid as usize].store(was, std::sync::atomic::Ordering::Relaxed);
    }

    pub fn next_level(
        &self,
        done: impl IntoIterator<Item = FormulaId>,
        next: impl IntoIterator<Item = FormulaId>,
    ) {
        for f in done {
            self.owner[f as usize].store(0, std::sync::atomic::Ordering::Relaxed);
        }
        for f in next {
            self.owner[f as usize].store(1, std::sync::atomic::Ordering::Relaxed);
        }
    }

    #[inline]
    fn check(&self, fid: FormulaId) {
        let o = self.owner[fid as usize].load(std::sync::atomic::Ordering::Relaxed);
        assert!(
            o == 0 || o == Self::tag(),
            "formula {fid} of a fused level read by another thread"
        );
    }
}

pub struct FormulaMut<'a> {
    cell: &'a mut FormulaCell,
    hot: &'a mut Hot,
    cold: &'a mut FormulaCold,

    was: *const Formula,
}

impl FormulaMut<'_> {
    #[inline]
    pub fn hot(&mut self) -> &mut Hot {
        self.hot
    }

    #[inline]
    pub fn parts(&mut self) -> (&mut FormulaCell, &mut Hot) {
        (self.cell, self.hot)
    }

    #[inline]
    pub fn cold(&mut self) -> &mut FormulaCold {
        self.cold
    }

    pub fn set_text(&mut self, text: String) {
        self.cold.text = FormulaText::Printed(text);
    }
}

pub struct ValueMut<'a> {
    cell: &'a mut FormulaCell,
    hot: &'a mut Hot,
}

impl ValueMut<'_> {
    #[inline]
    pub fn value(&mut self) -> &mut Value {
        &mut self.cell.value
    }

    #[inline]
    pub fn set_stored(&mut self, stores: u64) {
        self.cell.stored = stores;
    }

    #[inline]
    pub fn hot(&mut self) -> &mut Hot {
        self.hot
    }
}

impl Drop for ValueMut<'_> {
    #[inline]
    fn drop(&mut self) {
        let array = matches!(self.cell.value, Value::Array(_));
        self.hot.shape =
            (self.hot.shape & !Hot::SHAPE_VALUE_ARRAY) | (array as u8 * Hot::SHAPE_VALUE_ARRAY);
    }
}

impl std::ops::Deref for FormulaMut<'_> {
    type Target = FormulaCell;
    #[inline]
    fn deref(&self) -> &FormulaCell {
        self.cell
    }
}

impl std::ops::DerefMut for FormulaMut<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut FormulaCell {
        self.cell
    }
}

impl Drop for FormulaMut<'_> {
    #[inline]
    fn drop(&mut self) {
        self.hot.sync(self.cell);
        if !std::ptr::eq(Arc::as_ptr(&self.cell.formula), self.was) {
            self.hot.class = 0;
        }
    }
}

#[repr(C, align(64))]
pub struct FormulaCell {
    pub addr: CellAddr,

    pub stored: u64,

    pub value: Value,

    pub formula: Arc<Formula>,

    pub partial: Option<Box<PartialCirc>>,

    pub array: Option<(u32, u32)>,

    pub spill: Option<Rect>,
    pub precedents: precs::Precs,
}

const _: () = {
    assert!(std::mem::size_of::<FormulaCell>() == 128);
    assert!(std::mem::size_of::<Option<FormulaCell>>() == 128);
    assert!(std::mem::size_of::<Hot>() == 32);
    assert!(std::mem::offset_of!(FormulaCell, addr) == 0);
    assert!(std::mem::offset_of!(FormulaCell, stored) == 16);
    assert!(std::mem::offset_of!(FormulaCell, value) == 24);
    assert!(std::mem::offset_of!(FormulaCell, formula) == 48);
    assert!(std::mem::offset_of!(FormulaCell, partial) == 56);
    assert!(std::mem::offset_of!(FormulaCell, array) == 64);
    assert!(std::mem::offset_of!(FormulaCell, spill) == 76);
    assert!(std::mem::offset_of!(FormulaCell, precedents) == 96);
};

#[derive(Clone, Debug)]
pub struct FormulaCold {
    pub text: FormulaText,

    pub born: i64,

    pub share: Option<u32>,

    pub legacy_entry: bool,
}

impl Default for FormulaCold {
    fn default() -> Self {
        FormulaCold {
            text: FormulaText::Printed(String::new()),
            born: 0,
            share: None,
            legacy_entry: false,
        }
    }
}

#[derive(Clone, Debug)]
pub enum FormulaText {
    Printed(String),

    Pure,

    Shadow(String),
}
impl FormulaText {
    pub fn into_string(
        self,
        model: &Model,
        hd: Option<&xlcalc_formula::formula_print::HostDisplay>,
        root: &formula::Node,
        host: CellAddr,
    ) -> String {
        match self {
            FormulaText::Printed(s) | FormulaText::Shadow(s) => s,
            FormulaText::Pure => model.print_node(hd, root, host),
        }
    }
}
impl From<String> for FormulaText {
    fn from(s: String) -> Self {
        FormulaText::Printed(s)
    }
}
impl FormulaCell {
    #[inline]
    pub fn shape(&self) -> u8 {
        (matches!(self.value, Value::Array(_)) as u8 * Hot::SHAPE_VALUE_ARRAY)
            | (self.spill.is_some() as u8 * Hot::SHAPE_SPILL)
            | (self.array.is_some() as u8 * Hot::SHAPE_ARRAY)
            | (self.partial.is_some() as u8 * Hot::SHAPE_PARTIAL)
    }
}

#[derive(Clone, Debug)]
pub struct PartialCirc {
    pub pass: u32,

    pub mask: Vec<bool>,

    pub sources: Vec<FormulaId>,

    pub tries: u8,
}
impl FormulaCell {
    pub fn is_legacy_array(&self) -> bool {
        self.array.is_some()
    }

    #[inline]
    pub fn value_at(&self, row: u32, col: u32) -> Value {
        if let (Some(rect), Value::Array(a)) = (self.spill, &self.value) {
            if rect.contains(row, col) {
                return a.get(row - rect.r0, col - rect.c0).clone();
            }
            return Value::Blank;
        }
        if row == self.addr.row && col == self.addr.col {
            match &self.value {
                Value::Array(a) => a.data[0].clone(),
                v => v.clone(),
            }
        } else {
            Value::Blank
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum EditError {
    Parse(xlcalc_parser::ParseError),

    Compile(String),

    NoSuchSheet,

    NoVisibleSheet,

    BadName(String),

    DuplicateSheet(String),

    Locked,

    OutOfScope(&'static str),

    OffGrid,
}
impl fmt::Display for EditError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            EditError::Parse(e) => write!(f, "formula error: {e}"),
            EditError::Compile(e) => write!(f, "formula error: {e}"),
            EditError::NoSuchSheet => f.write_str("no such sheet"),
            EditError::NoVisibleSheet => {
                f.write_str("a workbook must contain at least one visible worksheet")
            }
            EditError::BadName(n) => write!(f, "invalid name '{n}'"),
            EditError::DuplicateSheet(n) => write!(f, "a sheet named '{n}' already exists"),
            EditError::Locked => f.write_str("cell is locked"),
            EditError::OutOfScope(what) => write!(f, "out of scope: {what}"),
            EditError::OffGrid => f.write_str("cell is outside the sheet"),
        }
    }
}
impl std::error::Error for EditError {}

pub struct Model {
    pub(crate) stamps: StampSource,

    pub session: Session,
    pub sheets: Vec<Sheet>,

    pub ext_sheets: Vec<Sheet>,
    pub ext: ext::ExtCell,
    pub next_sheet: u32,

    pub file_load: bool,
    pub formulas: Vec<Option<FormulaCell>>,

    pub hot: Vec<Hot>,

    pub cold: Vec<FormulaCold>,

    pub fill_memo: Vec<tables::FillMemo>,

    pub key_cache: store_cache::KeyCache,
    pub free: Vec<FormulaId>,

    pub names: Names,

    pub settings: Settings,

    pub locale: Locale,

    pub tables: Vec<tables::Table>,

    pub tables_made: usize,

    pub next_table_id: u64,

    pub next_column_id: u64,

    pub cellfmt: crate::cellfmt::CellFormats,

    pub data_tables: Vec<crate::datatable::DataTable>,

    pub merges: crate::merge::Merges,

    pub object_formulas:
        FxHashMap<(SheetId, u32, crate::objfmla::ObjFmla), xlcalc_formula::formula::Node>,

    pub arrays_seen: bool,

    pub apostrophe: FxHashMap<CellAddr, Text>,

    pub views: FxHashMap<SheetId, crate::view::SheetView>,

    pub pivot_layouts: Vec<pivot_data::PivotLayout>,

    pub templates: template::Templates,

    pub next_share: u32,

    pub(crate) doc: crate::doc::DocData,

    #[cfg(debug_assertions)]
    pub fused_guard: Option<FusedGuard>,
}

pub struct Session {
    pub active: SheetId,
    pub selection: FxHashMap<SheetId, Selection>,

    pub fill_selected: FxHashMap<SheetId, (u32, u32)>,

    pub copy_mark: Option<(SheetId, Rect, bool)>,

    pub rows_over_header: bool,

    pub last_format: LastFormat,

    pub keep_corners: bool,

    pub directory: String,
}

#[derive(Clone, Debug)]
pub struct LastFormat(pub Arc<Mutex<Option<String>>>);
impl Default for LastFormat {
    fn default() -> LastFormat {
        LastFormat(Arc::new(Mutex::new(Some("General".into()))))
    }
}
impl LastFormat {
    pub fn lock(&self) -> std::sync::MutexGuard<'_, Option<String>> {
        self.0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    #[inline]
    pub fn get(&self) -> Option<String> {
        self.lock().clone()
    }

    pub fn set(&self, fmt: Option<String>) {
        *self.lock() = fmt;
    }

    pub fn take(&self) -> Option<String> {
        self.lock().take()
    }

    pub fn is(&self, other: &LastFormat) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Selection {
    pub areas: Vec<Rect>,

    pub active: (u32, u32),
}
impl Selection {
    pub fn cell(row: u32, col: u32) -> Selection {
        Selection {
            areas: vec![Rect::cell(row, col)],
            active: (row, col),
        }
    }

    pub fn of(areas: &[Rect]) -> Selection {
        let first = areas.first().copied().unwrap_or(Rect::cell(0, 0));
        Selection {
            areas: if areas.is_empty() {
                vec![first]
            } else {
                areas.to_vec()
            },
            active: (first.r0, first.c0),
        }
    }

    pub fn contains(&self, row: u32, col: u32) -> bool {
        self.areas.iter().any(|a| a.contains(row, col))
    }
}

pub trait HostNames: Send + Sync {
    fn bind(&self, _name: &str) -> Option<String> {
        None
    }

    fn display(&self, _key: &str) -> Option<String> {
        None
    }
}

#[derive(Clone, Copy, Default)]
pub struct CompileEnv<'a> {
    pub function_host: Option<&'a dyn HostNames>,
    pub eager_text: bool,
    pub mode: formula::CompileMode,
}
pub struct Resolve<'a> {
    pub model: &'a Model,
    pub env: CompileEnv<'a>,
    pub host: CellAddr,
}
impl SheetResolver for Resolve<'_> {
    fn ext_sheet(&self, book: &str, sheet: &str) -> Option<SheetId> {
        self.model.ext_resolve(book, sheet).ok()
    }

    fn ext_book(&self, book: &str) -> bool {
        self.model.ext_touch_book(book)
    }

    fn ext_name(
        &self,
        sheet: xlcalc_formula::formula::SheetRef,
        key: &str,
    ) -> xlcalc_formula::formula::SheetRef {
        self.model.ext_bind_name(sheet, key)
    }

    fn sheet_id(&self, name: &str) -> Option<SheetId> {
        self.model
            .sheets
            .iter()
            .find(|s| xlcalc_core::text::eq_sheet_name(&s.name, name))
            .map(|s| s.id)
    }

    fn is_chart_sheet(&self, id: SheetId) -> bool {
        self.model
            .sheet(id)
            .is_some_and(|s| s.kind == SheetKind::Chart)
    }

    fn macro_host(&self) -> bool {
        self.env.mode.force_macro
            || self
                .model
                .sheet(self.host.sheet)
                .is_some_and(|s| s.kind.is_macro())
    }

    fn table(&self, name: Option<&str>) -> Option<(String, Vec<String>)> {
        let t = match name {
            Some(n) => self.model.table_by_name(n),
            None => self.model.table_at(self.host),
        }?;
        Some((t.name.clone(), t.columns.clone()))
    }

    fn bind_function(&self, name: &str) -> Option<String> {
        self.env.function_host?.bind(name)
    }

    fn name_exists(&self, name: &str) -> bool {
        self.model
            .names
            .lookup(&xlcalc_core::text::name_key(name), self.host.sheet)
            .is_some()
    }
}
impl crate::workbook::Model {
    pub fn stamps(&self) -> &StampSource {
        &self.stamps
    }
}
impl crate::workbook::Model {
    pub fn set_name_macro_type(&mut self, key: &str, scope: Option<SheetId>, t: Option<i32>) {
        self.names.note_definition(key, scope);
        self.names.set_macro_type(key, scope, t);
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn sheet(&self, id: SheetId) -> Option<&Sheet> {
        if id.0 >= xlcalc_formula::formula::EXT_BASE {
            return self.ext_sheets.iter().find(|s| s.id == id);
        }

        let guess = (id.0 as usize).wrapping_sub(1);
        match self.sheets.get(guess) {
            Some(s) if s.id == id => Some(s),
            _ => self.sheets.iter().find(|s| s.id == id),
        }
    }

    #[inline]
    pub fn sheet_mut(&mut self, id: SheetId) -> Option<&mut Sheet> {
        if id.0 >= xlcalc_formula::formula::EXT_BASE {
            return self.ext_sheets.iter_mut().find(|s| s.id == id);
        }
        let guess = (id.0 as usize).wrapping_sub(1);
        if self.sheets.get(guess).is_some_and(|s| s.id == id) {
            return self.sheets.get_mut(guess);
        }
        self.sheets.iter_mut().find(|s| s.id == id)
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn sheet_by_name(&self, name: &str) -> Option<&Sheet> {
        self.sheets
            .iter()
            .find(|s| xlcalc_core::text::eq_sheet_name(&s.name, name))
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn sheet_position(&self, id: SheetId) -> Option<usize> {
        self.sheets.iter().position(|s| s.id == id)
    }

    #[inline]
    pub fn sheet_at(&self, i: usize) -> &Sheet {
        &self.sheets[i]
    }

    #[inline]
    pub fn doc(&self) -> &crate::doc::DocData {
        &self.doc
    }

    #[inline]
    pub fn doc_mut(&mut self) -> &mut crate::doc::DocData {
        &mut self.doc
    }

    pub fn sheet_count(&self) -> usize {
        self.sheets.len()
    }

    pub fn sheets(&self) -> impl Iterator<Item = &Sheet> {
        self.sheets.iter()
    }

    #[inline]
    pub fn formula(&self, fid: FormulaId) -> &FormulaCell {
        #[cfg(debug_assertions)]
        if let Some(g) = &self.fused_guard {
            g.check(fid);
        }
        self.formulas[fid as usize]
            .as_ref()
            .expect("live formula id")
    }

    #[inline]
    pub fn formula_mut(&mut self, fid: FormulaId) -> FormulaMut<'_> {
        self.note_formula_value(fid);
        self.formula_mut_quiet(fid)
    }

    #[inline]
    pub fn formula_value_mut(&mut self, fid: FormulaId) -> ValueMut<'_> {
        ValueMut {
            cell: self.formulas[fid as usize]
                .as_mut()
                .expect("live formula id"),
            hot: &mut self.hot[fid as usize],
        }
    }

    #[inline]
    pub fn formula_mut_quiet(&mut self, fid: FormulaId) -> FormulaMut<'_> {
        let cell = self.formulas[fid as usize]
            .as_mut()
            .expect("live formula id");
        FormulaMut {
            was: Arc::as_ptr(&cell.formula),
            cell,
            hot: &mut self.hot[fid as usize],
            cold: &mut self.cold[fid as usize],
        }
    }

    pub fn note_formula_value(&mut self, fid: FormulaId) {
        let Some(Some(f)) = self.formulas.get(fid as usize) else {
            return;
        };
        let a = f.addr;
        if let Some(sh) = self.sheet_mut(a.sheet) {
            sh.cells.note_value(a.row, a.col);
        }
    }
}
impl crate::workbook::Model {
    pub fn formula_ids(&self) -> impl Iterator<Item = FormulaId> + '_ {
        self.hot
            .iter()
            .enumerate()
            .filter(|(_, h)| h.live)
            .map(|(i, _)| i as FormulaId)
    }

    #[inline]
    pub fn hot(&self, fid: FormulaId) -> &Hot {
        #[cfg(debug_assertions)]
        if let Some(g) = &self.fused_guard {
            g.check(fid);
        }
        &self.hot[fid as usize]
    }

    #[inline]
    pub fn hot_mut(&mut self, fid: FormulaId) -> &mut Hot {
        &mut self.hot[fid as usize]
    }

    #[inline]
    pub fn cold(&self, fid: FormulaId) -> &FormulaCold {
        &self.cold[fid as usize]
    }

    #[inline]
    pub fn cold_mut(&mut self, fid: FormulaId) -> &mut FormulaCold {
        &mut self.cold[fid as usize]
    }

    pub fn formula_text(
        &self,
        fid: FormulaId,
        hd: Option<&xlcalc_formula::formula_print::HostDisplay>,
    ) -> std::borrow::Cow<'_, str> {
        let cell = self.formula(fid);
        match &self.cold[fid as usize].text {
            FormulaText::Printed(s) => s.as_str().into(),
            FormulaText::Pure => self.print_node(hd, &cell.formula.root, cell.addr).into(),
            FormulaText::Shadow(s) => {
                let now = self.print_node(hd, &cell.formula.root, cell.addr);
                assert_eq!(
                    *s, now,
                    "lazy formula text differs from the entered print at {:?}",
                    cell.addr
                );
                s.as_str().into()
            }
        }
    }

    pub fn put_formula(
        &mut self,
        slot: Option<FormulaId>,
        cell: FormulaCell,
        cold: FormulaCold,
        mut hot: Hot,
    ) -> FormulaId {
        hot.live = true;
        hot.volatile = false;
        hot.class = 0;
        hot.sync(&cell);
        match slot {
            Some(fid) => {
                self.formulas[fid as usize] = Some(cell);
                self.hot[fid as usize] = hot;
                self.cold[fid as usize] = cold;
                fid
            }
            None => {
                self.formulas.push(Some(cell));
                self.hot.push(hot);
                self.cold.push(cold);
                (self.formulas.len() - 1) as FormulaId
            }
        }
    }

    #[inline]
    pub fn set_volatile(&mut self, fid: FormulaId, on: bool) {
        if let Some(h) = self.hot.get_mut(fid as usize).filter(|h| h.live) {
            h.volatile = on;
        }
    }

    pub fn clear_volatile(&mut self) {
        for h in &mut self.hot {
            h.volatile = false;
        }
    }

    #[inline]
    pub fn set_class(&mut self, fid: FormulaId, class: u8) {
        if let Some(h) = self.hot.get_mut(fid as usize).filter(|h| h.live) {
            h.class = class;
        }
    }

    pub fn take_formula(&mut self, fid: FormulaId) -> Option<(FormulaCell, FormulaCold)> {
        self.hot[fid as usize] = Hot::default();
        let cold = std::mem::take(&mut self.cold[fid as usize]);
        self.formulas[fid as usize].take().map(|c| (c, cold))
    }

    pub fn hot_mismatch(&self) -> Option<String> {
        if self.hot.len() != self.formulas.len() {
            return Some(format!(
                "the state table has {} records for {} formula slots",
                self.hot.len(),
                self.formulas.len()
            ));
        }
        if self.cold.len() != self.formulas.len() {
            return Some(format!(
                "the cold table has {} records for {} formula slots",
                self.cold.len(),
                self.formulas.len()
            ));
        }
        self.formulas
            .iter()
            .zip(&self.hot)
            .position(|(f, h)| match f {
                Some(c) => !h.live || h.addr() != c.addr || h.shape != c.shape(),
                None => *h != Hot::default(),
            })
            .map(|i| {
                format!(
                    "formula slot {i}: state record {:?} for the cell at {:?}",
                    self.hot[i],
                    self.formulas[i].as_ref().map(|c| c.addr)
                )
            })
    }
}

pub enum CellRead {
    Done(Value),

    Formula(FormulaId, u32, u32),
}
impl crate::workbook::Model {
    pub fn value(&self, addr: CellAddr) -> Value {
        match self.read_cell(addr) {
            CellRead::Done(v) => v,
            CellRead::Formula(fid, row, col) => self.formula(fid).value_at(row, col),
        }
    }

    pub fn read_cell(&self, addr: CellAddr) -> CellRead {
        let Some(sh) = self.sheet(addr.sheet) else {
            return CellRead::Done(Value::Blank);
        };
        let (mut row, mut col) = (addr.row, addr.col);
        let fid = match sh.cells.get(addr.row, addr.col) {
            Some(Entry::Const(_)) if self.ext_const_closed(addr.sheet) => {
                return CellRead::Done(Value::Error(xlcalc_core::XlError::REF))
            }
            Some(Entry::Const(v)) => return CellRead::Done(v.clone()),
            Some(Entry::Formula(fid)) => *fid,
            None => match sh.spills.owner_of(addr.row, addr.col) {
                Some(fid) => {
                    match sh.spills.source(fid, row, col) {
                        Some(spill::SpillSource::Zero) => {
                            return CellRead::Done(Value::Number(0.0))
                        }
                        Some(spill::SpillSource::Value(v)) => return CellRead::Done(v),
                        Some(spill::SpillSource::At(r, c)) => (row, col) = (r, c),
                        None => {}
                    }
                    fid
                }
                None => return CellRead::Done(Value::Blank),
            },
        };
        CellRead::Formula(fid, row, col)
    }
}
impl crate::workbook::Model {
    pub fn has_own_entry(&self, addr: CellAddr) -> bool {
        self.sheet(addr.sheet)
            .is_some_and(|s| s.cells.get(addr.row, addr.col).is_some())
    }

    #[inline]
    pub fn formula_at(&self, addr: CellAddr) -> Option<FormulaId> {
        match self.sheet(addr.sheet)?.cells.get(addr.row, addr.col)? {
            Entry::Formula(fid) => Some(*fid),
            _ => None,
        }
    }
}
impl crate::workbook::Model {
    pub fn spill_anchor(&self, addr: CellAddr) -> Option<CellAddr> {
        let sh = self.sheet(addr.sheet)?;
        let fid = match sh.cells.get(addr.row, addr.col) {
            Some(Entry::Formula(f)) => *f,
            Some(_) => return None,
            None => sh.spills.owner_of(addr.row, addr.col)?,
        };
        let f = self.formula(fid);
        f.spill.map(|_| f.addr)
    }
}
impl crate::workbook::Model {
    pub fn precedents(&self, addr: CellAddr) -> Vec<String> {
        let Some(fid) = self.formula_at(addr) else {
            return vec![];
        };
        let name = |s: SheetId| {
            self.sheet(s)
                .map(|s| s.name.clone())
                .unwrap_or_else(|| "#REF".into())
        };
        self.formula(fid)
            .precedents
            .iter()
            .map(|p| match p {
                Prec::Cell(s, r, c) => format!("{}!{}", name(*s), Rect::cell(*r, *c).a1()),
                Prec::Range(s, rect) => format!("{}!{}", name(*s), rect.a1()),
                Prec::Name(k) => match k.strip_prefix("\u{1}TABLE:") {
                    Some(t) => format!(
                        "table {}",
                        self.table_by_name(t).map_or(t, |x| x.name.as_str())
                    ),
                    None => k.to_string(),
                },
            })
            .collect::<Vec<_>>()
            .into_iter()
            .fold(Vec::new(), |mut v, p| {
                if !v.contains(&p) {
                    v.push(p);
                }
                v
            })
    }
}
impl crate::workbook::Model {
    pub fn compile_normalized(
        &self,
        text: &str,
        host: CellAddr,
        env: CompileEnv<'_>,
    ) -> Result<(Formula, FormulaText), EditError> {
        if text.starts_with('=') || text.trim_matches(' ').is_empty() {
            return Err(EditError::Parse(xlcalc_parser::ParseError {
                pos: 0,
                message: "empty or doubled equals sign".into(),
            }));
        }
        let parse_err = |m| EditError::Parse(xlcalc_parser::ParseError { pos: 0, message: m });
        let text = if xlcalc_parser::wild::may_expand(text) {
            let host_kind = self.sheet(host.sheet).map(|s| s.kind);
            let wild: Vec<xlcalc_parser::wild::WildSheet> = self
                .sheets
                .iter()
                .map(|s| xlcalc_parser::wild::WildSheet {
                    name: &s.name,
                    candidate: s.id != host.sheet && Some(s.kind) == host_kind,
                })
                .collect();
            std::borrow::Cow::Owned(xlcalc_parser::wild::expand(text, &wild).map_err(parse_err)?)
        } else {
            std::borrow::Cow::Borrowed(text)
        };
        let text =
            xlcalc_parser::r1c1::rewrite_cow(&text, host.row, host.col).map_err(parse_err)?;
        let exists = |name: &str| {
            self.sheets
                .iter()
                .any(|s| xlcalc_core::text::eq_sheet_name(&s.name, name))
        };
        let ast = if self.file_load {
            xlcalc_parser::parse_with(&text, &exists)
        } else {
            xlcalc_parser::parse_typed(&text, &exists)
        }
        .map_err(EditError::Parse)?;
        let r = self.compile_expr_normalized(&ast, host, env);
        ast.drop_deep();
        r
    }

    pub fn compile_expr_normalized(
        &self,
        ast: &xlcalc_parser::ast::Expr,
        host: CellAddr,
        env: CompileEnv<'_>,
    ) -> Result<(Formula, FormulaText), EditError> {
        let resolver = Resolve {
            model: self,
            env,
            host,
        };
        let cx = CompileCtx {
            sheets: &resolver,
            host_row: host.row,
            host_col: host.col,
            keep_corners: self.session.keep_corners,
            mode: env.mode,
        };
        let f = formula::compile(ast, &cx).map_err(|e| EditError::Compile(e.0))?;

        let mut on_chart = false;
        if self.sheets.iter().any(|s| s.kind == SheetKind::Chart) {
            formula::walk(&f.root, &mut |n| {
                if let formula::Node::Ref(formula::SheetRef::Missing(name), _) = n {
                    on_chart |= self
                        .sheet_by_name(name)
                        .is_some_and(|s| s.kind == SheetKind::Chart);
                }
            });
        }
        if on_chart {
            return Err(EditError::Compile(
                "a formula cannot refer to a chart sheet".into(),
            ));
        }
        let f = self.normalize_spans(f);

        let text = if env.eager_text || !xlcalc_formula::formula_print::pure(&f.root) {
            let host_display = env.function_host.map(|h| move |key: &str| h.display(key));
            FormulaText::Printed(xlcalc_formula::formula_print::print_node(
                self,
                host_display
                    .as_ref()
                    .map(|f| f as &xlcalc_formula::formula_print::HostDisplay),
                &f.root,
                host,
            ))
        } else {
            FormulaText::Pure
        };
        Ok((f, text))
    }
}
impl crate::workbook::Model {
    pub fn text_date_format(
        &self,
        input: &str,
        env: &xlcalc_fnlib::coerce::ParseEnv,
    ) -> Option<String> {
        let t = input.trim_end();
        let (head, last) = t.rsplit_once(' ')?;
        let (head, time, marked) =
            if last.eq_ignore_ascii_case("am") || last.eq_ignore_ascii_case("pm") {
                let (h, tm) = head.trim_end().rsplit_once(' ')?;
                (h, tm, true)
            } else {
                (head, last, false)
            };
        let (clock, frac) = time
            .split_once(env.locale.decimal_sep)
            .map_or((time, ""), |(c, f)| (c, f));
        let parts: Vec<&str> = clock.split(':').collect();
        let digits = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
        if !parts.iter().all(|p| digits(p))
            || parts.len() > 3
            || !frac.bytes().all(|b| b.is_ascii_digit())
            || (parts.len() == 1 && (!marked || !frac.is_empty()))
        {
            return None;
        }
        let p = xlcalc_fnlib::coerce::parse_number_text(head.trim_end(), *env)?;
        if p.kind != xlcalc_fnlib::coerce::NumberKind::Date {
            return None;
        }
        p.format.or_else(|| input::auto_format(&p.kind, env))
    }
}
impl crate::workbook::Model {
    pub fn in_totals_row(&self, addr: CellAddr) -> bool {
        self.tables.iter().any(|t| {
            t.sheet == addr.sheet
                && t.totals
                && t.contains(addr.sheet, addr.row, addr.col)
                && addr.row == t.rect.r1
        })
    }
}
impl crate::workbook::Model {
    pub fn mark_dynamic_entry(&mut self, addr: CellAddr) {
        if let Some(fid) = self.formula_at(addr) {
            self.formula(fid).formula.dynamic.set(true);
        }
    }
}
impl crate::workbook::Model {
    #[inline]
    pub fn active_sheet(&self) -> SheetId {
        self.session.active
    }
}
impl crate::workbook::Model {
    pub fn sheet_state(&self, sheet: SheetId) -> Option<SheetState> {
        self.sheet(sheet).map(|s| s.state)
    }
}
impl crate::workbook::Model {
    pub fn shown_sheet(&self, sheet: SheetId) -> SheetId {
        let Some(pos) = self.sheet_position(sheet) else {
            return sheet;
        };
        let shown = |s: &&Sheet| s.state == SheetState::Visible;
        self.sheets[pos..]
            .iter()
            .find(shown)
            .or_else(|| self.sheets[..pos].iter().rev().find(shown))
            .map_or(sheet, |s| s.id)
    }
}
impl crate::workbook::Model {
    pub fn active_cell(&self) -> (u32, u32) {
        self.active_cell_of(self.session.active)
    }

    pub fn active_cell_of(&self, sheet: SheetId) -> (u32, u32) {
        let (r, c) = self
            .session
            .selection
            .get(&sheet)
            .map_or((0, 0), |s| s.active);
        match self.merges(sheet).into_iter().find(|m| m.contains(r, c)) {
            Some(m) => (m.r0, m.c0),
            None => (r, c),
        }
    }

    pub fn selection_of(&self, sheet: SheetId) -> Selection {
        self.session
            .selection
            .get(&sheet)
            .cloned()
            .unwrap_or(Selection::cell(0, 0))
    }
}
impl crate::workbook::Model {
    pub fn backward_cellish_span(&self, body: &str) -> bool {
        let b: Vec<char> = body.chars().collect();
        let word = |c: char| c.is_alphanumeric() || c == '_' || c == '.';
        let mut i = 0;
        while i < b.len() {
            match b[i] {
                q @ ('"' | '\'') => {
                    i += 1;
                    while i < b.len() {
                        if b[i] == q {
                            if b.get(i + 1) == Some(&q) {
                                i += 1;
                            } else {
                                break;
                            }
                        }
                        i += 1;
                    }
                    i += 1;
                }
                c if word(c) && (i == 0 || !word(b[i - 1])) => {
                    let s = i;
                    while i < b.len() && word(b[i]) {
                        i += 1;
                    }
                    if b.get(i) != Some(&':') {
                        continue;
                    }
                    let m = i + 1;
                    let mut e = m;
                    while e < b.len() && word(b[e]) {
                        e += 1;
                    }
                    if e == m || b.get(e) != Some(&'!') {
                        continue;
                    }
                    let x: String = b[s..i].iter().collect();
                    let y: String = b[m..e].iter().collect();
                    if xlcalc_core::address::parse_a1_cell(&y).is_none()
                        || xlcalc_core::address::parse_a1_cell(&x).is_some()
                    {
                        continue;
                    }
                    let pos = |n: &str| {
                        self.sheet_by_name(n)
                            .and_then(|sh| self.sheet_position(sh.id))
                    };
                    if let (Some(px), Some(py)) = (pos(&x), pos(&y)) {
                        if py < px {
                            return true;
                        }
                    }
                }
                _ => i += 1,
            }
        }
        false
    }
}
impl crate::workbook::Model {
    pub fn settings(&self) -> &Settings {
        &self.settings
    }

    pub fn set_force_full(&mut self, on: bool) {
        self.settings.force_full = on;
        self.settings.force_full_seen |= on;
    }
}
impl crate::workbook::Model {
    pub fn date_compat(&self) -> bool {
        self.settings.date_compat
    }

    pub fn set_threads(&mut self, threads: usize) {
        self.settings.threads = threads;
    }
}
impl crate::workbook::Model {
    pub fn set_multi_threaded(&mut self, on: bool) {
        self.settings.multi_threaded = on;
    }

    pub fn names(&self) -> &Names {
        &self.names
    }
}
impl crate::workbook::Model {
    pub fn set_name_visible(&mut self, key: &str, scope: Option<SheetId>, visible: bool) {
        self.names.set_visible(key, scope, visible);
    }

    pub fn set_name_notes(
        &mut self,
        key: &str,
        scope: Option<SheetId>,
        comment: Option<String>,
        shortcut: Option<String>,
    ) {
        if comment.is_some() {
            self.names.note_definition(key, scope);
        }
        let n = self.names.notes_mut(key, scope);
        if let Some(c) = comment {
            n.comment = c;
        }
        if shortcut.is_some() {
            n.shortcut = shortcut;
        }
    }

    pub fn delete_hidden_name(&mut self, key: &str) -> bool {
        self.names.delete_hidden(key)
    }

    pub fn tables(&self) -> &[tables::Table] {
        &self.tables
    }

    pub fn has_data_tables(&self) -> bool {
        !self.data_tables.is_empty()
    }

    pub fn locale(&self) -> &Locale {
        &self.locale
    }
}

pub fn local_serial(now: chrono::NaiveDateTime) -> f64 {
    use chrono::{Datelike, Timelike};
    let days = xlcalc_core::datetime::serial_from_ymd(
        DateSystem::D1900,
        now.year() as i64,
        now.month() as i64,
        now.day() as i64,
    );
    let secs = now.num_seconds_from_midnight() as f64 + now.nanosecond() as f64 / 1e9;
    days as f64 + secs / 86_400.0
}
pub fn current_serial() -> f64 {
    local_serial(chrono::Local::now().naive_local())
}
pub mod chain_model;
pub mod notice_model;
pub mod passes_model;
pub mod sbr_model;
pub mod transfer_model;

#[derive(Clone, Debug, Default)]
pub struct RecalcReport {
    pub evaluations: usize,

    pub changed: Vec<CellAddr>,

    pub circular: Option<CellAddr>,

    pub sheets: Vec<SheetId>,
}

impl RecalcReport {
    pub fn evaluated(&mut self, sheet: SheetId) {
        self.evaluations += 1;
        if self.sheets.last() != Some(&sheet) && !self.sheets.contains(&sheet) {
            self.sheets.push(sheet);
        }
    }

    pub fn add_sheet_list(&mut self, sheets: Vec<SheetId>) {
        for s in sheets {
            if !self.sheets.contains(&s) {
                self.sheets.push(s);
            }
        }
    }

    pub fn add_sheets(&mut self, other: &RecalcReport) {
        for &s in &other.sheets {
            if !self.sheets.contains(&s) {
                self.sheets.push(s);
            }
        }
    }
}
