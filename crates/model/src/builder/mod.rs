mod formulas;
mod names;
mod objects;
mod plan;
mod tables;
#[cfg(test)]
mod tests;

pub use formulas::FormulaKind;
pub use names::NameSpec;
pub use plan::{FirstCalc, Iterate, LoadPlan};
pub use tables::TableSpec;

use crate::view::filterfile::RangeFilterFile;
use crate::workbook::{
    CellStore, DirtyIndex, EditError, Entry, LastFormat, Model, Names, Session, Settings, Sheet,
    SheetKind, SheetState, SpillIndex, StampSource,
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::Arc;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;

pub struct Built {
    pub model: Model,

    pub plan: LoadPlan,

    pub next_born: i64,

    pub range_filters: Vec<(SheetId, RangeFilterFile)>,

    pub filter_modes: Vec<SheetId>,

    pub data_tables: Vec<DataTableSpec>,

    pub uncached: Vec<CellAddr>,

    pub refused: Vec<(CellAddr, EditError)>,

    pub refused_names: Vec<(String, EditError)>,

    pub slicer_files: Vec<crate::workbook::slicer_data::SlicerFile>,
}

pub struct ModelBuilder {
    model: Model,
    pending: Vec<formulas::Pending>,

    masters: FxHashSet<CellAddr>,
    names: Vec<names::PendingName>,
    next_born: i64,
    plan: LoadPlan,
    table_filters: Vec<(String, Option<RangeFilterFile>)>,
    range_filters: Vec<(SheetId, RangeFilterFile)>,
    filter_modes: Vec<SheetId>,
    data_tables: Vec<DataTableSpec>,
    uncached: Vec<CellAddr>,
    mem_errs: FxHashMap<CellAddr, Vec<(usize, xlcalc_core::XlError)>>,
    slicer_files: Vec<crate::workbook::slicer_data::SlicerFile>,
}

#[derive(Clone, Debug)]
pub struct DataTableSpec {
    pub sheet: SheetId,

    pub rect: xlcalc_core::address::Rect,
    pub row_input: Option<crate::datatable::TableInput>,
    pub col_input: Option<crate::datatable::TableInput>,
}

impl Model {
    pub fn new() -> Model {
        Model {
            stamps: StampSource::new(),
            session: Session {
                active: SheetId(0),
                selection: Default::default(),
                fill_selected: Default::default(),
                copy_mark: None,
                rows_over_header: false,
                last_format: LastFormat::default(),
                keep_corners: false,
                directory: String::new(),
            },
            sheets: Vec::new(),
            ext_sheets: Vec::new(),
            ext: Default::default(),
            file_load: false,
            next_sheet: 1,
            formulas: Vec::new(),
            hot: Vec::new(),
            cold: Vec::new(),
            key_cache: Default::default(),
            fill_memo: Vec::new(),
            free: Vec::new(),
            names: Names::default(),
            settings: Settings::default(),
            locale: Default::default(),
            tables: Vec::new(),
            tables_made: 0,
            next_table_id: 1,
            next_column_id: 1,
            cellfmt: Default::default(),
            data_tables: Vec::new(),
            merges: Default::default(),
            arrays_seen: false,
            apostrophe: FxHashMap::default(),
            views: Default::default(),
            object_formulas: Default::default(),
            pivot_layouts: Vec::new(),
            templates: Default::default(),
            next_share: 0,
            doc: Default::default(),
            #[cfg(debug_assertions)]
            fused_guard: None,
        }
    }
}
impl Default for Model {
    fn default() -> Model {
        Model::new()
    }
}

impl Default for ModelBuilder {
    fn default() -> ModelBuilder {
        ModelBuilder::new()
    }
}

impl ModelBuilder {
    pub fn new() -> ModelBuilder {
        let mut model = Model::new();

        model.file_load = true;
        ModelBuilder {
            model,
            pending: Vec::new(),
            masters: FxHashSet::default(),
            names: Vec::new(),
            next_born: 0,
            plan: LoadPlan::default(),
            table_filters: Vec::new(),
            range_filters: Vec::new(),
            filter_modes: Vec::new(),
            data_tables: Vec::new(),
            uncached: Vec::new(),
            mem_errs: FxHashMap::default(),
            slicer_files: Vec::new(),
        }
    }

    pub fn model(&self) -> &Model {
        &self.model
    }

    pub fn raw(&mut self) -> &mut Model {
        &mut self.model
    }

    pub fn plan_mut(&mut self) -> &mut LoadPlan {
        &mut self.plan
    }

    pub fn set_date_system(&mut self, ds: xlcalc_core::datetime::DateSystem) {
        self.model.settings.date_system = ds;
        self.derive_date_system();
    }

    pub fn set_date_compat(&mut self, on: bool) {
        self.model.settings.date_compat = on;
        self.derive_date_system();
    }

    fn derive_date_system(&mut self) {
        use xlcalc_core::datetime::DateSystem;
        let s = &mut self.model.settings;
        s.date_system = match s.date_system {
            DateSystem::D1900 | DateSystem::D1900Gregorian if s.date_compat => DateSystem::D1900,
            DateSystem::D1900 | DateSystem::D1900Gregorian => DateSystem::D1900Gregorian,
            other => other,
        };
    }

    pub fn set_calc_on_save(&mut self, on: bool) {
        self.model.doc.calc_on_save = on;
    }

    pub fn sheet(
        &mut self,
        name: &str,
        kind: SheetKind,
        state: SheetState,
    ) -> Result<SheetId, EditError> {
        if self.model.sheet_by_name(name).is_some() {
            return Err(EditError::DuplicateSheet(name.to_string()));
        }
        let id = SheetId(self.model.next_sheet);
        self.model.next_sheet += 1;
        self.model.session.active = id;
        self.model.sheets.push(Sheet {
            id,
            name: name.to_string(),
            state,
            kind,
            cells: CellStore::new(self.model.stamps().clone()),
            spills: SpillIndex::default(),
            dirty: DirtyIndex::default(),
        });
        Ok(id)
    }

    pub fn set_active_sheet(&mut self, id: SheetId) -> Result<(), EditError> {
        match self.model.sheet(id) {
            None => Err(EditError::NoSuchSheet),
            Some(s) if s.state != SheetState::Visible => Err(EditError::NoVisibleSheet),
            Some(_) => {
                self.model.session.active = id;
                Ok(())
            }
        }
    }

    pub fn constant(&mut self, addr: CellAddr, v: Value) -> Result<(), EditError> {
        if matches!(v, Value::Blank) {
            return Ok(());
        }
        let sh = self
            .model
            .sheet_mut(addr.sheet)
            .ok_or(EditError::NoSuchSheet)?;
        if !addr.in_grid() {
            return Err(EditError::OffGrid);
        }
        sh.cells.set(addr.row, addr.col, Entry::Const(v));
        Ok(())
    }

    pub fn constants(
        &mut self,
        sheet: SheetId,
        cells: impl IntoIterator<Item = (u32, u32, Value)>,
    ) -> Result<(), EditError> {
        let sh = self.model.sheet_mut(sheet).ok_or(EditError::NoSuchSheet)?;
        if !sh.cells.is_empty() {
            for (r, c, v) in cells {
                self.constant(CellAddr::new(sheet, r, c), v)?;
            }
            return Ok(());
        }
        for (r, c, v) in cells {
            if matches!(v, Value::Blank) {
                continue;
            }
            if !xlcalc_core::address::in_grid(r, c) {
                sh.cells.finish_fresh();
                return Err(EditError::OffGrid);
            }
            sh.cells.set_fresh(r, c, Entry::Const(v));
        }
        sh.cells.finish_fresh();
        Ok(())
    }

    pub fn apostrophe(&mut self, addr: CellAddr) {
        if let Value::Text(t) = self.model.value(addr) {
            self.model.apostrophe.insert(addr, t);
        }
    }

    pub fn finish(mut self) -> Built {
        let refused_names = self.compile_names();
        let refused = self.compile_formulas();
        for (table, filter) in std::mem::take(&mut self.table_filters) {
            self.model.load_table_filter(&table, filter.as_ref());
        }
        self.load_table_selection();
        let plan = std::mem::take(&mut self.plan);
        self.model.settings.mode = if plan.manual {
            crate::workbook::CalcMode::Manual
        } else {
            crate::workbook::CalcMode::Automatic
        };
        if let Some(it) = plan.iterate {
            self.model.settings.iteration = true;
            self.model.settings.max_iterations = it.count;
            self.model.settings.max_change = it.delta;
        }
        self.model.cellfmt.precision = plan.precision_as_displayed;
        self.model.file_load = false;
        Built {
            model: self.model,
            plan,
            next_born: self.next_born,
            range_filters: self.range_filters,
            filter_modes: self.filter_modes,
            data_tables: self.data_tables,
            uncached: self.uncached,
            refused,
            refused_names,
            slicer_files: self.slicer_files,
        }
    }

    fn load_table_selection(&mut self) {
        for v in self.model.views.values_mut() {
            v.sel_table = None;
        }
        let sheet = self.model.active_sheet();
        let (r, c) = self.model.active_cell_of(sheet);
        let before = self.model.filter_mode(sheet);
        let Some(name) = self
            .model
            .table_at(CellAddr::new(sheet, r, c))
            .map(|t| t.name.clone())
        else {
            return;
        };
        self.model.view_notify_sel(sheet, r, c);
        if !self.model.table_filter_has_crit(sheet, &name) {
            self.model.set_filter_mode(sheet, before);
        }
    }
}

type Shared = FxHashMap<CellAddr, Arc<xlcalc_formula::formula::Formula>>;
