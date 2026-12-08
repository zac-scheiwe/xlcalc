use std::sync::atomic::AtomicU64;

use rustc_hash::FxHashSet;

use crate::graph::DepGraph;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_model::workbook::FormulaId;

pub type WindowMemo = (
    (xlcalc_core::address::SheetId, xlcalc_core::address::Rect),
    u64,
    std::sync::Arc<Vec<xlcalc_core::Value>>,
);

macro_rules! counters {
    ($($(#[$m:meta])* $name:ident),* $(,)?) => {

        #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
        pub struct CalcStats {
            $($(#[$m])* pub $name: u64,)*
        }
        impl CalcStats {

            pub fn add(&mut self, o: &CalcStats) {
                $(self.$name += o.$name;)*
            }
        }

        #[derive(Default)]
        pub struct EvalTally {
            $(pub $name: std::cell::Cell<u64>,)*
        }
        impl EvalTally {

            pub fn take(&self) -> CalcStats {
                CalcStats { $($name: self.$name.take(),)* }
            }

            pub fn add(&self, s: &CalcStats) {
                $(self.$name.set(self.$name.get() + s.$name);)*
            }
        }
    };
}

counters! {

    mtr_passes,

    mtr_ahead,

    fast_hits,

    vol_marked_together,

    vol_fresh_skipped,

    fresh_filters_skipped,

    dense_sorts,

    deps_marked_together,

    ahead_run_stores,

    ahead_run_fused,

    ahead_fast,

    ahead_kernel,

    par_hits,

    seq_volatile,

    crit_formula_cells,

    crit_walk_formula_cells,

    crit_skip_hits,

    plain_lookup_hits,

    formula_hits,

    formula_index_hits,

    memo_hits,

    formula_builds,

    text_selects,

    sumproduct_lockstep,

    area_numbers,

    chain_from_map,

    chain_kept,

    chain_waits,

    plain_stores,

    plain_roots,

    forwarded,

    level_cache_hits,

    fused_levels,

    fused_undone,

    persistent_runs,

    table_replays,

    early_aggregates,

    spill_alone,

    spill_same_hints,
}

#[derive(Clone, Debug, Default)]
pub struct CalcOptions {
    pub no_fast_scalar: bool,

    pub no_name_fast: bool,

    pub no_plain_store: bool,

    pub no_plain_root: bool,

    pub no_forward: bool,

    pub legacy_sched: bool,

    pub no_level_cache: bool,

    pub no_fused_store: bool,

    pub no_persistent_levels: bool,

    pub no_mtr: bool,

    pub no_mtr_lanes: bool,

    pub no_early_aggregates: bool,

    pub no_chain_waits: bool,

    pub no_iter_parallel: bool,

    pub no_bulk_mark: bool,

    pub no_fresh_marks: bool,

    pub no_serial_bulk_mark: bool,

    pub no_dense_sort: bool,

    pub eager_text: bool,

    pub no_template: bool,

    pub no_fast_creation: bool,

    pub no_seq_volatile: bool,

    pub no_vol_kernel: bool,

    pub no_vol_164: bool,

    pub no_fast_write: bool,

    pub no_fast_sort: bool,

    pub no_fused_formulas: bool,

    pub no_formula_index: bool,

    pub full_arg_scans: bool,

    pub no_plain_lookup_args: bool,

    pub no_concat_chain: bool,

    pub legacy_table_report: bool,

    pub no_table_replay: bool,

    pub no_fast_spill_store: bool,

    pub no_clean_memo: bool,

    pub no_walk_skip: bool,

    pub no_sumproduct_lockstep: bool,

    pub no_area_numbers: bool,

    pub no_small_area_array: bool,

    pub no_column_cache: bool,

    pub no_chain_fast: bool,

    pub shuffle_seed: Option<u64>,

    pub walk_check: bool,

    pub walk_trace: bool,
}

impl Calc {
    pub fn set_options(&mut self, options: CalcOptions) {
        self.graph.set_shuffle(options.shuffle_seed);
        self.state.level_cache = None;
        self.options = options;
    }
}

impl CalcOptions {
    pub fn from_env() -> CalcOptions {
        CalcOptions {
            shuffle_seed: std::env::var("XLC_SHUFFLE_SEED")
                .ok()
                .and_then(|s| s.parse().ok()),
            walk_check: std::env::var_os("XLCALC_WALK_CHECK").is_some(),
            walk_trace: std::env::var_os("XLCALC_WALK_TRACE").is_some(),
            ..CalcOptions::default()
        }
    }
}

pub struct CalcState {
    pub input_locale: Option<xlcalc_core::locale::Locale>,

    now: AtomicU64,

    pub current_year: i64,
    pub rng: AtomicU64,

    pub pre: crate::volpre::Precomputed,
    pub pass: u32,

    pub window_memo: std::sync::Mutex<Vec<WindowMemo>>,

    pub crit_memo: std::sync::Mutex<crate::functions::criteria::crit::CritMemo>,

    pub next_new_seq: i64,

    pub creation: Option<crate::workbook::chain::Creation>,

    pub chain: crate::workbook::chain::ChainMap,

    pub unseen: crate::host::Unseen,

    pub mtr: crate::mtr::MtrState,

    pub waited: Vec<(u32, FormulaId)>,

    pub deferred_waits: (rustc_hash::FxHashMap<FormulaId, FormulaId>, Vec<FormulaId>),

    pub scratch: crate::calc::Scratch,

    pub dep_cache: crate::calc::DepCache,

    pub stores: u64,
    pub next_born: i64,

    pub skip_volatile: bool,

    pub frees: u64,

    pub inert_sheets: Vec<SheetId>,

    pub skip_position_volatile: bool,

    pub spill_resized: bool,

    pub skip_host_volatile: bool,

    pub defer_host: bool,

    pub hot_list: bool,

    pub sheet_calc_pending: bool,

    pub load_pending: Option<u32>,

    pub hold_free: bool,
    pub held: Vec<FormulaId>,

    pub drop_later: Option<
        Vec<(
            xlcalc_model::workbook::FormulaCell,
            xlcalc_model::workbook::FormulaCold,
        )>,
    >,

    pub spilling: FxHashSet<FormulaId>,

    pub shifted: xlcalc_model::workbook::FidSet,

    pub keep_walk: bool,

    pub no_empty_call: bool,

    pub moved_now: xlcalc_model::workbook::FidSet,

    pub dead_pending: bool,

    pub stale_tables: bool,

    pub stale_copy: Vec<FormulaId>,
    pub volatile: FxHashSet<FormulaId>,

    pub host_volatile: FxHashSet<FormulaId>,

    pub cmd_manual: bool,

    pub defer_entry: bool,
    pub circular: FxHashSet<FormulaId>,
    pub dirty_list: Vec<FormulaId>,

    pub all_dirty: Option<crate::calc::AllDirty>,

    pub fresh_plain: Option<crate::calc::AllDirty>,

    pub spill_dirty: Vec<FormulaId>,

    pub read_spill: bool,

    pub same_hint: Option<bool>,

    pub replaced: Vec<xlcalc_core::Value>,

    pub partials: Vec<FormulaId>,

    pub circular_ref: Vec<CellAddr>,

    pub circ_iterating: bool,

    pub fixed_now: Option<f64>,

    pub dt_seed: Vec<FormulaId>,

    pub relink_scope: Option<crate::calc::DirtyScope>,

    pub whole_blocks: rustc_hash::FxHashSet<FormulaId>,

    pub entered: Vec<FormulaId>,

    pub settled: FxHashSet<FormulaId>,

    pub bulk: bool,

    pub stuck_pending: bool,

    pub bulk_stuck: bool,

    pub stuck_huge: Vec<FormulaId>,

    pub stuck_members: Vec<FormulaId>,

    pub chain_epoch: u64,

    pub topo: u64,

    pub walk: crate::walk::WalkState,

    pub manual_walk: bool,

    pub level_cache: Option<Box<LevelCache>>,

    pub names_static: Option<(usize, u64, bool)>,

    pub bound: Option<SheetId>,

    pub bound_stale: Vec<FormulaId>,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct LevelKey {
    pub epoch: u64,
    pub topo: u64,
    pub slots: usize,
    pub volatile_defs: usize,
    pub volatile: usize,
    pub threads: usize,
    pub multi_threaded: bool,
    pub sheets: Vec<SheetId>,
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct LevelGraph {
    pub indeg: Vec<u32>,
    pub start: Vec<u32>,
    pub readers: Vec<u32>,
    pub seqs: Vec<i64>,
    pub waits: Option<Box<WaitOrder>>,

    pub loose: Vec<u32>,
    pub loose_names: (usize, u64),
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct WaitOrder {
    pub edges: Vec<(u32, u32)>,

    pub wide: Vec<(u32, Vec<u32>)>,

    pub at: Vec<u32>,

    pub wide_todo: Vec<u32>,

    pub edge_waits: bool,
}

impl WaitOrder {
    pub fn new(n: usize, edges: Vec<(u32, u32)>, wide_todo: Vec<u32>, edge_waits: bool) -> Self {
        let mut at = vec![0u32; n + 1];
        for &(_, i) in &edges {
            at[i as usize + 1] += 1;
        }
        for k in 0..n {
            at[k + 1] += at[k];
        }
        WaitOrder {
            edges,
            wide: Vec::new(),
            at,
            wide_todo,
            edge_waits,
        }
    }

    pub fn precedents(&self, i: u32) -> impl Iterator<Item = u32> + '_ {
        self.edge_precedents(i)
            .chain(self.wide_precedents(i).iter().copied())
    }

    pub fn edge_precedents(&self, i: u32) -> impl Iterator<Item = u32> + '_ {
        self.edges[self.at[i as usize] as usize..self.at[i as usize + 1] as usize]
            .iter()
            .map(|e| e.0)
    }

    pub fn wide_precedents(&self, i: u32) -> &[u32] {
        match self.wide.binary_search_by_key(&i, |w| w.0) {
            Ok(k) => self.wide[k].1.as_slice(),
            Err(_) => &[],
        }
    }
}

#[derive(Debug)]
pub struct LevelCache {
    pub key: LevelKey,

    pub dirty: Vec<FormulaId>,
    pub volatile_users: FxHashSet<FormulaId>,

    pub graph: LevelGraph,

    pub levels: Vec<Vec<u32>>,

    pub rest: Vec<u32>,

    pub replays: crate::calc::Replays,
}

pub struct Calc {
    pub notes: crate::calc_notes::Notes,
    pub graph: DepGraph,

    pub state: CalcState,

    pub options: CalcOptions,

    pub stats: CalcStats,

    pub col_index: crate::functions::criteria::index::Cache,

    pub sum_cache: crate::functions::sum_cache::Cache,

    pub parse_memo: crate::eval::fdyn::ParseMemo,

    pub text_formats: crate::functions::textfmt::TextFormats,

    pub op: crate::workbook::op::OpFlags,

    pub passes: crate::workbook::passes::Passes,

    pub general_flag: std::sync::atomic::AtomicU32,

    pub sbr: crate::workbook::sbr::Sbr,

    pub function_host: Option<std::sync::Arc<dyn crate::host::FunctionHost>>,

    pub host_epoch: u16,

    pub rtd_source: Option<std::sync::Arc<dyn crate::host::RtdSource>>,

    pub xlm_info: std::sync::Mutex<crate::xlm::XlmInfo>,

    pub xlm_pending: std::sync::Mutex<crate::xlm::XlmPending>,
}

const CLOCK_UNREAD: u64 = u64::MAX;

impl CalcState {
    pub fn now(&self) -> f64 {
        use std::sync::atomic::Ordering::Relaxed;
        let bits = self.now.load(Relaxed);
        if bits != CLOCK_UNREAD {
            return f64::from_bits(bits);
        }
        let v = self
            .fixed_now
            .unwrap_or_else(xlcalc_model::workbook::current_serial)
            .to_bits();
        match self.now.compare_exchange(CLOCK_UNREAD, v, Relaxed, Relaxed) {
            Ok(_) => f64::from_bits(v),
            Err(first) => f64::from_bits(first),
        }
    }

    pub fn restart_clock(&mut self) {
        *self.now.get_mut() = CLOCK_UNREAD;
    }
}

impl Calc {
    pub fn new() -> Calc {
        let now = chrono::Local::now().naive_local();
        let serial = xlcalc_model::workbook::local_serial(now);
        Calc {
            notes: Default::default(),
            op: crate::workbook::op::OpFlags::IDLE,
            passes: Default::default(),
            graph: DepGraph::default(),
            options: CalcOptions::default(),
            stats: CalcStats::default(),
            col_index: Default::default(),
            sum_cache: Default::default(),
            parse_memo: Default::default(),
            text_formats: Default::default(),
            state: CalcState {
                input_locale: None,
                now: AtomicU64::new(serial.to_bits()),
                current_year: chrono::Datelike::year(&now) as i64,
                rng: std::sync::atomic::AtomicU64::new(0x853c_49e6_748f_ea9b),
                pre: Default::default(),
                pass: 0,
                window_memo: std::sync::Mutex::new(Vec::new()),
                crit_memo: Default::default(),
                next_new_seq: -1,
                creation: None,
                chain: Default::default(),
                unseen: Default::default(),
                waited: Default::default(),
                deferred_waits: Default::default(),
                scratch: Default::default(),
                dep_cache: Default::default(),
                stores: 0,
                next_born: 0,
                skip_volatile: false,
                frees: 0,
                inert_sheets: Vec::new(),
                skip_position_volatile: false,
                spill_resized: false,
                skip_host_volatile: false,
                defer_host: false,
                hot_list: false,
                sheet_calc_pending: false,
                load_pending: None,
                hold_free: false,
                held: Vec::new(),
                drop_later: None,
                spilling: FxHashSet::default(),
                shifted: xlcalc_model::workbook::FidSet::default(),
                keep_walk: false,
                no_empty_call: false,
                mtr: Default::default(),
                moved_now: xlcalc_model::workbook::FidSet::default(),
                dead_pending: false,
                stale_tables: false,
                stale_copy: Vec::new(),
                volatile: FxHashSet::default(),
                host_volatile: FxHashSet::default(),
                cmd_manual: false,
                defer_entry: false,
                circular: FxHashSet::default(),
                dirty_list: Vec::new(),
                all_dirty: None,
                fresh_plain: None,
                spill_dirty: Vec::new(),
                read_spill: false,
                same_hint: None,
                replaced: Vec::new(),
                partials: Vec::new(),
                circular_ref: Vec::new(),
                circ_iterating: false,
                fixed_now: None,
                dt_seed: Vec::new(),
                relink_scope: None,
                whole_blocks: Default::default(),
                entered: Vec::new(),
                bulk: false,
                stuck_pending: false,
                bulk_stuck: false,
                stuck_huge: Vec::new(),
                stuck_members: Vec::new(),
                settled: FxHashSet::default(),
                chain_epoch: 0,
                topo: 0,
                walk: Default::default(),
                manual_walk: false,
                level_cache: None,
                names_static: None,
                bound: None,
                bound_stale: Vec::new(),
            },
            general_flag: std::sync::atomic::AtomicU32::new(0),
            sbr: Default::default(),
            function_host: None,
            host_epoch: 0,
            rtd_source: None,
            xlm_info: Default::default(),
            xlm_pending: Default::default(),
        }
    }
}
impl Default for Calc {
    fn default() -> Calc {
        Calc::new()
    }
}

pub struct ScratchBook {
    pub model: xlcalc_model::workbook::Model,
    pub calc: Calc,
}
impl ScratchBook {
    pub fn new() -> ScratchBook {
        let mut model = xlcalc_model::workbook::Model::new();
        let id = SheetId(model.next_sheet);
        model.next_sheet += 1;
        model.session.active = id;
        model.sheets.push(xlcalc_model::workbook::Sheet {
            id,
            name: "Sheet1".to_string(),
            state: xlcalc_model::workbook::SheetState::Visible,
            kind: xlcalc_model::workbook::SheetKind::Worksheet,
            cells: xlcalc_model::workbook::CellStore::new(model.stamps().clone()),
            spills: Default::default(),
            dirty: Default::default(),
        });
        let mut calc = Calc::new();
        calc.state.dead_pending = true;
        ScratchBook { model, calc }
    }

    pub fn book(&self) -> crate::host::BookRef<'_> {
        crate::host::BookRef {
            model: &self.model,
            calc: &self.calc,
        }
    }
}
impl Default for ScratchBook {
    fn default() -> ScratchBook {
        ScratchBook::new()
    }
}

impl Calc {
    pub fn host_display(&self) -> Option<impl Fn(&str) -> Option<String> + '_> {
        self.function_host
            .as_deref()
            .map(|h| move |key: &str| xlcalc_model::workbook::HostNames::display(h, key))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RetryWhy {
    Circular,

    Spill,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Settle {
    Clean,

    Pending,

    Retry(RetryWhy),

    Deferred,
}

impl Calc {
    pub fn settle(&self, model: &xlcalc_model::workbook::Model, fid: FormulaId) -> Settle {
        let h = model.hot(fid);
        if self.state.circular.contains(&fid) {
            return Settle::Retry(RetryWhy::Circular);
        }
        if !h.dirty {
            return Settle::Clean;
        }
        let f = model.formula(fid);

        if h.spill_src {
            return Settle::Retry(RetryWhy::Spill);
        }
        if model.is_semiautomatic() && xlcalc_model::datatable::is_table_formula(&f.formula) {
            return Settle::Deferred;
        }
        Settle::Pending
    }
}
