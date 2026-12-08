use crate::view::ColWidth;
use crate::workbook::slicer_data;
use rustc_hash::FxHashMap;
use std::collections::{BTreeMap, BTreeSet};
use xlcalc_core::address::SheetId;

pub struct DocData {
    pub book_name: Option<String>,

    pub calc_on_save: bool,

    pub auto_fill_lists: bool,

    pub custom_lists: Vec<Vec<String>>,

    pub drawings: crate::drawing::Drawings,

    pub control_anchors: FxHashMap<(SheetId, u32), crate::drawing::Pos>,

    pub shape_ids: crate::spid::ShapeIds,

    pub scenarios: FxHashMap<SheetId, crate::scenarios::SheetScenarios>,

    pub sparklines: FxHashMap<SheetId, Vec<crate::sparkline::SparkGroup>>,

    pub spark_next: u32,

    pub spark_free: FxHashMap<SheetId, Vec<u32>>,

    pub hyperlinks: FxHashMap<SheetId, Vec<crate::hyperlink::Hyperlink>>,

    pub hl_next: u32,

    pub cell_notes: FxHashMap<SheetId, crate::notes::NoteMap>,

    pub note_next: u32,

    pub styles: xlcalc_core::style::StyleTable,

    pub sheets: FxHashMap<SheetId, SheetDoc>,

    pub rich: FxHashMap<SheetId, crate::rich::RichMap>,

    pub slicer_caches: Vec<slicer_data::SlicerCache>,

    pub pivots: crate::workbook::pivot_data::Pivots,

    pub tracks: crate::workbook::track::Tracks,

    pub cfv: FxHashMap<SheetId, crate::cfv::SheetCfv>,
}

impl Default for DocData {
    fn default() -> DocData {
        DocData {
            book_name: None,
            calc_on_save: true,
            auto_fill_lists: true,
            custom_lists: Vec::new(),
            drawings: Default::default(),
            control_anchors: Default::default(),
            shape_ids: Default::default(),
            scenarios: Default::default(),
            sparklines: Default::default(),
            spark_next: 0,
            spark_free: Default::default(),
            hyperlinks: Default::default(),
            hl_next: 0,
            cell_notes: Default::default(),
            note_next: 0,
            styles: Default::default(),
            sheets: Default::default(),
            rich: Default::default(),
            slicer_caches: Vec::new(),
            cfv: Default::default(),
            pivots: Default::default(),
            tracks: Default::default(),
        }
    }
}
impl DocData {
    pub fn book_name(&self) -> &str {
        self.book_name.as_deref().unwrap_or("Book1")
    }

    pub fn set_book_name(&mut self, name: &str) {
        self.book_name = Some(name.to_string());
    }

    pub fn set_calc_on_save(&mut self, on: bool) {
        self.calc_on_save = on;
    }

    pub fn set_custom_lists(&mut self, lists: Vec<Vec<String>>) {
        self.custom_lists = lists;
    }

    pub fn set_auto_fill_lists(&mut self, on: bool) {
        self.auto_fill_lists = on;
    }
}
impl DocData {
    pub fn style_table(&self) -> &xlcalc_core::style::StyleTable {
        &self.styles
    }

    pub fn style_table_mut(&mut self) -> &mut xlcalc_core::style::StyleTable {
        &mut self.styles
    }
}

#[derive(Clone, Debug, Default)]
pub struct SheetDoc {
    pub hbreaks: BTreeSet<u32>,
    pub vbreaks: BTreeSet<u32>,

    pub row_h: BTreeMap<u32, crate::rowheight::RowHt>,

    pub std_frozen: Option<u32>,

    pub table_rows: BTreeSet<u32>,

    pub row_origin: BTreeMap<u32, u32>,

    pub col_origin: BTreeMap<u32, u32>,
    pub hidden_cols: BTreeSet<u32>,

    pub col_px: BTreeMap<u32, ColWidth>,

    pub std_cw: Option<f64>,

    pub levels: BTreeMap<u32, u8>,

    pub col_levels: BTreeMap<u32, u8>,

    pub summary_above: bool,
    pub summary_left: bool,

    pub auto_styles: bool,

    pub used_r1: Option<u32>,
}

impl DocData {
    #[inline]
    pub fn sheet_doc(&self, sheet: SheetId) -> Option<&SheetDoc> {
        self.sheets.get(&sheet)
    }

    #[inline]
    pub fn sheet_doc_get_mut(&mut self, sheet: SheetId) -> Option<&mut SheetDoc> {
        self.sheets.get_mut(&sheet)
    }

    #[inline]
    pub fn sheet_doc_mut(&mut self, sheet: SheetId) -> &mut SheetDoc {
        self.sheets.entry(sheet).or_default()
    }
}
