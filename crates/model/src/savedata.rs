use crate::drawing::{NameLink, Part};
use crate::fileform::FileFormula;
use crate::ifmt_slots::NumberFormatTable;
use crate::rich::{Phonetic, RunFont};
use crate::workbook::ext::{ExtEntry, ExtSheetData};
use crate::workbook::Model;
use rustc_hash::FxHashMap;
use std::sync::Arc;
use xlcalc_core::address::CellAddr;

pub type RichPieces = Vec<(String, Option<RunFont>)>;

#[derive(Clone, Debug, Default)]
pub struct RichCell {
    pub pieces: Option<RichPieces>,
    pub phonetic: Option<Arc<Phonetic>>,
}

#[derive(Clone, Debug, Default)]
pub struct ExtLinkData {
    pub data: Vec<ExtSheetData>,
    pub table: Vec<ExtEntry>,
}

#[derive(Default)]
pub struct SaveData {
    pub load_pending: Option<u32>,

    pub number_format_table: NumberFormatTable,

    pub cfv_retired_names: Vec<(String, String)>,

    pub file_formulas: FxHashMap<CellAddr, FileFormula>,

    pub rich: FxHashMap<CellAddr, RichCell>,

    pub ext: FxHashMap<usize, ExtLinkData>,

    pub table_formulas: FxHashMap<CellAddr, String>,

    pub chart_names: FxHashMap<(Option<xlcalc_core::address::SheetId>, String), Part>,
}
static DEAD: Part = Part::Dead;
impl SaveData {
    pub fn file_formula(&self, addr: CellAddr) -> Option<&FileFormula> {
        self.file_formulas.get(&addr)
    }

    pub fn formula_text(&self, addr: CellAddr) -> Option<&str> {
        self.table_formulas.get(&addr).map(String::as_str)
    }
    pub fn rich_segments(&self, addr: CellAddr) -> Option<&RichPieces> {
        self.rich.get(&addr)?.pieces.as_ref()
    }
    pub fn rich_phonetic(&self, addr: CellAddr) -> Option<&Arc<Phonetic>> {
        self.rich.get(&addr)?.phonetic.as_ref()
    }
    pub fn ext_data_read(&self, link: usize) -> &[ExtSheetData] {
        self.ext.get(&link).map_or(&[], |e| &e.data)
    }
    pub fn ext_link_table(&self, link: usize) -> &[ExtEntry] {
        self.ext.get(&link).map_or(&[], |e| &e.table)
    }

    pub fn resolve_part<'p>(&'p self, p: &'p Part) -> &'p Part {
        match p {
            Part::Name(NameLink { scope, name }) => self
                .chart_names
                .get(&(*scope, name.clone()))
                .unwrap_or(&DEAD),
            _ => p,
        }
    }
}

impl Model {
    pub fn has_apostrophe(&self, addr: CellAddr) -> bool {
        match self.value(addr) {
            xlcalc_core::Value::Text(t) => self.apostrophe.get(&addr).is_some_and(|a| *a == t),
            _ => false,
        }
    }

    pub fn cell_formats_in_table_order(&self) -> Vec<(&xlcalc_core::style::Style, bool)> {
        use crate::cellfmt::key_of;
        let mut used: FxHashMap<usize, [bool; 2]> = FxHashMap::default();
        for (&(sheet, r, c), s) in &self.cellfmt.map {
            if self.sheet(sheet).is_some() {
                let quote = self.has_apostrophe(CellAddr::new(sheet, r, c));
                used.entry(key_of(s)).or_default()[usize::from(quote)] = true;
            }
        }
        let mut out = Vec::new();
        for s in &self.cellfmt.xf_order {
            if let Some(&[plain, quoted]) = used.get(&key_of(s)) {
                out.extend(plain.then_some((&**s, false)));
                out.extend(quoted.then_some((&**s, true)));
            }
        }
        out
    }
}
