pub mod autofill_smart;
mod builder;
pub mod carry;
pub mod cellfmt;
pub mod cfblock;
pub mod cfgradient;
pub mod cfv;
pub mod cfv_edit;
pub mod chart_src;
pub mod colwidth;
pub mod cse_model;
pub mod datatable;
pub mod doc;
pub mod drawing;
pub mod drawing_groups;
pub mod editcell;
pub mod evaluated;
pub mod fileform;
pub mod fillbase;
pub mod fmtmove;
pub mod formula_print;
pub mod host_model;
pub mod hyperlink;
pub mod ifmt_auto;
pub mod ifmt_slots;
pub mod legacy;
pub mod legacy_pass;
pub mod listhdr;
pub mod merge;
pub mod merge_edit;
pub mod moves_model;
pub mod notes;
pub mod objfmla;
pub mod pagebreak;
pub mod pastespecial;
pub mod refedit;
pub mod refit;
pub mod rich;
pub mod rowheight;
mod savedata;
pub mod scenarios;
pub mod share_model;
pub mod slicer_layout;
pub mod sparkline;
pub mod spid;
pub mod structure_model;
pub mod token_classes;
pub mod view;
pub mod workbook;
pub mod xlm_model;

pub use builder::{
    Built, DataTableSpec, FirstCalc, FormulaKind, Iterate, LoadPlan, ModelBuilder, NameSpec,
    TableSpec,
};
pub use savedata::{ExtLinkData, RichCell, RichPieces, SaveData};

#[inline]
pub fn deep<R>(f: impl FnOnce() -> R) -> R {
    xlcalc_stack::maybe_grow(64 * 1024, 1024 * 1024, f)
}

#[inline]
pub fn command_stack<R>(f: impl FnOnce() -> R) -> R {
    xlcalc_stack::maybe_grow(4 * 1024 * 1024, 64 * 1024 * 1024, f)
}
