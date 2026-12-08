use xlcalc_core::address::CellAddr;
use xlcalc_core::address::Rect;
use xlcalc_core::address::SheetId;
use xlcalc_model::workbook::Model;

pub mod calc;
pub mod calc_fast;
pub mod calc_notes;
mod calc_state;
pub mod carry_book;
pub mod cellfmt_book;
pub mod cfv_book;
pub mod cfv_edit_book;
pub mod cfv_eval;
pub mod colwidth_book;
pub mod cse_eval;
pub mod datatable_calc;
pub mod drawing_book;
pub mod eval;
pub mod formula_print_book;
pub mod functions;
pub mod graph;
pub mod host;
pub mod legacy_book;
pub mod listhdr_book;
pub mod mtr;
pub mod objfmla_book;
pub mod refit_book;
pub mod rich_book;
pub mod rowheight_book;
pub mod save_data;
pub mod scenarios_book;
#[cfg(test)]
mod test_support;
pub mod view_book;
pub mod view_filter;
pub(crate) mod volkern;
pub mod volpre;
pub mod walk;
pub mod workbook;
pub mod xlm;

pub fn parse_cell_ref_in(model: &Model, text: &str, default_sheet: SheetId) -> Option<CellAddr> {
    let (sheet, cell) = match text.rfind('!') {
        Some(i) => {
            let name = text[..i].trim_matches('\'').replace("''", "'");
            (model.sheet_by_name(&name)?.id, &text[i + 1..])
        }
        None => (default_sheet, text),
    };
    let (row, col, _, _) = xlcalc_core::address::parse_a1_cell(cell.trim())?;
    Some(xlcalc_core::address::CellAddr::new(sheet, row, col))
}

pub fn parse_range_ref_in(
    model: &Model,
    text: &str,
    default_sheet: SheetId,
) -> Option<(SheetId, Rect)> {
    let (sheet, body) = match text.rfind('!') {
        Some(i) => {
            let name = text[..i].trim_matches('\'').replace("''", "'");
            (model.sheet_by_name(&name)?.id, &text[i + 1..])
        }
        None => (default_sheet, text),
    };
    Some((
        sheet,
        xlcalc_core::address::parse_a1_rect(&body.trim().replace('$', ""))?,
    ))
}
