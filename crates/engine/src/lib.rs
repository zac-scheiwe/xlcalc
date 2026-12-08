#[inline]
pub(crate) fn command_stack<R>(f: impl FnOnce() -> R) -> R {
    xlcalc_stack::maybe_grow(4 * 1024 * 1024, 64 * 1024 * 1024, f)
}

#[inline]
pub(crate) fn deep<R>(f: impl FnOnce() -> R) -> R {
    xlcalc_stack::maybe_grow(64 * 1024, 1024 * 1024, f)
}

pub mod edit;
mod op;
mod workbook;

pub use op::cmdstate::CommandState;
pub use op::load::Loaded;
pub use op::notice::{paste_area, Outcome};
pub use op::options::{EditOptions, EditStats};
pub use workbook::Workbook;

pub fn sheet_name_text(name: &str) -> String {
    xlcalc_parser::print::sheet_name_text(name)
}

pub fn function_signatures() -> Vec<String> {
    xlcalc_formula::meta::names()
        .into_iter()
        .map(|n| {
            let d = xlcalc_calc::functions::def(xlcalc_formula::meta::lookup(n).unwrap());
            format!("{} {} {} {:?}", n, d.min_args, d.max_args, d.params)
        })
        .collect()
}
use xlcalc_calc::{parse_cell_ref_in, parse_range_ref_in};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::gdi_metrics;
use xlcalc_legacy_tables::legacy_ftab;

pub fn window_header_hp(zoom: u32) -> i64 {
    let z = zoom.clamp(10, 400);
    let ppem = ((220 + 5) / 10 * z + 50) / 100;
    let (a, d) =
        gdi_metrics::ascent_descent(&gdi_metrics::tm("Aptos Narrow", false, false, ppem.max(2)));
    i64::from(a + d)
}

pub fn window_rows_with(zoom: f64, hp: &dyn Fn(u32) -> u32) -> u32 {
    let z = i64::from(zoom.round().clamp(10.0, 400.0) as u32);
    let avail = 1376_i64;
    let mut acc = window_header_hp(z as u32);
    let mut r = 0_u32;
    while r < 1_048_576 {
        let u = (i64::from(hp(r)) * z * 2 + 100) / 200;
        if acc + u > avail {
            return r + 1;
        }
        acc += u;
        r += 1;
        if acc == avail {
            return r;
        }
    }
    1_048_576
}

pub fn ifunc_name(ifunc: u16) -> Option<&'static str> {
    legacy_ftab::FTAB.get(usize::from(ifunc)).map(|f| f.name)
}

pub fn ifunc_arg_mask(ifunc: u16, arg: usize) -> Option<u32> {
    let m = legacy_ftab::FTAB.get(usize::from(ifunc))?.masks;
    m.get(arg).or_else(|| m.last()).copied()
}

pub fn parse_cell_ref(wb: &Workbook, text: &str, default_sheet: SheetId) -> Option<CellAddr> {
    parse_cell_ref_in(wb.model(), text, default_sheet)
}

pub fn round_worksheet(x: f64, digits: i32) -> f64 {
    xlcalc_fnlib::mathk::round_decimal(x, digits, xlcalc_fnlib::mathk::RoundMode::HalfAway)
}

pub fn parse_range_ref(
    wb: &Workbook,
    text: &str,
    default_sheet: SheetId,
) -> Option<(SheetId, Rect)> {
    parse_range_ref_in(wb.model(), text, default_sheet)
}
