use crate::coerce::ParseEnv;
use crate::types::{Area, Operand, RefGrid};
use xlcalc_core::address::SheetId;
use xlcalc_core::datetime::DateSystem;
use xlcalc_core::{Value, XlError};

pub trait Host {
    fn to_number(&self, v: &Value) -> Result<f64, XlError>;

    fn to_number_atp(&self, v: &Value) -> Result<f64, XlError>;

    fn atp_text_shift(&self, v: &Value) -> f64;

    fn parse_env(&self) -> ParseEnv<'_>;

    fn date_system(&self) -> DateSystem;

    fn random(&self) -> f64;

    fn now(&self) -> f64;

    fn interrupted(&self) -> bool;

    fn cell_value(&mut self, sheet: SheetId, row: u32, col: u32) -> Value;

    fn area_array(&mut self, area: &Area) -> Value;

    fn grid_cells(&mut self, g: &RefGrid) -> Value;

    fn deref(&mut self, op: Operand) -> Value;

    fn visit_area_until(&mut self, area: &Area, f: &mut dyn FnMut(u32, u32, &Value) -> bool);

    fn visit_area_numbers(
        &mut self,
        _area: &Area,
        _a_variant: bool,
        _propagate_errors: bool,
        _f: &mut dyn FnMut(&[f64]),
    ) -> Option<Result<(), XlError>> {
        None
    }
}
