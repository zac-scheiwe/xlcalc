use xlcalc_core::Value;
use xlcalc_fnlib::types::Area;

#[derive(Clone, Debug)]
pub enum Evaluated {
    Value(Value),
    Ref(Vec<Area>),
}
