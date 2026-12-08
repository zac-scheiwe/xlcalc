use crate::eval::EvalCtx;
use xlcalc_core::{Array, Value, XlError};
use xlcalc_fnlib::types::Operand;

pub fn first_cell_or_lift(ctx: &mut EvalCtx, op: &Operand, f: fn(&Value) -> Value) -> Operand {
    let v = match op {
        Operand::Ref(r) => match r.areas().first() {
            Some(a) => ctx.cell_value(a.sheet, a.rect.r0, a.rect.c0),
            None => Value::Error(XlError::REF),
        },
        Operand::Val(v) => v.clone(),
        Operand::Missing => Value::Blank,
    };
    Operand::Val(match v {
        Value::Array(a) => {
            ctx.circ_lifted |= ctx.has_placeholders() && Value::Array(a.clone()).contains_circ();
            Array::new(a.rows, a.cols, a.data.iter().map(f).collect()).into_value()
        }
        v => f(&v),
    })
}
