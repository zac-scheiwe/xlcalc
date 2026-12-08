use super::{args, FnDef};
use crate::eval::call::call_lifted;
use crate::eval::EvalCtx;
use xlcalc_core::{Value, XlError};
use xlcalc_fnlib::statdist::regress::{linest, trend};
use xlcalc_fnlib::types::Operand;

pub const DEFS: &[FnDef] = &[
    args("LINEST", 1, 4, "RRRR", |c, o| linest_lifted(c, o, false)),
    args("LOGEST", 1, 4, "RRRR", |c, o| linest_lifted(c, o, true)),
    args("TREND", 1, 4, "RRRR", |c, o| trend_lifted(c, o, false)),
    args("GROWTH", 1, 4, "RRRR", |c, o| trend_lifted(c, o, true)),
];

const LIFT_LINEST: FnDef = args("LINEST", 1, 4, "RRVV", |_, _| Operand::Missing);
const LIFT_TREND: FnDef = args("TREND", 1, 4, "RRRV", |_, _| Operand::Missing);

fn flags_first_cell(ctx: &mut EvalCtx, ops: &[Operand], flags: &[usize]) -> Vec<Operand> {
    let mut ops = ops.to_vec();
    for &i in flags {
        if let Some(Operand::Ref(r)) = ops.get(i) {
            if let Some(a) = r.single() {
                let v = match ctx.cell_value(a.sheet, a.rect.r0, a.rect.c0) {
                    Value::Error(_) => Value::Error(XlError::VALUE),
                    v => v,
                };
                ops[i] = Operand::Val(v);
            }
        }
    }
    ops
}

fn linest_lifted(ctx: &mut EvalCtx, o: &[Operand], log: bool) -> Operand {
    let ops = flags_first_cell(ctx, o, &[2, 3]);
    call_lifted(ctx, &LIFT_LINEST, ops, &mut |c, o| linest(c, o, log))
}

fn trend_lifted(ctx: &mut EvalCtx, o: &[Operand], log: bool) -> Operand {
    let ops = flags_first_cell(ctx, o, &[3]);
    call_lifted(ctx, &LIFT_TREND, ops, &mut |c, o| trend(c, o, log))
}
