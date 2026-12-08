use crate::host::Host;
use crate::types::Operand;
use xlcalc_core::Value;

#[derive(Clone, Copy)]
pub enum KImp {
    Scalar(fn(&mut dyn Host, &[Value]) -> Value),

    Args(fn(&mut dyn Host, &[Operand]) -> Operand),
}

#[derive(Clone, Copy)]
pub struct KDef {
    pub name: &'static str,
    pub min_args: u8,
    pub max_args: u8,
    pub params: &'static str,
    pub imp: KImp,
}

pub const MANY: u8 = 255;

pub const MANY254: u8 = 254;

pub const fn scalar_p(
    name: &'static str,
    min: u8,
    max: u8,
    params: &'static str,
    f: fn(&mut dyn Host, &[Value]) -> Value,
) -> KDef {
    KDef {
        params,
        ..scalar(name, min, max, f)
    }
}

pub const fn scalar(
    name: &'static str,
    min: u8,
    max: u8,
    f: fn(&mut dyn Host, &[Value]) -> Value,
) -> KDef {
    KDef {
        name,
        min_args: min,
        max_args: max,
        params: "",
        imp: KImp::Scalar(f),
    }
}

pub const fn args(
    name: &'static str,
    min: u8,
    max: u8,
    params: &'static str,
    f: fn(&mut dyn Host, &[Operand]) -> Operand,
) -> KDef {
    KDef {
        name,
        min_args: min,
        max_args: max,
        params,
        imp: KImp::Args(f),
    }
}
