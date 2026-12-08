pub mod args;
pub mod arrays;
mod casemap;
mod casemap_letters;
mod cellformat;
pub mod criteria;
pub mod dynamic;
pub mod info;
pub mod logical;
pub mod lookup;
pub mod lookup_index;
pub mod math;
mod regress_lift;
pub mod stats;
pub mod sum_cache;
pub mod text;
mod text_fast;
pub mod textfmt;
pub mod xlm;

use std::sync::LazyLock;

use crate::eval::EvalCtx;
use xlcalc_core::Value;
use xlcalc_fnlib::types::Operand;
use xlcalc_formula::formula::Node;
use xlcalc_formula::meta::flags_of;
use xlcalc_formula::meta::FnCls;
use xlcalc_formula::meta::FuncId;
use xlcalc_formula::meta::ParamClass;

#[derive(Clone, Copy)]
pub enum Imp {
    Scalar(fn(&mut EvalCtx, &[Value]) -> Value),

    Args(fn(&mut EvalCtx, &[Operand]) -> Operand),

    Lazy(fn(&mut EvalCtx, &[Node]) -> Operand),

    HScalar(fn(&mut dyn xlcalc_fnlib::host::Host, &[Value]) -> Value),

    HArgs(fn(&mut dyn xlcalc_fnlib::host::Host, &[Operand]) -> Operand),
}

#[derive(Clone, Copy)]
pub struct FnDef {
    pub name: &'static str,
    pub min_args: u8,
    pub max_args: u8,

    pub params: &'static str,
    pub imp: Imp,

    pub info: Option<&'static FnInfo>,
}

impl FnDef {
    fn from_lib(k: &xlcalc_fnlib::def::KDef) -> FnDef {
        use xlcalc_fnlib::def::KImp;
        FnDef {
            name: k.name,
            min_args: k.min_args,
            max_args: k.max_args,
            params: k.params,
            imp: match k.imp {
                KImp::Scalar(f) => Imp::HScalar(f),
                KImp::Args(f) => Imp::HArgs(f),
            },
            info: None,
        }
    }

    pub fn param_letter(&self, i: usize) -> u8 {
        xlcalc_formula::meta::param_letter(self.params, i)
    }

    pub fn volatile(&self) -> bool {
        xlcalc_formula::meta::volatile(self.name, &cls_of(self))
    }

    pub fn volatile_record(&self) -> bool {
        xlcalc_formula::meta::volatile_record(&cls_of(self))
    }

    pub fn param_class(&self, i: usize) -> ParamClass {
        xlcalc_formula::meta::param_class(self.params, &cls_of(self), i)
    }
}

#[derive(Clone, Copy)]
pub struct SlotInfo {
    pub value_arg: bool,

    pub mask: u32,

    pub class: ParamClass,

    pub letter_b: bool,

    pub consumes_span: bool,
}

const SLOTS: usize = 8;

pub struct FnInfo {
    pub flags: u32,
    pub slots: [SlotInfo; SLOTS],

    pub tail: TailFacts,
}

#[derive(Clone, Copy)]
pub struct TailFacts {
    pub lead: bool,

    pub array_slot: bool,

    pub long: Option<[u8; SLOTS]>,
}

fn tail_facts(def: &FnDef, cls: FnCls) -> TailFacts {
    TailFacts {
        lead: def.params.bytes().any(|b| matches!(b, b'E' | b'X' | b'M')),
        array_slot: cls
            .ftab
            .is_some_and(|f| f.masks.iter().any(|m| m & 0x40 != 0)),
        long: (def.name != "SWITCH").then(|| {
            std::array::from_fn(|i| crate::eval::call::long_slot(def, cls, i, usize::MAX))
        }),
    }
}

fn slot_for(def: &FnDef, cls: FnCls, i: usize) -> SlotInfo {
    use xlcalc_formula::formula::classes;
    use xlcalc_formula::legacy_classes::{class_of_arg_mask, mask_in};
    let letter = cls
        .flags
        .map(|e| class_of_arg_mask(mask_in(e, i, usize::MAX)));
    let b = def.params.as_bytes();
    let class = if letter == Some(b'Q') {
        xlcalc_formula::meta::ParamClass::Reference
    } else if b.is_empty() {
        xlcalc_formula::meta::ParamClass::Value
    } else {
        match b[i.min(b.len() - 1)] {
            b'R' | b'E' | b'X' | b'M' => xlcalc_formula::meta::ParamClass::Raw,
            b'Q' if cls.flags.is_none() => xlcalc_formula::meta::ParamClass::Reference,
            _ => xlcalc_formula::meta::ParamClass::Value,
        }
    };
    let mask = classes::arg_mask(cls.ftab, i);
    SlotInfo {
        value_arg: letter == Some(b'V'),
        mask,
        class,
        letter_b: def.param_letter(i) == b'B',
        consumes_span: mask & 0x8 != 0 && classes::takes_span(cls.ftab),
    }
}

impl FnDef {
    #[inline]
    pub fn slot(&self, i: usize) -> SlotInfo {
        match self.info {
            Some(inf) if i < SLOTS => inf.slots[i],
            _ => slot_for(self, cls_of(self), i),
        }
    }

    #[inline]
    pub fn tail(&self) -> TailFacts {
        match self.info {
            Some(inf) => inf.tail,
            None => tail_facts(self, cls_of(self)),
        }
    }

    #[inline]
    pub fn flags(&self) -> u32 {
        match self.info {
            Some(inf) => inf.flags,
            None => flags_of(self.name),
        }
    }
}

pub const MANY: u8 = 255;

pub const MANY254: u8 = 254;

pub const fn scalar_p(
    name: &'static str,
    min: u8,
    max: u8,
    params: &'static str,
    f: fn(&mut EvalCtx, &[Value]) -> Value,
) -> FnDef {
    FnDef {
        params,
        ..scalar(name, min, max, f)
    }
}

pub const fn scalar(
    name: &'static str,
    min: u8,
    max: u8,
    f: fn(&mut EvalCtx, &[Value]) -> Value,
) -> FnDef {
    FnDef {
        name,
        min_args: min,
        max_args: max,
        params: "",
        imp: Imp::Scalar(f),
        info: None,
    }
}

pub const fn args(
    name: &'static str,
    min: u8,
    max: u8,
    params: &'static str,
    f: fn(&mut EvalCtx, &[Operand]) -> Operand,
) -> FnDef {
    FnDef {
        name,
        min_args: min,
        max_args: max,
        params,
        imp: Imp::Args(f),
        info: None,
    }
}

pub const fn lazy(
    name: &'static str,
    min: u8,
    max: u8,
    f: fn(&mut EvalCtx, &[Node]) -> Operand,
) -> FnDef {
    FnDef {
        name,
        min_args: min,
        max_args: max,
        params: "R",
        imp: Imp::Lazy(f),
        info: None,
    }
}

struct Registry {
    defs: Vec<FnDef>,
}

pub fn cls_of(d: &FnDef) -> FnCls {
    let at = std::ptr::from_ref(d) as usize;
    let r = REGISTRY.defs.as_ptr_range();
    let (lo, hi) = (r.start as usize, r.end as usize);
    if at >= lo && at < hi {
        xlcalc_formula::meta::cls_at((at - lo) / std::mem::size_of::<FnDef>())
    } else {
        xlcalc_formula::meta::FnCls::of_name(d.name)
    }
}

static REGISTRY: LazyLock<Registry> = LazyLock::new(|| {
    let mut defs = Vec::new();
    let lib = |defs: &mut Vec<FnDef>, group: &[xlcalc_fnlib::def::KDef]| {
        defs.extend(group.iter().map(FnDef::from_lib));
    };
    for group in [
        math::DEFS,
        stats::DEFS,
        logical::DEFS,
        xlm::DEFS,
        xlm::REF_DEFS,
        info::DEFS,
        text::DEFS,
        lookup::DEFS,
    ] {
        defs.extend_from_slice(group);
    }
    lib(&mut defs, xlcalc_fnlib::datetime_fns::DEFS);
    for group in [dynamic::DEFS, criteria::DEFS, arrays::DEFS, textfmt::DEFS] {
        defs.extend_from_slice(group);
    }
    lib(&mut defs, xlcalc_fnlib::financial::DEFS);
    lib(&mut defs, xlcalc_fnlib::statdist::DEFS);
    defs.extend_from_slice(regress_lift::DEFS);
    lib(&mut defs, xlcalc_fnlib::engineering::DEFS);
    lib(&mut defs, xlcalc_fnlib::calendar::DEFS);
    lib(&mut defs, xlcalc_fnlib::xml::DEFS);
    assert_eq!(
        defs.len(),
        xlcalc_formula::meta::count(),
        "registry and meta table differ in length"
    );
    for (i, d) in defs.iter().enumerate() {
        let t = xlcalc_formula::meta::of(i as FuncId);
        assert!(
            (t.name, t.min_args, t.max_args, t.params)
                == (d.name, d.min_args, d.max_args, d.params),
            "meta entry {i} ({}) differs from the definition of {}",
            t.name,
            d.name
        );
    }
    let cls: Vec<FnCls> = (0..defs.len()).map(xlcalc_formula::meta::cls_at).collect();
    for (d, c) in defs.iter_mut().zip(&cls) {
        let slots = std::array::from_fn(|i| slot_for(d, *c, i));
        let tail = tail_facts(d, *c);
        d.info = Some(Box::leak(Box::new(FnInfo {
            flags: flags_of(d.name),
            slots,
            tail,
        })));
    }
    Registry { defs }
});

pub fn def(id: FuncId) -> &'static FnDef {
    &REGISTRY.defs[id as usize]
}

#[cfg(test)]
mod parser_names {
    #[test]
    fn names_match_parser_list() {
        assert_eq!(xlcalc_formula::meta::names(), xlcalc_parser::fnnames::NAMES);
    }
}

#[cfg(test)]
mod legacy_table_tests {
    use super::def;
    use xlcalc_formula::meta::{lookup, names};

    #[test]
    fn defs_match_table() {
        for n in names() {
            let d = def(lookup(n).unwrap());
            let Some(f) = xlcalc_formula::legacy_single::ftab(&n.to_uppercase()) else {
                continue;
            };
            if n.eq_ignore_ascii_case("IF") {
                continue;
            }
            let (min, max) = ((f.arity & 0xff) as u8, (f.argc_max - 1).min(255) as u8);
            assert_eq!((d.min_args, d.max_args), (min, max), "{n}");
        }
    }
}
