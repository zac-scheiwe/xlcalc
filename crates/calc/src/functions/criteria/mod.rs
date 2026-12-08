pub mod crit;
pub mod db;
pub mod ifs;
pub mod index;
pub mod stats;
pub mod subtotal;

use self::db::{dfunc, DKind};
use self::ifs::Agg;
use super::{args, FnDef};

const PAIRS: &str = concat!(
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
);

const VALUE_PAIRS: &str = concat!(
    "R",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
    "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV",
);

pub const DEFS: &[FnDef] = &[
    args("COUNTIF", 2, 2, "RV", ifs::countif),
    args("SUMIF", 2, 3, "RVR", |c, o| ifs::sumif(c, o, Agg::Sum)),
    args("AVERAGEIF", 2, 3, "RVR", |c, o| {
        ifs::sumif(c, o, Agg::Average)
    }),
    args("COUNTIFS", 2, 255, PAIRS, |c, o| ifs::ifs(c, o, Agg::Count)),
    args("SUMIFS", 3, 255, VALUE_PAIRS, |c, o| {
        ifs::ifs(c, o, Agg::Sum)
    }),
    args("AVERAGEIFS", 3, 255, VALUE_PAIRS, |c, o| {
        ifs::ifs(c, o, Agg::Average)
    }),
    args("MAXIFS", 3, 254, VALUE_PAIRS, |c, o| {
        ifs::ifs(c, o, Agg::Max)
    }),
    args("MINIFS", 3, 254, VALUE_PAIRS, |c, o| {
        ifs::ifs(c, o, Agg::Min)
    }),
    args("DSUM", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Sum)),
    args("DAVERAGE", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Average)),
    args("DCOUNT", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Count)),
    args("DCOUNTA", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::CountA)),
    args("DGET", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Get)),
    args("DMAX", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Max)),
    args("DMIN", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Min)),
    args("DPRODUCT", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Product)),
    args("DSTDEV", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::StDev)),
    args("DSTDEVP", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::StDevP)),
    args("DVAR", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::Var)),
    args("DVARP", 3, 3, "RRR", |c, o| dfunc(c, o, DKind::VarP)),
    args("SUBTOTAL", 2, 255, "VR", subtotal::subtotal),
    args("AGGREGATE", 3, 254, "RRR", subtotal::aggregate),
];
