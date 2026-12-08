use xlcalc_core::address::CellAddr;

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Iterate {
    pub count: u32,
    pub delta: f64,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct LoadPlan {
    pub manual: bool,

    pub kept: bool,

    pub calc_id: u32,

    pub iterate: Option<Iterate>,

    pub precision_as_displayed: bool,

    pub uncached_arrays: Vec<CellAddr>,

    pub always_recalc: Vec<CellAddr>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum FirstCalc {
    KeepStale { pending: Option<u32> },

    OpenLikeExcel,

    Full,
}

impl LoadPlan {
    pub fn first_calc(&self) -> FirstCalc {
        match (self.manual, self.kept) {
            (true, kept) => FirstCalc::KeepStale {
                pending: (!kept).then_some(self.calc_id),
            },
            (false, true) => FirstCalc::OpenLikeExcel,
            (false, false) => FirstCalc::Full,
        }
    }
}
