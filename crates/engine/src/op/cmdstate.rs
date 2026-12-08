use xlcalc_core::address::{Rect, SheetId};

pub type TtcBlock = (SheetId, Rect, Vec<(u32, u32)>);

pub struct CommandState {
    pub insert_format_below: bool,

    pub ttc_block: Option<TtcBlock>,

    pub(crate) legacy_entry: bool,

    pub(crate) math_error: bool,
    pub(crate) share_plan: Option<crate::edit::share::SharePlan>,
}
