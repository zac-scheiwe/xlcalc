use smallvec::SmallVec;
use xlcalc_core::address::{Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Text;

#[derive(Clone, Debug, PartialEq)]
pub enum Prec {
    Cell(SheetId, u32, u32),
    Range(SheetId, Rect),
    Name(Text),
}
impl Prec {
    pub fn is_line(&self) -> bool {
        matches!(self, Prec::Range(_, r)
            if (r.r0 == 0 && r.r1 == MAX_ROWS - 1) || (r.c0 == 0 && r.c1 == MAX_COLS - 1))
    }
}

pub type Precs = SmallVec<[Prec; 1]>;
