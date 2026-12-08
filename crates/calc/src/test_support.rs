use crate::calc_state::ScratchBook;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::Value;
use xlcalc_fnlib::types::{Area, Operand, Reference};
use xlcalc_model::workbook::Entry;

pub struct TestBook(pub ScratchBook);

impl TestBook {
    pub fn new() -> TestBook {
        TestBook(ScratchBook::new())
    }

    pub fn sheet(&self) -> xlcalc_core::address::SheetId {
        self.0.model.sheet_at(0).id
    }

    pub fn put(&mut self, row: u32, col: u32, v: Value) {
        let s = self.sheet();
        let sh = self.0.model.sheet_mut(s).expect("the first sheet");
        sh.cells.set(row, col, Entry::Const(v));
    }

    pub fn area(&self, r0: u32, c0: u32, r1: u32, c1: u32) -> Operand {
        Operand::Ref(Reference::Area(self.area_of(r0, c0, r1, c1)))
    }

    pub fn area_of(&self, r0: u32, c0: u32, r1: u32, c1: u32) -> Area {
        Area {
            sheet: self.sheet(),
            rect: Rect::new(r0, c0, r1, c1),
        }
    }

    pub fn host(&self) -> CellAddr {
        CellAddr::new(self.sheet(), 0, 20)
    }
}

pub struct Rng(pub u64);
impl Rng {
    pub fn next(&mut self, m: u32) -> u32 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        ((self.0 >> 33) % m as u64) as u32
    }
}
