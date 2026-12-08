use crate::calc_notes::Command;
use rustc_hash::FxHashSet;
use xlcalc_model::workbook::FormulaId;

pub const SLOTS: usize = 100;

pub const WHOLE_ROW: u16 = 0xffff;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Slot {
    pub col: u16,
    pub row: u32,
}

#[derive(Clone, Debug, Default)]
pub struct Sbr {
    pub slots: Vec<Option<Slot>>,

    pub cmd: Option<Command>,

    pub entry: bool,

    pub spared: Option<FxHashSet<FormulaId>>,

    pub edits: u32,
}
impl Sbr {
    pub fn forget_slots(&mut self) {
        self.slots.clear();
    }

    pub fn rec(&mut self, recs: &[Option<Slot>]) {
        if recs.len() > SLOTS {
            self.forget_slots();
            return;
        }
        if self.slots.len() < recs.len() {
            self.slots.resize(recs.len(), None);
        }
        self.slots[..recs.len()].copy_from_slice(recs);
    }

    pub fn slot(&self, i: usize) -> Option<Slot> {
        self.slots.get(i).copied().flatten()
    }
}
