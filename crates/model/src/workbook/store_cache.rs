use rustc_hash::FxHashMap;
use std::sync::atomic::AtomicU32;
use std::sync::{Arc, RwLock};
use xlcalc_core::address::Rect;
use xlcalc_core::XlError;
use xlcalc_formula::formula::Formula;

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub enum Kind {
    Ordinal,

    Collate,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Id {
    pub kind: Kind,
    pub vertical: bool,
    pub fixed: u32,
    pub lo: u32,
    pub hi: u32,
}
pub type Pos = (u32, u32);

#[derive(Default)]
pub struct Index {
    pub num: FxHashMap<u64, Pos>,
    pub text: FxHashMap<Box<[u8]>, Pos>,
    pub bools: [Option<Pos>; 2],
    pub errs: Vec<(XlError, Pos)>,
    pub cells: usize,
}
pub struct Slot {
    pub formulas: bool,
    pub seen: AtomicU32,
    pub index: Option<Arc<Index>>,
}

#[derive(Default)]
pub struct Inner {
    pub slots: FxHashMap<Id, Slot>,
    pub cells: usize,
}

#[derive(Default)]
pub struct LookupCache {
    pub inner: RwLock<Inner>,
}
impl LookupCache {
    pub fn invalidate(&mut self, row: u32, col: u32) {
        let Ok(inner) = self.inner.get_mut() else {
            return;
        };
        if inner.slots.is_empty() {
            return;
        }
        let mut dropped = 0;
        inner.slots.retain(|id, slot| {
            let (at, along) = if id.vertical { (col, row) } else { (row, col) };
            let hit = id.fixed == at && (id.lo..=id.hi).contains(&along);
            if hit {
                dropped += slot.index.as_ref().map_or(0, |ix| ix.cells);
            }
            !hit
        });
        inner.cells -= dropped;
    }
}

pub type ColStates = Box<[(u64, u64, u64)]>;

#[derive(Default)]
pub struct CleanMemo {
    pub map: RwLock<FxHashMap<(Rect, bool), ColStates>>,
}

pub type KeyCache = std::sync::Mutex<std::collections::HashMap<usize, (Arc<Formula>, Arc<str>)>>;
