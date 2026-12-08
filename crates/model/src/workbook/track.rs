use rustc_hash::FxHashMap;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_formula::edit_geom::Shift;
use xlcalc_formula::edit_geom::{Adj, Move};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct TrackId(pub u32);

#[derive(Default)]
pub struct Tracks {
    pub next: u32,
    pub live: FxHashMap<u32, (SheetId, Rect)>,
}
impl Tracks {
    pub fn adjust(&mut self, sheet: SheetId, f: impl Fn(&Rect) -> Option<Rect>) {
        self.live.retain(|_, (s, r)| {
            if *s != sheet {
                return true;
            }
            match f(r) {
                Some(n) => {
                    *r = n;
                    true
                }
                None => false,
            }
        });
    }
}
impl crate::doc::DocData {
    pub fn track(&mut self, sheet: SheetId, rect: Rect) -> TrackId {
        let id = self.tracks.next;
        self.tracks.next += 1;
        self.tracks.live.insert(id, (sheet, rect));
        TrackId(id)
    }

    pub fn tracked(&self, id: TrackId) -> Option<(SheetId, Rect)> {
        self.tracks.live.get(&id.0).copied()
    }

    pub fn untrack(&mut self, id: TrackId) {
        self.tracks.live.remove(&id.0);
    }
}
impl crate::doc::DocData {
    pub fn track_shift(&mut self, s: &Shift) {
        self.tracks.adjust(s.sheet, |r| s.adjust_rect(r));
    }
}
impl crate::doc::DocData {
    pub fn track_move(&mut self, mv: &Move) {
        self.tracks.live.retain(|_, (s, r)| match mv.adjust(*s, r) {
            Adj::Keep => true,
            Adj::To(n) | Adj::Moved(n) => {
                *r = n;
                true
            }
            Adj::Dead => false,
        });
    }
}
impl crate::doc::DocData {
    pub fn track_drop_sheet(&mut self, sheet: SheetId) {
        self.tracks.live.retain(|_, (s, _)| *s != sheet);
    }
}
