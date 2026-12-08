use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_formula::edit_geom::Move;
use xlcalc_formula::edit_geom::{edit_refs, map_refs, shift_cref, targets_sheet, within_limit};
use xlcalc_formula::edit_geom::{RefEdit, Shift};
use xlcalc_formula::formula::SheetRef;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum ObjFmla {
    Link,

    Fill,

    Drawing,
}

pub type Obj = (SheetId, u32);

pub fn host(sheet: SheetId) -> CellAddr {
    CellAddr::new(sheet, 0, 0)
}
impl crate::workbook::Model {
    pub fn object_formulas_shift(&mut self, s: &Shift) {
        for (&(sheet, ..), root) in &mut self.object_formulas {
            let at = host(sheet);
            *root = map_refs(root, &mut |sh, cref| {
                if !targets_sheet(sh, sheet, s.sheet) {
                    None
                } else if within_limit(cref, at, s) {
                    Some(shift_cref(cref, at, at, s).ok())
                } else {
                    s.straddle(cref, at, at).map(Some)
                }
            });
        }
    }

    pub fn object_formulas_move(&mut self, mv: &Move) {
        for (&(sheet, ..), root) in &mut self.object_formulas {
            let at = host(sheet);
            *root = edit_refs(root, &mut |sh, cref| match mv.edit(sh, cref, at, at) {
                RefEdit::Set(SheetRef::Sheet(to), _)
                    if matches!(sh, SheetRef::Current) && to != sheet =>
                {
                    RefEdit::Dead(SheetRef::Current)
                }
                e => e,
            });
        }
    }
}
