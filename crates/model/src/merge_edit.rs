use xlcalc_core::address::{CellAddr, Rect, SheetId};

use crate::merge::merged_cell;
use xlcalc_formula::edit_geom::inside;
pub type ArrayPaste = Vec<(
    CellAddr,
    std::sync::Arc<xlcalc_formula::formula::Formula>,
    (u32, u32),
)>;
use crate::workbook::EditError;

pub struct PasteBlocks {
    pub arrays: ArrayPaste,
    pub dest_sheet: SheetId,
    pub dest: Rect,

    pub merges: Vec<Rect>,
}
impl crate::workbook::Model {
    pub fn guard_paste_merges(
        &self,
        sheet: SheetId,
        target: Rect,
        dst: Rect,
        keep_one: bool,
        spec: &crate::pastespecial::PasteSpecial,
    ) -> Result<(Vec<Rect>, Vec<Rect>), EditError> {
        use crate::pastespecial::PasteWhat;
        if spec.what == PasteWhat::Values {
            self.guard_merges_touch(sheet, target)?;
            return Ok((vec![], vec![]));
        }
        if keep_one {
            return Ok((vec![], vec![]));
        }

        let region = if spec.what == PasteWhat::Formats && (dst.rows() > 1 || dst.cols() > 1) {
            dst
        } else {
            target
        };
        let hit: Vec<Rect> = self.merges.hitting(sheet, &region).into_iter().collect();

        let loose = spec.what == PasteWhat::All && spec.op != crate::pastespecial::PasteOp::None;
        if !loose && hit.iter().any(|m| !inside(m, &region)) {
            return Err(merged_cell());
        }
        Ok(if spec.what == PasteWhat::Formulas {
            (vec![], hit)
        } else {
            (hit, vec![])
        })
    }
}
