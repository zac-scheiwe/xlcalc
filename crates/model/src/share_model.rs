use crate::workbook::Entry;
use rustc_hash::FxHashMap;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
impl crate::workbook::Model {
    pub fn share_members(&self, used: &[u32]) -> FxHashMap<u32, usize> {
        let mut members: FxHashMap<u32, usize> = used.iter().map(|&g| (g, 0)).collect();
        let mut short = members.len();
        if short == 0 {
            return members;
        }

        for f in &self.cold {
            if let Some(n) = f.share.and_then(|g| members.get_mut(&g)) {
                *n += 1;
                if *n == 2 {
                    short -= 1;
                    if short == 0 {
                        break;
                    }
                }
            }
        }
        members
    }

    pub fn share_pairs(
        &self,
        sheet: SheetId,
        src: Rect,
        tiles: &[CellAddr],
    ) -> Vec<(CellAddr, CellAddr)> {
        let Some(sh) = self.sheet(sheet) else {
            return Vec::new();
        };
        let cells: Vec<(u32, u32)> = sh
            .cells
            .iter_rect(src)
            .filter(|(_, _, e)| matches!(e, Entry::Formula(_)))
            .map(|(r, c, _)| (r, c))
            .collect();
        tiles
            .iter()
            .flat_map(|t| {
                cells.iter().map(move |&(r, c)| {
                    (
                        CellAddr::new(sheet, r, c),
                        CellAddr::new(t.sheet, t.row + r - src.r0, t.col + c - src.c0),
                    )
                })
            })
            .collect()
    }
}
