use crate::workbook::{EditError, Entry, FormulaId, Model};
use xlcalc_core::address::{CellAddr, Rect, SheetId};

pub const PART_OF_ARRAY: &str = "You can't change part of an array.";
pub fn part_of_array() -> EditError {
    EditError::Compile(PART_OF_ARRAY.into())
}
pub fn inside(a: &Rect, b: &Rect) -> bool {
    b.r0 <= a.r0 && a.r1 <= b.r1 && b.c0 <= a.c0 && a.c1 <= b.c1
}

pub fn shift_keeps_block(s: &xlcalc_formula::edit_geom::Shift, b: &Rect) -> bool {
    use xlcalc_formula::edit_geom::Axis;
    let (p, q, u, v) = match s.axis {
        Axis::Rows => (b.r0, b.r1, b.c0, b.c1),
        Axis::Cols => (b.c0, b.c1, b.r0, b.r1),
    };
    let (l0, l1) = s.limit.unwrap_or((0, u32::MAX));
    if v < l0 || u > l1 || q < s.at {
        return true;
    }
    let across = l0 <= u && v <= l1;
    if s.insert {
        p >= s.at && across
    } else {
        let end = s.at + s.count - 1;
        across && (p > end || (s.at <= p && q <= end))
    }
}
impl Model {
    pub fn array_block(&self, fid: FormulaId) -> Option<Rect> {
        let f = self.formula(fid);
        let (rows, cols) = f.array?;
        Some(Rect::new(
            f.addr.row,
            f.addr.col,
            f.addr.row + rows - 1,
            f.addr.col + cols - 1,
        ))
    }

    pub fn array_at(&self, addr: CellAddr) -> Option<(FormulaId, Rect)> {
        let sh = self.sheet(addr.sheet)?;
        let fid = match sh.cells.get(addr.row, addr.col) {
            Some(Entry::Formula(f)) => *f,
            Some(_) => return None,
            None => sh.spills.owner_of(addr.row, addr.col)?,
        };
        let block = self.array_block(fid)?;
        block.contains(addr.row, addr.col).then_some((fid, block))
    }

    pub fn current_array(&self, addr: CellAddr) -> Option<Rect> {
        if let Some(t) = self.data_tables.iter().find(|t| t.contains_interior(addr)) {
            let sheet = t.sheet;
            let all = self
                .merges(sheet)
                .into_iter()
                .filter(|m| m.intersects(&t.rect))
                .fold(t.rect, |a, m| a.union_bounds(&m));
            return Some(all);
        }
        let (_, b) = self.array_at(addr)?;
        if b.is_cell() {
            if let Some(m) = self.merge_at(addr) {
                return Some(m);
            }
        }
        Some(b)
    }

    pub fn host_block(&self, host: CellAddr) -> Option<Rect> {
        let fid = self.formula_at(host)?;
        self.array_block(fid).filter(|b| !b.is_cell())
    }

    pub fn in_multi_cell_array(&self, addr: CellAddr) -> bool {
        self.array_at(addr).is_some_and(|(_, b)| !b.is_cell())
    }
    pub fn has_arrays(&self) -> bool {
        self.arrays_seen
            && self
                .formulas
                .iter()
                .flatten()
                .any(|f| f.array.is_some_and(|(r, c)| r > 1 || c > 1))
    }

    pub fn array_blocks(&self, sheet: SheetId) -> Vec<(FormulaId, Rect)> {
        if !self.arrays_seen {
            return Vec::new();
        }
        self.formula_ids()
            .filter(|&f| self.formula(f).addr.sheet == sheet)
            .filter_map(|f| self.array_block(f).map(|b| (f, b)))
            .filter(|(_, b)| !b.is_cell())
            .collect()
    }

    pub fn guard_arrays_rect(&self, sheet: SheetId, rect: Rect) -> Result<(), EditError> {
        if !self.has_arrays() {
            return Ok(());
        }
        for (_, b) in self.array_blocks(sheet) {
            if b.intersects(&rect) && b.intersection(&rect) != Some(b) {
                return Err(part_of_array());
            }
        }
        Ok(())
    }

    pub fn cells_to_visit(&self, sheet: SheetId, rect: Rect) -> Vec<(u32, u32)> {
        if rect.rows() as u64 * rect.cols() as u64 <= 1 << 20 {
            let mut v = Vec::with_capacity((rect.rows() * rect.cols()) as usize);
            for r in rect.r0..=rect.r1 {
                for c in rect.c0..=rect.c1 {
                    v.push((r, c));
                }
            }
            return v;
        }
        let mut v: Vec<(u32, u32)> = self
            .sheet(sheet)
            .map(|sh| sh.cells.iter_rect(rect).map(|(r, c, _)| (r, c)).collect())
            .unwrap_or_default();
        v.sort_unstable();
        v
    }

    pub fn guard_arrays_shift(
        &self,
        s: &xlcalc_formula::edit_geom::Shift,
    ) -> Result<(), EditError> {
        if !self.has_arrays() {
            return Ok(());
        }
        for (_, b) in self.array_blocks(s.sheet) {
            if !shift_keeps_block(s, &b) {
                return Err(part_of_array());
            }
        }
        Ok(())
    }

    pub fn guard_arrays_move(
        &self,
        ss: SheetId,
        src: Rect,
        ds: SheetId,
        dest: Rect,
    ) -> Result<(), EditError> {
        if !self.has_arrays() {
            return Ok(());
        }
        self.guard_arrays_rect(ss, src)?;
        for (_, b) in self.array_blocks(ds) {
            let moving = ds == ss && inside(&b, &src);
            if !moving && b.intersects(&dest) && !inside(&b, &dest) {
                return Err(part_of_array());
            }
        }
        Ok(())
    }

    pub fn clear_allowed(&mut self, addr: CellAddr) -> bool {
        self.sheet(addr.sheet).is_some()
            && !self.data_table_ignores(addr)
            && !self.in_multi_cell_array(addr)
    }
}
