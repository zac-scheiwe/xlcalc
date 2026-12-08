use crate::drawing::{Emu4, Pos, Shape, ShapeKind, SheetDrawing};
use xlcalc_core::address::SheetId;

impl SheetDrawing {
    pub fn block(&self, id: u32) -> Vec<u32> {
        let mut out = Vec::new();
        self.collect_block(id, &mut out);
        out
    }

    pub fn collect_block(&self, id: u32, out: &mut Vec<u32>) {
        out.push(id);
        if let Some(Shape {
            kind: ShapeKind::Group(kids),
            ..
        }) = self.get(id)
        {
            for k in kids {
                self.collect_block(*k, out);
            }
        }
    }

    pub fn leaves(&self, id: u32) -> Vec<u32> {
        self.block(id)
            .into_iter()
            .filter(|i| {
                self.get(*i)
                    .is_some_and(|s| !matches!(s.kind, ShapeKind::Group(_)))
            })
            .collect()
    }

    pub fn listed_leaves(&self, id: u32) -> Vec<u32> {
        match self.listing.get(&id) {
            Some(l) => l
                .iter()
                .copied()
                .filter(|i| self.get(*i).is_some())
                .collect(),
            None => self.leaves(id),
        }
    }

    pub fn list_group(&mut self, id: u32) {
        if !self.listing.contains_key(&id) {
            let l = self.leaves(id);
            self.listing.insert(id, l);
        }
    }

    pub fn top_group(&self, id: u32) -> Option<u32> {
        let mut cur = self.get(id)?.parent?;
        while let Some(p) = self.get(cur).and_then(|s| s.parent) {
            cur = p;
        }
        Some(cur)
    }
}
impl crate::doc::DocData {
    pub fn ungroup_shape(&mut self, sheet: SheetId, id: u32) -> Option<Vec<u32>> {
        let d = self.drawing_mut(sheet);
        let i = d.index_of(id)?;
        let ShapeKind::Group(kids) = d.shapes[i].kind.clone() else {
            return None;
        };
        let outer = d.shapes[i].parent;
        d.listing.remove(&id);
        d.shapes.remove(i);
        for k in &kids {
            if let Some(s) = d.get_mut(*k) {
                s.parent = outer;
            }
        }
        if let Some(Shape {
            kind: ShapeKind::Group(sib),
            ..
        }) = outer.and_then(|o| d.get_mut(o))
        {
            let mut v = Vec::new();
            for x in sib.iter() {
                if *x == id {
                    v.extend(kids.iter().copied());
                } else {
                    v.push(*x);
                }
            }
            *sib = v;
        }
        Some(kids)
    }
}
impl crate::doc::DocData {
    pub fn z_order(&mut self, sheet: SheetId, id: u32, cmd: i32) {
        let d = self.drawing_mut(sheet);
        let Some(start) = d.index_of(id) else { return };
        let end = start + d.block(id).len();
        let parent = d.shapes[start].parent;
        let plen = parent.map_or(0, |p| d.block(p).len());
        let moved: Vec<Shape> = d.shapes.drain(start..end).collect();

        let pidx = parent.and_then(|p| d.index_of(p));
        let at = match cmd {
            0 if parent.is_none() => d.shapes.len(),
            1 if parent.is_none() => 0,
            0 if pidx.is_some() => pidx.map_or(start, |i| i + plen - moved.len()),
            1 if pidx.is_some() => pidx.map_or(start, |i| i + 1),
            2 if start < d.shapes.len() && d.shapes[start].parent == parent => {
                start + d.block(d.shapes[start].id).len()
            }
            3 => (0..start)
                .rev()
                .find(|i| d.shapes[*i].parent == parent)
                .unwrap_or(start),
            _ => start,
        };
        d.shapes.splice(at..at, moved);

        if let Some(p) = parent {
            let order: Vec<u32> = d.shapes.iter().map(|s| s.id).collect();
            if let Some(Shape {
                kind: ShapeKind::Group(kids),
                ..
            }) = d.shapes.iter_mut().find(|s| s.id == p)
            {
                kids.sort_by_key(|k| order.iter().position(|o| o == k));
            }
        }
    }
}

impl crate::workbook::Model {
    pub fn pos_for(&self, sheet: SheetId, placement: i32, r: Emu4) -> Pos {
        let (x, y, w, h) = r;

        let (x, y) = (
            x.clamp(
                0,
                self.col_left_emu(sheet, xlcalc_core::address::MAX_COLS) - 9525,
            ),
            y.clamp(
                0,
                self.row_top_emu(sheet, xlcalc_core::address::MAX_ROWS) - 9525,
            ),
        );
        match placement {
            1 => {
                let from = self.xy_anchor(sheet, x, y);
                let to = self.xy_anchor(sheet, x + w, y + h);
                let (fx, fy) = self.anchor_xy(sheet, &from);
                let (tx, ty) = self.anchor_xy(sheet, &to);
                if tx - fx == w && ty - fy == h {
                    Pos::Both { from, to }
                } else {
                    Pos::One { from, w, h }
                }
            }
            2 => Pos::One {
                from: self.xy_anchor(sheet, x, y),
                w,
                h,
            },
            _ => Pos::Abs { x, y, w, h },
        }
    }
}
