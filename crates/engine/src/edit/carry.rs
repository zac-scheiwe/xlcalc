use crate::workbook::Workbook;
use xlcalc_core::address::SheetId;
use xlcalc_model::carry::*;
use xlcalc_model::drawing::{Anchor, Pos, Shape, ShapeKind};
impl Workbook {
    pub fn control_anchor_set(
        &mut self,
        sheet: SheetId,
        spid: u32,
        placement: i32,
        rect: [f64; 4],
    ) {
        let pos = self.model().pos_for(sheet, placement, rect_emu(rect));
        self.model
            .doc_mut()
            .control_anchors
            .insert((sheet, spid), pos);
    }

    pub fn pos_between(&self, sheet: SheetId, placement: i32, [from, to]: [Anchor; 2]) -> Pos {
        let (x, y) = self.model.anchor_xy(sheet, &from);
        let (x2, y2) = self.model.anchor_xy(sheet, &to);
        let (w, h) = ((x2 - x).max(0), (y2 - y).max(0));
        match placement {
            1 => Pos::Both { from, to },
            2 => Pos::One { from, w, h },
            _ => Pos::Abs { x, y, w, h },
        }
    }
}
impl Workbook {
    pub fn shift_shape(&mut self, sheet: SheetId, id: u32, rows: i64, cols: i64) {
        let Some(d) = self.model.doc().drawing(sheet) else {
            return;
        };
        let block = d.block(id);
        for sh in &mut self.model.doc_mut().drawing_mut(sheet).shapes {
            if block.contains(&sh.id) {
                sh.pos = sh.pos.shifted(rows, cols);
            }
        }
        self.refresh_groups(sheet);
    }

    pub fn carry_shape(
        &mut self,
        (from, id): (SheetId, u32),
        to: SheetId,
        (rows, cols): (i64, i64),
        base: impl Fn(&ShapeKind) -> &'static str,
    ) -> Option<u32> {
        let d = self.model.doc().drawing(from)?;
        let block: Vec<Shape> = d
            .block(id)
            .into_iter()
            .filter_map(|i| d.get(i).cloned())
            .collect();
        let next = self.model.doc_mut().drawing_mut(to).next_id;
        let ids: Vec<(u32, u32)> = block.iter().map(|s| s.id).zip(next..).collect();
        let renamed = |old: u32| ids.iter().find(|i| i.0 == old).map(|i| i.1);
        let first = renamed(id)?;
        let copies: Vec<Shape> = block
            .into_iter()
            .filter_map(|mut s| {
                let nid = renamed(s.id)?;
                let kind = base(&s.kind);
                if s.name == format!("{kind} {}", s.id.wrapping_sub(1)) {
                    s.name = format!("{kind} {}", nid - 1);
                }
                s.id = nid;
                s.pos = s.pos.shifted(rows, cols);
                s.parent = s.parent.and_then(renamed);
                if let ShapeKind::Group(kids) = &mut s.kind {
                    *kids = kids.iter().filter_map(|k| renamed(*k)).collect();
                }
                Some(s)
            })
            .collect();
        let d = self.model.doc_mut().drawing_mut(to);
        d.next_id += copies.len() as u32;
        d.shapes.extend(copies);
        self.refresh_groups(to);
        Some(first)
    }
}
