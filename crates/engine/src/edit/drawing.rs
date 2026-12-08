use crate::workbook::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_formula::edit_geom::{Axis, Shift};
use xlcalc_model::drawing::*;
impl Workbook {
    pub fn add_shape(
        &mut self,
        sheet: SheetId,
        kind: ShapeKind,
        base_name: &str,
        rect_pt: [f64; 4],
    ) -> u32 {
        let r = (
            pt_to_emu(rect_pt[0]),
            pt_to_emu(rect_pt[1]),
            pt_to_emu(rect_pt[2]),
            pt_to_emu(rect_pt[3]),
        );
        let pos = self.model().pos_for(sheet, 1, r);
        let d = self.model.doc_mut().drawing_mut(sheet);
        let id = d.next_id;
        d.next_id += 1;
        d.shapes.push(Shape {
            id,
            name: format!("{base_name} {}", id - 1),
            kind,
            pos,
            visible: true,
            text: String::new(),
            chart: None,
            flip_h: false,
            flip_v: false,
            rotation: 0.0,
            locked: true,
            alt_text: String::new(),
            parent: None,
            lock_aspect: false,
            image: None,
            props: ShapeProps::default(),
        });
        id
    }

    pub fn duplicate_shape(&mut self, sheet: SheetId, id: u32, base: &str) -> Option<u32> {
        let src = self.model.doc().drawing(sheet)?.get(id)?.clone();
        let (x, y, w, h) = self.model.shape_rect_emu(sheet, &src.pos);
        let off = pt_to_emu(12.0);
        let pos = self
            .model()
            .pos_for(sheet, src.pos.placement(), (x + off, y + off, w, h));
        let d = self.model.doc_mut().drawing_mut(sheet);
        let nid = d.next_id;
        d.next_id += 1;
        let mut copy = src.clone();
        copy.id = nid;
        copy.pos = pos;
        if src.name == format!("{base} {}", src.id - 1) {
            copy.name = format!("{base} {}", nid - 1);
        }

        if let Some(p) = src.parent {
            if let Some(at) = d.index_of(p) {
                let end = at + d.block(p).len();
                d.shapes.insert(end, copy);
                if let Some(ShapeKind::Group(kids)) = d.get_mut(p).map(|g| &mut g.kind) {
                    kids.push(nid);
                }
                self.refresh_groups(sheet);
                return Some(nid);
            }
        }
        d.shapes.push(copy);
        Some(nid)
    }

    pub fn paste_shape(
        &mut self,
        sheet: SheetId,
        src: &Shape,
        base: &str,
        at: (i64, i64, i64, i64),
    ) -> u32 {
        let (x, y, w, h) = at;
        let pos = self
            .model()
            .pos_for(sheet, src.pos.placement(), (x, y, w, h));
        let d = self.model.doc_mut().drawing_mut(sheet);
        let nid = d.next_id;
        d.next_id += 1;
        let mut copy = src.clone();
        copy.id = nid;
        copy.pos = pos;
        copy.parent = None;
        if src.name == format!("{base} {}", src.id - 1) {
            copy.name = format!("{base} {}", nid - 1);
        }
        d.shapes.push(copy);
        nid
    }

    pub fn set_shape_rect(&mut self, sheet: SheetId, id: u32, r: Emu4) {
        let Some(s) = self.model.doc().drawing(sheet).and_then(|d| d.get(id)) else {
            return;
        };
        let pos = self.model().pos_for(sheet, s.pos.placement(), r);
        if let Some(s) = self.model.doc_mut().drawing_mut(sheet).get_mut(id) {
            s.pos = pos;
        }
    }

    pub fn set_shape_placement(&mut self, sheet: SheetId, id: u32, placement: i32) {
        let Some(s) = self.model.doc().drawing(sheet).and_then(|d| d.get(id)) else {
            return;
        };
        let r = self.model.shape_rect_emu(sheet, &s.pos);
        let pos = self.model().pos_for(sheet, placement, r);
        if let Some(s) = self.model.doc_mut().drawing_mut(sheet).get_mut(id) {
            s.pos = pos;
        }
    }

    pub(crate) fn drawing_shift(&mut self, s: &Shift) -> Vec<(SheetId, u32, bool)> {
        self.model.doc_mut().drawing_hide_live();
        let rows = s.axis == Axis::Rows;
        let map = |a: &Anchor| -> Anchor {
            let mut a = *a;
            let i = if rows { a.row } else { a.col };
            let n = match s.map_index(i) {
                Some(n) => n,
                None => {
                    if rows {
                        a.row_off = 0;
                    } else {
                        a.col_off = 0;
                    }
                    s.at
                }
            };
            if rows {
                a.row = n;
            } else {
                a.col = n;
            }
            a
        };
        let in_block = |a: &Anchor| {
            let i = if rows { a.row } else { a.col };
            !s.insert && i >= s.at && i < s.at + s.count
        };

        let past_hidden = s.limit.is_some_and(|(_, p1)| {
            if rows {
                self.model.column_points(s.sheet, p1 + 1) == 0.0
            } else {
                self.model.row_height(s.sheet, p1 + 1) == 0.0
            }
        });
        let across = |a: &Anchor| if rows { a.col } else { a.row };
        let reached = |pos: &Pos| match (s.limit, pos) {
            (None, _) => true,
            (Some((p0, _)), Pos::Both { from, .. } | Pos::One { from, .. }) if past_hidden => {
                across(from) >= p0
            }
            (Some((p0, p1)), Pos::Both { from, to }) => {
                (p0..=p1).contains(&across(from)) && across(to) <= p1 + 1
            }
            (Some((p0, p1)), Pos::One { from, .. }) => (p0..=p1).contains(&across(from)),
            (Some(_), Pos::Abs { .. }) => false,
        };

        let tabs: Vec<Rect> = self
            .model
            .tables
            .iter()
            .filter(|t| t.sheet == s.sheet)
            .map(|t| t.rect)
            .collect();
        let in_table = |r: &Rect| {
            tabs.iter()
                .any(|t| t.r0 <= r.r0 && r.r1 <= t.r1 && t.c0 <= r.c0 && r.c1 <= t.c1)
        };

        self.model
            .doc_mut()
            .control_anchors
            .retain(|&(sheet, _), pos| {
                if sheet != s.sheet || !reached(pos) {
                    return true;
                }
                match pos {
                    Pos::Both { from, to } => {
                        if in_block(from) && in_block(to) && from != to {
                            return false;
                        }
                        *from = map(from);
                        *to = map(to);
                    }
                    Pos::One { from, .. } => *from = map(from),
                    Pos::Abs { .. } => {}
                }
                true
            });
        let mut resplit = Vec::new();
        let shifted = self
            .model
            .sheet(s.sheet)
            .map(|x| xlcalc_parser::print::sheet_name_text(&x.name));
        let sheets: Vec<SheetId> = self.model.doc().drawings.keys().copied().collect();
        for sheet in sheets {
            let Some(d) = self.model.doc_mut().drawings.get_mut(&sheet) else {
                continue;
            };
            if sheet == s.sheet {
                d.shapes.retain(|sh| match sh.pos {
                    Pos::Both { from, to } => {
                        let flat = from == to;
                        !(reached(&sh.pos) && in_block(&from) && in_block(&to) && !flat)
                    }
                    _ => true,
                });
                for sh in &mut d.shapes {
                    if !reached(&sh.pos) {
                        continue;
                    }
                    match &mut sh.pos {
                        Pos::Both { from, to } => {
                            *from = map(from);
                            *to = map(to);
                        }
                        Pos::One { from, .. } => *from = map(from),
                        Pos::Abs { .. } => {}
                    }
                }
            }
            for sh in &mut d.shapes {
                if let Some(c) = &mut sh.chart {
                    let dead = |c: &Chart| {
                        c.series
                            .iter()
                            .filter(|x| matches!(x.values, Part::Dead))
                            .count()
                    };
                    if std::mem::take(&mut c.pb_pending) {
                        c.plot_by = 0;
                        c.source = None;
                    }
                    let dead0 = dead(c);
                    let linked = c.plot_by != 0
                        && c.pivot.is_none()
                        && c.source.is_some_and(|(ss, r)| {
                            let lo = if s.axis == Axis::Rows { r.r0 } else { r.c0 };
                            let gone =
                                !s.insert && s.limit.is_none() && s.at <= lo && lo < s.at + s.count;
                            ss == s.sheet && in_table(&r) && !gone
                        });
                    let mut trimmed = false;
                    let named: Vec<bool> = c
                        .series
                        .iter()
                        .map(|x| matches!(x.name, Part::Refs(_)))
                        .collect();
                    for cell in c.label_cells_mut() {
                        let Some(at) = *cell else { continue };
                        let one = Rect::new(at.row, at.col, at.row, at.col);
                        let mut p = Part::Refs(vec![(at.sheet, one)]);
                        shift_part(&mut p, s);
                        *cell = match p {
                            Part::Refs(v) => v.first().map(|&(x, r)| CellAddr::new(x, r.r0, r.c0)),
                            _ => None,
                        };
                    }
                    let (parts, texts) = c.parts_split_mut();
                    for p in parts {
                        trimmed |= shift_part(p, s);
                    }

                    for p in texts {
                        if shift_part(p, s) && *p == Part::Dead {
                            if let Some(name) = &shifted {
                                *p = Part::External(format!("{name}!#REF!"), Vec::new());
                            }
                        }
                    }

                    if s.limit.is_some() {
                        for (x, was) in c.series.iter_mut().zip(named) {
                            if was && x.name == Part::Dead && x.values != Part::Dead {
                                x.name = Part::Text("#REF!".into());
                            }
                        }
                    }

                    let only_parts = s.limit.is_none() && trimmed && dead(c) == dead0;
                    if s.limit.is_none() {
                        trimmed = false;
                    }
                    trimmed |= dead(c) > dead0;
                    if only_parts && !linked {
                        c.pb_pending = true;
                    }

                    if trimmed && !linked {
                        c.pb_stale = true;
                        c.source = None;

                        let combo = c
                            .series
                            .windows(2)
                            .any(|w| w[0].chart_type != w[1].chart_type);
                        if s.limit.is_none() && combo && dead(c) > dead0 {
                            c.plot_by = 0;
                        }
                    }

                    if let (true, Some((ss, r)), None) = (linked, c.source, &c.pivot) {
                        {
                            let shrinks = s.limit.is_some() && !s.insert;
                            let n = if s.limit.is_some() && !shrinks {
                                s.adjust_rect(&r)
                            } else {
                                s.adjust_rect_whole(&r)
                            };
                            if let Some(n) = n {
                                c.source = Some((ss, n));
                                resplit.push((sheet, sh.id, s.limit.is_some() && !shrinks));
                            }
                        }
                    }
                }
            }
        }
        resplit
    }
}
impl Workbook {
    pub(crate) fn drawing_resplit(&mut self, list: &[(SheetId, u32, bool)]) {
        for &(sheet, id, check) in list {
            let Some(c) = self
                .model
                .doc()
                .drawing(sheet)
                .and_then(|d| d.get(id)?.chart.as_ref())
            else {
                continue;
            };
            let Some((ss, r)) = c.source else { continue };
            let (by, mut series) = xlcalc_model::chart_src::series_from_block(
                &self.model,
                ss,
                r,
                Some(c.plot_by),
                c.chart_type,
                &[],
            );

            if check
                && (series.len() != c.series.len()
                    || series
                        .iter()
                        .zip(&c.series)
                        .any(|(n, o)| n.name != o.name || n.x != o.x || n.values != o.values))
            {
                if let Some(c) = self
                    .model
                    .doc_mut()
                    .drawing_mut(sheet)
                    .get_mut(id)
                    .and_then(|s| s.chart.as_mut())
                {
                    c.plot_by = 0;
                    c.source = None;
                }
                continue;
            }

            for n in &mut series {
                if let Some(o) = c.series.iter().find(|o| o.values == n.values) {
                    n.fmt = o.fmt.clone();
                    n.chart_type = o.chart_type;
                    n.axis_group = o.axis_group;
                }
            }
            if let Some(c) = self
                .model
                .doc_mut()
                .drawing_mut(sheet)
                .get_mut(id)
                .and_then(|s| s.chart.as_mut())
            {
                c.series = series;
                c.plot_by = by;
            }
        }
    }
}
