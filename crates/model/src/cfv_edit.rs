use crate::cfblock::{minimized, Placed};
use crate::cfv::CfKind;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::cfv_hosed::{End, Tok, R4};
use xlcalc_formula::edit_geom::{encode, map_refs, resolve, Axis, Shift};
use xlcalc_formula::formula::{CRef, Node, Rc, SheetRef};

#[derive(Clone)]
pub struct Core {
    pub applies: Vec<Rect>,
    pub f: [Option<String>; 2],
}

#[derive(Clone, Copy)]
pub struct Piece {
    pub old: Rect,
    pub new: Rect,

    pub sheet: Option<SheetId>,

    pub area: usize,

    pub fresh: bool,

    pub read: Option<(u32, u32, u32, u32)>,

    pub unit: Option<usize>,
}

pub struct Group {
    pub sheet: SheetId,
    pub applies: Vec<Rect>,
    pub f: [Option<String>; 2],

    pub first: usize,

    pub orig: bool,
}
pub struct Built {
    pub first: usize,
    pub sheet: SheetId,
    pub rects: Vec<(usize, Rect)>,
    pub roots: [Option<Node>; 2],
    pub lit: [Option<String>; 2],
}

pub type Outcome = Option<(Vec<Group>, Option<Vec<i32>>)>;

pub type Bases = Vec<((usize, usize), Vec<(usize, Vec<u8>)>)>;

pub fn rel_sig(root: &Node, abs: bool) -> Vec<Option<i32>> {
    let mut out = Vec::new();
    map_refs(root, &mut |_: &SheetRef, cref: &CRef| {
        let (rcs, ext) = match *cref {
            CRef::Cell { row, col } => (vec![row, col], vec![]),
            CRef::Area { r0, c0, r1, c1 } => (vec![r0, c0, r1, c1], vec![(r0, r1), (c0, c1)]),
            CRef::Cols { c0, c1 } => (vec![c0, c1], vec![(c0, c1)]),
            CRef::Rows { r0, r1 } => (vec![r0, r1], vec![(r0, r1)]),
        };
        out.extend(
            rcs.into_iter()
                .flat_map(|rc| [Some(i32::from(rc.abs)), (!rc.abs || abs).then_some(rc.v)]),
        );
        out.extend(
            ext.into_iter()
                .map(|(a, b)| (a.abs && b.abs).then_some(b.v - a.v)),
        );
        None
    });
    out
}
pub fn bbox_tl(applies: &[Rect]) -> (u32, u32) {
    (
        applies.iter().map(|r| r.r0).min().unwrap_or(0),
        applies.iter().map(|r| r.c0).min().unwrap_or(0),
    )
}

pub fn coalesce(mut v: Vec<Rect>) -> Vec<Rect> {
    'again: loop {
        for i in 0..v.len() {
            for j in (i + 1)..v.len() {
                let (a, b) = (v[i], v[j]);
                let same_cols = a.c0 == b.c0 && a.c1 == b.c1;
                let same_rows = a.r0 == b.r0 && a.r1 == b.r1;
                let joins =
                    (same_cols && a.r0 <= b.r1.saturating_add(1) && b.r0 <= a.r1.saturating_add(1))
                        || (same_rows
                            && a.c0 <= b.c1.saturating_add(1)
                            && b.c0 <= a.c1.saturating_add(1))
                        || a.contains_rect(&b)
                        || b.contains_rect(&a);
                if joins {
                    v[i] = a.union_bounds(&b);
                    v.remove(j);
                    continue 'again;
                }
            }
        }
        return v;
    }
}

pub fn shift_pieces(s: &Shift, r: Rect, area: usize) -> Vec<Piece> {
    let same = |r: Rect| Piece {
        old: r,
        new: r,
        sheet: None,
        area,
        fresh: false,
        read: None,
        unit: None,
    };
    let (p, q, lo, hi) = match s.axis {
        Axis::Rows => (r.r0, r.r1, r.c0, r.c1),
        Axis::Cols => (r.c0, r.c1, r.r0, r.r1),
    };
    let mk = |a: u32, b: u32, c: u32, d: u32| match s.axis {
        Axis::Rows => Rect::new(a, c, b, d),
        Axis::Cols => Rect::new(c, a, d, b),
    };
    let (b0, b1) = match s.limit {
        Some((l0, l1)) => (lo.max(l0), hi.min(l1)),
        None => (lo, hi),
    };
    if b0 > b1 {
        return vec![same(r)];
    }

    if (b0, b1) != (lo, hi) {
        return cell_shift_pieces(s, r, area, (p, q, b0, b1));
    }
    let mut keep: Vec<Rect> = Vec::new();
    let mut moved: Vec<(Rect, Rect)> = Vec::new();
    if lo < b0 {
        keep.push(mk(p, q, lo, b0 - 1));
    }
    if hi > b1 {
        keep.push(mk(p, q, b1 + 1, hi));
    }
    let (at, n) = (s.at, s.count);
    if s.insert {
        if at <= p {
            moved.push((mk(p, q, b0, b1), mk(p + n, q + n, b0, b1)));
        } else if at <= q + 1 {
            moved.push((mk(p, q, b0, b1), mk(p, q + n, b0, b1)));
        } else {
            keep.push(mk(p, q, b0, b1));
        }
    } else {
        let end = at + n - 1;
        if p < at {
            keep.push(mk(p, q.min(at - 1), b0, b1));
        }
        if q > end {
            let a = p.max(end + 1);
            moved.push((mk(a, q, b0, b1), mk(a - n, q - n, b0, b1)));
        }
    }
    let mut out: Vec<Piece> = keep.into_iter().map(same).collect();
    out.extend(moved.into_iter().map(|(old, new)| Piece {
        old,
        new,
        sheet: None,
        area,
        fresh: false,
        read: None,
        unit: None,
    }));
    out
}

pub fn cell_shift_pieces(
    s: &Shift,
    r: Rect,
    area: usize,
    (p, q, b0, b1): (u32, u32, u32, u32),
) -> Vec<Piece> {
    let mk = |a: u32, b: u32| match s.axis {
        Axis::Rows => Rect::new(a, b0, b, b1),
        Axis::Cols => Rect::new(b0, a, b1, b),
    };
    let piece = |old: Rect, new: Rect, fresh: bool| Piece {
        old,
        new,
        sheet: None,
        area,
        fresh,
        read: None,
        unit: None,
    };
    let (at, n) = (s.at, s.count);
    let mut out = Vec::new();
    let band = (at <= q).then(|| mk(p.max(at), q));
    match band {
        Some(b) => out.extend(r.subtract(&b).into_iter().map(|x| piece(x, x, false))),
        None => out.push(piece(r, r, false)),
    }
    if s.insert {
        if at > p && at <= q + 1 {
            let f = mk(at, at + n - 1);
            out.push(piece(f, f, true));
        }
        if let Some(b) = band {
            let (a, e) = (p.max(at), q);
            out.push(piece(b, mk(a + n, e + n), false));
        }
    } else {
        let end = at + n - 1;
        if q > end {
            let a = p.max(end + 1);
            out.push(piece(mk(a, q), mk(a - n, q - n), false));
        }
    }
    out
}

pub fn split_line_insert(s: &Shift, raw: Vec<Piece>) -> Vec<Piece> {
    let (at, n) = (s.at, s.count);
    let span = |r: &Rect| match s.axis {
        Axis::Rows => (r.r0, r.r1),
        Axis::Cols => (r.c0, r.c1),
    };
    let mk = |r: &Rect, a: u32, b: u32| match s.axis {
        Axis::Rows => Rect::new(a, r.c0, b, r.c1),
        Axis::Cols => Rect::new(r.r0, a, r.r1, b),
    };
    let mut out = Vec::new();
    for p in raw {
        let (p0, q0) = span(&p.old);
        if p.old == p.new || p0 >= at || q0 < at || p.sheet.is_some() {
            out.push(p);
            continue;
        }
        out.push(Piece {
            old: mk(&p.old, p0, at - 1),
            new: mk(&p.old, p0, at + n - 1),
            ..p
        });
        out.push(Piece {
            old: mk(&p.old, at, q0),
            new: mk(&p.old, at + n, q0 + n),
            ..p
        });
    }
    out
}

pub fn join_areas(into: &mut Vec<Rect>, more: Vec<Rect>) {
    into.extend(more);
    *into = minimized(into);
}

pub fn delete_regions(s: &Shift) -> Option<(Rect, Rect, Rect)> {
    let (l0, l1) = s.limit?;
    if s.insert {
        return None;
    }
    let (last, band_last) = match s.axis {
        Axis::Rows => (MAX_ROWS - 1, MAX_COLS - 1),
        Axis::Cols => (MAX_COLS - 1, MAX_ROWS - 1),
    };
    let end = s.at + s.count - 1;
    if end >= last {
        return None;
    }
    let mk = |a: u32, b: u32| match s.axis {
        Axis::Rows => Rect::new(a, l0, b, l1.min(band_last)),
        Axis::Cols => Rect::new(l0, a, l1.min(band_last), b),
    };
    Some((mk(s.at, end), mk(end + 1, last), mk(s.at, last - s.count)))
}

pub fn ref_span(cref: &CRef, h: &Rect) -> Option<Rect> {
    let at = |rc: Rc, base: u32, max: u32| {
        let v = if rc.abs {
            i64::from(rc.v)
        } else {
            i64::from(base) + i64::from(rc.v)
        };
        u32::try_from(v).ok().filter(|&v| v < max)
    };
    let (r0, c0, r1, c1) = match *cref {
        CRef::Cell { row, col } => (
            at(row, h.r0, MAX_ROWS)?,
            at(col, h.c0, MAX_COLS)?,
            at(row, h.r1, MAX_ROWS)?,
            at(col, h.c1, MAX_COLS)?,
        ),
        CRef::Area { r0, c0, r1, c1 } => (
            at(r0, h.r0, MAX_ROWS)?,
            at(c0, h.c0, MAX_COLS)?,
            at(r1, h.r1, MAX_ROWS)?,
            at(c1, h.c1, MAX_COLS)?,
        ),
        _ => return None,
    };
    (r0 <= r1 && c0 <= c1).then(|| Rect::new(r0, c0, r1, c1))
}
pub fn hosed_tok(cref: &CRef) -> Tok {
    let row = |rc: Rc| End {
        v: i64::from((rc.v as u16) as i16),
        rel: !rc.abs,
    };
    let col = |rc: Rc| End {
        v: i64::from(rc.v & 0x3fff),
        rel: !rc.abs,
    };
    let fixed = |v: u32| End {
        v: v.into(),
        rel: false,
    };
    match *cref {
        CRef::Cell { row: r, col: c } => Tok {
            row: [row(r), row(r)],
            col: [col(c), col(c)],
        },
        CRef::Area { r0, c0, r1, c1 } => Tok {
            row: [row(r0), row(r1)],
            col: [col(c0), col(c1)],
        },
        CRef::Rows { r0, r1 } => Tok {
            row: [row(r0), row(r1)],
            col: [fixed(0), fixed(MAX_COLS - 1)],
        },
        CRef::Cols { c0, c1 } => Tok {
            row: [fixed(0), fixed(MAX_ROWS - 1)],
            col: [col(c0), col(c1)],
        },
    }
}
pub fn r4(r: &Rect) -> R4 {
    [r.r0.into(), r.r1.into(), r.c0.into(), r.c1.into()]
}

pub fn move_pieces(
    src: Rect,
    dr: i64,
    dc: i64,
    dst_sheet: SheetId,
    r: Rect,
    area: usize,
) -> Vec<Piece> {
    let mut out: Vec<Piece> = r
        .subtract(&src)
        .into_iter()
        .map(|x| Piece {
            old: x,
            new: x,
            sheet: None,
            area,
            fresh: false,
            read: None,
            unit: None,
        })
        .collect();
    if let Some(i) = r.intersection(&src) {
        let sh = |v: u32, d: i64| (i64::from(v) + d).clamp(0, i64::from(u32::MAX)) as u32;
        out.push(Piece {
            old: i,
            new: Rect::new(sh(i.r0, dr), sh(i.c0, dc), sh(i.r1, dr), sh(i.c1, dc)),
            sheet: Some(dst_sheet),
            area,
            fresh: false,
            read: None,
            unit: None,
        });
    }
    out
}

pub fn cut_cref(
    cref: &CRef,
    old: CellAddr,
    new: CellAddr,
    src: Rect,
    d: (i64, i64),
) -> Option<CRef> {
    let mv = |r: u32, c: u32, inside: bool| -> (u32, u32) {
        if inside {
            (
                (i64::from(r) + d.0).clamp(0, i64::from(MAX_ROWS) - 1) as u32,
                (i64::from(c) + d.1).clamp(0, i64::from(MAX_COLS) - 1) as u32,
            )
        } else {
            (r, c)
        }
    };
    match *cref {
        CRef::Cell { row, col } => {
            let r = resolve(row, old.row, MAX_ROWS)?;
            let c = resolve(col, old.col, MAX_COLS)?;
            let (nr, nc) = mv(r, c, src.contains(r, c));
            Some(CRef::Cell {
                row: encode(nr, row.abs, new.row),
                col: encode(nc, col.abs, new.col),
            })
        }
        CRef::Area { r0, c0, r1, c1 } => {
            let (a, b) = (
                resolve(r0, old.row, MAX_ROWS)?,
                resolve(c0, old.col, MAX_COLS)?,
            );
            let (x, y) = (
                resolve(r1, old.row, MAX_ROWS)?,
                resolve(c1, old.col, MAX_COLS)?,
            );
            let inside = src.contains(a, b) && src.contains(x, y);
            let (na, nb) = mv(a, b, inside);
            let (nx, ny) = mv(x, y, inside);
            Some(CRef::Area {
                r0: encode(na, r0.abs, new.row),
                c0: encode(nb, c0.abs, new.col),
                r1: encode(nx, r1.abs, new.row),
                c1: encode(ny, c1.abs, new.col),
            })
        }
        other => Some(other),
    }
}

#[derive(Clone, Copy)]
pub enum Rewrite {
    Shift(Shift),

    Cut(SheetId, Rect, (i64, i64)),

    Copy,
}
impl crate::workbook::Model {
    pub fn edit_regions(how: Rewrite) -> Option<(SheetId, Vec<Rect>)> {
        match how {
            Rewrite::Copy => None,
            Rewrite::Cut(sheet, src, _) => Some((sheet, vec![src])),
            Rewrite::Shift(s) => {
                let (l0, l1) = s.limit.unwrap_or((0, u32::MAX));
                let mk = |a: u32, b: u32| match s.axis {
                    Axis::Rows => Rect::new(a, l0, b, l1.min(MAX_COLS - 1)),
                    Axis::Cols => Rect::new(l0, a, l1.min(MAX_ROWS - 1), b),
                };
                let last = match s.axis {
                    Axis::Rows => MAX_ROWS - 1,
                    Axis::Cols => MAX_COLS - 1,
                };
                let end = s.at + s.count - 1;
                Some((
                    s.sheet,
                    if s.insert {
                        vec![mk(s.at, last)]
                    } else if end < last {
                        vec![mk(s.at, end), mk(end + 1, last)]
                    } else {
                        vec![mk(s.at, end)]
                    },
                ))
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn cf_area_hidden(&self, sheet: SheetId, rule: &Placed, how: Rewrite) -> bool {
        let Rewrite::Shift(s) = how else {
            return false;
        };
        if s.sheet != sheet {
            return false;
        }
        let size = |r: &Rect| (r.r1 - r.r0, r.c1 - r.c0);
        matches!(
            rule.rule.kind,
            CfKind::AboveAverage { .. } | CfKind::Top10 { .. }
        ) && rule
            .areas
            .iter()
            .any(|r| s.adjust_rect(r).is_none_or(|x| size(&x) != size(r)))
    }
}
impl crate::workbook::Model {
    pub fn cfv_put_top(&mut self, sheet: SheetId, mut new: Vec<Placed>) {
        let sh = self.doc.cfv_sheet_mut(sheet);
        let mut held = sh.placed();
        let n = new.len() as i32;
        for r in &mut held {
            r.rule.prio += n;
        }
        let first = sh.blocks.len();
        let last = held.iter().map(|r| r.seq).max().unwrap_or(0);
        for (k, r) in (1..).zip(&mut new) {
            (r.rule.id, r.rule.prio) = (sh.fresh_id(), k);
            (r.block, r.seq) = (first + r.block, last + r.seq);
        }
        new.extend(held);
        sh.append_placed(new, first);
    }
}

pub fn subtract_all_of(areas: &[Rect], holes: &[Rect]) -> Vec<Rect> {
    areas.iter().flat_map(|a| subtract_all(a, holes)).collect()
}

pub fn paste_areas(areas: &[Rect], src: Rect, dst: Rect) -> Vec<Rect> {
    let mut out = Vec::new();
    for x in areas.iter().filter_map(|a| a.intersection(&src)) {
        if x == src {
            return vec![dst];
        }
        for c in (dst.c0..=dst.c1).step_by(src.cols() as usize) {
            for r in (dst.r0..=dst.r1).step_by(src.rows() as usize) {
                let (top, left) = (r + (x.r0 - src.r0), c + (x.c0 - src.c0));
                let tile = Rect::new(top, left, top + (x.r1 - x.r0), left + (x.c1 - x.c0));
                out.extend(tile.intersection(&dst));
            }
        }
    }
    minimized(&out)
}
pub fn subtract_all(a: &Rect, holes: &[Rect]) -> Vec<Rect> {
    let mut cur = vec![*a];
    for h in holes {
        cur = cur.iter().flat_map(|x| x.subtract(h)).collect();
    }
    cur
}

pub fn grew(old: &[Rect], new: &[Rect]) -> bool {
    let cells = |v: &[Rect]| -> u64 {
        v.iter()
            .map(|r| u64::from(r.rows()) * u64::from(r.cols()))
            .sum()
    };
    cells(new) > cells(old)
}

pub struct CfvRoots(pub Vec<RootSlot>);
impl CfvRoots {
    pub fn nodes(&self) -> impl Iterator<Item = &Node> {
        self.0.iter().map(|s| &s.root)
    }
}
pub struct RootSlot {
    pub sheet: SheetId,
    pub dv: bool,
    pub index: usize,
    pub slot: usize,
    pub anchor: CellAddr,
    pub root: Node,
}
