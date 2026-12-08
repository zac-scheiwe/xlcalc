use crate::adjust::{adjust_area, AdjustContext, Kind};
use crate::formula::{CRef, LambdaDef, Node, Rc, SheetRef};
use crate::formula_print::cref_on_grid;
use std::sync::Arc;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};

pub fn copy_keeps_tree(root: &Node, to: CellAddr) -> bool {
    let mut keeps = true;
    crate::formula::walk(root, &mut |n| {
        if let Node::Ref(_, cref) = n {
            keeps &= cref_on_grid(cref, to) && normalize_cref(cref, to) == *cref;
        }
    });
    keeps
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Axis {
    Rows,

    Cols,
}

#[derive(Clone, Copy, Debug)]
pub struct Shift {
    pub sheet: SheetId,

    pub axis: Axis,

    pub at: u32,

    pub count: u32,

    pub insert: bool,

    pub limit: Option<(u32, u32)>,

    pub cells: bool,

    pub opts: ShiftOpts,
}

impl Shift {
    pub fn fast_rect(&self, r: &Rect) -> Option<Rect> {
        if let Some((l0, l1)) = self.limit {
            if !self.cells {
                return None;
            }
            let (a, b) = match self.axis {
                Axis::Rows => (r.c0, r.c1),
                Axis::Cols => (r.r0, r.r1),
            };
            if b < l0 || a > l1 {
                return Some(*r);
            }
            if a < l0 || b > l1 {
                return None;
            }
        }
        let (lo, hi) = match self.axis {
            Axis::Rows => (r.r0, r.r1),
            Axis::Cols => (r.c0, r.c1),
        };
        if hi < self.at {
            return Some(*r);
        }
        let (nlo, nhi) = if self.insert {
            if lo < self.at || hi as u64 + self.count as u64 >= self.max() as u64 {
                return None;
            }
            (lo + self.count, hi + self.count)
        } else {
            if lo < self.at + self.count || hi + 1 >= self.max() {
                return None;
            }
            (lo - self.count, hi - self.count)
        };
        Some(match self.axis {
            Axis::Rows => Rect {
                r0: nlo,
                r1: nhi,
                ..*r
            },
            Axis::Cols => Rect {
                c0: nlo,
                c1: nhi,
                ..*r
            },
        })
    }

    pub fn max(&self) -> u32 {
        match self.axis {
            Axis::Rows => MAX_ROWS,
            Axis::Cols => MAX_COLS,
        }
    }

    pub fn map_index(&self, i: u32) -> Option<u32> {
        if self.insert {
            if i >= self.at {
                let n = i as u64 + self.count as u64;
                (n < self.max() as u64).then_some(n as u32)
            } else {
                Some(i)
            }
        } else if i < self.at {
            Some(i)
        } else if i < self.at + self.count {
            None
        } else {
            Some(i - self.count)
        }
    }

    pub fn map_span(&self, a: u32, b: u32) -> Option<(u32, u32)> {
        let last = self.max() - 1;
        if self.insert {
            if a >= self.at {
                let na = a as u64 + self.count as u64;
                if na > last as u64 {
                    return None;
                }
                Some((
                    na as u32,
                    (b as u64 + self.count as u64).min(last as u64) as u32,
                ))
            } else if b >= self.at {
                Some((a, (b as u64 + self.count as u64).min(last as u64) as u32))
            } else {
                Some((a, b))
            }
        } else {
            let (at, end) = (self.at, self.at + self.count);
            if b < at {
                Some((a, b))
            } else if a >= end {
                Some((a - self.count, b - self.count))
            } else if a >= at && b < end {
                None
            } else {
                let na = if a < at { a } else { at };
                let nb = if b >= end { b - self.count } else { at - 1 };
                Some((na, nb))
            }
        }
    }
}

pub fn resolve(rc: Rc, host: u32, max: u32) -> Option<u32> {
    rc.resolve(host, max, false)
}

pub fn encode(abs_index: u32, abs: bool, host: u32) -> Rc {
    if abs {
        Rc {
            v: abs_index as i32,
            abs: true,
        }
    } else {
        Rc {
            v: abs_index as i32 - host as i32,
            abs: false,
        }
    }
}

#[allow(clippy::result_unit_err)]
pub fn shift_cref(cref: &CRef, old: CellAddr, new: CellAddr, s: &Shift) -> Result<CRef, ()> {
    shift_cref_with(cref, old, new, &|rect| match s.fast_rect(rect) {
        Some(to) if !s.opts.fast_off() => Some(to),
        _ => crate::adjust::AdjustContext::of_shift(s).area(rect),
    })
}

#[allow(clippy::result_unit_err)]
pub fn shift_cref_with(
    cref: &CRef,
    old: CellAddr,
    new: CellAddr,
    area: &dyn Fn(&Rect) -> Option<Rect>,
) -> Result<CRef, ()> {
    let (rmax, cmax) = (MAX_ROWS, MAX_COLS);
    let (r0, r1, c0, c1) = match *cref {
        CRef::Cell { row, col } => (row, row, col, col),
        CRef::Area { r0, c0, r1, c1 } => (r0, r1, c0, c1),
        CRef::Cols { c0, c1 } => (
            Rc { v: 0, abs: true },
            Rc {
                v: rmax as i32 - 1,
                abs: true,
            },
            c0,
            c1,
        ),
        CRef::Rows { r0, r1 } => (
            r0,
            r1,
            Rc { v: 0, abs: true },
            Rc {
                v: cmax as i32 - 1,
                abs: true,
            },
        ),
    };
    let at = |rc: Rc, h: u32, max: u32| resolve(rc, h, max).ok_or(());
    let (a, b, x, y) = (
        at(r0, old.row, rmax)?,
        at(r1, old.row, rmax)?,
        at(c0, old.col, cmax)?,
        at(c1, old.col, cmax)?,
    );
    let rect = Rect::new(a.min(b), x.min(y), a.max(b), x.max(y));
    let to = area(&rect).ok_or(())?;

    let (na, nb) = if a <= b {
        (to.r0, to.r1)
    } else {
        (to.r1, to.r0)
    };
    let (nx, ny) = if x <= y {
        (to.c0, to.c1)
    } else {
        (to.c1, to.c0)
    };
    let e = |rc: Rc, i: u32, h: u32| encode(i, rc.abs, h);
    Ok(match *cref {
        CRef::Cell { row, col } => CRef::Cell {
            row: e(row, na, new.row),
            col: e(col, nx, new.col),
        },
        CRef::Area { r0, c0, r1, c1 } => CRef::Area {
            r0: e(r0, na, new.row),
            c0: e(c0, nx, new.col),
            r1: e(r1, nb, new.row),
            c1: e(c1, ny, new.col),
        },
        CRef::Cols { c0, c1 } => CRef::Cols {
            c0: e(c0, nx, new.col),
            c1: e(c1, ny, new.col),
        },
        CRef::Rows { r0, r1 } => CRef::Rows {
            r0: e(r0, na, new.row),
            r1: e(r1, nb, new.row),
        },
    })
}

pub fn normalize_cref(cref: &CRef, host: CellAddr) -> CRef {
    let swap = |a: Rc, b: Rc, h: u32, max: u32| -> (Rc, Rc) {
        match (a.resolve(h, max, false), b.resolve(h, max, false)) {
            (Some(i), Some(j)) if i > j => (b, a),
            _ => (a, b),
        }
    };
    match *cref {
        CRef::Area { r0, c0, r1, c1 } => {
            let (r0, r1) = swap(r0, r1, host.row, MAX_ROWS);
            let (c0, c1) = swap(c0, c1, host.col, MAX_COLS);
            CRef::Area { r0, c0, r1, c1 }
        }
        CRef::Cols { c0, c1 } => {
            let (c0, c1) = swap(c0, c1, host.col, MAX_COLS);
            CRef::Cols { c0, c1 }
        }
        CRef::Rows { r0, r1 } => {
            let (r0, r1) = swap(r0, r1, host.row, MAX_ROWS);
            CRef::Rows { r0, r1 }
        }
        c => c,
    }
}

pub fn map_refs(node: &Node, f: &mut dyn FnMut(&SheetRef, &CRef) -> Option<Option<CRef>>) -> Node {
    edit_refs(node, &mut |sheet, cref| match f(sheet, cref) {
        None => RefEdit::Keep,
        Some(Some(c)) => RefEdit::Set(sheet.clone(), c),
        Some(None) => RefEdit::Dead(sheet.clone()),
    })
}

pub enum RefEdit {
    Keep,

    Set(SheetRef, CRef),

    Dead(SheetRef),
}

pub fn edit_refs(node: &Node, f: &mut dyn FnMut(&SheetRef, &CRef) -> RefEdit) -> Node {
    edit_refs_at(node, &mut |s, c, _| f(s, c), false)
}

pub fn edit_refs_at(
    node: &Node,
    f: &mut dyn FnMut(&SheetRef, &CRef, bool) -> RefEdit,
    implicit: bool,
) -> Node {
    crate::deadref::settle(edit_refs_rec(node, f, implicit))
}

fn edit_refs_rec(
    node: &Node,
    f: &mut dyn FnMut(&SheetRef, &CRef, bool) -> RefEdit,
    implicit: bool,
) -> Node {
    crate::deep(|| edit_refs_at_inner(node, f, implicit))
}

fn edit_refs_at_inner(
    node: &Node,
    f: &mut dyn FnMut(&SheetRef, &CRef, bool) -> RefEdit,
    implicit: bool,
) -> Node {
    let mut m = |n: &Node| edit_refs_rec(n, f, false);
    match node {
        Node::Ref(sheet, cref) => match f(sheet, cref, implicit) {
            RefEdit::Keep => node.clone(),
            RefEdit::Set(s, c) => Node::Ref(s, c),
            RefEdit::Dead(s) => Node::DeadRef(s),
        },
        Node::Unary(op, x) => Node::Unary(
            *op,
            Box::new(edit_refs_rec(
                x,
                f,
                matches!(*op, xlcalc_parser::ast::UnaryOp::Implicit),
            )),
        ),
        Node::Percent(x) => Node::Percent(Box::new(m(x))),
        Node::Spill(x) => Node::Spill(Box::new(m(x))),
        Node::Paren(x) => Node::Paren(Box::new(m(x))),
        Node::MemErr(e, x) => Node::MemErr(*e, Box::new(m(x))),
        Node::Binary(op, a, b) => Node::Binary(*op, Box::new(m(a)), Box::new(m(b))),
        Node::Func { id, args } => Node::Func {
            id: *id,
            args: args.iter().map(&mut m).collect(),
        },
        Node::NamedCall { key, display, args } => Node::NamedCall {
            key: key.clone(),
            display: display.clone(),
            args: args.iter().map(&mut m).collect(),
        },
        Node::Call { callee, args } => Node::Call {
            callee: Box::new(m(callee)),
            args: args.iter().map(&mut m).collect(),
        },
        Node::Let {
            names,
            values,
            body,
            base,
        } => Node::Let {
            names: names.clone(),
            values: values.iter().map(&mut m).collect(),
            body: Box::new(m(body)),
            base: *base,
        },
        Node::Lambda(def) => Node::Lambda(Arc::new(LambdaDef {
            params: def.params.clone(),
            required: def.required,
            base: def.base,
            body: m(&def.body),
        })),
        Node::Ws {
            before,
            after,
            node,
        } => Node::Ws {
            before: before.clone(),
            after: after.clone(),
            node: Box::new(m(node)),
        },
        Node::Lit(_)
        | Node::Name { .. }
        | Node::Local { .. }
        | Node::Missing
        | Node::Unwritten
        | Node::Unsupported { .. }
        | Node::DeadRef(_)
        | Node::StructRef { .. } => node.clone(),
    }
}

pub fn within_limit(cref: &CRef, host: CellAddr, s: &Shift) -> bool {
    let Some((l0, l1)) = s.limit else {
        return true;
    };
    let col = |rc: Rc| resolve(rc, host.col, MAX_COLS).is_some_and(|c| (l0..=l1).contains(&c));
    let row = |rc: Rc| resolve(rc, host.row, MAX_ROWS).is_some_and(|r| (l0..=l1).contains(&r));
    match (cref, s.axis) {
        (CRef::Cell { col: c, .. }, Axis::Rows) => col(*c),
        (CRef::Area { c0, c1, .. }, Axis::Rows) => col(*c0) && col(*c1),
        (CRef::Cell { row: r, .. }, Axis::Cols) => row(*r),
        (CRef::Area { r0, r1, .. }, Axis::Cols) => row(*r0) && row(*r1),
        _ => false,
    }
}

impl Shift {
    pub fn map_sticky(&self, b: Rect) -> Rect {
        let (lo, hi) = if self.axis == Axis::Rows {
            (b.r0, b.r1)
        } else {
            (b.c0, b.c1)
        };
        let push = |i: u32| (i as u64 + self.count as u64).min(self.max() as u64 - 1) as u32;
        let (lo, hi) = if self.insert {
            let lo = if self.axis == Axis::Rows && self.limit.is_none() && self.at > 0 {
                lo.min(self.at - 1)
            } else {
                lo
            };
            (lo, if hi >= self.at { push(hi) } else { hi })
        } else if self.limit.is_none() && lo >= self.at {
            (lo.saturating_sub(self.count).max(self.at).min(hi), hi)
        } else {
            (lo, hi)
        };
        if self.axis == Axis::Rows {
            Rect::new(lo, b.c0, hi, b.c1)
        } else {
            Rect::new(b.r0, lo, b.r1, hi)
        }
    }

    pub fn in_band(&self, r: u32, c: u32) -> bool {
        let p = if self.axis == Axis::Rows { c } else { r };
        self.limit.is_none_or(|(l0, l1)| (l0..=l1).contains(&p))
    }

    pub fn rect_outside_band(&self, r: &Rect) -> bool {
        let (a, b) = if self.axis == Axis::Rows {
            (r.c0, r.c1)
        } else {
            (r.r0, r.r1)
        };
        self.limit.is_some_and(|(l0, l1)| b < l0 || a > l1)
    }

    pub fn rect_in_band(&self, r: &Rect) -> bool {
        let (a, b) = if self.axis == Axis::Rows {
            (r.c0, r.c1)
        } else {
            (r.r0, r.r1)
        };
        self.limit.is_none_or(|(l0, l1)| l0 <= a && b <= l1)
    }

    pub fn adjust_rect_whole(&self, r: &Rect) -> Option<Rect> {
        let (lo, hi) = if self.axis == Axis::Rows {
            (r.r0, r.r1)
        } else {
            (r.c0, r.c1)
        };
        let (a, b) = self.map_span(lo, hi)?;
        Some(if self.axis == Axis::Rows {
            Rect::new(a, r.c0, b, r.c1)
        } else {
            Rect::new(r.r0, a, r.r1, b)
        })
    }

    pub fn trims(&self, r: &Rect) -> bool {
        let Some(x) = self.deleted_rect() else {
            return false;
        };
        if self.insert {
            return false;
        }
        let rows_all = x.r0 <= r.r0 && r.r1 <= x.r1;
        let cols_all = x.c0 <= r.c0 && r.c1 <= x.c1;

        let rows_hit = x.r0 <= r.r1 && r.r0 <= x.r1;
        let cols_hit = x.c0 <= r.c1 && r.c0 <= x.c1;
        (cols_all && rows_hit) || (rows_all && cols_hit)
    }

    pub fn deleted_rect(&self) -> Option<Rect> {
        let (l0, l1) = self.limit?;
        let (a, b) = (self.at, self.at + self.count - 1);
        Some(if self.axis == Axis::Rows {
            Rect::new(a, l0, b, l1)
        } else {
            Rect::new(l0, a, l1, b)
        })
    }

    pub fn adjust_rect(&self, r: &Rect) -> Option<Rect> {
        let host = CellAddr::new(self.sheet, 0, 0);
        let abs = |i: u32| encode(i, true, 0);
        let cref = CRef::Area {
            r0: abs(r.r0),
            c0: abs(r.c0),
            r1: abs(r.r1),
            c1: abs(r.c1),
        };
        let to = if within_limit(&cref, host, self) {
            shift_cref(&cref, host, host, self).ok()?
        } else {
            self.straddle(&cref, host, host).unwrap_or(cref)
        };
        crate::edit_geom::cref_rect(&to, host)
    }

    pub fn straddle(&self, cref: &CRef, old: CellAddr, new: CellAddr) -> Option<CRef> {
        if !self.cells || self.insert {
            return None;
        }
        self.limit?;
        let r = crate::edit_geom::cref_rect(cref, old)?;
        let to = crate::adjust::AdjustContext::of_shift(self).area(&r)?;
        (to != r).then(|| crate::edit_geom::encode_rect(cref, to, new))
    }
}

pub fn targets_sheet(sheet: &SheetRef, host_sheet: SheetId, s: SheetId) -> bool {
    match sheet {
        SheetRef::Current | SheetRef::Own => host_sheet == s,
        SheetRef::Sheet(id) => *id == s,
        _ => false,
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ShiftOpts {
    pub force_full: bool,

    pub no_fast_shift: bool,
}

impl ShiftOpts {
    #[inline]
    pub fn fast_off(self) -> bool {
        self.no_fast_shift || self.force_full
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Adj {
    Keep,

    To(Rect),

    Moved(Rect),
    Dead,
}

pub fn inside(a: &Rect, b: &Rect) -> bool {
    b.r0 <= a.r0 && a.r1 <= b.r1 && b.c0 <= a.c0 && a.c1 <= b.c1
}

pub fn offset(r: &Rect, dr: i64, dc: i64) -> Rect {
    Rect::new(
        (r.r0 as i64 + dr) as u32,
        (r.c0 as i64 + dc) as u32,
        (r.r1 as i64 + dr) as u32,
        (r.c1 as i64 + dc) as u32,
    )
}

fn adjusted(kind: Kind, r: &Rect, s: &Rect, dr: i64, dc: i64) -> Adj {
    let x = AdjustContext {
        kind,
        rect: *s,
        dr,
        dc,
        dest: offset(s, dr, dc),
    };
    let mut touched = false;
    let a = adjust_area(
        &x,
        r,
        MAX_ROWS as i64,
        MAX_COLS as i64,
        &|_| false,
        &mut touched,
    );
    match a.code {
        8 => Adj::Keep,
        1 | 2 => Adj::Dead,
        5 => Adj::Moved(a.rect),
        _ if a.rect == *r => Adj::Keep,
        _ if kind == Kind::Move && inside(r, s) => Adj::Moved(a.rect),
        _ => Adj::To(a.rect),
    }
}

pub fn move_area(r: &Rect, s: &Rect, dr: i64, dc: i64) -> Adj {
    adjusted(Kind::Move, r, s, dr, dc)
}

pub fn cref_rect(cref: &CRef, host: CellAddr) -> Option<Rect> {
    let r = |rc: Rc| rc.resolve(host.row, MAX_ROWS, false);
    let c = |rc: Rc| rc.resolve(host.col, MAX_COLS, false);
    match *cref {
        CRef::Cell { row, col } => {
            let (y, x) = (r(row)?, c(col)?);
            Some(Rect::new(y, x, y, x))
        }
        CRef::Area { r0, c0, r1, c1 } => {
            let (a, b, x, y) = (r(r0)?, r(r1)?, c(c0)?, c(c1)?);
            Some(Rect::new(a.min(b), x.min(y), a.max(b), x.max(y)))
        }
        _ => None,
    }
}

fn enc(abs_index: u32, abs: bool, host: u32) -> Rc {
    if abs {
        Rc {
            v: abs_index as i32,
            abs: true,
        }
    } else {
        Rc {
            v: abs_index as i32 - host as i32,
            abs: false,
        }
    }
}

pub fn encode_rect(cref: &CRef, to: Rect, host: CellAddr) -> CRef {
    match *cref {
        CRef::Cell { row, col } => CRef::Cell {
            row: enc(to.r0, row.abs, host.row),
            col: enc(to.c0, col.abs, host.col),
        },
        CRef::Area { r0, c0, r1, c1 } => CRef::Area {
            r0: enc(to.r0, r0.abs, host.row),
            c0: enc(to.c0, c0.abs, host.col),
            r1: enc(to.r1, r1.abs, host.row),
            c1: enc(to.c1, c1.abs, host.col),
        },
        c => c,
    }
}

pub fn rebase(cref: &CRef, old: CellAddr, new: CellAddr) -> Option<CRef> {
    let re = |rc: Rc, oh: u32, nh: u32, max: u32| -> Option<Rc> {
        Some(enc(rc.resolve(oh, max, false)?, rc.abs, nh))
    };
    Some(match *cref {
        CRef::Cell { row, col } => CRef::Cell {
            row: re(row, old.row, new.row, MAX_ROWS)?,
            col: re(col, old.col, new.col, MAX_COLS)?,
        },
        CRef::Area { r0, c0, r1, c1 } => CRef::Area {
            r0: re(r0, old.row, new.row, MAX_ROWS)?,
            c0: re(c0, old.col, new.col, MAX_COLS)?,
            r1: re(r1, old.row, new.row, MAX_ROWS)?,
            c1: re(c1, old.col, new.col, MAX_COLS)?,
        },
        CRef::Cols { c0, c1 } => CRef::Cols {
            c0: re(c0, old.col, new.col, MAX_COLS)?,
            c1: re(c1, old.col, new.col, MAX_COLS)?,
        },
        CRef::Rows { r0, r1 } => CRef::Rows {
            r0: re(r0, old.row, new.row, MAX_ROWS)?,
            r1: re(r1, old.row, new.row, MAX_ROWS)?,
        },
    })
}

#[derive(Clone, Copy, Debug)]
pub struct Move {
    pub ss: SheetId,
    pub src: Rect,
    pub ds: SheetId,
    pub dr: i64,
    pub dc: i64,
}

impl Move {
    pub fn dest(&self) -> Rect {
        offset(&self.src, self.dr, self.dc)
    }

    pub fn adjust(&self, t: SheetId, r: &Rect) -> Adj {
        let with = |kind| adjusted(kind, r, &self.src, self.dr, self.dc);
        if self.ss == self.ds {
            if t != self.ss {
                return Adj::Keep;
            }
            return move_area(r, &self.src, self.dr, self.dc);
        }
        if t == self.ss {
            with(Kind::MoveSource)
        } else if t == self.ds {
            with(Kind::Overwrite)
        } else {
            Adj::Keep
        }
    }

    pub fn edit(&self, sheet: &SheetRef, cref: &CRef, old: CellAddr, new: CellAddr) -> RefEdit {
        let target = match sheet {
            SheetRef::Current | SheetRef::Own => Some(old.sheet),
            SheetRef::Sheet(id) => Some(*id),
            _ => None,
        };

        let stay = |sheet: &SheetRef| stay_ref(sheet, cref, old, new);
        let Some(t) = target else {
            return stay(sheet);
        };

        if new.sheet != old.sheet
            && t == self.ss
            && matches!(sheet, SheetRef::Current | SheetRef::Own)
        {
            let area = as_area(cref);
            return match cref_rect(&area, old).map(|r| (r, r.intersection(&self.src))) {
                Some((r, Some(i))) if i != r || area == *cref => RefEdit::Set(
                    self.moved_sheet(sheet, new),
                    encode_rect(&area, offset(&i, self.dr, self.dc), new),
                ),
                _ => stay(sheet),
            };
        }
        let Some(rect) = cref_rect(cref, old) else {
            return stay(sheet);
        };
        let adj = self.adjust(t, &rect);
        match adj {
            Adj::Keep => stay(sheet),
            Adj::Dead => RefEdit::Dead(sheet.clone()),
            Adj::To(to) => {
                let s = match sheet {
                    SheetRef::Current if new.sheet != old.sheet => SheetRef::Sheet(old.sheet),
                    s => s.clone(),
                };
                RefEdit::Set(s, encode_rect(cref, to, new))
            }
            Adj::Moved(to) => {
                RefEdit::Set(self.moved_sheet(sheet, new), encode_rect(cref, to, new))
            }
        }
    }

    fn moved_sheet(&self, written: &SheetRef, new: CellAddr) -> SheetRef {
        match written {
            SheetRef::Current if new.sheet == self.ds => SheetRef::Current,
            _ => SheetRef::Sheet(self.ds),
        }
    }
}

fn as_area(cref: &CRef) -> CRef {
    let end = |v: u32| Rc {
        v: v as i32,
        abs: true,
    };
    match *cref {
        CRef::Cols { c0, c1 } => CRef::Area {
            r0: end(0),
            c0,
            r1: end(MAX_ROWS - 1),
            c1,
        },
        CRef::Rows { r0, r1 } => CRef::Area {
            r0,
            c0: end(0),
            r1,
            c1: end(MAX_COLS - 1),
        },
        c => c,
    }
}

pub fn stay_ref(sheet: &SheetRef, cref: &CRef, old: CellAddr, new: CellAddr) -> RefEdit {
    let s = match sheet {
        SheetRef::Current if new.sheet != old.sheet => SheetRef::Sheet(old.sheet),
        s => s.clone(),
    };
    if old == new && s == *sheet {
        return RefEdit::Keep;
    }
    match rebase(cref, old, new) {
        Some(c) => RefEdit::Set(s, c),
        None => RefEdit::Keep,
    }
}

#[derive(Clone, Debug)]
pub struct Pts {
    pts: Vec<(u32, u32)>,

    cum: Vec<u32>,
    opts: ShiftOpts,
}

impl Pts {
    pub fn new(pts: &[(u32, u32)], opts: ShiftOpts) -> Pts {
        let mut t = 0;
        Pts {
            opts,
            pts: pts.to_vec(),
            cum: pts
                .iter()
                .map(|p| {
                    t += p.1;
                    t
                })
                .collect(),
        }
    }

    pub fn points(&self) -> &[(u32, u32)] {
        &self.pts
    }

    pub fn first(&self) -> u32 {
        self.pts[0].0
    }

    pub fn before(&self, i: u32) -> u32 {
        match self.pts.partition_point(|p| p.0 <= i) {
            0 => 0,
            k => self.cum[k - 1],
        }
    }

    pub fn group(&self, i: u32) -> u32 {
        self.pts.partition_point(|p| p.0 <= i) as u32
    }

    pub fn running(&self) -> impl Iterator<Item = (u32, u32)> + '_ {
        self.pts
            .iter()
            .enumerate()
            .map(|(i, &(at, n))| (at + if i == 0 { 0 } else { self.cum[i - 1] }, n))
    }

    pub fn map_row(&self, i: u32) -> Option<u32> {
        let n = i as u64 + self.before(i) as u64;
        (n < MAX_ROWS as u64).then_some(n as u32)
    }

    pub fn fast_rect(&self, r: &Rect) -> Option<Rect> {
        let d = self.before(r.r0);
        if d != self.before(r.r1) {
            return None;
        }
        if d == 0 {
            return Some(*r);
        }
        if r.r1 as u64 + d as u64 >= MAX_ROWS as u64 {
            return None;
        }
        Some(Rect {
            r0: r.r0 + d,
            r1: r.r1 + d,
            ..*r
        })
    }

    pub fn rect(&self, sheet: SheetId, r: &Rect) -> Option<Rect> {
        if !self.opts.fast_off() {
            if let Some(t) = self.fast_rect(r) {
                return Some(t);
            }
        }
        let mut cur = *r;
        let mut added = 0;
        let mut k = 0;

        let above = self.pts.partition_point(|p| p.0 <= r.r0);
        if above > 0 && !self.opts.fast_off() {
            let d = self.cum[above - 1];
            if r.r1 as u64 + d as u64 >= MAX_ROWS as u64 {
            } else {
                cur.r0 += d;
                cur.r1 += d;
                added = d;
                k = above;
            }
        }
        for &(at, n) in &self.pts[k..] {
            let run = at + added;
            if run > cur.r1 {
                break;
            }
            let s = Shift {
                sheet,
                axis: Axis::Rows,
                at: run,
                count: n,
                insert: true,
                limit: None,
                cells: false,
                opts: self.opts,
            };
            cur = match s.fast_rect(&cur) {
                Some(t) if !self.opts.fast_off() => t,
                _ => crate::adjust::AdjustContext::of_shift(&s).area(&cur)?,
            };
            added += n;
        }
        Some(cur)
    }
}

#[derive(Clone, Debug)]
pub struct DelRows {
    rows: Vec<u32>,
    opts: ShiftOpts,
}

impl DelRows {
    pub fn new(rows: &[u32], opts: ShiftOpts) -> DelRows {
        DelRows {
            opts,
            rows: rows.to_vec(),
        }
    }

    pub fn rows(&self) -> &[u32] {
        &self.rows
    }

    pub fn first(&self) -> u32 {
        self.rows[0]
    }

    pub fn below(&self, i: u32) -> u32 {
        self.rows.partition_point(|&d| d < i) as u32
    }

    pub fn upto(&self, i: u32) -> u32 {
        self.rows.partition_point(|&d| d <= i) as u32
    }

    pub fn map_row(&self, i: u32) -> Option<u32> {
        let b = self.below(i);
        (self.upto(i) == b).then(|| i - b)
    }

    pub fn fast_rect(&self, r: &Rect) -> Option<Rect> {
        let d = self.below(r.r0);
        if d != self.upto(r.r1) {
            return None;
        }
        if d == 0 {
            return Some(*r);
        }
        if r.r1 as u64 + 1 >= MAX_ROWS as u64 {
            return None;
        }
        Some(Rect {
            r0: r.r0 - d,
            r1: r.r1 - d,
            ..*r
        })
    }

    pub fn folded(&self, sheet: SheetId, r: &Rect) -> Option<Rect> {
        let mut cur = *r;
        for &d in self.rows[..self.upto(r.r1) as usize].iter().rev() {
            let s = Shift {
                sheet,
                axis: Axis::Rows,
                at: d,
                count: 1,
                insert: false,
                limit: None,
                cells: false,
                opts: self.opts,
            };
            cur = match s.fast_rect(&cur) {
                Some(t) if !self.opts.fast_off() => t,
                _ => crate::adjust::AdjustContext::of_shift(&s).area(&cur)?,
            };
        }
        Some(cur)
    }

    pub fn rect(&self, sheet: SheetId, r: &Rect) -> Option<Rect> {
        if !self.opts.fast_off() && (r.r1 as u64) + 1 < MAX_ROWS as u64 {
            let (a, b) = (self.below(r.r0), self.upto(r.r1));
            if (b - a) as u64 == (r.r1 - r.r0) as u64 + 1 {
                return None;
            }
            return Some(Rect {
                r0: r.r0 - a,
                r1: r.r1 - b,
                ..*r
            });
        }
        self.folded(sheet, r)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::formula_print::cref_text;

    #[test]
    fn on_grid_matches_the_printer() {
        let mut seed = 0x9e37_79b9_7f4a_7c15u64;
        let mut next = move || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        let mut rc = |max: u32| {
            let x = next();
            let abs = x & 1 == 1;
            let v = if abs {
                ((x >> 1) % max as u64) as i32
            } else {
                ((x >> 1) % 40) as i32 - 20 + if x & 2 == 2 { max as i32 } else { 0 }
                    - if x & 4 == 4 { max as i32 } else { 0 }
            };
            Rc { v, abs }
        };
        let hosts = [
            (0, 0),
            (5, 7),
            (MAX_ROWS - 1, MAX_COLS - 1),
            (MAX_ROWS - 10, 3),
            (2, MAX_COLS - 4),
        ];
        for i in 0..20_000 {
            let cref = match i % 4 {
                0 => CRef::Cell {
                    row: rc(MAX_ROWS),
                    col: rc(MAX_COLS),
                },
                1 => CRef::Area {
                    r0: rc(MAX_ROWS),
                    c0: rc(MAX_COLS),
                    r1: rc(MAX_ROWS),
                    c1: rc(MAX_COLS),
                },
                2 => CRef::Cols {
                    c0: rc(MAX_COLS),
                    c1: rc(MAX_COLS),
                },
                _ => CRef::Rows {
                    r0: rc(MAX_ROWS),
                    r1: rc(MAX_ROWS),
                },
            };
            for &(r, c) in &hosts {
                let host = CellAddr::new(SheetId(0), r, c);
                assert_eq!(
                    cref_on_grid(&cref, host),
                    cref_text(&cref, host).is_some(),
                    "{cref:?} at {host:?}"
                );
            }
        }
    }
}
