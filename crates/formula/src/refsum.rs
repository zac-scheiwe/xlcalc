use std::sync::OnceLock;

use smallvec::SmallVec;

use crate::edit_geom::{Axis, Shift};
use crate::formula::{CRef, Node, Rc, SheetRef};
use xlcalc_core::address::{CellAddr, SheetId, MAX_COLS, MAX_ROWS};

#[derive(Default, Debug)]
pub struct Lazy(
    OnceLock<Summary>,
    std::sync::atomic::AtomicU8,
    std::sync::atomic::AtomicU8,
    OnceLock<Option<Box<[PlainRef]>>>,
);

pub type PlainRef = (Option<SheetId>, CRef);

impl Lazy {
    pub fn get(&self, root: &Node) -> &Summary {
        self.0.get_or_init(|| Summary::of(root))
    }

    #[inline]
    pub fn table_flag(&self, f: impl FnOnce() -> bool) -> bool {
        flag(&self.1, f)
    }

    #[inline]
    pub fn inert_flag(&self, f: impl FnOnce() -> bool) -> bool {
        flag(&self.2, f)
    }

    #[inline]
    pub fn plain_refs(&self, f: impl FnOnce() -> Option<Box<[PlainRef]>>) -> Option<&[PlainRef]> {
        self.3.get_or_init(f).as_deref()
    }
}

#[inline]
fn flag(cell: &std::sync::atomic::AtomicU8, f: impl FnOnce() -> bool) -> bool {
    use std::sync::atomic::Ordering::Relaxed;
    match cell.load(Relaxed) {
        1 => false,
        2 => true,
        _ => {
            let v = f();
            cell.store(1 + v as u8, Relaxed);
            v
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Kind {
    Own,
    Sheet(SheetId),

    Other,
}

#[derive(Clone, Copy, Debug)]
struct Agg {
    amax: i32,

    amin: i32,

    omin: i32,
    omax: i32,

    mixed: bool,
}

impl Agg {
    const NONE: Agg = Agg {
        amax: -1,
        amin: i32::MAX,
        omin: i32::MAX,
        omax: i32::MIN,
        mixed: false,
    };

    fn add(&mut self, rc: Rc) {
        if rc.abs {
            self.amax = self.amax.max(rc.v);
            self.amin = self.amin.min(rc.v);
        } else {
            self.omin = self.omin.min(rc.v);
            self.omax = self.omax.max(rc.v);
        }
    }

    fn has_rel(&self) -> bool {
        self.omin <= self.omax
    }

    fn extent(&self, host: u32) -> (i64, i64) {
        let (mut lo, mut hi) = (i64::MAX, i64::MIN);
        if self.amax >= 0 {
            lo = lo.min(self.amin as i64);
            hi = hi.max(self.amax as i64);
        }
        if self.has_rel() {
            lo = lo.min(host as i64 + self.omin as i64);
            hi = hi.max(host as i64 + self.omax as i64);
        }
        (lo, hi)
    }

    fn valid(&self, host: u32, max: u32) -> bool {
        !self.has_rel()
            || (host as i64 + self.omin as i64 >= 0
                && (host as i64 + self.omax as i64) < max as i64)
    }
}

#[derive(Clone, Copy, Debug)]
struct Group {
    kind: Kind,
    rows: Agg,
    cols: Agg,
}

#[derive(Debug)]
pub struct Summary {
    groups: SmallVec<[Group; 1]>,

    dead: bool,

    complex: bool,

    pub plain: bool,

    pub plain_one_each: bool,

    pub pure_text: bool,

    pub inert: bool,
}

const INERT_FUNCS: &[&str] = &[
    "ABS",
    "ROUND",
    "ROUNDUP",
    "ROUNDDOWN",
    "INT",
    "MOD",
    "SUM",
    "MAX",
    "MIN",
    "AVERAGE",
    "IF",
    "AND",
    "OR",
    "NOT",
    "SQRT",
    "POWER",
    "SIGN",
    "LEN",
    "UPPER",
    "LOWER",
    "TRIM",
    "LEFT",
    "RIGHT",
    "MID",
    "IFERROR",
];

fn inert_tree(node: &Node) -> bool {
    use xlcalc_parser::ast::{BinOp, UnaryOp};
    match node {
        Node::Lit(v) => !matches!(v, xlcalc_core::Value::Array(_)),
        Node::Ref(SheetRef::Current | SheetRef::Own, CRef::Cell { .. }) => true,
        Node::Unary(op, x) => matches!(op, UnaryOp::Neg | UnaryOp::Plus) && inert_tree(x),
        Node::Percent(x) | Node::Paren(x) => inert_tree(x),
        Node::Ws { node, .. } => inert_tree(node),
        Node::Binary(op, a, b) => {
            !matches!(op, BinOp::Range | BinOp::Intersect | BinOp::Union)
                && inert_tree(a)
                && inert_tree(b)
        }
        Node::Func { id, args } => {
            let name = crate::meta::of(*id).name;
            INERT_FUNCS.contains(&name)
                && args.iter().all(|a| {
                    inert_tree(a)
                        || (RANGE_FUNCS.contains(&name)
                            && matches!(
                                a,
                                Node::Ref(SheetRef::Current | SheetRef::Own, CRef::Area { .. })
                            ))
                })
        }
        _ => false,
    }
}

const RANGE_FUNCS: &[&str] = &["SUM", "MAX", "MIN", "AVERAGE"];

const MAX_GROUPS: usize = 4;

impl Summary {
    pub fn of(root: &Node) -> Summary {
        let mut s = Summary {
            groups: SmallVec::new(),
            dead: false,
            complex: false,
            plain: true,
            plain_one_each: true,
            pure_text: crate::formula_print::pure(root),
            inert: inert_tree(root),
        };
        crate::formula::walk(root, &mut |n| {
            let mut plain = true;
            let mut one_each = true;
            match n {
                Node::Name { .. } | Node::NamedCall { .. } | Node::StructRef { .. } => {
                    plain = false;
                }
                Node::Ref(SheetRef::Span(..) | SheetRef::Missing(_), _) => plain = false,
                Node::Binary(xlcalc_parser::ast::BinOp::Range, ..)
                | Node::Let { .. }
                | Node::Lambda(_)
                | Node::Call { .. }
                | Node::Local { .. }
                | Node::Spill(_)
                | Node::Unsupported { .. }
                | Node::Ref(_, CRef::Rows { .. } | CRef::Cols { .. }) => one_each = false,
                Node::Func { id, args } if args.len() == 3 => {
                    one_each = !matches!(crate::meta::of(*id).name, "SUMIF" | "AVERAGEIF");
                }
                _ => {}
            }
            s.plain &= plain;
            s.plain_one_each &= plain && one_each;
            match n {
                Node::DeadRef(SheetRef::Current) => s.dead = true,
                Node::Ref(sheet, cref) => s.add(sheet, cref),
                _ => {}
            }
        });
        s
    }

    fn add(&mut self, sheet: &SheetRef, cref: &CRef) {
        let kind = match sheet {
            SheetRef::Current | SheetRef::Own => Kind::Own,
            SheetRef::Sheet(id) => Kind::Sheet(*id),
            SheetRef::Span(..) | SheetRef::Missing(_) => Kind::Other,
        };

        let top = Rc { v: 0, abs: true };
        let rmax = Rc {
            v: MAX_ROWS as i32 - 1,
            abs: true,
        };
        let cmax = Rc {
            v: MAX_COLS as i32 - 1,
            abs: true,
        };
        let (r0, r1, c0, c1) = match *cref {
            CRef::Cell { row, col } => (row, row, col, col),
            CRef::Area { r0, c0, r1, c1 } => (r0, r1, c0, c1),
            CRef::Cols { c0, c1 } => (top, rmax, c0, c1),
            CRef::Rows { r0, r1 } => (r0, r1, top, cmax),
        };
        if [r0, r1, c0, c1].iter().any(|rc| rc.abs && rc.v < 0) {
            self.complex = true;
            return;
        }
        let at = match self.groups.iter().position(|g| g.kind == kind) {
            Some(i) => i,
            None => {
                if self.groups.len() == MAX_GROUPS {
                    self.complex = true;
                    return;
                }
                self.groups.push(Group {
                    kind,
                    rows: Agg::NONE,
                    cols: Agg::NONE,
                });
                self.groups.len() - 1
            }
        };
        let g = &mut self.groups[at];
        g.rows.add(r0);
        g.rows.add(r1);
        g.cols.add(c0);
        g.cols.add(c1);
        g.rows.mixed |= r0.abs != r1.abs;
        g.cols.mixed |= c0.abs != c1.abs;
    }

    pub fn may_target(&self, host_sheet: SheetId, sheet: SheetId) -> bool {
        self.dead
            || self.complex
            || !self.plain
            || self.groups.iter().any(|g| match g.kind {
                Kind::Own => host_sheet == sheet,
                Kind::Sheet(id) => id == sheet,
                Kind::Other => true,
            })
    }

    pub fn rewrite_memo_ok(&self, host: CellAddr) -> bool {
        !self.dead
            && !self.complex
            && self
                .groups
                .iter()
                .all(|g| g.rows.valid(host.row, MAX_ROWS) && g.cols.valid(host.col, MAX_COLS))
    }

    pub fn untouched(&self, old: CellAddr, new: CellAddr, s: &Shift) -> bool {
        if self.dead || self.complex {
            return false;
        }
        let (max_rows, max_cols) = (MAX_ROWS, MAX_COLS);
        for g in &self.groups {
            let mut targets = match g.kind {
                Kind::Own => old.sheet == s.sheet,
                Kind::Sheet(id) => id == s.sheet,
                Kind::Other => false,
            };

            if targets {
                if let Some((l0, l1)) = s.limit {
                    let (cross, h_cross) = match s.axis {
                        Axis::Rows => (&g.cols, old.col),
                        Axis::Cols => (&g.rows, old.row),
                    };
                    let (lo, hi) = cross.extent(h_cross);
                    if lo >= l0 as i64 && hi <= l1 as i64 {
                    } else if hi < l0 as i64 || lo > l1 as i64 {
                        targets = false;
                    } else {
                        return false;
                    }
                }
            }
            if !targets {
                if old != new {
                    if (old.row != new.row
                        && (g.rows.has_rel() || g.rows.amax as i64 >= max_rows as i64 - 1))
                        || (old.col != new.col
                            && (g.cols.has_rel() || g.cols.amax as i64 >= max_cols as i64 - 1))
                    {
                        return false;
                    }
                    if !g.rows.valid(old.row, max_rows) || !g.cols.valid(old.col, max_cols) {
                        return false;
                    }
                }
                continue;
            }
            let (along, other, h, h2, h_other, max, max_other) = match s.axis {
                Axis::Rows => (
                    &g.rows, &g.cols, old.row, new.row, old.col, max_rows, max_cols,
                ),
                Axis::Cols => (
                    &g.cols, &g.rows, old.col, new.col, old.row, max_cols, max_rows,
                ),
            };
            if !other.valid(h_other, max_other) || !along.valid(h, max) {
                return false;
            }
            let at = s.at as i64;

            if along.amax as i64 >= at {
                return false;
            }
            if along.has_rel() {
                let (lo, hi) = (h as i64 + along.omin as i64, h as i64 + along.omax as i64);
                let count = s.count as i64;
                let moved = h2 != h;
                let ok = if !moved {
                    hi < at
                } else {
                    let (first, delta) = if s.insert {
                        (at, count)
                    } else {
                        (at + count, -count)
                    };
                    h2 as i64 == h as i64 + delta
                        && lo >= first
                        && !along.mixed
                        && if s.insert {
                            hi + count < max as i64
                        } else {
                            hi + 1 < max as i64
                        }
                };
                if !ok {
                    return false;
                }
            }
        }
        true
    }

    pub fn deep_range(&self, moved: bool, s: &Shift) -> (i64, i64) {
        let (mut omin, mut omax) = (i64::MAX, i64::MIN);
        for g in &self.groups {
            let along = match s.axis {
                Axis::Rows => &g.rows,
                Axis::Cols => &g.cols,
            };
            if along.has_rel() {
                omin = omin.min(along.omin as i64);
                omax = omax.max(along.omax as i64);
            }
        }
        if omin > omax {
            return (i64::MIN, i64::MAX);
        }
        let max = s.max() as i64;
        let (at, count) = (s.at as i64, s.count as i64);

        let mut lo = -omin;
        let mut hi = max - 1 - omax;
        if moved {
            let first = if s.insert { at } else { at + count };
            lo = lo.max(first - omin);
            hi = hi.min(max - 1 - count - omax).min(max - 2 - omax);
        } else {
            hi = hi.min(at - 1 - omax);
        }
        (lo, hi)
    }

    pub fn untouched_pts(
        &self,
        old: CellAddr,
        new: CellAddr,
        sheet: SheetId,
        pts: &crate::edit_geom::Pts,
    ) -> bool {
        if self.dead || self.complex {
            return false;
        }
        let (max_rows, max_cols) = (MAX_ROWS, MAX_COLS);
        for g in &self.groups {
            let targets = match g.kind {
                Kind::Own => old.sheet == sheet,
                Kind::Sheet(id) => id == sheet,
                Kind::Other => false,
            };
            if !targets {
                if old != new {
                    if (old.row != new.row
                        && (g.rows.has_rel() || g.rows.amax as i64 >= max_rows as i64 - 1))
                        || (old.col != new.col
                            && (g.cols.has_rel() || g.cols.amax as i64 >= max_cols as i64 - 1))
                    {
                        return false;
                    }
                    if !g.rows.valid(old.row, max_rows) || !g.cols.valid(old.col, max_cols) {
                        return false;
                    }
                }
                continue;
            }
            let along = &g.rows;
            let (h, h2) = (old.row, new.row);
            if !g.cols.valid(old.col, max_cols) || !along.valid(h, max_rows) {
                return false;
            }

            if along.amax as i64 >= pts.first() as i64 {
                return false;
            }
            if along.has_rel() {
                let lo = (h as i64 + along.omin as i64).min(h as i64);
                let hi = (h as i64 + along.omax as i64).max(h as i64);
                let d = pts.before(h);
                if h2 as i64 != h as i64 + d as i64
                    || pts.before(lo as u32) != d
                    || pts.before(hi as u32) != d
                {
                    return false;
                }
                if d > 0 && (along.mixed || hi + d as i64 >= max_rows as i64) {
                    return false;
                }
            }
        }
        true
    }

    pub fn untouched_dels(
        &self,
        old: CellAddr,
        new: CellAddr,
        sheet: SheetId,
        dels: &crate::edit_geom::DelRows,
    ) -> bool {
        if self.dead || self.complex {
            return false;
        }
        let (max_rows, max_cols) = (MAX_ROWS, MAX_COLS);
        for g in &self.groups {
            let targets = match g.kind {
                Kind::Own => old.sheet == sheet,
                Kind::Sheet(id) => id == sheet,
                Kind::Other => false,
            };
            if !targets {
                if old != new {
                    if (old.row != new.row
                        && (g.rows.has_rel() || g.rows.amax as i64 >= max_rows as i64 - 1))
                        || (old.col != new.col
                            && (g.cols.has_rel() || g.cols.amax as i64 >= max_cols as i64 - 1))
                    {
                        return false;
                    }
                    if !g.rows.valid(old.row, max_rows) || !g.cols.valid(old.col, max_cols) {
                        return false;
                    }
                }
                continue;
            }
            let along = &g.rows;
            let (h, h2) = (old.row, new.row);
            if !g.cols.valid(old.col, max_cols) || !along.valid(h, max_rows) {
                return false;
            }

            if along.amax as i64 >= dels.first() as i64 {
                return false;
            }
            if along.has_rel() {
                let lo = (h as i64 + along.omin as i64).min(h as i64) as u32;
                let hi = (h as i64 + along.omax as i64).max(h as i64) as u32;
                let d = dels.below(h);

                if h2 as i64 != h as i64 - d as i64 || dels.below(lo) != d || dels.upto(hi) != d {
                    return false;
                }
                if d > 0 && (along.mixed || hi as i64 + 1 >= max_rows as i64) {
                    return false;
                }
            }
        }
        true
    }
}
