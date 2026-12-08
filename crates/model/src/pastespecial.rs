use std::sync::Arc;
use xlcalc_core::address::{CellAddr, Rect, MAX_COLS, MAX_ROWS};

use xlcalc_core::Value;
use xlcalc_formula::formula::{CRef, Formula, Rc, SheetRef};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PasteWhat {
    All,

    Values,

    Formulas,

    Formats,

    Validation,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PasteOp {
    None,

    Add,

    Sub,

    Mul,

    Div,
}

#[derive(Clone, Copy, Debug)]
pub struct PasteSpecial {
    pub what: PasteWhat,

    pub op: PasteOp,

    pub skip_blanks: bool,

    pub transpose: bool,
}
impl Default for PasteSpecial {
    fn default() -> Self {
        PasteSpecial {
            what: PasteWhat::All,
            op: PasteOp::None,
            skip_blanks: false,
            transpose: false,
        }
    }
}

pub enum Act {
    Skip,
    Set(Value),

    SetCalc(Value),
    Formula(Box<Formula>, Option<Value>),

    Shared(Arc<Formula>, Value),
}
pub fn pos(x: Rc, host: u32) -> i64 {
    if x.abs {
        x.v as i64
    } else {
        host as i64 + x.v as i64
    }
}

pub fn retarget(cref: &CRef, dr: i64, dc: i64) -> CRef {
    let mv = |x: Rc, d: i64| {
        if x.abs {
            x
        } else {
            Rc {
                v: (x.v as i64 - d) as i32,
                abs: false,
            }
        }
    };
    match *cref {
        CRef::Cell { row, col } => CRef::Cell {
            row: mv(row, dr),
            col: mv(col, dc),
        },
        CRef::Area { r0, c0, r1, c1 } => CRef::Area {
            r0: mv(r0, dr),
            c0: mv(c0, dc),
            r1: mv(r1, dr),
            c1: mv(c1, dc),
        },
        CRef::Cols { c0, c1 } => CRef::Cols {
            c0: mv(c0, dc),
            c1: mv(c1, dc),
        },
        CRef::Rows { r0, r1 } => CRef::Rows {
            r0: mv(r0, dr),
            r1: mv(r1, dr),
        },
    }
}

#[derive(Clone, Copy)]
pub struct Corner {
    pub row: i64,
    pub col: i64,
    pub row_abs: bool,
    pub col_abs: bool,
}

pub fn transpose_corner(k: Corner, from: CellAddr, to: CellAddr) -> Option<Corner> {
    let (last_row, last_col) = (MAX_ROWS as i64 - 1, MAX_COLS as i64 - 1);
    let col = if k.row == last_row {
        last_col
    } else {
        k.row - from.row as i64 + to.col as i64
    };
    let row = if k.col == last_col {
        last_row
    } else {
        k.col - from.col as i64 + to.row as i64
    };
    ((0..=last_row).contains(&row) && (0..=last_col).contains(&col)).then_some(Corner {
        row,
        col,
        row_abs: k.col_abs,
        col_abs: k.row_abs,
    })
}

pub fn stored(k: Corner, host: CellAddr) -> (Rc, Rc) {
    let part = |p: i64, abs: bool, host: u32| Rc {
        v: if abs { p } else { p - host as i64 } as i32,
        abs,
    };
    (
        part(k.row, k.row_abs, host.row),
        part(k.col, k.col_abs, host.col),
    )
}

pub fn transpose_ref(
    cref: &CRef,
    sheet: &SheetRef,
    from: CellAddr,
    to: CellAddr,
    src: Rect,
) -> Option<CRef> {
    let (dr, dc) = (
        to.row as i64 - from.row as i64,
        to.col as i64 - from.col as i64,
    );
    let corner = |row: Rc, col: Rc| Corner {
        row: pos(row, from.row),
        col: pos(col, from.col),
        row_abs: row.abs,
        col_abs: col.abs,
    };
    let full = |v: u32| Rc {
        v: v as i32,
        abs: true,
    };
    let copied_sheet = match sheet {
        SheetRef::Current | SheetRef::Own => true,
        SheetRef::Sheet(id) => *id == from.sheet,
        _ => false,
    };
    let goes = |k: Corner| {
        (!k.row_abs && !k.col_abs)
            || (copied_sheet
                && k.row >= 0
                && k.col >= 0
                && src.contains(k.row as u32, k.col as u32))
    };
    let (a, b) = match *cref {
        CRef::Cell { row, col } => {
            let k = corner(row, col);
            if !goes(k) {
                return Some(retarget(cref, dr, dc));
            }
            let (row, col) = stored(transpose_corner(k, from, to)?, to);
            return Some(CRef::Cell { row, col });
        }
        CRef::Area { r0, c0, r1, c1 } => (corner(r0, c0), corner(r1, c1)),
        CRef::Cols { c0, c1 } => (corner(full(0), c0), corner(full(MAX_ROWS - 1), c1)),
        CRef::Rows { r0, r1 } => (corner(r0, full(0)), corner(r1, full(MAX_COLS - 1))),
    };
    let whole_cols = a.row == 0 && b.row == MAX_ROWS as i64 - 1 && !a.col_abs && !b.col_abs;
    let whole_rows = a.col == 0 && b.col == MAX_COLS as i64 - 1 && !a.row_abs && !b.row_abs;
    if !(whole_cols || whole_rows || goes(a) || goes(b)) {
        return Some(retarget(cref, dr, dc));
    }
    let (r0, c0) = stored(transpose_corner(a, from, to)?, to);
    let (r1, c1) = stored(transpose_corner(b, from, to)?, to);
    Some(CRef::Area { r0, c0, r1, c1 })
}
impl crate::workbook::Model {
    pub fn src_blank(&self, from: CellAddr) -> bool {
        self.sheet(from.sheet)
            .is_none_or(|s| s.cells.get(from.row, from.col).is_none())
            && !self
                .merges(from.sheet)
                .iter()
                .any(|m| m.contains(from.row, from.col))
    }
}
impl crate::workbook::Model {
    pub fn in_merge(&self, from: CellAddr) -> bool {
        self.merges(from.sheet)
            .iter()
            .any(|m| m.contains(from.row, from.col))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_core::address::SheetId;

    fn cell(r: u32, c: u32) -> CellAddr {
        CellAddr::new(SheetId(0), r, c)
    }

    fn part(p: u32, abs: bool, host: u32) -> Rc {
        Rc {
            v: if abs {
                p as i32
            } else {
                p as i32 - host as i32
            },
            abs,
        }
    }

    const FROM: (u32, u32) = (2, 2);
    const TO: (u32, u32) = (9, 7);

    fn cref(r: (u32, bool), c: (u32, bool)) -> (Rc, Rc) {
        (part(r.0, r.1, FROM.0), part(c.0, c.1, FROM.1))
    }

    fn run(r: CRef, sheet: SheetRef) -> Option<CRef> {
        transpose_ref(
            &r,
            &sheet,
            cell(FROM.0, FROM.1),
            cell(TO.0, TO.1),
            Rect::new(1, 1, 3, 3),
        )
    }

    fn target(r: Option<CRef>) -> Vec<(i64, i64, bool, bool)> {
        let at = |row: Rc, col: Rc| (pos(row, TO.0), pos(col, TO.1), row.abs, col.abs);
        match r {
            Some(CRef::Cell { row, col }) => vec![at(row, col)],
            Some(CRef::Area { r0, c0, r1, c1 }) => vec![at(r0, c0), at(r1, c1)],
            Some(_) => panic!("whole reference"),
            None => Vec::new(),
        }
    }

    fn single(r: (u32, bool), c: (u32, bool), sheet: SheetRef) -> Vec<(i64, i64, bool, bool)> {
        let (row, col) = cref(r, c);
        target(run(CRef::Cell { row, col }, sheet))
    }

    #[test]
    fn dollar_corner_goes_through_only_inside_the_copied_block() {
        assert_eq!(
            single((2, true), (1, true), SheetRef::Current),
            [(8, 7, true, true)]
        );

        assert_eq!(
            single((2, true), (1, false), SheetRef::Current),
            [(8, 7, false, true)]
        );

        assert_eq!(
            single((19, true), (5, true), SheetRef::Current),
            [(19, 5, true, true)]
        );
        assert_eq!(
            single((2, true), (1, true), SheetRef::Sheet(SheetId(1))),
            [(2, 1, true, true)]
        );

        assert_eq!(
            single((19, false), (5, false), SheetRef::Sheet(SheetId(1))),
            [(12, 24, false, false)]
        );
    }

    #[test]
    fn last_row_and_column_swap() {
        assert_eq!(
            single((MAX_ROWS - 1, false), (0, false), SheetRef::Current),
            [(7, MAX_COLS as i64 - 1, false, false)]
        );
        assert_eq!(
            single((0, false), (MAX_COLS - 1, false), SheetRef::Current),
            [(MAX_ROWS as i64 - 1, 5, false, false)]
        );
    }

    #[test]
    fn area_corners_move_together() {
        let area = |a: (u32, bool, u32, bool), b: (u32, bool, u32, bool)| {
            let (r0, c0) = cref((a.0, a.1), (a.2, a.3));
            let (r1, c1) = cref((b.0, b.1), (b.2, b.3));
            target(run(CRef::Area { r0, c0, r1, c1 }, SheetRef::Current))
        };

        assert_eq!(
            area((0, true, 0, true), (1, true, 1, true)),
            [(7, 5, true, true), (8, 6, true, true)]
        );

        assert_eq!(
            area((2, true, 2, true), (8, true, 5, true)),
            [(9, 7, true, true), (12, 13, true, true)]
        );

        assert_eq!(
            area((4, true, 4, true), (8, true, 5, true)),
            [(4, 4, true, true), (8, 5, true, true)]
        );
    }

    #[test]
    fn whole_rows_and_columns() {
        let rows = |r0: u32, a0: bool, r1: u32, a1: bool| {
            target(run(
                CRef::Rows {
                    r0: part(r0, a0, FROM.0),
                    r1: part(r1, a1, FROM.0),
                },
                SheetRef::Current,
            ))
        };

        assert_eq!(
            rows(5, false, 6, false),
            [(7, 10, true, false), (MAX_ROWS as i64 - 1, 11, true, false)]
        );

        assert_eq!(
            run(
                CRef::Rows {
                    r0: part(5, true, FROM.0),
                    r1: part(6, false, FROM.0),
                },
                SheetRef::Current
            ),
            Some(CRef::Rows {
                r0: part(5, true, TO.0),
                r1: part(6, false, TO.0),
            })
        );
    }
}
