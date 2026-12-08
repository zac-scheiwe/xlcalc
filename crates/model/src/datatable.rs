use std::sync::OnceLock;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_formula::formula::TABLE_FN;

use crate::workbook::EditError;
use xlcalc_formula::formula::{CRef, Formula, Node, Rc, SheetRef};
use xlcalc_formula::meta::{self, FuncId};

pub const PART_ERROR: &str = "Can't change part of a data table.";

pub const INPUT_ERROR: &str = "Input cell reference is not valid.";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TableInput {
    Cell(CellAddr),

    Deleted,
}

#[derive(Clone, Debug)]
pub struct DataTable {
    pub sheet: SheetId,

    pub rect: Rect,

    pub dirty: bool,
}
impl DataTable {
    pub fn interior(&self) -> Rect {
        Rect::new(
            self.rect.r0 + 1,
            self.rect.c0 + 1,
            self.rect.r1,
            self.rect.c1,
        )
    }

    pub fn contains_interior(&self, a: CellAddr) -> bool {
        a.sheet == self.sheet && self.interior().contains(a.row, a.col)
    }
}
pub fn table_id() -> FuncId {
    static ID: OnceLock<FuncId> = OnceLock::new();
    *ID.get_or_init(|| meta::lookup(TABLE_FN).expect("TABLE registered"))
}

#[inline]
pub fn is_table_formula(f: &Formula) -> bool {
    f.is_table()
}
pub fn rel(target: CellAddr, host: CellAddr) -> Node {
    Node::Ref(
        SheetRef::Current,
        CRef::Cell {
            row: Rc {
                v: target.row as i32 - host.row as i32,
                abs: false,
            },
            col: Rc {
                v: target.col as i32 - host.col as i32,
                abs: false,
            },
        },
    )
}

pub fn arg_cell(node: &Node, host: CellAddr) -> Option<CellAddr> {
    match node.unwrap_ws() {
        Node::Ref(SheetRef::Current, CRef::Cell { row, col }) => Some(CellAddr::new(
            host.sheet,
            row.resolve(host.row, MAX_ROWS, false)?,
            col.resolve(host.col, MAX_COLS, false)?,
        )),
        _ => None,
    }
}

pub type Inputs = [(bool, Option<CellAddr>); 2];
pub fn inputs(model: &crate::workbook::Model, t: &DataTable) -> Option<Inputs> {
    let int = t.interior();
    let host = CellAddr::new(t.sheet, int.r0, int.c0);
    let fid = model.formula_at(host)?;
    let f = model.formula(fid);
    let Node::Func { id, args } = &f.formula.root else {
        return None;
    };
    if *id != table_id() || args.len() < 2 {
        return None;
    }
    let one = |n: &Node| (!matches!(n, Node::Missing), arg_cell(n, host));
    Some([one(&args[0]), one(&args[1])])
}
impl crate::workbook::Model {
    pub fn drop_sheet_data_tables(&mut self, sheet: SheetId) {
        self.data_tables.retain(|t| t.sheet != sheet);
    }
}
impl crate::workbook::Model {
    pub fn copy_sheet_data_tables(&mut self, src: SheetId, new: SheetId) {
        let copies: Vec<DataTable> = self
            .data_tables
            .iter()
            .filter(|t| t.sheet == src)
            .map(|t| DataTable {
                sheet: new,
                ..t.clone()
            })
            .collect();
        self.data_tables.extend(copies);
    }
}
impl crate::workbook::Model {
    pub fn move_data_tables(
        &mut self,
        moving: &[usize],
        doomed: &[usize],
        sheet: SheetId,
        dr: i64,
        dc: i64,
    ) {
        for &i in moving {
            let t = &mut self.data_tables[i];
            t.rect = Rect::new(
                (t.rect.r0 as i64 + dr) as u32,
                (t.rect.c0 as i64 + dc) as u32,
                (t.rect.r1 as i64 + dr) as u32,
                (t.rect.c1 as i64 + dc) as u32,
            );
            t.sheet = sheet;
        }
        let mut i = 0;
        self.data_tables.retain(|_| {
            i += 1;
            !doomed.contains(&(i - 1))
        });
    }
}
impl crate::workbook::Model {
    pub fn data_table_ignores(&mut self, addr: CellAddr) -> bool {
        let Some(i) = self
            .data_tables
            .iter()
            .position(|t| t.contains_interior(addr))
        else {
            return false;
        };
        if self.data_tables[i].interior().cell_count() > 1 {
            return true;
        }
        self.data_tables.remove(i);
        false
    }
}
impl crate::workbook::Model {
    pub fn data_tables_overwritten(&mut self, sheet: SheetId, rect: Rect) -> Result<(), EditError> {
        let mut doomed = Vec::new();
        for (i, t) in self.data_tables.iter().enumerate() {
            let int = t.interior();
            if t.sheet != sheet || !int.intersects(&rect) {
                continue;
            }
            if rect.intersection(&int) == Some(int) {
                doomed.push(i);
            } else {
                return Err(EditError::Compile(PART_ERROR.into()));
            }
        }
        for i in doomed.into_iter().rev() {
            self.data_tables.remove(i);
        }
        Ok(())
    }
}
