use crate::workbook::tables::{Table, TableKey};
use crate::workbook::{EditError, Model};
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_formula::formula::{CRef, Node, Rc, SheetRef};
use xlcalc_formula::tspec::Spec;

fn rc(v: i64, abs: bool) -> Rc {
    Rc { v: v as i32, abs }
}
impl Table {
    pub fn plain_ref(&self, spec: &Spec, host: CellAddr) -> Node {
        let cols = match &spec.cols {
            Some((a, b)) => match (self.column_index(a), self.column_index(b)) {
                (Some(a), Some(b)) => Some((a, b)),
                _ => return Node::DeadRef(SheetRef::Current),
            },
            None => None,
        };
        let (d0, d1) = self.data_rows();
        let (rect, relative) = match self.resolve(spec.items, cols, host.row) {
            Some(Ok(r)) => (r, spec.items.this_row),
            Some(Err(())) => (Rect::new(d0, self.rect.c0, d1, self.rect.c1), true),
            None => (self.rect, false),
        };
        let h = host.row as i64;
        let (r0, r1) = if relative {
            (rc(rect.r0 as i64 - h, false), rc(rect.r1 as i64 - h, false))
        } else {
            (rc(rect.r0 as i64, true), rc(rect.r1 as i64, true))
        };
        let (c0, c1) = (rc(rect.c0 as i64, true), rc(rect.c1 as i64, true));
        let cref = if rect.is_cell() {
            CRef::Cell { row: r0, col: c0 }
        } else {
            CRef::Area { r0, c0, r1, c1 }
        };
        Node::Ref(SheetRef::Sheet(self.sheet), cref)
    }
}
impl Model {
    pub fn table_position(&self, key: TableKey<'_>) -> Result<usize, EditError> {
        self.table(key)
            .map(|t| t.id)
            .and_then(|id| self.tables.iter().position(|t| t.id == id))
            .ok_or_else(|| {
                EditError::Compile(match key {
                    TableKey::Name(name) => format!("no such table '{name}'"),
                    TableKey::Id(_) => "no such table".into(),
                })
            })
    }
}
