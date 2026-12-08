use std::borrow::Cow;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_model::drawing::*;
use xlcalc_model::evaluated::Evaluated;

impl crate::host::BookRef<'_> {
    pub fn resolve_part<'a>(&self, p: &'a Part) -> Cow<'a, Part> {
        let Part::Name(n) = p else {
            return Cow::Borrowed(p);
        };
        let item = |v: &Value| match v {
            Value::Number(x) => x.to_string(),
            Value::Text(t) => quoted_item(t),
            Value::Bool(b) => quoted_item(if *b { "TRUE" } else { "FALSE" }),
            _ => "0".to_string(),
        };
        Cow::Owned(match self.read_name_link(n) {
            NameRead::Refs(v) => Part::Refs(v),
            NameRead::Value(Value::Error(_)) | NameRead::Undefined => Part::Dead,
            NameRead::Value(Value::Array(a)) => {
                let items: Vec<String> = a.data.iter().map(item).collect();
                Part::Text(format!("{{{}}}", items.join(",")))
            }
            NameRead::Value(v) => Part::Text(format!("{{{}}}", item(&v))),
        })
    }
}
impl crate::host::BookRef<'_> {
    pub fn read_name_link(&self, n: &NameLink) -> NameRead {
        if self.model.names().get(&n.name, n.scope).is_none() {
            return NameRead::Undefined;
        }
        let host = n.scope.or_else(|| {
            let shadowed = |s: SheetId| self.model.names().get(&n.name, Some(s)).is_some();
            self.model.sheets().map(|s| s.id).find(|&s| !shadowed(s))
        });
        let Some(host) = host else {
            return NameRead::Undefined;
        };
        match self.evaluate_text(&n.name, CellAddr::new(host, 0, 0)) {
            Evaluated::Ref(a) => NameRead::Refs(a.iter().map(|a| (a.sheet, a.rect)).collect()),
            Evaluated::Value(v) => NameRead::Value(v),
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn shape_cells(&self, sheet: SheetId, pos: &Pos) -> ((u32, u32), (u32, u32)) {
        let (x, y, w, h) = self.model.shape_rect_emu(sheet, pos);
        let a = match pos {
            Pos::Both { from, .. } | Pos::One { from, .. } => *from,
            Pos::Abs { .. } => self.model.xy_anchor(sheet, x, y),
        };
        let (b_row, b_col) = match pos {
            Pos::Both { to, .. } => (to.row, to.col),
            _ => {
                let b = self.model.xy_anchor(sheet, x + w, y + h);
                let (bx, by) = self.model.anchor_xy(sheet, &b);
                let c = self.model.xy_anchor(sheet, bx, by);
                (c.row, c.col)
            }
        };
        ((a.row, a.col), (b_row, b_col))
    }
}
impl crate::host::BookRef<'_> {
    pub fn cell_corner_emu(&self, sheet: SheetId, row: u32, col: u32) -> (i64, i64) {
        (
            self.model.col_left_emu(sheet, col),
            self.model.row_top_emu(sheet, row),
        )
    }
}
