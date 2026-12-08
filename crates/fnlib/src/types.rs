use std::sync::Arc;

use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::{Value, XlError};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Area {
    pub sheet: SheetId,
    pub rect: Rect,
}

impl Area {
    pub fn cell(sheet: SheetId, row: u32, col: u32) -> Area {
        Area {
            sheet,
            rect: Rect::cell(row, col),
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum Reference {
    Area(Area),
    Multi(Arc<[Area]>),

    Span(Arc<[Area]>),

    Grid(Arc<RefGrid>),
}

#[derive(Debug, PartialEq)]
pub struct RefGrid {
    pub rows: u32,
    pub cols: u32,
    pub items: Vec<Result<Area, XlError>>,

    pub areas: Arc<[Area]>,

    pub by_index: bool,
}

impl RefGrid {
    pub fn new(rows: u32, cols: u32, items: Vec<Result<Area, XlError>>) -> RefGrid {
        let areas = items
            .iter()
            .filter_map(|a| a.ok())
            .map(|a| Area::cell(a.sheet, a.rect.r0, a.rect.c0))
            .collect::<Vec<_>>()
            .into();
        RefGrid {
            rows,
            cols,
            items,
            areas,
            by_index: false,
        }
    }

    pub fn value_array(&self) -> Arc<xlcalc_core::Array> {
        Arc::new(xlcalc_core::Array::new(
            self.rows,
            self.cols,
            self.items
                .iter()
                .map(|i| Value::Error(i.err().unwrap_or(XlError::VALUE)))
                .collect(),
        ))
    }

    pub fn first_error(&self) -> Option<XlError> {
        self.items.iter().find_map(|i| i.err())
    }

    pub fn all_errors(&self) -> bool {
        self.items.iter().all(|i| i.is_err())
    }

    pub fn broadcast_get(&self, r: u32, c: u32) -> Operand {
        let rr = if self.rows == 1 { 0 } else { r };
        let cc = if self.cols == 1 { 0 } else { c };
        if rr >= self.rows || cc >= self.cols {
            return Operand::err(XlError::NA);
        }
        match self.items[(rr * self.cols + cc) as usize] {
            Ok(a) => Operand::Ref(Reference::Area(a)),
            Err(e) => Operand::err(e),
        }
    }
}

impl Reference {
    pub fn areas(&self) -> &[Area] {
        match self {
            Reference::Area(a) => std::slice::from_ref(a),
            Reference::Multi(v) | Reference::Span(v) => v,
            Reference::Grid(g) => &g.areas,
        }
    }

    pub fn single(&self) -> Option<&Area> {
        match self {
            Reference::Area(a) => Some(a),
            Reference::Multi(v) | Reference::Span(v) if v.len() == 1 => Some(&v[0]),
            Reference::Multi(_) | Reference::Span(_) | Reference::Grid(_) => None,
        }
    }

    pub fn is_span(&self) -> bool {
        matches!(self, Reference::Span(_))
    }

    pub fn from_areas(mut areas: Vec<Area>) -> Reference {
        if areas.len() == 1 {
            Reference::Area(areas.pop().unwrap())
        } else {
            Reference::Multi(areas.into())
        }
    }
}

#[derive(Clone, Debug)]
pub enum Operand {
    Val(Value),
    Ref(Reference),

    Missing,
}

impl Operand {
    pub fn err(e: XlError) -> Operand {
        Operand::Val(Value::Error(e))
    }

    pub fn is_missing(&self) -> bool {
        matches!(self, Operand::Missing)
    }
}

impl From<Value> for Operand {
    fn from(v: Value) -> Self {
        Operand::Val(v)
    }
}
