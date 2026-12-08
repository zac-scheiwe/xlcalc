use xlcalc_core::address::{Rect, SheetId};

use crate::host::BookMut;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Op {
    NoAutoExpand,

    SeriesAutofill,

    DeferPasteRecalc,

    HoldIter,

    DtBlock,

    ReplaceEntry,

    TextToColumns,

    PasteHeader,

    PivotWrite,

    SubtotalDelete,

    RangeEntry,

    HeaderSession,
}

impl Op {
    pub const fn bit(self) -> u16 {
        1 << self as u16
    }
}

pub struct OpFlags {
    pub on: u16,

    pub paste_block: Option<(SheetId, Rect)>,

    pub hdr_cache: Option<Box<xlcalc_model::workbook::tables::HdrCache>>,
}

impl OpFlags {
    pub const IDLE: OpFlags = OpFlags {
        on: 0,
        paste_block: None,
        hdr_cache: None,
    };
}

impl BookMut<'_> {
    #[inline]
    pub fn op_on(&self, op: Op) -> bool {
        self.calc.op.on & op.bit() != 0
    }

    pub fn with_op<R>(&mut self, op: Op, on: bool, f: impl FnOnce(&mut BookMut<'_>) -> R) -> R {
        struct Restore<'a, 'b> {
            wb: &'a mut BookMut<'b>,
            saved_on: u16,
            saved_block: Option<(SheetId, Rect)>,
        }
        impl Drop for Restore<'_, '_> {
            fn drop(&mut self) {
                self.wb.calc.op.on = self.saved_on;
                self.wb.calc.op.paste_block = self.saved_block;
            }
        }
        let scope = Restore {
            saved_on: self.calc.op.on,
            saved_block: self.calc.op.paste_block,
            wb: self,
        };
        if on {
            scope.wb.calc.op.on |= op.bit();
        } else {
            scope.wb.calc.op.on &= !op.bit();
        }
        f(scope.wb)
    }
}
