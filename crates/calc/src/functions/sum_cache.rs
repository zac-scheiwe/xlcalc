use crate::eval::EvalCtx;
use std::collections::HashMap;
use std::sync::Mutex;
use xlcalc_core::address::{Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::Value;
use xlcalc_model::workbook::Entry;

const MIN_ROWS: u32 = 512;

const STEP: u32 = 256;

const LIMIT: usize = 64;

#[derive(Clone, Copy)]
pub struct State {
    acc: f64,
    last: (f64, f64),

    min: f64,
    max: f64,

    nums: u32,
    nonblank: u32,

    err: bool,
}

const START: State = State {
    acc: 0.0,
    last: (0.0, 0.0),
    min: 0.0,
    max: 0.0,
    nums: 0,
    nonblank: 0,
    err: false,
};

impl State {
    fn take(&mut self, v: &Value) {
        if !v.is_blank() {
            self.nonblank += 1;
        }
        match v {
            Value::Number(x) => {
                let x = *x;
                self.last = (self.acc, x);
                self.acc = xlcalc_core::x87::add(self.acc, x);
                if self.nums == 0 {
                    (self.min, self.max) = (x, x);
                } else {
                    (self.min, self.max) = (self.min.min(x), self.max.max(x));
                }
                self.nums += 1;
            }
            Value::Error(_) => self.err = true,
            _ => {}
        }
    }

    fn sum(&self) -> f64 {
        xlcalc_core::number::snap_add(self.last.0, self.last.1, self.acc)
    }
}

pub struct Slot {
    stamp: u64,

    cps: Vec<State>,
}

pub type Key = (SheetId, u32, u32);

#[derive(Default)]
pub struct Cache(Mutex<HashMap<Key, Slot>>);

impl Cache {
    pub fn holds(&self, key: &Key) -> bool {
        self.0.lock().unwrap().contains_key(key)
    }
}

fn scan(cells: &xlcalc_model::workbook::CellStore, col: u32, r0: u32, r1: u32, st: &mut State) {
    cells.for_each_in_until(Rect::new(r0, col, r1, col), |_, _, e| {
        if let Entry::Const(v) = e {
            st.take(v);
        }
        true
    });
}

fn column(ctx: &EvalCtx, sheet: SheetId, rect: &Rect) -> Option<State> {
    if rect.c0 != rect.c1 || rect.c0 >= MAX_COLS || rect.r0 > rect.r1 {
        return None;
    }
    let r1 = rect.r1.min(MAX_ROWS - 1);
    let rows = r1 - rect.r0 + 1;
    if rows < MIN_ROWS
        || ctx.wb.calc.options.no_column_cache
        || ctx.xlm_cells.is_some()
        || ctx.wb.model.ext_const_closed(sheet)
    {
        return None;
    }
    let sh = ctx.wb.model.sheet(sheet)?;
    let col = rect.c0;
    if !sh.spills.is_empty()
        && !sh
            .spills
            .intersecting(&Rect::new(rect.r0, col, r1, col))
            .is_empty()
    {
        return None;
    }
    if sh.cells.column_has_formula(col, rect.r0, r1) {
        return None;
    }
    let stamp = sh.cells.column_stamp(col);
    if stamp == 0 {
        return None;
    }
    let key = (sheet, col, rect.r0);
    let full = (rows / STEP) as usize;
    let mut st = START;
    {
        let mut c = ctx.wb.calc.sum_cache.0.lock().ok()?;
        if c.len() >= LIMIT && !c.contains_key(&key) {
            c.clear();
        }
        let slot = c.entry(key).or_insert(Slot {
            stamp,
            cps: Vec::new(),
        });
        if slot.stamp != stamp {
            let first = sh.cells.first_row_written_since(col, slot.stamp);
            slot.stamp = stamp;
            match first {
                Some(m) => {
                    let keep = (u64::from(m).saturating_sub(u64::from(rect.r0)) / u64::from(STEP))
                        as usize;
                    slot.cps.truncate(keep);
                }
                None => slot.cps.clear(),
            }
        }
        if slot.cps.len() < full {
            let mut cur = slot.cps.last().copied().unwrap_or(START);
            for i in slot.cps.len()..full {
                let a = rect.r0 + i as u32 * STEP;
                scan(&sh.cells, col, a, a + STEP - 1, &mut cur);
                slot.cps.push(cur);
            }
        }
        if full > 0 {
            st = slot.cps[full - 1];
        }
    }
    let a = rect.r0 + full as u32 * STEP;
    if a <= r1 {
        scan(&sh.cells, col, a, r1, &mut st);
    }
    Some(st)
}

pub fn sum_column(ctx: &EvalCtx, sheet: SheetId, rect: &Rect) -> Option<f64> {
    column(ctx, sheet, rect).filter(|s| !s.err).map(|s| s.sum())
}

pub fn count_column(ctx: &EvalCtx, sheet: SheetId, rect: &Rect) -> Option<f64> {
    column(ctx, sheet, rect).map(|s| f64::from(s.nums))
}

pub fn counta_column(ctx: &EvalCtx, sheet: SheetId, rect: &Rect) -> Option<f64> {
    column(ctx, sheet, rect).map(|s| f64::from(s.nonblank))
}

pub fn average_column(ctx: &EvalCtx, sheet: SheetId, rect: &Rect) -> Option<(f64, u32)> {
    column(ctx, sheet, rect)
        .filter(|s| !s.err)
        .map(|s| (s.sum(), s.nums))
}

pub fn extreme_column(
    ctx: &EvalCtx,
    sheet: SheetId,
    rect: &Rect,
    is_max: bool,
) -> Option<Option<f64>> {
    column(ctx, sheet, rect)
        .filter(|s| !s.err)
        .map(|s| (s.nums > 0).then_some(if is_max { s.max } else { s.min }))
}
