use super::crit::{Criterion, Flavor};
use super::index;
use crate::eval::EvalCtx;
use std::sync::Arc;
use xlcalc_core::address::{Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::{Value, XlError};
use xlcalc_fnlib::types::{Area, Operand};

type R<T> = Result<T, XlError>;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Agg {
    Count,
    Sum,
    Average,
    Max,
    Min,
}

pub struct Window {
    pub clip: Option<Rect>,
    data: Arc<Vec<Value>>,
}

pub const SKIP_MIN: u32 = 64;

impl Window {
    fn empty() -> Window {
        Window {
            clip: None,
            data: Arc::new(Vec::new()),
        }
    }

    fn probe_interrupt(
        ctx: &mut EvalCtx,
        sheet: SheetId,
        abs: &Rect,
        dr: u32,
        dc: u32,
        keep: &impl Fn(u32, u32) -> bool,
    ) -> bool {
        let wb = ctx.wb;
        let Some(sh) = wb.model.sheet(sheet) else {
            return false;
        };
        if !ctx.walk
            || wb.calc.options.no_walk_skip
            || ctx.defers_cycles()
            || ctx.interrupt.is_some()
            || abs.c0 != abs.c1
            || abs.rows() < SKIP_MIN
            || ctx.xlm_cells.is_some()
            || !(sh.spills.is_empty() || sh.spills.intersecting(abs).is_empty())
            || !sh.cells.column_has_formula(abs.c0, abs.r0, abs.r1)
        {
            return false;
        }
        let Some(row) = crate::walk::first_not_clean(wb, sheet, abs.c0, abs.r0, abs.r1, ctx.own)
        else {
            return false;
        };
        let up = row - abs.r0;
        let sub = Rect { r0: row, ..*abs };
        ctx.visit_area_where(
            &Area { sheet, rect: sub },
            |r, c| keep(r + up + dr, c + dc),
            |_, _, _| true,
        );
        let hit = ctx.interrupt.is_some();
        if hit {
            ctx.tally
                .crit_skip_hits
                .set(ctx.tally.crit_skip_hits.get() + 1);
        }
        hit
    }

    fn const_column_window(
        ctx: &EvalCtx,
        sheet: SheetId,
        abs: &Rect,
    ) -> Option<(u64, Arc<Vec<Value>>)> {
        let wb = ctx.wb;
        let sh = wb.model.sheet(sheet)?;
        if !ctx.walk
            || wb.calc.options.no_walk_skip
            || abs.c0 != abs.c1
            || abs.rows() < SKIP_MIN
            || ctx.xlm_cells.is_some()
            || sh.cells.column_has_formula(abs.c0, abs.r0, abs.r1)
            || !(sh.spills.is_empty() || sh.spills.intersecting(abs).is_empty())
        {
            return None;
        }
        let stamp = sh.cells.column_stamp(abs.c0);
        if stamp == 0 {
            return None;
        }
        let hit = wb.calc.state.window_memo.lock().ok().and_then(|m| {
            m.iter()
                .find(|(k, st, _)| k == &(sheet, *abs) && *st == stamp)
                .map(|(_, _, d)| d.clone())
        });
        hit.map(|d| (stamp, d))
            .or(Some((stamp, Arc::new(Vec::new()))))
    }
}

impl Window {
    pub fn new(
        ctx: &mut EvalCtx,
        sheet: SheetId,
        r0: u32,
        c0: u32,
        rows: u32,
        cols: u32,
    ) -> R<Window> {
        Window::new_where(ctx, sheet, r0, c0, rows, cols, |_, _| true)
    }

    pub fn new_where(
        ctx: &mut EvalCtx,
        sheet: SheetId,
        r0: u32,
        c0: u32,
        rows: u32,
        cols: u32,
        keep: impl Fn(u32, u32) -> bool,
    ) -> R<Window> {
        let wb = ctx.wb;
        let Some(sh) = wb.model.sheet(sheet) else {
            return Err(XlError::REF);
        };
        let r1 = (r0 as u64 + rows as u64 - 1).min(MAX_ROWS as u64 - 1) as u32;
        let c1 = (c0 as u64 + cols as u64 - 1).min(MAX_COLS as u64 - 1) as u32;
        let Some(abs) = sh.bounded(&Rect { r0, c0, r1, c1 }) else {
            return Ok(Window::empty());
        };
        let w = abs.cols() as usize;
        let (dr, dc) = (abs.r0 - r0, abs.c0 - c0);
        if ctx.interrupt.is_some() || Window::probe_interrupt(ctx, sheet, &abs, dr, dc, &keep) {
            return Ok(Window::empty());
        }
        let memo = Window::const_column_window(ctx, sheet, &abs);
        let clip = Rect {
            r0: abs.r0 - r0,
            c0: abs.c0 - c0,
            r1: abs.r1 - r0,
            c1: abs.c1 - c0,
        };

        let full = memo.is_some() && (0..abs.rows()).all(|r| keep(r + dr, dc));
        if let Some((_, d)) = &memo {
            if full && !d.is_empty() {
                return Ok(Window {
                    clip: Some(clip),
                    data: d.clone(),
                });
            }
        }
        let mut data = vec![Value::Blank; abs.rows() as usize * w];
        ctx.visit_area_where(
            &Area { sheet, rect: abs },
            |r, c| keep(r + dr, c + dc),
            |r, c, v| {
                data[r as usize * w + c as usize] = v.clone();
                true
            },
        );
        let data = Arc::new(data);
        if let Some((stamp, _)) = memo {
            if full {
                if let Ok(mut m) = ctx.wb.calc.state.window_memo.lock() {
                    if m.len() >= 4 {
                        m.clear();
                    }
                    m.push(((sheet, abs), stamp, data.clone()));
                }
            }
        }
        Ok(Window {
            clip: Some(clip),
            data,
        })
    }

    pub fn of_area(ctx: &mut EvalCtx, a: &Area) -> R<Window> {
        Window::new(
            ctx,
            a.sheet,
            a.rect.r0,
            a.rect.c0,
            a.rect.rows(),
            a.rect.cols(),
        )
    }

    #[inline]
    pub fn get(&self, r: u32, c: u32) -> Option<&Value> {
        let k = self.clip?;
        if r < k.r0 || r > k.r1 || c < k.c0 || c > k.c1 {
            return None;
        }
        Some(&self.data[(r - k.r0) as usize * k.cols() as usize + (c - k.c0) as usize])
    }
}

static BLANK: Value = Value::Blank;

pub const PAR_MIN_ROWS: u32 = 16384;

pub const PAR_CHUNK: u32 = 8192;

fn par_chunks<T: Send>(
    ctx: &EvalCtx,
    lo: u32,
    hi: u32,
    f: impl Fn(&EvalCtx, u32, u32) -> T + Sync,
) -> Option<Vec<T>> {
    use rayon::prelude::*;
    let rows = hi - lo + 1;
    if rows < PAR_MIN_ROWS || ctx.walk || ctx.wb.model.settings.threads == 1 {
        return None;
    }
    let chunks = rows.div_ceil(PAR_CHUNK);
    let seed = ctx.seed();
    let parts: Vec<(T, crate::calc_state::CalcStats)> = (0..chunks)
        .into_par_iter()
        .map(|k| {
            let c0 = lo + k * PAR_CHUNK;
            let c1 = hi.min(c0 + (PAR_CHUNK - 1));
            let c = seed.ctx();
            let r = f(&c, c0, c1);
            (r, c.tally.take())
        })
        .collect();
    Some(
        parts
            .into_iter()
            .map(|(r, st)| {
                ctx.tally.add(&st);
                r
            })
            .collect(),
    )
}

struct ColReader<'a> {
    cells: &'a xlcalc_model::workbook::CellStore,
    wb: crate::host::BookRef<'a>,

    own: Option<xlcalc_model::workbook::FormulaId>,

    walk: bool,

    bad: &'a std::cell::Cell<bool>,
    col: u32,
    bi: u32,
    block: Option<&'a [Option<xlcalc_model::workbook::Entry>]>,
}

impl<'a> ColReader<'a> {
    fn new(
        ctx: &EvalCtx<'a>,
        cells: &'a xlcalc_model::workbook::CellStore,
        col: u32,
        bad: &'a std::cell::Cell<bool>,
    ) -> Self {
        ColReader {
            cells,
            wb: ctx.wb,
            own: ctx.own,
            walk: ctx.walk,
            bad,
            col,
            bi: u32::MAX,
            block: None,
        }
    }

    #[inline]
    fn get(&mut self, row: u32) -> &'a Value {
        let bi = row >> xlcalc_model::workbook::BLOCK_BITS;
        if bi != self.bi {
            self.bi = bi;
            self.block = self.cells.column_block(self.col, bi);
        }
        match self.block.and_then(|b| b[(row & 255) as usize].as_ref()) {
            Some(xlcalc_model::workbook::Entry::Const(v)) => v,
            Some(xlcalc_model::workbook::Entry::Formula(fid)) => {
                match plain_formula(self.wb, self.own, self.walk, *fid) {
                    Some(v) => v,
                    None => {
                        self.bad.set(true);
                        &BLANK
                    }
                }
            }
            None => &BLANK,
        }
    }
}

pub fn plain_formula(
    wb: crate::host::BookRef<'_>,
    own: Option<xlcalc_model::workbook::FormulaId>,
    walk: bool,
    fid: xlcalc_model::workbook::FormulaId,
) -> Option<&Value> {
    let f = wb.model.formula(fid);
    let h = wb.model.hot(fid);

    let calculated = if walk {
        crate::walk::read_target(wb, crate::walk::Node::head(fid)).is_none()
    } else {
        !h.dirty
    };
    let plain = own != Some(fid)
        && calculated
        && !h.spill_src
        && f.spill.is_none()
        && f.array.is_none()
        && !matches!(f.value, Value::Array(_));
    plain.then_some(&f.value)
}

fn const_column<'a>(
    ctx: &EvalCtx<'a>,
    sheet: SheetId,
    r0: u32,
    c0: u32,
    rows: u32,
    bad: &'a std::cell::Cell<bool>,
) -> Option<ColReader<'a>> {
    if ctx.xlm_cells.is_some() || ctx.wb.model.ext_const_closed(sheet) {
        return None;
    }
    let sh = ctx.wb.model.sheet(sheet)?;
    let r1 = (r0 as u64 + rows as u64 - 1).min(MAX_ROWS as u64 - 1) as u32;
    if c0 >= MAX_COLS
        || r0 > r1
        || !sh
            .spills
            .intersecting(&Rect::new(r0, c0, r1, c0))
            .is_empty()
        || (ctx.wb.calc.options.no_fused_formulas && sh.cells.column_has_formula(c0, r0, r1))
    {
        return None;
    }

    if sh.cells.column_has_formula(c0, r0, r1) {
        if !super::super::lookup_index::formulas_clean(ctx, sheet, sh, &Rect::new(r0, c0, r1, c0)) {
            return None;
        }

        let n = (r1 - r0 + 1) as u64;
        ctx.tally
            .crit_formula_cells
            .set(ctx.tally.crit_formula_cells.get() + n);
        if ctx.walk {
            ctx.tally
                .crit_walk_formula_cells
                .set(ctx.tally.crit_walk_formula_cells.get() + n);
        }
    }
    Some(ColReader::new(ctx, &sh.cells, c0, bad))
}

fn fused(
    ctx: &EvalCtx,
    tests: &[(Area, &Criterion)],
    values: Option<Area>,
    rows: u32,
    agg: Agg,
) -> Option<Value> {
    let bad = std::cell::Cell::new(false);
    let v = fused_pass(ctx, tests, values, rows, agg, &bad);
    if bad.get() {
        return None;
    }
    v
}

fn fused_pass<'a>(
    ctx: &EvalCtx<'a>,
    tests: &[(Area, &Criterion)],
    values: Option<Area>,
    rows: u32,
    agg: Agg,
    bad: &'a std::cell::Cell<bool>,
) -> Option<Value> {
    if ctx.interrupted() {
        return None;
    }
    let mut readers = Vec::with_capacity(tests.len());
    for (a, _) in tests {
        readers.push(const_column(ctx, a.sheet, a.rect.r0, a.rect.c0, rows, bad)?);
    }

    let holds = |readers: &mut [ColReader], r: u32| {
        tests
            .iter()
            .zip(readers.iter_mut())
            .all(|((a, cr), rd)| cr.matches(ctx, rd.get(a.rect.r0 + r)))
    };

    let holds_rest = |readers: &mut [ColReader], covered: &[bool], r: u32| {
        tests
            .iter()
            .zip(readers.iter_mut())
            .zip(covered)
            .all(|(((a, cr), rd), done)| *done || cr.matches(ctx, rd.get(a.rect.r0 + r)))
    };
    let sel = candidates(ctx, tests, rows);
    let Some(va) = values else {
        if let Some((bits, covered)) = &sel {
            let mut n: u64 = 0;
            for_each_bit(bits, |o| {
                if holds_rest(&mut readers, covered, o) {
                    n += 1;
                }
                true
            });
            return Some(Value::Number(n as f64));
        }

        let mut clips: Option<(u32, u32)> = None;
        for (a, _) in tests {
            let sh = ctx.wb.model.sheet(a.sheet)?;
            let r1 = (a.rect.r0 as u64 + rows as u64 - 1).min(MAX_ROWS as u64 - 1) as u32;
            let rect = Rect::new(a.rect.r0, a.rect.c0, r1, a.rect.c0);
            if let Some(b) = sh.bounded(&rect) {
                let (lo, hi) = (b.r0 - a.rect.r0, b.r1 - a.rect.r0);
                clips = Some(clips.map_or((lo, hi), |(l, h)| (l.min(lo), h.max(hi))));
            }
        }
        let all_blank = tests.iter().all(|(_, cr)| cr.matches(ctx, &BLANK));
        let mut n: u64 = 0;
        match clips {
            Some((lo, hi)) => {
                let parts = par_chunks(ctx, lo, hi, |c, lo, hi| {
                    let b = std::cell::Cell::new(false);
                    let Some(mut rds) = chunk_readers(c, tests, &b) else {
                        return (0u64, true);
                    };
                    let mut n = 0u64;
                    for r in lo..=hi {
                        if tests
                            .iter()
                            .zip(rds.iter_mut())
                            .all(|((a, cr), rd)| cr.matches(c, rd.get(a.rect.r0 + r)))
                        {
                            n += 1;
                        }
                    }
                    (n, b.get())
                });
                if let Some(parts) = parts {
                    for (k, b) in parts {
                        n += k;
                        if b {
                            bad.set(true);
                        }
                    }
                } else {
                    for r in lo..=hi {
                        if holds(&mut readers, r) {
                            n += 1;
                        }
                    }
                }
                if all_blank {
                    n += rows as u64 - (hi - lo + 1) as u64;
                }
            }
            None if all_blank => n = rows as u64,
            None => {}
        }
        return Some(Value::Number(n as f64));
    };
    let mut vr = const_column(ctx, va.sheet, va.rect.r0, va.rect.c0, rows, bad)?;
    let sh = ctx.wb.model.sheet(va.sheet)?;
    let r1 = (va.rect.r0 as u64 + rows as u64 - 1).min(MAX_ROWS as u64 - 1) as u32;
    let used = sh.bounded(&Rect::new(va.rect.r0, va.rect.c0, r1, va.rect.c0));
    let mut sum = 0.0f64;
    let mut count = 0u64;
    let mut best: Option<f64> = None;
    let mut early = None;
    if let Some((bits, covered)) = &sel {
        for_each_bit(bits, |o| {
            let x = match vr.get(va.rect.r0 + o) {
                Value::Number(x) => *x,
                Value::Error(e) => {
                    if holds_rest(&mut readers, covered, o) {
                        early = Some(*e);
                        return false;
                    }
                    return true;
                }
                _ => return true,
            };
            if !holds_rest(&mut readers, covered, o) {
                return true;
            }
            match agg {
                Agg::Sum | Agg::Average => {
                    sum = xlcalc_core::x87::add(sum, x);
                    count += 1;
                }
                Agg::Max => best = Some(best.map_or(x, |m| if x > m { x } else { m })),
                Agg::Min => best = Some(best.map_or(x, |m| if x < m { x } else { m })),
                Agg::Count => count += 1,
            }
            true
        });
        if let Some(e) = early {
            return Some(Value::Error(e));
        }
    } else if let Some(u) = used {
        let parts = par_chunks(ctx, u.r0, u.r1, |c, lo, hi| {
            let b = std::cell::Cell::new(false);
            let mut part = Chunk {
                vals: Vec::new(),
                err: None,
                bad: false,
            };
            let Some(mut rds) = chunk_readers(c, tests, &b) else {
                part.bad = true;
                return part;
            };
            let Some(sh) = c.wb.model.sheet(va.sheet) else {
                part.bad = true;
                return part;
            };
            let mut vr = ColReader::new(c, &sh.cells, va.rect.c0, &b);
            for row in lo..=hi {
                let x = match vr.get(row) {
                    Value::Number(x) => *x,
                    Value::Error(e) => {
                        if tests.iter().zip(rds.iter_mut()).all(|((a, cr), rd)| {
                            cr.matches(c, rd.get(a.rect.r0 + row - va.rect.r0))
                        }) {
                            part.err = Some(*e);
                            break;
                        }
                        continue;
                    }
                    _ => continue,
                };
                if tests
                    .iter()
                    .zip(rds.iter_mut())
                    .all(|((a, cr), rd)| cr.matches(c, rd.get(a.rect.r0 + row - va.rect.r0)))
                {
                    part.vals.push(x);
                }
            }
            part.bad = b.get();
            part
        });
        if let Some(parts) = parts {
            for part in parts {
                if part.bad {
                    bad.set(true);
                }
                if let Some(e) = part.err {
                    return Some(Value::Error(e));
                }
                for x in part.vals {
                    match agg {
                        Agg::Sum | Agg::Average => {
                            sum = xlcalc_core::x87::add(sum, x);
                            count += 1;
                        }
                        Agg::Max => best = Some(best.map_or(x, |m| if x > m { x } else { m })),
                        Agg::Min => best = Some(best.map_or(x, |m| if x < m { x } else { m })),
                        Agg::Count => count += 1,
                    }
                }
            }
            return Some(match agg {
                Agg::Sum => Value::num(sum),
                Agg::Average if count == 0 => Value::Error(XlError::DIV0),
                Agg::Average => Value::num(sum / count as f64),
                Agg::Max | Agg::Min => Value::num(best.unwrap_or(0.0)),
                Agg::Count => Value::Number(count as f64),
            });
        }
        for row in u.r0..=u.r1 {
            let x = match vr.get(row) {
                Value::Number(x) => *x,
                Value::Error(e) => {
                    if holds(&mut readers, row - va.rect.r0) {
                        return Some(Value::Error(*e));
                    }
                    continue;
                }
                _ => continue,
            };
            if !holds(&mut readers, row - va.rect.r0) {
                continue;
            }
            match agg {
                Agg::Sum | Agg::Average => {
                    sum = xlcalc_core::x87::add(sum, x);
                    count += 1;
                }
                Agg::Max => best = Some(best.map_or(x, |m| if x > m { x } else { m })),
                Agg::Min => best = Some(best.map_or(x, |m| if x < m { x } else { m })),
                Agg::Count => count += 1,
            }
        }
    }
    Some(match agg {
        Agg::Sum => Value::num(sum),
        Agg::Average if count == 0 => Value::Error(XlError::DIV0),
        Agg::Average => Value::num(sum / count as f64),
        Agg::Max | Agg::Min => Value::num(best.unwrap_or(0.0)),
        Agg::Count => Value::Number(count as f64),
    })
}

struct Chunk {
    vals: Vec<f64>,

    err: Option<XlError>,

    bad: bool,
}

fn chunk_readers<'c>(
    c: &EvalCtx<'c>,
    tests: &[(Area, &Criterion)],
    bad: &'c std::cell::Cell<bool>,
) -> Option<Vec<ColReader<'c>>> {
    tests
        .iter()
        .map(|(a, _)| {
            Some(ColReader::new(
                c,
                &c.wb.model.sheet(a.sheet)?.cells,
                a.rect.c0,
                bad,
            ))
        })
        .collect()
}

fn for_each_bit(bits: &[u64], mut f: impl FnMut(u32) -> bool) {
    for (i, &w) in bits.iter().enumerate() {
        let mut w = w;
        while w != 0 {
            let o = (i as u32) << 6 | w.trailing_zeros();
            w &= w - 1;
            if !f(o) {
                return;
            }
        }
    }
}

fn candidates(
    ctx: &EvalCtx,
    tests: &[(Area, &Criterion)],
    rows: u32,
) -> Option<(Vec<u64>, Vec<bool>)> {
    if rows < index::MIN_ROWS {
        return None;
    }
    let mut acc: Option<Vec<u64>> = None;
    let mut covered = vec![false; tests.len()];
    for (i, (a, cr)) in tests.iter().enumerate() {
        let num = cr.num_target();
        let text = cr.text_query();
        if num.is_none() && text.is_none() {
            continue;
        }
        if a.rect.r0 as u64 + rows as u64 > MAX_ROWS as u64 {
            continue;
        }
        let Some(sh) = ctx.wb.model.sheet(a.sheet) else {
            continue;
        };
        let Some(ix) = index::get(&sh.cells, ctx.wb, &ctx.tally, a.rect.c0, a.rect.r0, rows) else {
            continue;
        };
        let bits = match (num, &text) {
            (Some((op, x)), _) => match ix.select(op, x) {
                Some(b) => b,
                None => continue,
            },
            (None, Some((op, q))) => {
                ctx.tally.text_selects.set(ctx.tally.text_selects.get() + 1);
                ix.select_text(*op, q)
            }
            (None, None) => continue,
        };
        covered[i] = true;
        acc = Some(match acc {
            None => bits,
            Some(mut prev) => {
                prev.iter_mut().zip(&bits).for_each(|(p, b)| *p &= b);
                prev
            }
        });
    }
    acc.map(|b| (b, covered))
}

pub fn area_of(op: &Operand) -> R<Area> {
    match op {
        Operand::Ref(r) => r.single().copied().ok_or(XlError::VALUE),
        Operand::Val(Value::Error(e)) => Err(*e),
        _ => Err(XlError::VALUE),
    }
}

pub fn crit_value(op: &Operand) -> Value {
    match op {
        Operand::Val(v) => v.clone(),
        _ => Value::Blank,
    }
}

fn dims(a: &Area) -> (u32, u32) {
    (a.rect.rows(), a.rect.cols())
}

fn evaluate(
    ctx: &mut EvalCtx,
    tests: &[(Window, Arc<Criterion>)],
    values: Option<&Window>,
    rows: u32,
    cols: u32,
    agg: Agg,
) -> Value {
    if ctx.interrupted() {
        return Value::Error(XlError::CALC);
    }
    let blank = Value::Blank;
    let ctx: &EvalCtx = ctx;
    let all_match = |r: u32, c: u32| {
        tests
            .iter()
            .all(|(w, cr)| cr.matches(ctx, w.get(r, c).unwrap_or(&blank)))
    };
    let Some(vw) = values else {
        let all_blank = tests.iter().all(|(_, cr)| cr.matches(ctx, &blank));
        let total = rows as u64 * cols as u64;
        let bbox = tests
            .iter()
            .filter_map(|(w, _)| w.clip)
            .reduce(|a, b| a.union_bounds(&b));
        let mut n: u64 = 0;
        match bbox {
            Some(b) => {
                for r in b.r0..=b.r1 {
                    for c in b.c0..=b.c1 {
                        if all_match(r, c) {
                            n += 1;
                        }
                    }
                }
                if all_blank {
                    n += total - b.cell_count();
                }
            }
            None if all_blank => n = total,
            None => {}
        }
        return Value::Number(n as f64);
    };
    let mut sum = 0.0f64;
    let mut count = 0u64;
    let mut best: Option<f64> = None;
    if let Some(k) = vw.clip {
        for r in k.r0..=k.r1 {
            for c in k.c0..=k.c1 {
                let x = match vw.get(r, c) {
                    Some(Value::Number(x)) => *x,
                    Some(Value::Error(e)) => {
                        if all_match(r, c) {
                            return Value::Error(*e);
                        }
                        continue;
                    }
                    _ => continue,
                };
                if !all_match(r, c) {
                    continue;
                }
                match agg {
                    Agg::Sum | Agg::Average => {
                        sum = xlcalc_core::x87::add(sum, x);
                        count += 1;
                    }
                    Agg::Max => best = Some(best.map_or(x, |m| if x > m { x } else { m })),
                    Agg::Min => best = Some(best.map_or(x, |m| if x < m { x } else { m })),
                    Agg::Count => count += 1,
                }
            }
        }
    }
    match agg {
        Agg::Sum => Value::num(sum),
        Agg::Average if count == 0 => Value::Error(XlError::DIV0),
        Agg::Average => Value::num(sum / count as f64),
        Agg::Max | Agg::Min => Value::num(best.unwrap_or(0.0)),
        Agg::Count => Value::Number(count as f64),
    }
}

fn lazy_window(
    ctx: &mut EvalCtx,
    sheet: SheetId,
    (r0, c0): (u32, u32),
    (rows, cols): (u32, u32),
    tests: &[(Window, Arc<Criterion>)],
) -> R<Window> {
    let wb = ctx.wb;
    let Some(sh) = wb.model.sheet(sheet) else {
        return Err(XlError::REF);
    };
    let r1 = (r0 as u64 + rows as u64 - 1).min(MAX_ROWS as u64 - 1) as u32;
    let c1 = (c0 as u64 + cols as u64 - 1).min(MAX_COLS as u64 - 1) as u32;
    let abs = match sh.bounded(&Rect { r0, c0, r1, c1 }) {
        Some(a) if !tests.is_empty() => a,
        _ => return Window::new(ctx, sheet, r0, c0, rows, cols),
    };
    let (dr, dc, w) = (abs.r0 - r0, abs.c0 - c0, abs.cols());
    let blank = Value::Blank;
    if ctx.interrupt.is_some() {
        return Ok(Window::empty());
    }

    if ctx.walk
        && !wb.calc.options.no_walk_skip
        && !ctx.defers_cycles()
        && w == 1
        && abs.rows() >= SKIP_MIN
        && ctx.xlm_cells.is_none()
        && (sh.spills.is_empty() || sh.spills.intersecting(&abs).is_empty())
        && sh.cells.column_has_formula(abs.c0, abs.r0, abs.r1)
    {
        if let Some(first) =
            crate::walk::first_not_clean(wb, sheet, abs.c0, abs.r0, abs.r1, ctx.own)
        {
            const CHUNK: u32 = 256;
            let mut row = first;
            while row <= abs.r1 {
                let end = abs.r1.min(row.saturating_add(CHUNK - 1));
                let mask: Vec<bool> = {
                    let ctx: &EvalCtx = ctx;
                    (row..=end)
                        .map(|r| {
                            tests.iter().all(|(t, cr)| {
                                cr.matches(ctx, t.get(r - r0, abs.c0 - c0).unwrap_or(&blank))
                            })
                        })
                        .collect()
                };
                ctx.visit_area_where(
                    &Area {
                        sheet,
                        rect: Rect {
                            r0: row,
                            r1: end,
                            ..abs
                        },
                    },
                    |r, _| mask[r as usize],
                    |_, _, _| true,
                );
                if ctx.interrupt.is_some() {
                    ctx.tally
                        .crit_skip_hits
                        .set(ctx.tally.crit_skip_hits.get() + 1);
                    return Ok(Window::empty());
                }
                row = end + 1;
            }
        }
    }
    let mask: Vec<bool> = {
        let ctx: &EvalCtx = ctx;
        (0..abs.rows())
            .flat_map(|r| (0..w).map(move |c| (r, c)))
            .map(|(r, c)| {
                tests
                    .iter()
                    .all(|(t, cr)| cr.matches(ctx, t.get(r + dr, c + dc).unwrap_or(&blank)))
            })
            .collect()
    };
    Window::new_where(ctx, sheet, r0, c0, rows, cols, move |r, c| {
        mask[((r - dr) * w + (c - dc)) as usize]
    })
}

fn run<T>(f: impl FnOnce() -> R<T>) -> R<T> {
    f()
}

pub fn countif(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let r = run(|| {
        let area = area_of(&ops[0])?;
        let crit = Criterion::parse_memo(ctx, &crit_value(&ops[1]), Flavor::Ifs)?;
        let (rows, cols) = dims(&area);
        if cols == 1 {
            if let Some(v) = fused(ctx, &[(area, &crit)], None, rows, Agg::Count) {
                return Ok(v);
            }
        }
        let w = Window::of_area(ctx, &area)?;
        Ok(evaluate(ctx, &[(w, crit)], None, rows, cols, Agg::Count))
    });
    Operand::Val(r.unwrap_or_else(Value::Error))
}

pub fn sumif(ctx: &mut EvalCtx, ops: &[Operand], agg: Agg) -> Operand {
    let r = run(|| {
        if let Some(Operand::Val(Value::Error(e))) = ops.get(2) {
            return Err(*e);
        }
        let area = area_of(&ops[0])?;
        let crit = Criterion::parse_memo(ctx, &crit_value(&ops[1]), Flavor::Ifs)?;
        let (rows, cols) = dims(&area);
        let target = match ops.get(2) {
            None | Some(Operand::Missing) => area,
            Some(op) => area_of(op)?,
        };
        if cols == 1 {
            if let Some(v) = fused(ctx, &[(area, &crit)], Some(target), rows, agg) {
                return Ok(v);
            }
        }
        let tests = [(Window::of_area(ctx, &area)?, crit)];
        let vw = lazy_window(
            ctx,
            target.sheet,
            (target.rect.r0, target.rect.c0),
            (rows, cols),
            &tests,
        )?;
        Ok(evaluate(ctx, &tests, Some(&vw), rows, cols, agg))
    });
    Operand::Val(r.unwrap_or_else(Value::Error))
}

pub fn ifs(ctx: &mut EvalCtx, ops: &[Operand], agg: Agg) -> Operand {
    let r = run(|| {
        let (values, pairs) = if agg == Agg::Count {
            (None, ops)
        } else {
            (Some(area_of(&ops[0])?), &ops[1..])
        };

        if pairs.is_empty() || pairs.len() % 2 != 0 {
            return Err(XlError::VALUE);
        }
        let mut areas = Vec::with_capacity(pairs.len() / 2);
        for p in pairs.chunks(2) {
            areas.push(area_of(&p[0])?);
        }
        let (rows, cols) = dims(values.as_ref().unwrap_or(&areas[0]));
        if areas.iter().any(|a| dims(a) != (rows, cols)) {
            return Err(XlError::VALUE);
        }
        let mut tests = Vec::with_capacity(areas.len());
        if cols == 1 {
            let crits: R<Vec<_>> = pairs
                .chunks(2)
                .map(|p| Criterion::parse_memo(ctx, &crit_value(&p[1]), Flavor::Ifs))
                .collect();
            if let Ok(crits) = crits {
                let pairs: Vec<(Area, &Criterion)> = areas
                    .iter()
                    .copied()
                    .zip(crits.iter().map(|c| &**c))
                    .collect();
                if let Some(v) = fused(ctx, &pairs, values, rows, agg) {
                    return Ok(v);
                }
            }
        }
        for (a, p) in areas.iter().zip(pairs.chunks(2)) {
            let crit = Criterion::parse_memo(ctx, &crit_value(&p[1]), Flavor::Ifs)?;
            let w = lazy_window(ctx, a.sheet, (a.rect.r0, a.rect.c0), dims(a), &tests)?;
            tests.push((w, crit));
        }
        let vw = match &values {
            Some(a) => Some(lazy_window(
                ctx,
                a.sheet,
                (a.rect.r0, a.rect.c0),
                dims(a),
                &tests,
            )?),
            None => None,
        };
        Ok(evaluate(ctx, &tests, vw.as_ref(), rows, cols, agg))
    });
    Operand::Val(r.unwrap_or_else(Value::Error))
}
