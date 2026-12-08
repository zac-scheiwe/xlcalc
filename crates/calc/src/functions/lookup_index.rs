use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::Arc;

use crate::eval::EvalCtx;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::text::Wildcard;
use xlcalc_core::Value;
use xlcalc_model::workbook::store_cache::ColStates;
use xlcalc_model::workbook::store_cache::Id;
use xlcalc_model::workbook::store_cache::Index;
use xlcalc_model::workbook::store_cache::Kind;
use xlcalc_model::workbook::store_cache::Pos;
use xlcalc_model::workbook::store_cache::Slot;
use xlcalc_model::workbook::{Entry, Sheet};

const MIN_LEN: u32 = 8;

const BUILD_AT: u32 = 16;

const MAX_CELLS: usize = 4_000_000;
const MAX_SLOTS: usize = 512;

fn num_key(n: f64) -> u64 {
    if n == 0.0 {
        0
    } else {
        n.to_bits()
    }
}

fn text_key(kind: Kind, s: &str) -> Box<[u8]> {
    match kind {
        xlcalc_model::workbook::store_cache::Kind::Collate => {
            xlcalc_core::text::collate_key(s).into_boxed_slice()
        }
        xlcalc_model::workbook::store_cache::Kind::Ordinal if s.is_ascii() => {
            s.to_ascii_lowercase().into_bytes().into_boxed_slice()
        }
        xlcalc_model::workbook::store_cache::Kind::Ordinal => s
            .chars()
            .map(xlcalc_core::text::lower_char)
            .collect::<String>()
            .into_bytes()
            .into_boxed_slice(),
    }
}

fn note(slot: &mut Pos, pos: u32) {
    slot.1 = pos;
}

#[inline]
pub fn build_index<'v>(kind: Kind, values: impl Iterator<Item = (u32, &'v Value)>) -> Index {
    let mut ix = xlcalc_model::workbook::store_cache::Index::default();
    for (pos, v) in values {
        ix.cells += 1;
        match v {
            Value::Number(n) if !n.is_nan() => {
                ix.num
                    .entry(num_key(*n))
                    .and_modify(|p| note(p, pos))
                    .or_insert((pos, pos));
            }
            Value::Text(s) => {
                ix.text
                    .entry(text_key(kind, s))
                    .and_modify(|p| note(p, pos))
                    .or_insert((pos, pos));
            }
            Value::Bool(b) => {
                let slot = &mut ix.bools[usize::from(*b)];
                match slot {
                    Some(p) => note(p, pos),
                    None => *slot = Some((pos, pos)),
                }
            }
            Value::Error(e) if kind == xlcalc_model::workbook::store_cache::Kind::Collate => {
                match ix.errs.iter_mut().find(|(k, _)| k == e) {
                    Some((_, p)) => note(p, pos),
                    None => ix.errs.push((*e, (pos, pos))),
                }
            }
            _ => {}
        }
    }
    ix
}

#[inline]
pub fn index_get(ix: &Index, kind: Kind, target: &Value, last: bool) -> Option<Option<u32>> {
    let pick = |p: Option<&Pos>| Some(p.map(|p| if last { p.1 } else { p.0 }));
    match target {
        Value::Number(n) if !n.is_nan() => pick(ix.num.get(&num_key(*n))),
        Value::Text(s) => {
            if kind == xlcalc_model::workbook::store_cache::Kind::Ordinal
                && Wildcard::has_wildcards(s)
            {
                return None;
            }
            pick(ix.text.get(&text_key(kind, s)))
        }
        Value::Bool(b) => pick(ix.bools[usize::from(*b)].as_ref()),
        Value::Error(e) if kind == xlcalc_model::workbook::store_cache::Kind::Collate => {
            pick(ix.errs.iter().find(|(k, _)| k == e).map(|(_, p)| p))
        }
        _ => None,
    }
}

pub fn clean_rect<'a>(ctx: &EvalCtx<'a>, sheet: SheetId, r: &Rect) -> Option<&'a Sheet> {
    let sh = usable(ctx, sheet, r)?;
    if !(r.c0..=r.c1).any(|c| sh.cells.column_has_formula(c, r.r0, r.r1)) {
        return Some(sh);
    }
    if !formulas_clean(ctx, sheet, sh, r) {
        return None;
    }

    let n = r.rows() as u64 * r.cols() as u64;
    ctx.tally.formula_hits.set(ctx.tally.formula_hits.get() + n);
    Some(sh)
}

const MEMO_LIMIT: usize = 256;

pub fn formulas_clean(ctx: &EvalCtx, sheet: SheetId, sh: &Sheet, r: &Rect) -> bool {
    if ctx.wb.calc.options.no_fused_formulas {
        return false;
    }

    if ctx.walk
        && !ctx.wb.calc.options.no_walk_skip
        && r.c0 == r.c1
        && r.rows() >= super::criteria::ifs::SKIP_MIN
        && ctx.own.is_none_or(|own| {
            ctx.wb
                .model
                .formulas
                .get(own as usize)
                .and_then(|f| f.as_ref())
                .is_none_or(|f| f.addr.sheet != sheet || !r.contains(f.addr.row, f.addr.col))
        })
    {
        return crate::walk::first_not_clean(ctx.wb, sheet, r.c0, r.r0, r.r1, ctx.own).is_none();
    }
    let scan = || {
        let (wb, own, walk) = (ctx.wb, ctx.own, ctx.walk);
        let scan_rect = |rect: Rect| {
            let mut ok = true;
            sh.cells.for_each_in_until(rect, |_, _, e| {
                if let Entry::Formula(fid) = e {
                    ok = super::criteria::ifs::plain_formula(wb, own, walk, *fid).is_some();
                }
                ok
            });
            ok
        };

        if !walk
            && r.c0 == r.c1
            && r.rows() >= super::criteria::ifs::PAR_MIN_ROWS
            && wb.model.settings.threads != 1
        {
            use rayon::prelude::*;
            let chunks = r.rows().div_ceil(super::criteria::ifs::PAR_CHUNK);
            return (0..chunks).into_par_iter().all(|k| {
                let r0 = r.r0 + k * super::criteria::ifs::PAR_CHUNK;
                let r1 = r.r1.min(r0 + (super::criteria::ifs::PAR_CHUNK - 1));
                scan_rect(Rect::new(r0, r.c0, r1, r.c1))
            });
        }
        scan_rect(*r)
    };
    if ctx.wb.calc.options.no_clean_memo {
        return scan();
    }
    if let Some(own) = ctx.own {
        if let Some(Some(f)) = ctx.wb.model.formulas.get(own as usize) {
            if f.addr.sheet == sheet && r.contains(f.addr.row, f.addr.col) {
                return false;
            }
        }
    }
    if ctx.walk {
        crate::walk::drain_unclean(ctx.wb);
    }
    let key = (*r, ctx.walk);
    let same = |m: &[(u64, u64, u64)]| {
        m.iter()
            .zip(r.c0..=r.c1)
            .all(|(s, c)| *s == sh.cells.column_state(c))
    };

    let hit = sh
        .cells
        .clean
        .map
        .read()
        .is_ok_and(|map| map.get(&key).is_some_and(|m| same(m)));
    if hit {
        ctx.tally.memo_hits.set(ctx.tally.memo_hits.get() + 1);

        debug_assert!(
            scan(),
            "a memo hit over a line that is not calculated and plain"
        );
        return true;
    }
    let now: ColStates = (r.c0..=r.c1).map(|c| sh.cells.column_state(c)).collect();
    if !scan() {
        return false;
    }
    if let Ok(mut map) = sh.cells.clean.map.write() {
        if map.len() >= MEMO_LIMIT {
            map.clear();
        }
        map.insert(key, now);
    }
    true
}

fn usable<'a>(ctx: &EvalCtx<'a>, sheet: SheetId, r: &Rect) -> Option<&'a Sheet> {
    if ctx.xlm_cells.is_some() || ctx.wb.model.ext_const_closed(sheet) {
        return None;
    }
    let sh = ctx.wb.model.sheet(sheet)?;
    if !sh.spills.is_empty() && !sh.spills.intersecting(r).is_empty() {
        return None;
    }
    Some(sh)
}

pub fn find(
    ctx: &EvalCtx,
    sheet: SheetId,
    rect: &Rect,
    vertical: bool,
    target: &Value,
    kind: Kind,
    last: bool,
) -> Option<Option<u32>> {
    let len = if vertical { rect.rows() } else { rect.cols() };
    if len < MIN_LEN {
        return None;
    }

    match target {
        Value::Number(n) if n.is_nan() => return None,
        Value::Number(_) | Value::Bool(_) => {}
        Value::Text(s)
            if !(kind == xlcalc_model::workbook::store_cache::Kind::Ordinal
                && Wildcard::has_wildcards(s)) => {}
        Value::Error(_) if kind == xlcalc_model::workbook::store_cache::Kind::Collate => {}
        _ => return None,
    }
    let sh = usable(ctx, sheet, rect)?;
    let cache = &sh.cells.lookup;
    let id = Id {
        kind,
        vertical,
        fixed: if vertical { rect.c0 } else { rect.r0 },
        lo: if vertical { rect.r0 } else { rect.c0 },
        hi: if vertical { rect.r1 } else { rect.c1 },
    };

    let has_formulas =
        |sh: &Sheet| (rect.c0..=rect.c1).any(|c| sh.cells.column_has_formula(c, rect.r0, rect.r1));
    let known = {
        let inner = cache.inner.read().ok()?;
        match inner.slots.get(&id) {
            Some(slot) => {
                if slot.formulas && !formulas_clean(ctx, sheet, sh, rect) {
                    return None;
                }
                match &slot.index {
                    Some(ix) => {
                        if slot.formulas {
                            ctx.tally
                                .formula_index_hits
                                .set(ctx.tally.formula_index_hits.get() + 1);
                        }
                        return index_get(ix, kind, target, last);
                    }
                    None => Some(slot.seen.fetch_add(1, Ordering::Relaxed) + 1),
                }
            }
            None => None,
        }
    };
    match known {
        Some(n) if n < BUILD_AT => return None,
        Some(_) => {}
        None => {
            let formulas = has_formulas(sh);
            if formulas
                && (ctx.wb.calc.options.no_formula_index || !formulas_clean(ctx, sheet, sh, rect))
            {
                return None;
            }
            if let Ok(mut inner) = cache.inner.write() {
                if inner.slots.len() >= MAX_SLOTS {
                    inner.slots.clear();
                    inner.cells = 0;
                }
                inner.slots.entry(id).or_insert(Slot {
                    seen: AtomicU32::new(1),
                    index: None,
                    formulas,
                });
            }
            return None;
        }
    }

    let mut values = Vec::new();
    sh.cells.for_each_in(*rect, |r, c, e| {
        let v = match e {
            Entry::Const(v) => v,
            Entry::Formula(fid) => &ctx.wb.model.formula(*fid).value,
        };
        values.push((if vertical { r - rect.r0 } else { c - rect.c0 }, v));
    });
    let ix = Arc::new(build_index(kind, values.iter().copied()));
    let answer = index_get(&ix, kind, target, last);
    if let Ok(mut inner) = cache.inner.write() {
        if inner.cells + ix.cells > MAX_CELLS {
            inner.slots.clear();
            inner.cells = 0;
        } else {
            inner.cells += ix.cells;
            inner
                .slots
                .entry(id)
                .or_insert(Slot {
                    seen: AtomicU32::new(BUILD_AT),
                    index: None,
                    formulas: has_formulas(sh),
                })
                .index = Some(ix);
        }
    }
    answer
}
