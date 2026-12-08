use super::crit::{far, fold_text, Op, TextQuery};
use std::cmp::Ordering;
use std::collections::HashMap;
use std::sync::{Arc, Mutex, OnceLock};
use xlcalc_core::address::Rect;
use xlcalc_core::number::cmp_numbers;
use xlcalc_core::text::compare_ci;
use xlcalc_core::Text;
use xlcalc_core::Value;
use xlcalc_model::workbook::{CellStore, Entry};

pub const MIN_ROWS: u32 = 512;

const CACHE_LIMIT: usize = 32;

pub struct ColIndex {
    rows: u32,

    nums: Vec<(f64, u32)>,
    pub has_text: bool,

    texts: Vec<(u32, Text)>,

    text_idx: OnceLock<TextIdx>,
}

struct TextIdx {
    groups: Vec<(Text, Vec<u32>)>,

    folded: Vec<(String, u32)>,
}

impl TextIdx {
    pub fn build(texts: &[(u32, Text)]) -> TextIdx {
        let mut distinct: HashMap<&Text, Vec<u32>> = HashMap::new();
        for (o, t) in texts {
            distinct.entry(t).or_default().push(*o);
        }
        let mut v: Vec<(&Text, Vec<u32>)> = distinct.into_iter().collect();

        v.sort_unstable_by(|a, b| compare_ci(a.0, b.0).then(a.1[0].cmp(&b.1[0])));
        let mut groups: Vec<(Text, Vec<u32>)> = Vec::new();
        for (t, offs) in v {
            match groups.last_mut() {
                Some((g, o)) if compare_ci(g, t) == Ordering::Equal => o.extend(offs),
                _ => groups.push((t.clone(), offs)),
            }
        }
        let mut folded: Vec<(String, u32)> = texts
            .iter()
            .map(|(o, t)| (fold_text(t).into_iter().collect(), *o))
            .collect();
        folded.sort_unstable();
        TextIdx { groups, folded }
    }
}

fn complement(w: &mut [u64], rows: u32) {
    for v in w.iter_mut() {
        *v = !*v;
    }
    let tail = rows % 64;
    if tail != 0 {
        if let Some(last) = w.last_mut() {
            *last &= (1u64 << tail) - 1;
        }
    }
}

impl ColIndex {
    pub fn build(
        cells: &CellStore,
        wb: Option<crate::host::BookRef<'_>>,
        col: u32,
        r0: u32,
        rows: u32,
    ) -> Option<ColIndex> {
        let mut nums = Vec::new();
        let mut has_text = false;
        let mut texts = Vec::new();
        let mut ok = true;
        cells.for_each_in(Rect::new(r0, col, r0 + rows - 1, col), |r, _, e| {
            let v = match (e, wb) {
                (Entry::Const(v), _) => v,
                (Entry::Formula(fid), Some(wb)) => &wb.model.formula(*fid).value,
                _ => {
                    ok = false;
                    return;
                }
            };
            match v {
                Value::Number(x) if x.is_finite() => nums.push((*x, r - r0)),
                Value::Text(t) => {
                    has_text = true;
                    texts.push((r - r0, t.clone()));
                }
                Value::Number(_) | Value::Array(_) => ok = false,
                _ => {}
            }
        });
        if !ok {
            return None;
        }
        nums.sort_unstable_by(|a, b| {
            a.0.partial_cmp(&b.0)
                .unwrap_or(Ordering::Equal)
                .then(a.1.cmp(&b.1))
        });
        Some(ColIndex {
            rows,
            nums,
            has_text,
            texts,
            text_idx: OnceLock::new(),
        })
    }

    pub fn select(&self, op: Op, x: f64) -> Option<Vec<u64>> {
        if !x.is_finite() || (op == Op::Eq && self.has_text) {
            return None;
        }

        let below = self.nums.partition_point(|e| e.0 < x && far(e.0, x));
        let above = self.nums.partition_point(|e| !(e.0 > x && far(e.0, x)));
        let mut w = vec![0u64; (self.rows as usize).div_ceil(64)];
        let mut set = |o: u32| w[(o >> 6) as usize] |= 1u64 << (o & 63);
        let band = &self.nums[below..above];
        let want = |o: Ordering| match op {
            Op::Eq | Op::Ne => o == Ordering::Equal,
            Op::Lt => o == Ordering::Less,
            Op::Le => o != Ordering::Greater,
            Op::Gt => o == Ordering::Greater,
            Op::Ge => o != Ordering::Less,
        };
        match op {
            Op::Lt | Op::Le => self.nums[..below].iter().for_each(|e| set(e.1)),
            Op::Gt | Op::Ge => self.nums[above..].iter().for_each(|e| set(e.1)),
            Op::Eq | Op::Ne => {}
        }
        for e in band {
            if want(cmp_numbers(e.0, x)) {
                set(e.1);
            }
        }
        if op == Op::Ne {
            complement(&mut w, self.rows);
        }
        Some(w)
    }

    pub fn select_text(&self, op: Op, q: &TextQuery) -> Vec<u64> {
        let ix = self.text_idx.get_or_init(|| TextIdx::build(&self.texts));
        let mut w = vec![0u64; (self.rows as usize).div_ceil(64)];
        let mut set = |o: u32| w[(o >> 6) as usize] |= 1u64 << (o & 63);
        match q {
            TextQuery::Plain(s) => {
                let g = &ix.groups;
                let lo = g.partition_point(|e| compare_ci(&e.0, s) == Ordering::Less);
                let hi = g.partition_point(|e| compare_ci(&e.0, s) != Ordering::Greater);
                let range = match op {
                    Op::Eq | Op::Ne => lo..hi,
                    Op::Lt => 0..lo,
                    Op::Le => 0..hi,
                    Op::Gt => hi..g.len(),
                    Op::Ge => lo..g.len(),
                };
                g[range]
                    .iter()
                    .for_each(|e| e.1.iter().for_each(|&o| set(o)));
            }
            TextQuery::Pattern(p) => {
                let f = &ix.folded;
                match p.literal_shape() {
                    Some((lit, star)) => {
                        let lo = f.partition_point(|e| e.0.as_str() < lit.as_str());
                        let hi = lo
                            + f[lo..].partition_point(|e| {
                                if star {
                                    e.0.starts_with(&lit)
                                } else {
                                    e.0 == lit
                                }
                            });
                        f[lo..hi].iter().for_each(|e| set(e.1));
                    }
                    None => {
                        let mut i = 0;
                        while i < f.len() {
                            let j = i + f[i..].partition_point(|e| e.0 == f[i].0);
                            let chars: Vec<char> = f[i].0.chars().collect();
                            if p.matches_folded(&chars) {
                                f[i..j].iter().for_each(|e| set(e.1));
                            }
                            i = j;
                        }
                    }
                }
            }
        }
        if op == Op::Ne {
            complement(&mut w, self.rows);
        }
        w
    }
}

type Key = (u64, u64, u32, u32, u32);

struct Slot {
    uses: u32,
    index: Option<Arc<ColIndex>>,

    failed: bool,
}

#[derive(Default)]
pub struct Cache(Mutex<HashMap<Key, Slot>>);

impl Cache {
    pub fn built(&self) -> usize {
        self.0
            .lock()
            .map_or(0, |c| c.values().filter(|s| s.index.is_some()).count())
    }
}

pub fn get(
    cells: &CellStore,
    wb: crate::host::BookRef<'_>,
    tally: &crate::calc_state::EvalTally,
    col: u32,
    r0: u32,
    rows: u32,
) -> Option<Arc<ColIndex>> {
    let (stamp, vstamp, _) = cells.column_state(col);
    if stamp == 0 || rows < MIN_ROWS {
        return None;
    }
    if wb.calc.options.no_formula_index && cells.column_has_formula(col, r0, r0 + rows - 1) {
        return None;
    }
    let key = (stamp, vstamp, col, r0, rows);
    let need = (u32::BITS - (rows - 1).leading_zeros()) + 1;
    {
        let mut c = wb.calc.col_index.0.lock().ok()?;
        if c.len() >= CACHE_LIMIT && !c.contains_key(&key) {
            c.clear();
        }
        let slot = c.entry(key).or_insert(Slot {
            uses: 0,
            index: None,
            failed: false,
        });
        slot.uses = slot.uses.saturating_add(1);
        if let Some(ix) = &slot.index {
            return Some(ix.clone());
        }
        if slot.failed || slot.uses < need {
            return None;
        }
    }
    let built = ColIndex::build(cells, Some(wb), col, r0, rows).map(Arc::new);
    if built.is_some() && cells.column_has_formula(col, r0, r0 + rows - 1) {
        tally.formula_builds.set(tally.formula_builds.get() + 1);
    }
    let mut c = wb.calc.col_index.0.lock().ok()?;
    if let Some(slot) = c.get_mut(&key) {
        match &built {
            Some(ix) => slot.index = Some(ix.clone()),
            None => slot.failed = true,
        }
    }
    built
}
