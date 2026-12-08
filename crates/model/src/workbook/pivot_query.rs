use super::pivot_data::*;
use super::Model;
use std::cmp::Ordering;
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::{Value, XlError};

#[derive(Hash, PartialEq, Eq)]
pub enum Key {
    Blank,
    Num(u64),
    Text(Vec<u8>),
    Bool(bool),
    Err(String),
}
pub fn key_of(v: &Value) -> Key {
    match v {
        Value::Number(n) => Key::Num(if *n == 0.0 { 0 } else { n.to_bits() }),
        Value::Text(t) if t.is_empty() => Key::Blank,
        Value::Text(t) => Key::Text(xlcalc_core::text::collate_key(t)),
        Value::Bool(b) => Key::Bool(*b),
        Value::Error(e) => Key::Err(e.to_string()),
        _ => Key::Blank,
    }
}
pub fn rank(v: &Value) -> u8 {
    match v {
        Value::Number(_) => 0,
        Value::Text(_) => 1,
        Value::Bool(_) => 2,
        Value::Error(_) => 3,
        _ => 4,
    }
}

pub fn item_order(a: &Item, b: &Item) -> Ordering {
    let r = |i: &Item| match (&i.value, i.date) {
        (Value::Number(_), true) => 3.5,
        (v, _) => f64::from(rank(v)),
    };
    r(a).partial_cmp(&r(b))
        .unwrap_or(Ordering::Equal)
        .then_with(|| item_cmp(&a.value, &b.value))
}

pub fn item_cmp(a: &Value, b: &Value) -> Ordering {
    match (a, b) {
        (Value::Number(x), Value::Number(y)) => x.partial_cmp(y).unwrap_or(Ordering::Equal),
        (Value::Text(x), Value::Text(y)) => xlcalc_core::text::collate_compare(x, y),
        (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
        (Value::Error(x), Value::Error(y)) => x.to_string().cmp(&y.to_string()),
        _ => rank(a).cmp(&rank(b)),
    }
}

pub fn map_idents(formula: &str, mut value: impl FnMut(&str) -> Option<String>) -> Option<String> {
    let ch: Vec<char> = formula.chars().collect();
    let mut out = String::new();
    let mut i = 0;
    while i < ch.len() {
        let x = ch[i];
        if x == '"' {
            out.push(x);
            i += 1;
            while i < ch.len() {
                out.push(ch[i]);
                i += 1;
                if ch[i - 1] == '"' {
                    break;
                }
            }
        } else if x == '\'' {
            let mut j = i + 1;
            while j < ch.len() && ch[j] != '\'' {
                j += 1;
            }
            let name: String = ch[i + 1..j.min(ch.len())].iter().collect();
            out.push_str(&value(&name)?);
            i = j + 1;
        } else if x.is_alphabetic() || x == '_' {
            let mut j = i;
            while j < ch.len() && (ch[j].is_alphanumeric() || ch[j] == '_' || ch[j] == '.') {
                j += 1;
            }
            let name: String = ch[i..j].iter().collect();
            let mut k = j;
            while k < ch.len() && ch[k] == ' ' {
                k += 1;
            }
            let is_fn = k < ch.len() && ch[k] == '(';
            if is_fn || matches!(name.to_uppercase().as_str(), "TRUE" | "FALSE") {
                out.push_str(&name);
            } else {
                out.push_str(&value(&name)?);
            }
            i = j;
        } else {
            out.push(x);
            i += 1;
        }
    }
    Some(out)
}

fn secs_of_day(v: f64) -> u32 {
    ((v - v.floor()) * 86400.0).round() as u32 % 86400
}
impl PivotCache {
    pub fn group_dates(
        &mut self,
        f: usize,
        (start, end): (Option<f64>, Option<f64>),
        unit: DateUnit,
        levels: bool,
        order: &[String],
    ) {
        use xlcalc_core::datetime::{ymd_from_serial, DateSystem};
        let ymd = |v: f64| ymd_from_serial(DateSystem::D1900, v.floor() as i64);
        let date_text = |v: f64| {
            let (y, m, d) = ymd(v);
            format!("{d}/{m:02}/{y}")
        };
        let old = self.fields[f].items.clone();
        let nums: Vec<f64> = old
            .iter()
            .filter_map(|i| match &i.value {
                Value::Number(n) => Some(*n),
                _ => None,
            })
            .collect();
        if nums.is_empty() {
            return;
        }
        let min = nums.iter().cloned().fold(f64::INFINITY, f64::min).floor();
        let max = nums
            .iter()
            .cloned()
            .fold(f64::NEG_INFINITY, f64::max)
            .floor();

        let (lo, hi) = (
            start.unwrap_or(min).floor(),
            end.map_or(max + 1.0, f64::floor),
        );
        let mk = |label: String, value: Value| Item {
            value,
            label,
            date: false,
        };
        let text = |s: String| mk(s.clone(), Value::text(s.as_str()));
        let mut items: Vec<Item> = vec![text(format!("<{}", date_text(lo)))];
        const MONTHS: [&str; 12] = [
            "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sept", "Oct", "Nov", "Dec",
        ];

        let bin: Box<dyn Fn(f64) -> u32> = match unit {
            DateUnit::Hour => {
                for h in 0..24 {
                    let (n, ap) = (if h % 12 == 0 { 12 } else { h % 12 }, ["am", "pm"][h / 12]);
                    items.push(text(format!("{n} {ap}")));
                }
                Box::new(move |v| secs_of_day(v) / 3600 + 1)
            }
            DateUnit::Minute => {
                for m in 0..60 {
                    items.push(text(format!(":{m:02}")));
                }
                Box::new(move |v| secs_of_day(v) / 60 % 60 + 1)
            }
            DateUnit::Second => {
                for m in 0..60 {
                    items.push(text(format!(":{m:02}")));
                }
                Box::new(move |v| secs_of_day(v) % 60 + 1)
            }
            DateUnit::Month => {
                for n in MONTHS {
                    items.push(text(n.to_string()));
                }
                Box::new(move |v| ymd(v).1)
            }
            DateUnit::Quarter => {
                for q in 1..=4 {
                    items.push(text(format!("Qtr{q}")));
                }
                Box::new(move |v| (ymd(v).1 - 1) / 3 + 1)
            }
            DateUnit::Year => {
                let (y0, y1) = (ymd(lo).0, ymd(hi).0);
                let mut ys: Vec<i64> = (y0..=y1).collect();
                ys.sort_by_key(|y| {
                    order
                        .iter()
                        .position(|l| *l == y.to_string())
                        .unwrap_or(usize::MAX)
                });
                for y in &ys {
                    items.push(text(y.to_string()));
                }
                Box::new(move |v| {
                    let y = ymd(v).0;
                    ys.iter().position(|x| *x == y).map_or(0, |p| p as u32 + 1)
                })
            }
            DateUnit::Days(n) if levels || n == 1 => {
                const LEN: [u32; 12] = [31, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
                for (m, len) in LEN.iter().enumerate() {
                    for d in 1..=*len {
                        items.push(text(format!("{d}-{}", MONTHS[m])));
                    }
                }
                Box::new(move |v| {
                    let (_, m, d) = ymd(v);
                    LEN[..m as usize - 1].iter().sum::<u32>() + d
                })
            }
            DateUnit::Days(n) => {
                let n = f64::from(n.max(1));
                let k = ((hi - lo) / n).floor() as usize + 1;
                for i in 0..k {
                    let a = lo + i as f64 * n;
                    items.push(text(format!(
                        "{} - {}",
                        date_text(a),
                        date_text((a + n - 1.0).min(hi))
                    )));
                }
                Box::new(move |v| ((v - lo) / n).floor() as u32 + 1)
            }
        };
        let last = items.len() as u32;
        items.push(text(format!(">{}", date_text(hi))));
        let mut extra: Vec<u32> = Vec::new();
        let mut map = vec![0u32; old.len()];
        for (i, it) in old.iter().enumerate() {
            map[i] = match &it.value {
                Value::Number(raw) => {
                    let v = raw.floor();
                    if v < lo {
                        0
                    } else if v > hi {
                        last
                    } else {
                        bin(*raw)
                    }
                }

                Value::Blank => 0,
                _ => {
                    extra.push(i as u32);
                    last + extra.len() as u32
                }
            };
        }
        for i in &extra {
            items.push(old[*i as usize].clone());
        }
        self.fields[f].items = items;
        for row in &mut self.idx {
            row[f] = map[row[f] as usize];
        }
    }

    pub fn push_copy(&mut self, src: usize, name: String) {
        let mut f = self.fields[src].clone();
        f.name = name;
        f.formula = None;
        self.fields.push(f);
        for (rec, ix) in self.records.iter_mut().zip(self.idx.iter_mut()) {
            let v = rec[src].clone();
            rec.push(v);
            let i = ix[src];
            ix.push(i);
        }
    }

    pub fn group_manual(&mut self, f: usize, groups: &[(String, Vec<String>)]) {
        let old = self.fields[f].items.clone();
        let mut items: Vec<Item> = Vec::new();
        let mut map = vec![0u32; old.len()];
        let mut at_group: Vec<Option<u32>> = vec![None; groups.len()];
        for (i, it) in old.iter().enumerate() {
            let g = groups
                .iter()
                .position(|(_, m)| m.iter().any(|l| same_text(l, &it.label)));
            map[i] = match g {
                Some(g) => match at_group[g] {
                    Some(k) => k,
                    None => {
                        items.push(Item {
                            value: Value::text(groups[g].0.as_str()),
                            label: groups[g].0.clone(),
                            date: false,
                        });
                        let k = (items.len() - 1) as u32;
                        at_group[g] = Some(k);
                        k
                    }
                },
                None => {
                    items.push(it.clone());
                    (items.len() - 1) as u32
                }
            };
        }
        self.fields[f].items = items;
        for row in &mut self.idx {
            row[f] = map[row[f] as usize];
        }
    }

    pub fn grouped(&self, t: &PivotTable) -> PivotCache {
        let mut g = self.clone();
        for (f, pf) in t.fields.iter().enumerate() {
            match &pf.group {
                Some(Group::Derived {
                    src,
                    start,
                    end,
                    unit,
                }) => {
                    if f == g.fields.len() && *src < f {
                        g.push_copy(*src, t.group_field_name(&g, f));
                        let levels = t
                            .fields
                            .iter()
                            .filter(|x| matches!(x.group, Some(Group::Derived { src: s, .. }) if s == *src))
                            .count()
                            > 1;
                        g.group_dates(f, (*start, *end), *unit, levels, &pf.group_order);
                    }
                    continue;
                }
                Some(Group::Manual { src, groups }) => {
                    if f == g.fields.len() && *src < f {
                        g.push_copy(*src, t.group_field_name(&g, f));
                        g.group_manual(f, groups);
                    }
                    continue;
                }
                _ => {}
            }
            let Some(Group::Num { start, end, by }) = &pf.group else {
                continue;
            };
            if f >= g.fields.len() {
                continue;
            }
            let data: Vec<f64> = self.fields[f]
                .items
                .iter()
                .filter_map(|i| match &i.value {
                    Value::Number(n) => Some(*n),
                    _ => None,
                })
                .collect();

            let start = start.unwrap_or_else(|| data.iter().cloned().fold(f64::INFINITY, f64::min));
            let end = end.unwrap_or_else(|| data.iter().cloned().fold(f64::NEG_INFINITY, f64::max));
            let by = *by;
            if !start.is_finite() || !end.is_finite() {
                continue;
            }

            let whole = by.fract() == 0.0
                && start.fract() == 0.0
                && end.fract() == 0.0
                && data.iter().all(|v| v.fract() == 0.0);
            let nb = (((end - start) / by).ceil() as i64).max(1) as usize;
            let lo = |k: usize| k as f64 * by + start;

            let hi = |k: usize| {
                let top = lo(k) + by;
                if whole && top != end {
                    top - 1.0
                } else {
                    top
                }
            };
            let mut items: Vec<Item> = Vec::new();
            let mk = |label: String| Item {
                value: Value::text(label.as_str()),
                label,
                date: false,
            };
            items.push(mk(format!("<{}", number_label(start))));
            for k in 0..nb {
                items.push(mk(format!(
                    "{}-{}",
                    number_label(lo(k)),
                    number_label(hi(k))
                )));
            }

            items.push(mk(format!(">{}", number_label(nb as f64 * by + start))));

            let top = hi(nb - 1).max(end);

            let mut extra: Vec<(usize, u32)> = Vec::new();
            let old = self.fields[f].items.clone();
            let mut map = vec![0u32; old.len()];
            for (i, it) in old.iter().enumerate() {
                map[i] = match &it.value {
                    Value::Number(v) => {
                        if *v < start {
                            0
                        } else if *v > top {
                            (nb + 1) as u32
                        } else {
                            1 + (((v - start) / by).floor() as usize).min(nb - 1) as u32
                        }
                    }
                    _ => {
                        extra.push((i, (nb + 2 + extra.len()) as u32));
                        (nb + 2 + extra.len() - 1) as u32
                    }
                };
            }
            for (i, _) in &extra {
                items.push(old[*i].clone());
            }
            g.fields[f].items = items;
            for row in &mut g.idx {
                row[f] = map[row[f] as usize];
            }
        }
        g
    }

    pub fn add_calc(&mut self, name: &str, formula: &str) {
        self.fields.push(CacheField {
            name: name.to_string(),
            items: Vec::new(),
            formula: Some(formula.to_string()),
            format: None,
        });
        for r in &mut self.records {
            r.push(Value::Blank);
        }
        for r in &mut self.idx {
            r.push(0);
        }
    }

    pub fn keep_calcs(&mut self, old: &PivotCache) {
        self.missing_limit = old.missing_limit;
        self.refresh_open = old.refresh_open;
        for f in &old.fields {
            if let Some(fm) = &f.formula {
                self.add_calc(&f.name.clone(), fm);
            }
        }
    }

    pub fn del_calc(&mut self, f: usize) {
        self.fields.remove(f);
        for r in &mut self.records {
            r.remove(f);
        }
        for r in &mut self.idx {
            r.remove(f);
        }
    }

    pub fn keep_item_order(&mut self, old: &PivotCache, dropped: &[usize]) {
        for (f, field) in self.fields.iter_mut().enumerate() {
            let Some(of) = old
                .fields
                .iter()
                .find(|o| o.name.eq_ignore_ascii_case(&field.name))
            else {
                continue;
            };

            let mut items: Vec<Item> = Vec::new();
            let mut remap = vec![u32::MAX; field.items.len()];
            for oi in &of.items {
                let k = key_of(&oi.value);
                if let Some(p) = field.items.iter().position(|n| key_of(&n.value) == k) {
                    remap[p] = items.len() as u32;
                    items.push(field.items[p].clone());
                } else if !dropped.contains(&f) {
                    items.push(oi.clone());
                }
            }

            let mut first = vec![usize::MAX; remap.len()];
            for (rec, row) in self.idx.iter().enumerate() {
                if let Some(x) = first.get_mut(row[f] as usize) {
                    *x = (*x).min(rec);
                }
            }
            let mut fresh: Vec<usize> =
                (0..remap.len()).filter(|&p| remap[p] == u32::MAX).collect();
            fresh.sort_by_key(|&p| first[p]);
            for p in fresh {
                remap[p] = items.len() as u32;
                items.push(field.items[p].clone());
            }
            field.items = items;
            for row in &mut self.idx {
                if let Some(r) = remap.get(row[f] as usize) {
                    row[f] = *r;
                }
            }
        }
    }
}

pub fn display_order(t: &PivotTable, c: &PivotCache, f: usize) -> Vec<u32> {
    let mut v: Vec<u32> = (0..c.fields[f].items.len() as u32).collect();
    let n = c.fields[f].items.len();
    if let Sort::Name(desc) = t.fields[f].sort {
        let key = |i: u32| match t.fields[f].item_caps.iter().find(|x| x.0 == i) {
            Some((_, cap)) => Item {
                value: Value::text(cap.as_str()),
                label: cap.clone(),
                date: false,
            },
            None => c.fields[f].items[i as usize].clone(),
        };
        v.sort_by(|a, b| item_order(&key(*a), &key(*b)));
        if desc {
            v.reverse();
        }
    }
    v.extend((0..t.fields[f].calc_items.len()).map(|j| (n + j) as u32));

    if let (Sort::Manual, Some(m)) = (&t.fields[f].sort, &t.fields[f].manual) {
        v.sort_by_key(|i| m.iter().position(|x| x == i).unwrap_or(usize::MAX));
    }
    v
}

struct SelFilt {
    axis: usize,
    pos: usize,
    field: Option<usize>,
    items: Vec<u32>,
    mask: u32,
}

fn sel_type(l: &SelLine, pos: usize) -> u16 {
    if l.kind == NON_VALUE || l.kind == GRAND || pos + 1 >= l.level {
        l.kind
    } else {
        DATA
    }
}

fn sel_filt_match(f: &SelFilt, l: &SelLine) -> bool {
    let item = match f.field {
        None if l.kind != DATA => l.data.unwrap_or(0) as u32,
        _ => {
            if f.field.is_some() {
                if l.level <= f.pos {
                    return false;
                }
                let t = u32::from(sel_type(l, f.pos));
                if t >= 32 || f.mask >> t & 1 == 0 {
                    return false;
                }
            }
            match l.items.get(f.pos) {
                Some(&i) => i,
                None => return false,
            }
        }
    };

    f.items.is_empty() || f.items.contains(&item)
}

fn sel_line_match(fs: &[SelFilt], grand: bool, axis: usize, l: &SelLine) -> bool {
    let on: Vec<&SelFilt> = fs.iter().filter(|f| f.axis == axis).collect();
    if l.kind == GRAND {
        return grand
            && on
                .iter()
                .filter(|f| f.field.is_none())
                .all(|f| sel_filt_match(f, l));
    }
    if grand || on.is_empty() {
        return false;
    }
    on.iter().all(|f| sel_filt_match(f, l))
}
impl Model {
    pub fn get_pivot_data_name(&self, ti: usize, text: &str) -> Value {
        let ref_err = Value::Error(XlError::REF);
        let Some((lay, q)) = self.pivot_query(ti) else {
            return ref_err;
        };
        let (t, c) = (&q.table, &q.cache);
        let chars: Vec<char> = text.chars().collect();
        let fs = if chars.is_empty() {
            Some(Vec::new())
        } else {
            let cx = NameCtx { t, c, s: &chars };
            let rule = scan_name_terms(&chars).and_then(|mut terms| {
                cx.fill_terms(&mut terms)?;
                cx.build_rule(&terms)
            });
            match rule {
                Some(fs) => fs,
                None => return Value::Error(XlError::NA),
            }
        };
        let (rax, cax) = t.axes();
        match fs.and_then(|fs| rule_cell(t, lay, [&rax, &cax], fs)) {
            Some(a) => match self.value(a) {
                Value::Blank => Value::Number(0.0),
                v => v,
            },
            None => ref_err,
        }
    }

    pub fn get_pivot_data(
        &self,
        data: &Value,
        anchor: CellAddr,
        single: bool,
        pairs: &[(Value, Value)],
    ) -> Value {
        let at = Rect::cell(anchor.row, anchor.col);
        let ref_err = Value::Error(XlError::REF);
        let ti = match self.pivot_meeting(anchor.sheet, &at) {
            Some(ti) => ti,

            None if single => {
                let below = Rect::cell(anchor.row + 1, anchor.col);
                match self.pivot_meeting(anchor.sheet, &below) {
                    Some(ti)
                        if self.pivot_layouts[ti].row0 == anchor.row + 1
                            && self.pivot_layouts[ti].col0 == anchor.col =>
                    {
                        ti
                    }
                    _ => return ref_err,
                }
            }
            None => return ref_err,
        };
        match self.pivot_data_cell(ti, data, pairs) {
            Some(a) => match self.value(a) {
                Value::Blank => Value::Number(0.0),
                v => v,
            },
            None => ref_err,
        }
    }
}

fn rule_cell(
    t: &PivotTable,
    lay: &PivotLayout,
    axes: [&Vec<Ax>; 2],
    mut fs: Vec<SelFilt>,
) -> Option<CellAddr> {
    let fs = &mut fs;

    let mut grand = [false; 2];
    for x in 0..2 {
        let named: Vec<usize> = (0..fs.len()).filter(|&i| fs[i].axis == x).collect();
        if named.is_empty() {
            grand[x] = true;
            continue;
        }
        let n = axes[x].len();
        if named.len() == n {
            continue;
        }
        let mut best: Option<usize> = None;
        let mut multi = false;
        for &i in &named {
            if fs[i].field.is_none() && named.len() == 1 && n != 1 {
                grand[x] = true;
            }

            if fs[i].mask > 1 {
                multi = true;
                break;
            }

            if fs[i].field.is_some() && best.is_none_or(|b| fs[b].pos < fs[i].pos) {
                best = Some(i);
            }
        }
        if multi {
            continue;
        }
        let mut last = n - 1;
        while last > 0 && axes[x][last] == Ax::Values {
            last -= 1;
        }
        if let Some(b) = best {
            if let Some(f) = fs[b].field {
                let pf = &t.fields[f];

                if fs[b].pos < last
                    && fs[b].items.len() == 1
                    && !pf.collapsed.contains(&fs[b].items[0])
                    && pf.subtotals
                    && pf.custom.is_empty()
                {
                    fs[b].mask = 2;
                }
            }
        }
    }

    let values_at = axes[0].iter().position(|a| *a == Ax::Values);
    let mut headers = false;
    for f in fs.iter_mut().filter(|f| f.axis == 0) {
        let Some(field) = f.field else {
            continue;
        };
        let pf = &t.fields[field];
        let single = usize::from(pf.subtotals) + pf.custom.len() == 1;
        if t.eff_form(field) != Form::Tabular && t.sub_at_top(field) && single {
            headers = true;
            if !(t.data.len() > 1 && values_at.is_some_and(|v| v > f.pos)) {
                f.mask = 1;
            }
        }
    }
    let starts = |l: &SelLine| {
        l.kind == GRAND
            || fs
                .iter()
                .any(|f| f.axis == 0 && f.pos < l.level && l.same <= f.pos)
    };
    let r = lay.layout.as_ref()?;
    let pick = |x: usize, ls: &[SelLine]| -> Option<u32> {
        let hit: Vec<u32> = if axes[x].is_empty() {
            ls.iter().map(|l| l.at).collect()
        } else {
            ls.iter()
                .filter(|l| sel_line_match(fs, grand[x], x, l))
                .filter(|l| x != 0 || !headers || starts(l))
                .map(|l| l.at)
                .collect()
        };
        match hit[..] {
            [one] => Some(one),
            _ => None,
        }
    };
    let row = pick(0, &r.sel_rows)?;
    let col = pick(1, &r.sel_cols)?;
    Some(CellAddr::new(
        lay.sheet,
        lay.row0 - r.top + row,
        lay.col0 + col,
    ))
}

fn pivot_data_named(t: &PivotTable, c: &PivotCache, name: &str) -> Option<usize> {
    t.data
        .iter()
        .position(|d| same_text(&d.caption, name))
        .or_else(|| {
            let over: Vec<usize> = (0..t.data.len())
                .filter(|&d| same_text(t.field_name(c, t.data[d].src), name))
                .collect();
            over.iter()
                .copied()
                .find(|&d| t.data[d].func == Func::Sum)
                .or(over.first().copied())
        })
}

const NAME_STOP_TOP: [char; 3] = [' ', '[', ':'];

const NAME_STOP_ITEM: [char; 4] = [',', ']', ';', ':'];

const TERM_FIELD: u8 = 1;
const TERM_ITEM: u8 = 2;
const TERM_SUB: u8 = 4;
const TERM_KEYWORD: u8 = 8;
const TERM_SPECIAL: u8 = 0x10;

const ITEM_ALL: i32 = 0x10_00fe;
const ITEM_BLANK: i32 = 0x10_0100;

const GRAND_WORDS: [&str; 4] = [
    "Grand Total",
    "Row Grand Total",
    "Column Grand Total",
    "Total",
];

const KEYWORDS: [(&str, u8); 18] = [
    ("Sum", 2),
    ("Count", 3),
    ("Average", 4),
    ("Max", 5),
    ("Min", 6),
    ("Product", 7),
    ("Count Numbers", 8),
    ("StdDev", 9),
    ("StdDevp", 10),
    ("Var", 11),
    ("Varp", 12),
    ("Distinct Count", 13),
    ("Total", 1),
    ("Data", 0),
    ("Blank", 0x11),
    ("Count Nums", 8),
    ("Stdev", 9),
    ("Stdevp", 10),
];

#[derive(Clone, Debug)]
pub struct SxTerm {
    pub start: usize,
    pub len: usize,

    pub quoted: bool,

    pub class: u8,

    pub cand: u8,

    pub kind: u8,

    pub isxvd: i32,

    pub item: i32,

    pub sub: u8,

    pub data: Option<usize>,

    pub position: bool,
}

fn scan_name_token(s: &[char], pos: &mut usize, stops: &[char]) -> Option<(usize, usize, bool)> {
    let mut p = *pos;
    while p < s.len() && s[p] == ' ' {
        p += 1;
    }
    if p >= s.len() {
        return None;
    }
    let quoted = s[p] == '\'';
    if quoted {
        p += 1;
    }
    let start = p;
    let len = loop {
        if p >= s.len() {
            if !quoted && stops[0] == ' ' {
                break p - start;
            }
            return None;
        }
        let ch = s[p];
        if quoted {
            p += 1;
            if ch != '\'' {
                continue;
            }
            if p < s.len() && s[p] == '\'' {
                p += 1;
                continue;
            }
            break p - start - 1;
        }
        if stops.contains(&ch) {
            let mut l = p - start;
            while l > 0 && s[start + l - 1] == ' ' {
                l -= 1;
            }
            break l;
        }
        p += 1;
    };

    if !quoted && len == 0 {
        return None;
    }
    while p < s.len() && s[p] == ' ' {
        p += 1;
    }
    *pos = p;
    Some((start, len, quoted))
}

pub fn scan_name_terms(s: &[char]) -> Option<Vec<SxTerm>> {
    let mut terms: Vec<SxTerm> = Vec::new();
    let mut state = 1u8;
    let mut pos = 0usize;
    loop {
        while pos < s.len() && s[pos] == ' ' {
            pos += 1;
        }
        let stops: &[char] = if matches!(state, 1 | 4) {
            &NAME_STOP_TOP
        } else {
            &NAME_STOP_ITEM
        };
        let Some((start, len, quoted)) = scan_name_token(s, &mut pos, stops) else {
            if state != 1 || terms.is_empty() || (pos < s.len() && s[pos] == '(') {
                return None;
            }
            return (pos == s.len()).then_some(terms);
        };
        let mut next = state;
        match state {
            1 => match s.get(pos) {
                Some('[') => {
                    next = 2;
                    pos += 1;
                }
                Some(':') => {
                    next = 4;
                    pos += 1;
                }
                _ => {}
            },
            2 | 3 | 5 => {
                let ch = *s.get(pos)?;
                pos += 1;
                next = match (state, ch) {
                    (_, ']') => 1,
                    (2, ':') => 5,
                    (2 | 5, ';') => 3,
                    (5, ',') => 2,
                    _ => state,
                };
            }
            _ => next = 1,
        }
        terms.push(SxTerm {
            start,
            len,
            quoted,
            class: state,
            cand: 0,
            kind: 0,
            isxvd: -1,
            item: -1,
            sub: 0,
            data: None,
            position: false,
        });
        state = next;
    }
}

pub fn name_position(text: &str) -> Option<i32> {
    let cs: Vec<char> = text.chars().collect();
    let first = *cs.first()?;
    let signed = first == '+' || first == '-';
    let digits = if signed { &cs[1..] } else { &cs[..] };
    if digits.is_empty() {
        return None;
    }
    let mut v = 0i32;
    for d in digits {
        v = v
            .wrapping_mul(10)
            .wrapping_add(i32::try_from(d.to_digit(10)?).ok()?);
    }
    let pos = if signed { v } else { v.wrapping_sub(1) };
    Some(if first == '-' {
        pos.wrapping_neg()
    } else {
        pos
    })
}

struct RuleFilt {
    axis: u8,
    dim: i32,
    field: i32,
    items: Vec<u32>,

    mask: u32,

    position: bool,
}

struct NameCtx<'a> {
    t: &'a PivotTable,
    c: &'a PivotCache,
    s: &'a [char],
}
impl NameCtx<'_> {
    fn text(&self, tm: &SxTerm) -> Option<String> {
        let sl = &self.s[tm.start..tm.start + tm.len];
        let mut out = String::new();
        if tm.quoted {
            let mut k = 0;
            while k < sl.len() {
                if sl[k] == '\'' {
                    k += 1;
                }
                if let Some(&ch) = sl.get(k) {
                    out.push(ch);
                }
                k += 1;
            }
        } else {
            out.extend(sl);
        }
        (out.encode_utf16().count() <= 256).then_some(out)
    }

    fn field_named(&self, name: &str) -> Option<i32> {
        let n = self.c.fields.len().min(self.t.fields.len());
        (0..n)
            .find(|&k| same_text(self.t.field_name(self.c, k), name))
            .map(|k| k as i32)
            .or_else(|| same_text(name, "Values").then_some(-2))
    }

    fn search_item(&self, f: i32, text: &str) -> Option<i32> {
        if f == -2 {
            let named = |d: &DataField| same_text(&d.caption, text);
            return self.t.data.iter().position(named).map(|d| d as i32);
        }
        let f = usize::try_from(f).ok()?;
        pivot_item_named(self.t, self.c, f, &Value::text(text)).map(|i| i as i32)
    }

    fn search_all(&self, text: &str) -> Option<Option<(i32, i32)>> {
        let nd = self.t.data.len();
        let n = self.c.fields.len().min(self.t.fields.len()) as i32;
        for pass in 0..2 {
            let mut hit = None;
            for f in -2..n {
                if f == -1 {
                    continue;
                }
                let active = if f == -2 {
                    nd > 1
                } else {
                    matches!(
                        self.t.fields[f as usize].orient,
                        Orient::Row | Orient::Column | Orient::Page
                    )
                };
                if (pass == 0) != active {
                    continue;
                }
                if let Some(it) = self.search_item(f, text) {
                    if hit.is_some() {
                        return None;
                    }
                    hit = Some((f, it));
                }
            }
            if hit.is_some() {
                return Some(hit);
            }
        }
        Some(None)
    }

    fn item_caption(&self, f: usize, i: u32) -> String {
        if let Some(cap) = self.t.fields[f].item_caps.iter().find(|x| x.0 == i) {
            return cap.1.to_string();
        }
        let items = &self.c.fields[f].items;
        match items.get(i as usize) {
            Some(it) => it.label.to_string(),
            None => self.t.fields[f]
                .calc_items
                .get(i as usize - items.len())
                .map_or_else(String::new, |x| x.name.to_string()),
        }
    }

    fn search_sub(&self, text: &str) -> Option<(i32, i32, u8, Option<usize>)> {
        let (rax, cax) = self.t.axes();
        let nd = self.t.data.len();
        let n = self.c.fields.len().min(self.t.fields.len());
        for f in 0..n {
            let Some(axis) = [&rax, &cax].into_iter().find(|a| a.contains(&Ax::Field(f))) else {
                continue;
            };
            let datas: Vec<Option<usize>> = if nd > 1 && axis.contains(&Ax::Values) {
                (0..nd).map(Some).collect()
            } else {
                vec![None]
            };
            let pf = &self.t.fields[f];
            let types: Vec<u8> = pf
                .subtotals
                .then_some(1)
                .into_iter()
                .chain(pf.custom.iter().copied())
                .collect();
            for i in self.order(f as i32) {
                let item = self.item_caption(f, i);
                for &ty in &types {
                    for &d in &datas {
                        let mut names = Vec::new();
                        if ty == 1 {
                            names.push(match d {
                                Some(d) => self.t.data[d].caption.to_string(),
                                None => "Total".to_string(),
                            });
                        } else {
                            names.push(sub_func(ty).1.to_string());

                            match ty {
                                9 => names.push("Stdev".to_string()),
                                10 => names.push("Stdevp".to_string()),
                                _ => {}
                            }
                            if let Some(d) = d {
                                let src = self.t.field_name(self.c, self.t.data[d].src);
                                for x in &mut names {
                                    *x = format!("{x} of {src}");
                                }
                            }
                        }
                        if names
                            .iter()
                            .any(|x| same_text(&format!("{item} {x}"), text))
                        {
                            return Some((f as i32, i as i32, ty, d));
                        }
                    }
                }
            }
        }
        None
    }

    fn search_data_total(&self, text: &str) -> Option<usize> {
        let (rax, cax) = self.t.axes();
        let shown = (rax.contains(&Ax::Values) && self.t.col_grand)
            || (cax.contains(&Ax::Values) && self.t.row_grand);
        (0..self.t.data.len()).find(|&d| {
            shown
                && self.t.data.len() > 1
                && same_text(&format!("Total {}", self.t.data[d].caption), text)
        })
    }

    fn order(&self, f: i32) -> Vec<u32> {
        if f == -2 {
            (0..self.t.data.len() as u32).collect()
        } else if f >= 0 {
            display_order(self.t, self.c, f as usize)
        } else {
            Vec::new()
        }
    }

    fn fill_one(&self, terms: &mut [SxTerm], i: usize) -> Option<bool> {
        if terms[i].class == 6 {
            let prev = terms[i - 1].clone();
            let tm = &mut terms[i];
            tm.start = prev.start;
            tm.len = prev.len;
            tm.quoted = prev.quoted;
            tm.isxvd = prev.isxvd;
            tm.item = prev.item;
            tm.kind = 0;
            return Some(true);
        }
        let text = self.text(&terms[i])?;
        let (class, cand) = (terms[i].class, terms[i].cand);
        if cand & TERM_FIELD != 0 {
            if let Some(f) = self.field_named(&text) {
                terms[i].kind = TERM_FIELD;
                terms[i].isxvd = f;
                return Some(true);
            }
        }
        if class == 1 && cand & TERM_ITEM != 0 {
            if let Some((f, it)) = self.search_all(&text)? {
                terms[i].kind = TERM_ITEM;
                terms[i].isxvd = f;
                terms[i].item = it;
                return Some(true);
            }
        }

        if cand & TERM_SUB != 0 {
            if GRAND_WORDS.iter().any(|w| same_text(w, &text)) {
                terms[i].class = 6;
                terms[i].kind = 0;
                return Some(true);
            }
            if let Some((f, it, ty, data)) = self.search_sub(&text) {
                let tm = &mut terms[i];
                tm.kind = TERM_SUB;
                tm.isxvd = f;
                tm.item = it;

                tm.sub = if ty == 1 && data.is_none() { 0 } else { ty };
                tm.data = data;
                return Some(true);
            }
            if let Some(d) = self.search_data_total(&text) {
                let tm = &mut terms[i];
                tm.kind = TERM_SUB;
                tm.isxvd = -1;
                tm.item = 0;
                tm.sub = GRAND as u8;
                tm.data = Some(d);
                return Some(true);
            }
        }
        if class == 1 {
            return Some(false);
        }
        let prev = terms[i - 1].isxvd;
        if cand & TERM_SPECIAL != 0 {
            let mut position = false;
            let special = if same_text(&text, "All") {
                Some(ITEM_ALL)
            } else if same_text(&text, "Blank") {
                Some(ITEM_BLANK)
            } else if let Some(pos) = name_position(&text) {
                position = true;

                Some(
                    usize::try_from(pos)
                        .ok()
                        .and_then(|p| self.order(prev).get(p).copied())
                        .map_or(-1, |i| i as i32),
                )
            } else {
                None
            };
            if let Some(item) = special {
                terms[i].kind = if item == ITEM_ALL || item == ITEM_BLANK {
                    TERM_SPECIAL
                } else {
                    TERM_ITEM
                };
                terms[i].isxvd = prev;
                terms[i].item = item;
                terms[i].position = position;
                return Some(true);
            }
        }
        if cand & TERM_KEYWORD != 0 {
            if let Some(k) = KEYWORDS.iter().find(|k| same_text(k.0, &text)) {
                terms[i].kind = TERM_KEYWORD;
                terms[i].isxvd = prev;
                terms[i].sub = k.1;
                return Some(true);
            }
        }
        if cand & TERM_ITEM != 0 {
            if let Some(it) = self.search_item(prev, &text) {
                terms[i].kind = TERM_ITEM;
                terms[i].isxvd = prev;
                terms[i].item = it;
                return Some(true);
            }
        }
        Some(false)
    }

    fn fill_terms(&self, terms: &mut [SxTerm]) -> Option<()> {
        let n = terms.len();
        for i in 0..n {
            let next = if i + 1 < n { terms[i + 1].class } else { 1 };
            terms[i].cand = match terms[i].class {
                1 => {
                    let m = if next == 2 { 0 } else { TERM_ITEM };
                    match next {
                        4 => m,
                        1 => m | TERM_SUB | TERM_FIELD,
                        _ => m | TERM_FIELD,
                    }
                }
                2 | 5 => {
                    if terms[i].quoted {
                        TERM_ITEM
                    } else {
                        TERM_ITEM | TERM_SPECIAL
                    }
                }
                3 => TERM_KEYWORD,
                4 => TERM_ITEM,
                _ => return None,
            };
        }
        for i in 0..n {
            let mut j = i;
            while !self.fill_one(terms, i)? {
                let nx = j + 1;
                let bad = nx >= n
                    || terms[i].quoted
                    || terms[nx].quoted
                    || !matches!(terms[i].class, 1 | 4)
                    || !matches!(terms[nx].class, 1 | 4);
                if bad {
                    return None;
                }
                terms[nx].class = 6;
                terms[i].len = terms[nx].start + terms[nx].len - terms[i].start;
                j = nx;
            }
        }
        let refused = (1..n).any(|i| {
            terms[i].kind == TERM_SPECIAL
                && (terms[i - 1].class == 2 || terms.get(i + 1).is_some_and(|t| t.class == 2))
        });
        (!refused).then_some(())
    }

    fn place(&self, isxvd: i32) -> (u8, i32) {
        let (rax, cax) = self.t.axes();
        let target = if isxvd == -2 {
            Ax::Values
        } else {
            Ax::Field(isxvd as usize)
        };
        if let Some(p) = rax.iter().position(|a| *a == target) {
            return (1, p as i32);
        }
        if let Some(p) = cax.iter().position(|a| *a == target) {
            return (2, p as i32);
        }
        if isxvd >= 0 {
            if let Some(p) = self.t.pages.iter().position(|&f| f as i32 == isxvd) {
                return (4, p as i32);
            }
        }
        if isxvd == -2 && self.t.data.len() == 1 {
            return (8, 0);
        }
        (0, -1)
    }

    fn filt(fs: &mut Vec<RuleFilt>, (axis, dim): (u8, i32), field: i32) -> &mut RuleFilt {
        let k = match fs.iter().position(|f| f.axis == axis && f.dim == dim) {
            Some(k) => k,
            None => {
                fs.push(RuleFilt {
                    axis,
                    dim,
                    field,
                    items: Vec::new(),
                    mask: 0,
                    position: false,
                });
                fs.len() - 1
            }
        };
        &mut fs[k]
    }

    fn add_item(f: &mut RuleFilt, item: i32) {
        f.mask |= 1;
        if item == ITEM_ALL {
            f.items.clear();
            return;
        }
        let it = u32::try_from(item).unwrap_or(u32::MAX);
        if !f.items.contains(&it) {
            f.items.push(it);
        }
    }

    fn build_rule(&self, terms: &[SxTerm]) -> Option<Option<Vec<SelFilt>>> {
        let mut fs: Vec<RuleFilt> = Vec::new();

        let mut cur = -1i32;
        let mut lo = 0i64;
        let n = terms.len();
        let pos_of = |f: i32, item: i32| -> i64 {
            self.order(f)
                .iter()
                .position(|&x| i64::from(x) == i64::from(item))
                .map_or(-1, |p| p as i64)
        };
        for (k, tm) in terms.iter().enumerate() {
            match tm.class {
                1 if tm.kind == TERM_SUB && u16::from(tm.sub) == GRAND => {
                    if let Some(d) = tm.data {
                        let f = Self::filt(&mut fs, self.place(-2), -2);
                        Self::add_item(f, d as i32);
                    }
                }
                1 | 2 => {
                    let (mut kind, mut isxvd, mut item) = (tm.kind, tm.isxvd, tm.item);
                    if tm.class == 1 {
                        let mut alone =
                            kind == TERM_FIELD && (k + 1 == n || terms[k + 1].class == 1);

                        if alone && isxvd >= 0 {
                            if let Some(d) = self.t.data.iter().position(|d| d.src as i32 == isxvd)
                            {
                                kind = TERM_ITEM;
                                isxvd = -2;
                                item = d as i32;
                                alone = false;
                            }
                        }
                        cur = isxvd;
                        let f = Self::filt(&mut fs, self.place(cur), cur);
                        if alone {
                            if f.mask != 0 {
                                return None;
                            }
                            f.mask = 1;
                        }
                        if kind == TERM_FIELD {
                            continue;
                        }
                    }
                    lo = pos_of(cur, item);
                    let f = Self::filt(&mut fs, self.place(cur), cur);
                    f.position = tm.position;
                    if tm.sub == 0 {
                        Self::add_item(f, item);
                        continue;
                    }

                    f.mask |= 1 << tm.sub;
                    let mask = f.mask;
                    Self::add_item(f, item);
                    f.mask = mask;

                    if let Some(d) = tm.data {
                        let it = self.order(cur).get(d).map_or(-1, |&i| i as i32);
                        Self::add_item(f, it);
                    }
                }
                3 => {
                    let f = Self::filt(&mut fs, self.place(cur), cur);
                    if terms[k - 1].class != 3 {
                        f.mask = 0;
                    }
                    f.mask |= 1 << tm.sub;
                }
                4 | 5 => {
                    let hi = pos_of(cur, tm.item);
                    let (a, b) = if hi < lo { (hi, lo) } else { (lo, hi) };
                    lo = a;
                    let order = self.order(cur);
                    let f = Self::filt(&mut fs, self.place(cur), cur);
                    for p in a.max(0)..=b.min(order.len() as i64 - 1) {
                        Self::add_item(f, order[p as usize] as i32);
                    }
                }
                6 => {}
                _ => return None,
            }
        }
        Some(fs.iter().all(|f| self.scans(f)).then(|| {
            fs.into_iter()
                .filter(|f| f.axis == 1 || f.axis == 2)
                .map(|f| SelFilt {
                    axis: usize::from(f.axis - 1),
                    pos: f.dim as usize,
                    field: usize::try_from(f.field).ok(),
                    items: f.items,
                    mask: f.mask,
                })
                .collect()
        }))
    }

    fn scans(&self, f: &RuleFilt) -> bool {
        if f.position {
            return false;
        }
        match f.axis {
            1 | 2 => true,
            4 if f.items.is_empty() => f.mask & 1 != 0,
            4 => usize::try_from(f.field)
                .ok()
                .and_then(|k| self.t.fields[k].page_item)
                .is_some_and(|i| f.items.contains(&i)),
            8 => f.items.is_empty() || f.items.contains(&0),
            _ => false,
        }
    }
}

fn pivot_item_named(t: &PivotTable, c: &PivotCache, f: usize, item: &Value) -> Option<u32> {
    let caps = &t.fields[f].item_caps;
    if let Value::Text(b) = item {
        if let Some(x) = caps.iter().find(|x| same_text(&x.1, b)) {
            return Some(x.0);
        }
    }
    let items = &c.fields[f].items;
    let by_value = (0..items.len()).find(|&i| match (&items[i].value, item) {
        (Value::Text(a), Value::Text(b)) => same_text(a, b),
        (Value::Number(a), Value::Number(b)) => a == b,
        (Value::Bool(a), Value::Bool(b)) => a == b,
        _ => false,
    });
    let text = match item {
        Value::Text(s) => s.to_string(),
        Value::Number(n) => number_label(*n),
        _ => return by_value.map(|i| i as u32),
    };
    let calc = &t.fields[f].calc_items;
    by_value
        .or_else(|| (0..items.len()).find(|&i| same_text(&items[i].label, &text)))
        .or_else(|| {
            (0..calc.len())
                .find(|&j| same_text(&calc[j].name, &text))
                .map(|j| items.len() + j)
        })
        .map(|i| i as u32)
}

pub fn number_label(x: f64) -> String {
    xlcalc_fnlib::coerce::to_text(&Value::Number(x))
        .map(|t| t.to_string())
        .unwrap_or_default()
}

impl Model {
    pub fn pivot_data_cell(
        &self,
        ti: usize,
        data: &Value,
        pairs: &[(Value, Value)],
    ) -> Option<CellAddr> {
        let (lay, q) = self.pivot_query(ti)?;
        let (t, c) = (&q.table, &q.cache);
        let text_of = |v: &Value| match v {
            Value::Text(s) => Some(s.to_string()),
            Value::Number(n) => Some(number_label(*n)),
            _ => None,
        };

        let data_by_name = |name: &str| pivot_data_named(t, c, name);
        let d = data_by_name(&text_of(data)?)?;
        let (rax, cax) = t.axes();
        let axes = [&rax, &cax];
        let place =
            |a: Ax| (0..2).find_map(|x| axes[x].iter().position(|y| *y == a).map(|p| (x, p)));
        let mut fs: Vec<SelFilt> = Vec::new();
        let add =
            |fs: &mut Vec<SelFilt>, axis: usize, pos: usize, field: Option<usize>, item: u32| {
                match fs.iter_mut().find(|f| f.field == field && f.axis == axis) {
                    Some(f) if !f.items.contains(&item) => f.items.push(item),
                    Some(_) => {}
                    None => fs.push(SelFilt {
                        axis,
                        pos,
                        field,
                        items: vec![item],
                        mask: 1,
                    }),
                }
            };
        if let Some((x, p)) = place(Ax::Values) {
            add(&mut fs, x, p, None, d as u32);
        }
        for (f, item) in pairs {
            let Value::Text(fname) = f else { return None };

            let Some(fi) = (0..c.fields.len()).find(|&k| same_text(t.field_name(c, k), fname))
            else {
                if !same_text(fname, "Values") {
                    return None;
                }
                let dd = data_by_name(&text_of(item)?)?;
                match place(Ax::Values) {
                    Some((x, p)) => add(&mut fs, x, p, None, dd as u32),
                    None if dd == d => {}
                    None => return None,
                }
                continue;
            };
            let ii = pivot_item_named(t, c, fi, item)?;
            match place(Ax::Field(fi)) {
                Some((x, p)) => add(&mut fs, x, p, Some(fi), ii),

                None if t.fields[fi].orient == Orient::Page
                    && t.fields[fi].page_item == Some(ii) => {}
                None => return None,
            }
        }
        rule_cell(t, lay, [&rax, &cax], fs)
    }

    fn pivot_query(&self, ti: usize) -> Option<(&PivotLayout, &PivotQuery)> {
        let lay = self.pivot_layouts.get(ti)?;
        let q = lay.layout.as_ref()?.query.as_deref()?;
        Some((lay, q))
    }
}
