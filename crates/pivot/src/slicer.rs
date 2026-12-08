use xlcalc_calc::host::BookRef;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::dfrtree::xls_qsort;
use xlcalc_core::text::collate_compare;
use xlcalc_core::{Value, XlError};
use xlcalc_model::slicer_layout::{header_ascent, SlicerBox};
use xlcalc_model::workbook::pivot_data::PivotCache;
use xlcalc_model::workbook::slicer_model::same;
use xlcalc_model::workbook::Model;

use std::cmp::Ordering;
use std::collections::hash_map::Entry;
use std::collections::HashMap;
use xlcalc_model::workbook::slicer_data::SlicerCache;

pub const BUILTIN_LISTS: [&str; 8] = [
    "Mon,Tue,Wed,Thu,Fri,Sat,Sun",
    "Monday,Tuesday,Wednesday,Thursday,Friday,Saturday,Sunday",
    "Jan,Feb,Mar,Apr,May,Jun,Jul,Aug,Sep,Oct,Nov,Dec",
    "January,February,March,April,May,June,July,August,September,October,November,December",
    "Mon,Tue,Wed,Thu,Fri,Sat,Sun",
    "Monday,Tuesday,Wednesday,Thursday,Friday,Saturday,Sunday",
    "Jan,Feb,Mar,Apr,May,Jun,Jul,Aug,Sept,Oct,Nov,Dec",
    "January,February,March,April,May,June,July,August,September,October,November,December",
];

struct Item {
    text: String,
    value: Value,
    data: bool,
}

fn same_entry(a: &str, b: &str) -> bool {
    a.chars().count() == b.chars().count()
        && a.chars()
            .zip(b.chars())
            .all(|(x, y)| x == y || xlcalc_core::text::equal_ignoring_accents(x, y))
}

fn list_cmp(a: &str, b: &str, lists: &[Vec<&str>]) -> Option<Ordering> {
    let place = |list: &[&str], s: &str| list.iter().rposition(|x| same_entry(x, s));
    let mut listed = false;
    for list in lists.iter().rev() {
        if let Some(x) = place(list, a) {
            listed = true;
            if let Some(y) = place(list, b) {
                return Some(x.cmp(&y));
            }
        }
    }
    if listed {
        return Some(Ordering::Less);
    }
    lists
        .iter()
        .any(|l| place(l, b).is_some())
        .then_some(Ordering::Greater)
}

fn smart_lists(on: bool, user: &[Vec<String>]) -> Vec<Vec<&str>> {
    if !on {
        return Vec::new();
    }
    BUILTIN_LISTS
        .iter()
        .map(|l| l.split(',').collect())
        .chain(user.iter().map(|l| l.iter().map(String::as_str).collect()))
        .collect()
}

fn drop_down_bucket(text: &str) -> usize {
    let upper = |u: u16| {
        let c = char::from_u32(u32::from(u));
        let mut up = c.into_iter().flat_map(char::to_uppercase);
        match (up.next(), up.next()) {
            (Some(x), None) => u16::try_from(u32::from(x)).unwrap_or(u),
            _ => u,
        }
    };
    let units: Vec<u16> = text.encode_utf16().collect();
    match (units.first(), units.last()) {
        (Some(&f), Some(&l)) => (usize::from(upper(f)) + usize::from(upper(l)) + units.len()) % 500,
        _ => 0,
    }
}

fn item_cmp(a: &Item, b: &Item, lists: &[Vec<&str>]) -> Ordering {
    let rank = |v: &Value| match v {
        Value::Text(_) => 1,
        Value::Bool(_) => 2,
        Value::Error(_) => 3,
        _ => 0,
    };
    match (&a.value, &b.value) {
        (Value::Number(x), Value::Number(y)) => x
            .total_cmp(y)
            .then_with(|| collate_compare(&a.text, &b.text)),
        (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
        (Value::Error(x), Value::Error(y)) => x.cmp(y),
        (Value::Text(_), Value::Text(_)) => {
            list_cmp(&a.text, &b.text, lists).unwrap_or_else(|| collate_compare(&a.text, &b.text))
        }

        (Value::Bool(x), Value::Error(XlError::NULL)) => x.cmp(&false),
        (Value::Error(XlError::NULL), Value::Bool(y)) => false.cmp(y),
        (x, y) => rank(x).cmp(&rank(y)),
    }
}

struct PivotItem {
    at: usize,
    index: usize,
    item: xlcalc_model::workbook::pivot_data::Item,
}

fn pivot_value_cmp(
    a: &xlcalc_model::workbook::pivot_data::Item,
    b: &xlcalc_model::workbook::pivot_data::Item,
    lists: &[Vec<&str>],
) -> Ordering {
    match (&a.value, &b.value) {
        (Value::Text(x), Value::Text(y)) => {
            list_cmp(x, y, lists).unwrap_or_else(|| collate_compare(x, y))
        }
        (Value::Error(x), Value::Error(y)) => y.cmp(x),
        _ => xlcalc_model::workbook::pivot_query::item_order(a, b),
    }
}

pub fn cache_name(field: &str) -> String {
    let f: String = field
        .chars()
        .map(|c| {
            if c.is_alphanumeric() || c == '_' {
                c
            } else {
                '_'
            }
        })
        .collect();
    format!("Slicer_{f}")
}

pub fn slicer_items(book: BookRef<'_>, i: usize) -> Vec<String> {
    slicer_items_data(book, i)
        .into_iter()
        .map(|(s, _)| s)
        .collect()
}
pub fn slicer_items_data(book: BookRef<'_>, i: usize) -> Vec<(String, bool)> {
    let Some(c) = book
        .model
        .doc()
        .slicer_caches
        .get(i)
        .filter(|c| c.timeline.is_none())
    else {
        return Vec::new();
    };
    if !c.pivot {
        return table_slicer_items(book, c);
    }
    pivot_slicer_items(book.model, c)
}

pub fn table_slicer_items(book: BookRef<'_>, c: &SlicerCache) -> Vec<(String, bool)> {
    let Some(t) = book.model.table_by_name(&c.table) else {
        return Vec::new();
    };
    let Some(col) = t.columns.iter().position(|x| same(x, &c.field)) else {
        return Vec::new();
    };
    let r0 = t.rect.r0 + u32::from(t.headers);
    let r1 = t.rect.r1.saturating_sub(u32::from(t.totals));
    let shown = rows_passing_others(book, t.sheet, &t.name, col as u32);
    let mut items: Vec<Item> = Vec::new();
    let mut index: HashMap<String, usize> = HashMap::new();
    let mut blank: Option<bool> = None;
    if r0 <= r1 {
        for r in r0..=r1 {
            let a = CellAddr::new(t.sheet, r, t.rect.c0 + col as u32);
            let data = shown.get((r - r0) as usize).copied().unwrap_or(true);
            let text = book.filter_text(a).trim().to_string();
            if text.is_empty() {
                blank = Some(blank.unwrap_or(false) | data);
                continue;
            }
            match index.entry(text.to_lowercase()) {
                Entry::Occupied(e) => items[*e.get()].data |= data,
                Entry::Vacant(e) => {
                    e.insert(items.len());
                    items.push(Item {
                        value: book.value(a),
                        text,
                        data,
                    });
                }
            }
        }
    }
    let lists = smart_lists(c.custom_lists, &c.loaded.lists);

    items.sort_by(|a, b| {
        drop_down_bucket(&a.text)
            .cmp(&drop_down_bucket(&b.text))
            .then_with(|| collate_compare(&a.text, &b.text))
    });

    let to_end = c.cross == 2;
    xls_qsort(&mut items, |a, b| {
        match (to_end && a.data != b.data, a.data) {
            (true, true) => Ordering::Less,
            (true, false) => Ordering::Greater,
            _ => {
                let o = item_cmp(a, b, &lists).then(Ordering::Less);
                if c.sort == 3 {
                    o.reverse()
                } else {
                    o
                }
            }
        }
    });
    let mut out: Vec<(String, bool)> = items.into_iter().map(|i| (i.text, i.data)).collect();
    if let Some(data) = blank {
        let mut at = out.len();
        if c.cross != 1 && data {
            while at > 0 && !out[at - 1].1 {
                at -= 1;
            }
        }
        out.insert(at, ("(blank)".into(), data));
    }
    out
}

pub fn rows_passing_others(book: BookRef<'_>, sheet: SheetId, name: &str, col: u32) -> Vec<bool> {
    let Some(f) = book
        .model
        .views
        .get(&sheet)
        .and_then(|v| v.filters.iter().find(|f| f.table.as_deref() == Some(name)))
    else {
        return Vec::new();
    };
    let Some(rect) = book.model.filter_rect(sheet, f) else {
        return Vec::new();
    };
    let mut ok = vec![true; (rect.r1 - rect.r0) as usize];
    for (&field, cc) in f.crit.iter().filter(|(&k, _)| k != col) {
        if let Some(p) = book.field_pass(sheet, rect, field, cc, None) {
            for (o, x) in ok.iter_mut().zip(p) {
                *o &= x;
            }
        }
    }
    ok
}

pub fn slicer_item_width(book: BookRef<'_>, i: usize, j: usize) -> Option<i64> {
    let s = book.model.doc().slicer_caches.get(i)?.slicers.get(j)?;
    let shape = book.model.doc().drawing(s.sheet)?.get(s.shape)?;
    let layout = SlicerBox {
        rect: book.model.shape_rect_emu(s.sheet, &shape.pos),
        header: s.header,
        ascent: header_ascent(&book.model.base_style().font),
        columns: i64::from(s.columns),
        items: slicer_items(book, i).len() as i64,
        row_height: s.row_h,
    };
    Some(layout.item_width())
}

pub fn pivot_slicer_items(model: &Model, c: &SlicerCache) -> Vec<(String, bool)> {
    let tables = &model.doc().pivots.tables;
    let Some(cache) = tables
        .iter()
        .find(|t| same(&t.name, &c.table))
        .and_then(|t| model.doc().pivots.caches.get(t.cache))
    else {
        return Vec::new();
    };
    let Some(fi) = cache.fields.iter().position(|f| same(&f.name, &c.field)) else {
        return Vec::new();
    };
    let items = &cache.fields[fi].items;
    let caption = |k: usize| {
        c.loaded
            .captions
            .iter()
            .find(|x| x.0 == k)
            .map(|x| x.1.as_str())
    };

    let mut first = vec![usize::MAX; items.len()];
    for (r, row) in cache.idx.iter().enumerate() {
        if let Some(f) = row.get(fi).and_then(|k| first.get_mut(*k as usize)) {
            *f = (*f).min(r);
        }
    }
    let mut numbered: Vec<usize> = (0..items.len()).collect();
    numbered.sort_by_key(|&k| (first[k], k));
    let keys: Vec<PivotItem> = numbered
        .into_iter()
        .enumerate()
        .map(|(index, at)| PivotItem {
            index,
            at,
            item: match caption(at) {
                Some(cap) => xlcalc_model::workbook::pivot_data::Item {
                    value: Value::text(cap),
                    label: cap.to_string(),
                    date: false,
                },
                None => items[at].clone(),
            },
        })
        .collect();
    let lists = smart_lists(c.custom_lists, &c.loaded.lists);
    let ghost_last = |k: &PivotItem| !c.show_all && first[k.at] == usize::MAX;
    let mut order: Vec<&PivotItem> = keys.iter().collect();
    xls_qsort(&mut order, |a, b| {
        ghost_last(a).cmp(&ghost_last(b)).then_with(|| {
            let o = pivot_value_cmp(&a.item, &b.item, &lists).then(a.index.cmp(&b.index));
            if c.sort == 3 {
                o.reverse()
            } else {
                o
            }
        })
    });
    let data = pivot_items_with_data(model, c, cache, fi);

    if c.cross == 2 || c.cross == 4 {
        order.sort_by_key(|k| !data[k.at]);
    }
    order
        .into_iter()
        .map(|k| {
            let name = model.slicer_item_label(c, &cache.fields[fi], k.at);
            (name, data[k.at])
        })
        .collect()
}

pub fn pivot_items_with_data(
    model: &Model,
    c: &SlicerCache,
    cache: &PivotCache,
    fi: usize,
) -> Vec<bool> {
    let mut pass = vec![true; cache.idx.len()];
    for t in c
        .pivots
        .iter()
        .filter_map(|p| model.doc().pivots.tables.iter().find(|t| same(&t.name, p)))
    {
        let grouped = cache.grouped(t);
        let mut hidden = crate::pivot::effective_hidden(t, &grouped).hard;

        for s in &model.doc().slicer_caches {
            if s.pivot && s.pivots.iter().any(|p| same(p, &t.name)) {
                let g = cache.fields.iter().position(|f| same(&f.name, &s.field));
                if let Some(g) = g.filter(|&g| g < t.fields.len()) {
                    hidden[g].clone_from(&t.fields[g].hidden);
                }
            }
        }
        if let Some(own) = hidden.get_mut(fi) {
            own.clear();
        }
        for (r, p) in pass.iter_mut().enumerate() {
            *p &= grouped.idx.get(r).is_none_or(|row| {
                hidden
                    .iter()
                    .zip(row)
                    .all(|(h, &k)| !h.contains(&(k as usize)))
            });
        }
    }
    let mut data = vec![false; cache.fields[fi].items.len()];
    for (row, _) in cache.idx.iter().zip(&pass).filter(|(_, &p)| p) {
        if let Some(d) = row.get(fi).and_then(|&k| data.get_mut(k as usize)) {
            *d = true;
        }
    }
    data
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn drop_down_bucket_takes_the_ends_and_the_length() {
        assert_eq!(drop_down_bucket(""), 0);
        assert_eq!(drop_down_bucket("a"), 65 + 65 + 1);
        assert_eq!(drop_down_bucket("Mar"), drop_down_bucket("mXr"));
    }

    #[test]
    fn list_cmp_asks_the_newest_common_list() {
        let user = vec![vec!["zeta".to_string(), "alpha".to_string()]];
        let lists = smart_lists(true, &user);
        assert_eq!(list_cmp("ZETA", "\u{e1}lpha", &lists), Some(Ordering::Less));
        assert_eq!(list_cmp("beta", "alpha", &lists), Some(Ordering::Greater));
        assert_eq!(list_cmp("beta", "gamma", &lists), None);

        assert_eq!(list_cmp("Monday", "Jan", &lists), Some(Ordering::Less));
        assert_eq!(list_cmp("Jan", "Monday", &lists), Some(Ordering::Less));
        assert!(smart_lists(false, &user).is_empty());
    }

    #[test]
    fn pivot_values_order_errors_from_the_highest_code() {
        let item = |value| xlcalc_model::workbook::pivot_data::Item {
            value,
            label: String::new(),
            date: false,
        };
        let na = item(Value::Error(XlError::NA));
        let null = item(Value::Error(XlError::NULL));
        assert_eq!(pivot_value_cmp(&na, &null, &[]), Ordering::Less);
        assert_eq!(
            pivot_value_cmp(&item(Value::Bool(true)), &na, &[]),
            Ordering::Less
        );
    }
}
