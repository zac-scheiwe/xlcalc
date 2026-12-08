use super::pivot_data::*;
use super::pivot_query::*;
use super::Model;
use std::collections::HashMap;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;

impl PivotCache {
    pub fn sort_items(&mut self) {
        for (f, field) in self.fields.iter_mut().enumerate() {
            let mut order: Vec<usize> = (0..field.items.len()).collect();
            order.sort_by(|&a, &b| item_order(&field.items[a], &field.items[b]));
            let mut remap = vec![0u32; order.len()];
            for (new, &old) in order.iter().enumerate() {
                remap[old] = new as u32;
            }
            field.items = order.iter().map(|&p| field.items[p].clone()).collect();
            for row in &mut self.idx {
                if let Some(r) = remap.get(row[f] as usize) {
                    row[f] = *r;
                }
            }
        }
    }

    pub fn from_records(
        source: &str,
        sheet: SheetId,
        names: Vec<String>,
        rows: Vec<Vec<Value>>,
        label: impl Fn(&Value) -> String,
    ) -> PivotCache {
        let mut fields: Vec<CacheField> = names
            .into_iter()
            .map(|name| CacheField {
                name,
                items: Vec::new(),
                formula: None,
                format: None,
            })
            .collect();
        let mut maps: Vec<HashMap<Key, u32>> = fields.iter().map(|_| HashMap::new()).collect();
        let mut idx = Vec::with_capacity(rows.len());
        for rec in &rows {
            let ix = rec
                .iter()
                .enumerate()
                .map(|(i, v)| {
                    *maps[i].entry(key_of(v)).or_insert_with(|| {
                        fields[i].items.push(Item {
                            value: v.clone(),
                            label: label(v),
                            date: false,
                        });
                        (fields[i].items.len() - 1) as u32
                    })
                })
                .collect();
            idx.push(ix);
        }
        let mut c = PivotCache {
            source: source.to_string(),
            sheet,
            rect: Rect::new(
                0,
                0,
                rows.len() as u32,
                fields.len().saturating_sub(1) as u32,
            ),
            fields,
            records: rows,
            idx,
            orphaned: false,
            missing_limit: -1,
            refresh_open: false,
        };
        c.sort_items();
        c
    }

    pub fn read(model: &Model, source: &str, sheet: SheetId, rect: Rect) -> Option<PivotCache> {
        if rect.r1 <= rect.r0 {
            return None;
        }
        let ncols = (rect.c1 - rect.c0 + 1) as usize;

        let mut names: Vec<Option<String>> = (rect.c0..=rect.c1)
            .map(|c| {
                let t = model.display_text(CellAddr::new(sheet, rect.r0, c));
                (!t.is_empty()).then_some(t)
            })
            .collect();
        let mut taken: Vec<String> = Vec::with_capacity(ncols);
        let unique = |taken: &[String], base: &str| {
            let mut name = base.to_string();
            let mut n = 2;
            while taken.iter().any(|f| xlcalc_core::text::eq_ci(f, &name)) {
                name = format!("{base}{n}");
                n += 1;
            }
            name
        };
        for slot in names.iter_mut().flatten() {
            *slot = unique(&taken, slot);
            taken.push(slot.clone());
        }
        let mut fields: Vec<CacheField> = Vec::with_capacity(ncols);
        for (i, name) in names.into_iter().enumerate() {
            let name = name.unwrap_or_else(|| {
                let n = unique(&taken, &format!("Field{}", i + 1));
                taken.push(n.clone());
                n
            });
            let column = rect.c0 + i as u32;
            let first = model.number_format(CellAddr::new(sheet, rect.r0 + 1, column));
            let mixed = (rect.r0 + 2..=rect.r1)
                .any(|r| model.number_format(CellAddr::new(sheet, r, column)) != first);
            let general = mixed || first.eq_ignore_ascii_case("general");
            let format = (!general).then(|| first.to_string());
            fields.push(CacheField {
                name,
                items: Vec::new(),
                formula: None,
                format,
            });
        }
        let mut maps: Vec<HashMap<Key, u32>> = (0..ncols).map(|_| HashMap::new()).collect();
        let mut records = Vec::new();
        let mut idx = Vec::new();
        for r in rect.r0 + 1..=rect.r1 {
            let mut rec = Vec::with_capacity(ncols);
            let mut ix = Vec::with_capacity(ncols);
            for (i, c) in (rect.c0..=rect.c1).enumerate() {
                let addr = CellAddr::new(sheet, r, c);
                let v = model.value(addr);
                let v = match v {
                    Value::Array(_) | Value::Lambda(_) => Value::Blank,
                    other => other,
                };
                let k = key_of(&v);
                let at = *maps[i].entry(k).or_insert_with(|| {
                    let label = model.display_text(addr);
                    let date = matches!(v, Value::Number(_))
                        && xlcalc_numfmt::NumberFormat::parse(model.number_format(addr))
                            .is_ok_and(|n| n.is_date());
                    fields[i].items.push(Item {
                        value: v.clone(),
                        label,
                        date,
                    });
                    (fields[i].items.len() - 1) as u32
                });
                rec.push(v);
                ix.push(at);
            }
            records.push(rec);
            idx.push(ix);
        }
        let mut c = PivotCache {
            source: source.to_string(),
            sheet,
            rect,
            fields,
            records,
            idx,
            orphaned: false,
            missing_limit: -1,
            refresh_open: false,
        };
        c.sort_items();
        Some(c)
    }
}

impl PivotTable {
    pub fn create(name: &str, cache: usize, nfields: usize) -> PivotTable {
        PivotTable {
            name: name.to_string(),
            cache,
            fields: vec![PtField::default(); nfields],
            rows: Vec::new(),
            cols: Vec::new(),
            pages: Vec::new(),
            page_over: false,
            page_wrap: 0,
            data: Vec::new(),
            form: Form::Compact,
            row_grand: true,
            col_grand: true,
            repeat_all: false,
            item_selection: true,
            style: "PivotStyleLight16".to_string(),
            style_flags: [true, true, false, false, true],
            row_caption: None,
            col_caption: None,
            ranges: Ranges::default(),
            opts: Opts::default(),
        }
    }

    pub fn row_columns(&self, rax: &[Ax]) -> (Vec<u32>, Vec<u32>) {
        let per_field = rax
            .iter()
            .any(|a| matches!(a, Ax::Field(f) if self.fields[*f].form.is_some()));
        let form_of = |a: &Ax| match a {
            Ax::Field(f) => self.eff_form(*f),
            Ax::Values => self.form,
        };
        let mut cols = Vec::new();
        let mut ind = Vec::new();
        for k in 0..rax.len() {
            let (c, i) = if !per_field {
                if self.form == Form::Compact {
                    (0, k as u32)
                } else {
                    (k as u32, 0)
                }
            } else if k == 0 {
                (0, 0)
            } else if form_of(&rax[k - 1]) == Form::Compact {
                (cols[k - 1], ind[k - 1] + 1)
            } else {
                (cols[k - 1] + 1, 0)
            };
            cols.push(c);
            ind.push(i);
        }
        (cols, ind)
    }

    pub fn page_grid(&self) -> (u32, u32) {
        let n = self.pages.len() as u32;
        let w = self.page_wrap;
        if n == 0 {
            return (0, 0);
        }
        if self.page_over {
            let cols = if w == 0 { n } else { w.min(n) };
            (n.div_ceil(cols), cols)
        } else {
            let rows = if w == 0 { n } else { w.min(n) };
            (rows, n.div_ceil(rows))
        }
    }

    pub fn set_orient(&mut self, field: usize, orient: Orient) {
        let placed = match orient {
            Orient::Row => self.rows.contains(&Ax::Field(field)),
            Orient::Column => self.cols.contains(&Ax::Field(field)),
            Orient::Page => self.pages.contains(&field),
            Orient::Hidden | Orient::Data => false,
        };
        if placed && self.fields[field].orient == orient {
            return;
        }
        self.rows.retain(|a| *a != Ax::Field(field));
        self.cols.retain(|a| *a != Ax::Field(field));
        self.pages.retain(|f| *f != field);
        self.fields[field].orient = orient;
        match orient {
            Orient::Row => self.rows.push(Ax::Field(field)),
            Orient::Column => self.cols.push(Ax::Field(field)),

            Orient::Page => self.pages.insert(0, field),
            Orient::Hidden | Orient::Data => {}
        }
    }

    pub fn add_data(&mut self, d: DataField) {
        self.data.push(d);
        if self.data.len() == 2
            && !self.rows.contains(&Ax::Values)
            && !self.cols.contains(&Ax::Values)
        {
            self.cols.push(Ax::Values);
        }
    }
}

impl Model {
    pub fn pivot_data_format(&self, t: &PivotTable, c: &PivotCache, d: usize) -> String {
        let df = &t.data[d];
        if let Some(f) = &df.numfmt {
            return f.clone();
        }
        if matches!(df.show.kind, 3 | 4 | 6 | 7 | 8 | 10 | 11 | 12 | 13) {
            return "0.00%".to_string();
        }
        let at = CellAddr::new(c.sheet, c.rect.r0 + 1, c.rect.c0 + df.src as u32);
        self.number_format(at).to_string()
    }

    pub fn pivot_add(&mut self, table: PivotTable, place: PivotLayout) -> usize {
        self.doc.pivots.tables.push(table);
        self.pivot_layouts.push(place);
        self.doc.pivots.tables.len() - 1
    }

    pub fn pivot_set_layout(&mut self, ti: usize, mut place: PivotLayout) {
        if let Some(r) = place.layout.as_mut().filter(|r| r.query.is_none()) {
            r.query = self.pivot_query_of(ti);
        }
        self.pivot_layouts[ti] = place;
    }

    fn pivot_query_of(&self, ti: usize) -> Option<std::sync::Arc<PivotQuery>> {
        let t = &self.doc.pivots.tables[ti];
        let cache = self.doc.pivots.caches.get(t.cache).map(|c| {
            if t.fields.iter().any(|f| f.group.is_some()) {
                let mut g = c.grouped(t);
                g.records = Vec::new();
                g.idx = Vec::new();
                g
            } else {
                c.without_records()
            }
        });
        cache.map(|cache| {
            std::sync::Arc::new(PivotQuery {
                table: t.clone(),
                cache,
            })
        })
    }

    pub fn pivot_forget(&mut self, ti: usize, orphan: bool) {
        self.pivot_layouts.remove(ti);
        let cache = self.doc.pivots.tables.remove(ti).cache;
        if orphan && !self.doc.pivots.tables.iter().any(|t| t.cache == cache) {
            if let Some(c) = self.doc.pivots.caches.get_mut(cache) {
                c.orphaned = true;
            }
        }
    }
}
