use super::pivot_data::{CacheField, Item};
use super::slicer_data::*;
use super::Model;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::Value;

pub fn same(a: &str, b: &str) -> bool {
    a.to_lowercase() == b.to_lowercase()
}

impl Model {
    pub fn pivot_item_name(&self, field: &CacheField, item: &Item) -> String {
        let n = match &item.value {
            Value::Blank => return "(blank)".into(),
            Value::Text(t) if t.is_empty() => return "(blank)".into(),
            Value::Number(n) => *n,
            _ => return item.label.clone(),
        };
        let code = match &field.format {
            Some(code) => code.clone(),
            None if !item.date => return xlcalc_core::number::format_general(n),
            None if n.trunc() == 0.0 => "h:mm:ss AM/PM".into(),
            None if n.fract() == 0.0 => self.locale.short_date_format.clone(),
            None => format!("{} h:mm", self.locale.short_date_format),
        };
        xlcalc_numfmt::NumberFormat::parse(&code)
            .ok()
            .and_then(|f| {
                f.format(&item.value, &self.locale, self.settings.date_system)
                    .ok()
            })
            .map_or_else(|| item.label.clone(), |r| r.text)
    }

    pub fn slicer_item_label(&self, c: &SlicerCache, field: &CacheField, k: usize) -> String {
        let caption = self.doc.slicer_captions(c).into_iter().find(|x| x.0 == k);
        caption.map_or_else(|| self.pivot_item_name(field, &field.items[k]), |x| x.1)
    }

    pub fn slicer_reload_cells(&mut self, sheet: SheetId, areas: &[Rect]) {
        for i in 0..self.doc.slicer_caches.len() {
            let c = &self.doc.slicer_caches[i];
            if c.pivot || c.timeline.is_some() {
                continue;
            }
            let Some(t) = self.table_by_name(&c.table).filter(|t| t.sheet == sheet) else {
                continue;
            };
            let Some(col) = t.columns.iter().position(|x| same(x, &c.field)) else {
                continue;
            };
            let col = t.rect.c0 + col as u32;
            let r0 = t.rect.r0 + u32::from(t.headers);
            let r1 = t.rect.r1.saturating_sub(u32::from(t.totals));
            let touched = areas
                .iter()
                .any(|a| a.c0 <= col && col <= a.c1 && a.r0 <= r1 && r0 <= a.r1);
            if touched {
                self.doc.slicer_reload(i);
            }
        }
    }

    pub fn slicer_off(&self, i: usize) -> Vec<String> {
        let Some(c) = self.doc.slicer_caches.get(i) else {
            return Vec::new();
        };
        if !c.pivot {
            return c.off.clone();
        }
        let Some(t) = self
            .doc
            .pivots
            .tables
            .iter()
            .find(|t| same(&t.name, &c.table))
        else {
            return Vec::new();
        };
        let Some(cache) = self.doc.pivots.caches.get(t.cache) else {
            return Vec::new();
        };
        let Some(fi) = cache.fields.iter().position(|f| same(&f.name, &c.field)) else {
            return Vec::new();
        };
        let hidden = t
            .fields
            .get(fi)
            .map(|f| f.hidden.clone())
            .unwrap_or_default();
        hidden
            .into_iter()
            .filter_map(|h| {
                let field = &cache.fields[fi];
                (h < field.items.len()).then(|| self.slicer_item_label(c, field, h))
            })
            .collect()
    }
}

#[derive(Debug, Default, PartialEq)]
pub struct SlicerGone {
    pub names: Vec<String>,
    pub shapes: Vec<(SheetId, u32)>,
}

impl Model {
    pub fn slicers_drop_sheet(&mut self, sheet: SheetId) -> SlicerGone {
        for c in &mut self.doc.slicer_caches {
            c.slicers.retain(|s| s.sheet != sheet);
        }
        let gone = |m: &Model, c: &SlicerCache| {
            if c.pivot {
                m.doc
                    .pivots
                    .tables
                    .iter()
                    .position(|t| same(&t.name, &c.table))
                    .is_some_and(|ti| m.pivot_layouts[ti].sheet == sheet)
            } else {
                m.tables
                    .iter()
                    .find(|t| same(&t.name, &c.table))
                    .is_some_and(|t| t.sheet == sheet)
            }
        };
        let mut out = SlicerGone::default();
        while let Some(i) =
            (0..self.doc.slicer_caches.len()).find(|&i| gone(self, &self.doc.slicer_caches[i]))
        {
            if let Some(g) = self.doc.slicer_cache_take(i) {
                out.names.extend(g.names);
                out.shapes.extend(g.shapes);
            }
        }
        out
    }
}
impl crate::doc::DocData {
    pub fn slicer_reload(&mut self, i: usize) {
        let Some(c) = self.slicer_caches.get(i) else {
            return;
        };
        let loaded = Loaded {
            lists: self.custom_lists.clone(),
            captions: if c.pivot {
                self.slicer_captions(c)
            } else {
                Vec::new()
            },
        };
        self.slicer_caches[i].loaded = loaded;
    }

    pub fn slicer_reload_all(&mut self) {
        for i in 0..self.slicer_caches.len() {
            self.slicer_reload(i);
        }
    }

    pub fn slicer_reload_pivot(&mut self, name: &str) {
        for i in 0..self.slicer_caches.len() {
            let c = &self.slicer_caches[i];
            if c.pivot && c.pivots.iter().any(|p| same(p, name)) {
                self.slicer_reload(i);
            }
        }
    }

    pub fn slicer_reload_table(&mut self, name: &str) {
        for i in 0..self.slicer_caches.len() {
            let c = &self.slicer_caches[i];
            if !c.pivot && c.timeline.is_none() && same(&c.table, name) {
                self.slicer_reload(i);
            }
        }
    }

    pub fn slicer_loads(&self) -> Vec<Loaded> {
        self.slicer_caches
            .iter()
            .map(|c| c.loaded.clone())
            .collect()
    }

    pub fn restore_slicer_loads(&mut self, loads: Vec<Loaded>) {
        for (c, l) in self.slicer_caches.iter_mut().zip(loads) {
            c.loaded = l;
        }
    }

    pub fn slicer_captions(&self, c: &SlicerCache) -> Vec<(usize, String)> {
        let tables = &self.pivots.tables;
        let Some(fi) = tables
            .iter()
            .find(|t| same(&t.name, &c.table))
            .and_then(|t| self.pivots.caches.get(t.cache))
            .and_then(|cache| cache.fields.iter().position(|f| same(&f.name, &c.field)))
        else {
            return Vec::new();
        };
        let mut out: Vec<(usize, String)> = Vec::new();
        for p in &c.pivots {
            let field = tables
                .iter()
                .find(|t| same(&t.name, p))
                .and_then(|t| t.fields.get(fi));
            for (k, caption) in field.into_iter().flat_map(|f| &f.item_caps) {
                if !out.iter().any(|x| x.0 == *k as usize) {
                    out.push((*k as usize, caption.clone()));
                }
            }
        }
        out
    }

    pub fn slicer_pivot_remove(&mut self, i: usize, pivot: &str) {
        if let Some(c) = self.slicer_caches.get_mut(i) {
            c.pivots.retain(|p| !same(p, pivot));
        }
    }

    pub fn slicer_rename(&mut self, i: usize, j: usize, name: &str) -> Result<(), SlicerError> {
        let taken = self.slicer_caches.iter().enumerate().any(|(ci, c)| {
            c.slicers
                .iter()
                .enumerate()
                .any(|(si, s)| (ci, si) != (i, j) && same(&s.name, name))
        });
        if name.is_empty() || taken {
            return Err(SlicerError::Invalid);
        }
        let s = self
            .slicer_caches
            .get_mut(i)
            .and_then(|c| c.slicers.get_mut(j))
            .ok_or(SlicerError::BadIndex)?;
        s.name = name.to_string();
        let (sheet, shape) = (s.sheet, s.shape);
        if let Some(sh) = self.drawing_mut(sheet).get_mut(shape) {
            sh.name = name.to_string();
        }
        Ok(())
    }

    pub fn slicer_cache_take(&mut self, i: usize) -> Option<SlicerGone> {
        if i >= self.slicer_caches.len() {
            return None;
        }
        let c = self.slicer_caches.remove(i);
        Some(SlicerGone {
            names: vec![c.name],
            shapes: c.slicers.iter().map(|s| (s.sheet, s.shape)).collect(),
        })
    }

    pub fn slicers_drop_shapes(&mut self, sheet: SheetId, gone: &[u32]) -> SlicerGone {
        let mut out = SlicerGone::default();
        let mut i = 0;
        while let Some(c) = self.slicer_caches.get_mut(i) {
            let before = c.slicers.len();
            c.slicers
                .retain(|s| s.sheet != sheet || !gone.contains(&s.shape));
            if c.timeline.is_none() && before > 0 && c.slicers.is_empty() {
                let c = self.slicer_caches.remove(i);
                out.names.push(c.name);
            } else {
                i += 1;
            }
        }
        out
    }

    pub fn slicers_drop_table(&mut self, name: &str) -> SlicerGone {
        let mut out = SlicerGone::default();
        while let Some(i) = self
            .slicer_caches
            .iter()
            .position(|c| !c.pivot && same(&c.table, name))
        {
            if let Some(g) = self.slicer_cache_take(i) {
                out.names.extend(g.names);
                out.shapes.extend(g.shapes);
            }
        }
        out
    }

    pub fn slicer_locked(&self, s: &Slicer) -> bool {
        self.drawing(s.sheet)
            .and_then(|d| d.get(s.shape))
            .is_none_or(|sh| sh.locked)
    }

    pub fn slicer_position_locked(&self, sheet: SheetId, shape: u32) -> bool {
        self.slicer_caches
            .iter()
            .flat_map(|c| &c.slicers)
            .any(|s| s.sheet == sheet && s.shape == shape && s.position_locked)
    }

    pub fn slicer_clip(&self, sheet: SheetId, shape: u32) -> Option<SlicerClip> {
        self.slicer_caches
            .iter()
            .enumerate()
            .find_map(|(index, c)| {
                let slicer = c
                    .slicers
                    .iter()
                    .find(|s| s.sheet == sheet && s.shape == shape)?
                    .clone();
                let mut cache = c.clone();
                cache.slicers.clear();
                Some(SlicerClip {
                    index,
                    cache,
                    slicer,
                })
            })
    }
}
