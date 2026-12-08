use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::{Arc, OnceLock};
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Text;
use xlcalc_formula::formula::Formula;

#[derive(Debug, Clone)]
pub struct NameDef {
    pub name: String,

    pub scope: Option<SheetId>,

    pub refers_to: String,

    pub formula: Arc<Formula>,

    pub def_info: Option<crate::legacy::DefInfo>,
}
impl NameDef {
    pub fn refresh_info(&mut self) {
        self.def_info = crate::legacy::definition_info(&self.refers_to);
    }

    pub fn host(&self) -> CellAddr {
        CellAddr::new(self.scope.unwrap_or(SheetId(0)), 0, 0)
    }
}

#[derive(Debug, Default)]
pub struct NameIndex {
    pub all: FxHashSet<String>,

    pub merged: FxHashMap<String, crate::legacy::DefInfo>,

    pub scoped: FxHashMap<(Option<SheetId>, String), crate::legacy::DefInfo>,

    pub volatile: Vec<String>,
}

#[derive(Default, Debug)]
pub struct Names {
    pub map: FxHashMap<(Option<SheetId>, Text), NameDef>,

    pub index: OnceLock<Arc<NameIndex>>,

    pub volatile_defs: usize,

    pub placeholders: FxHashMap<Text, Text>,

    pub deleted_scoped: rustc_hash::FxHashSet<(SheetId, Text)>,

    pub global_bound: FxHashMap<(SheetId, Text), Vec<Text>>,

    pub copy_stale: FxHashMap<(SheetId, Text), Vec<Text>>,

    pub hidden: std::collections::BTreeMap<String, String>,

    pub invisible: rustc_hash::FxHashSet<(Option<SheetId>, Text)>,

    pub macro_types: FxHashMap<(Option<SheetId>, Text), i32>,

    pub definitions: FxHashMap<(Option<SheetId>, Text), u32>,

    pub notes: FxHashMap<(Option<SheetId>, Text), NameNotes>,

    pub settled: rustc_hash::FxHashSet<(Option<SheetId>, Text)>,

    pub epoch: u64,
}

#[derive(Clone, Debug, Default)]
pub struct NameNotes {
    pub comment: String,
    pub shortcut: Option<String>,
}
impl Names {
    pub fn epoch(&self) -> u64 {
        self.epoch
    }

    pub fn macro_type(&self, key: &str, scope: Option<SheetId>) -> Option<i32> {
        self.macro_types.get(&(scope, key.into())).copied()
    }

    pub fn set_macro_type(&mut self, key: &str, scope: Option<SheetId>, t: Option<i32>) {
        self.epoch += 1;
        match t {
            Some(t) => {
                self.macro_types.insert((scope, key.into()), t);
            }
            None => {
                self.macro_types.remove(&(scope, key.into()));
            }
        }
    }

    pub fn definition_serial(&self, key: &str, scope: Option<SheetId>) -> u32 {
        let k = (scope, Text::from(key));
        self.definitions.get(&k).copied().unwrap_or(0)
    }

    pub fn note_definition(&mut self, key: &str, scope: Option<SheetId>) {
        self.epoch += 1;
        *self.definitions.entry((scope, key.into())).or_default() += 1;
    }

    pub fn notes(&self, key: &str, scope: Option<SheetId>) -> Option<&NameNotes> {
        self.notes.get(&(scope, key.into()))
    }

    pub fn notes_mut(&mut self, key: &str, scope: Option<SheetId>) -> &mut NameNotes {
        self.epoch += 1;
        self.notes.entry((scope, key.into())).or_default()
    }

    pub fn move_notes(&mut self, old: &str, new: &str, scope: Option<SheetId>) {
        self.epoch += 1;
        if let Some(n) = self.notes.remove(&(scope, old.into())) {
            self.notes.insert((scope, new.into()), n);
        }
    }

    pub fn get(&self, key: &str, scope: Option<SheetId>) -> Option<&NameDef> {
        let mut buf = [0u8; 64];
        let key: Text = match key.len() {
            n if key.is_ascii() && n <= buf.len() => {
                buf[..n].copy_from_slice(key.as_bytes());
                buf[..n].make_ascii_uppercase();
                Text::from(std::str::from_utf8(&buf[..n]).unwrap_or_default())
            }
            _ => Text::from(xlcalc_core::text::name_key(key)),
        };
        self.map.get(&(scope, key))
    }

    pub fn lookup(&self, key: &str, sheet: SheetId) -> Option<&NameDef> {
        self.get(key, Some(sheet)).or_else(|| self.get(key, None))
    }

    pub fn placeholder(&self, key: &str) -> Option<&Text> {
        self.placeholders
            .get(xlcalc_core::text::name_key(key).as_str())
    }

    pub fn note_placeholder(&mut self, key: &str, display: &Text) {
        if let std::collections::hash_map::Entry::Vacant(e) = self
            .placeholders
            .entry(Text::from(xlcalc_core::text::name_key(key)))
        {
            self.epoch += 1;
            e.insert(display.clone());
        }
    }

    pub fn insert(&mut self, mut def: NameDef) -> Option<NameDef> {
        self.epoch += 1;
        def.refresh_info();
        let key = (
            def.scope,
            Text::from(xlcalc_core::text::name_key(&def.name)),
        );
        self.settled.remove(&key);

        if !self.map.contains_key(&key) {
            self.invisible.remove(&key);
        }
        if let Some(s) = def.scope {
            self.deleted_scoped.remove(&(s, key.1.clone()));
            let bound = self.unbound_locals(&def, s);
            self.global_bound.insert((s, key.1.clone()), bound);
        }
        self.index = OnceLock::new();
        self.volatile_defs += usize::from(def.formula.volatile);
        let old = self.map.insert(key, def);
        self.volatile_defs -= usize::from(old.as_ref().is_some_and(|d| d.formula.volatile));
        old
    }

    pub fn volatile_defs(&self) -> usize {
        self.volatile_defs
    }

    pub fn mark_settled(&mut self, def: &NameDef) {
        let key = (
            def.scope,
            Text::from(xlcalc_core::text::name_key(&def.name)),
        );
        self.settled.insert(key);
    }

    pub fn is_settled(&self, def: &NameDef) -> bool {
        let key = (
            def.scope,
            Text::from(xlcalc_core::text::name_key(&def.name)),
        );
        self.settled.contains(&key)
    }

    pub fn index(&self) -> Arc<NameIndex> {
        let build = || {
            let mut out = NameIndex::default();
            for n in self.map.values() {
                let key = n.name.to_uppercase();
                out.all.insert(key.clone());
                if n.formula.volatile {
                    out.volatile.push(xlcalc_core::text::name_key(&n.name));
                }
                let Some((info, d1, multi)) = n.def_info.clone() else {
                    continue;
                };
                out.scoped
                    .entry((n.scope, key.clone()))
                    .or_insert_with(|| (info, d1.clone(), multi));
                match out.merged.get_mut(&key) {
                    Some((i, d, m)) => {
                        *i |= info;
                        *d = d.take().or(d1);
                        *m |= multi;
                    }
                    None => {
                        out.merged.insert(key, (info, d1, multi));
                    }
                }
            }
            Arc::new(out)
        };
        Arc::clone(self.index.get_or_init(build))
    }

    pub fn macro_keys(&self) -> FxHashSet<String> {
        self.macro_types
            .keys()
            .map(|(_, k)| k.to_string())
            .collect()
    }

    pub fn unbound_locals(&self, def: &NameDef, scope: SheetId) -> Vec<Text> {
        let mut out = Vec::new();
        xlcalc_formula::formula::walk(&def.formula.root, &mut |n| {
            if let xlcalc_formula::formula::Node::Name {
                key, sheet: None, ..
            } = n
            {
                if self.get(key, Some(scope)).is_none() && !out.contains(key) {
                    out.push(key.clone());
                }
            }
        });
        out
    }

    pub fn rebind(&mut self, scope: SheetId) {
        self.epoch += 1;
        let keys: Vec<Text> = self
            .map
            .keys()
            .filter(|(s, _)| *s == Some(scope))
            .map(|(_, k)| k.clone())
            .collect();
        for k in keys {
            let bound = self.unbound_locals(&self.map[&(Some(scope), k.clone())], scope);
            self.global_bound.insert((scope, k), bound);
        }
    }

    pub fn bound_global(&self, scope: SheetId, name: &str, key: &str) -> bool {
        self.global_bound
            .get(&(scope, Text::from(name)))
            .is_some_and(|v| v.iter().any(|k| &**k == key))
    }

    pub fn mark_copy_stale(&mut self, scope: SheetId, name: Text, keys: Vec<Text>) {
        self.epoch += 1;
        if keys.is_empty() {
            self.copy_stale.remove(&(scope, name));
        } else {
            self.copy_stale.insert((scope, name), keys);
        }
    }

    pub fn is_copy_stale(&self, scope: SheetId, name: &str, key: &str) -> bool {
        self.copy_stale
            .get(&(scope, Text::from(name)))
            .is_some_and(|v| v.iter().any(|k| &**k == key))
    }

    pub fn remove(&mut self, key: &str, scope: Option<SheetId>) -> Option<NameDef> {
        self.epoch += 1;
        self.invisible.remove(&(scope, Text::from(key)));
        self.notes.remove(&(scope, Text::from(key)));
        self.macro_types.remove(&(scope, Text::from(key)));
        if let Some(s) = scope {
            self.global_bound.remove(&(s, Text::from(key)));
            self.copy_stale.remove(&(s, Text::from(key)));
        }
        self.index = OnceLock::new();
        self.settled.remove(&(scope, Text::from(key)));
        let old = self.map.remove(&(scope, Text::from(key)));
        self.volatile_defs -= usize::from(old.as_ref().is_some_and(|d| d.formula.volatile));
        old
    }

    pub fn delete(&mut self, key: &str, scope: Option<SheetId>) -> Option<NameDef> {
        let d = self.remove(key, scope)?;
        if let Some(s) = scope {
            self.deleted_scoped.insert((s, Text::from(key)));
        }
        Some(d)
    }

    pub fn was_deleted(&self, key: &str, sheet: SheetId) -> bool {
        self.deleted_scoped.contains(&(sheet, Text::from(key)))
    }

    pub fn iter(&self) -> impl Iterator<Item = &NameDef> {
        self.map.values()
    }

    pub fn is_visible(&self, key: &str, scope: Option<SheetId>) -> bool {
        !self.invisible.contains(&(scope, Text::from(key)))
    }

    pub fn set_visible(&mut self, key: &str, scope: Option<SheetId>, visible: bool) {
        self.epoch += 1;
        let k = (scope, Text::from(key));
        if visible {
            self.invisible.remove(&k);
        } else if self.map.contains_key(&k) {
            self.invisible.insert(k);
        }
    }

    pub fn note_hidden(&mut self, name: &str) {
        if let std::collections::btree_map::Entry::Vacant(e) =
            self.hidden.entry(xlcalc_core::text::name_key(name))
        {
            self.epoch += 1;
            e.insert(name.to_string());
        }
    }

    pub fn has_hidden(&self, name: &str) -> bool {
        self.hidden.contains_key(&xlcalc_core::text::name_key(name))
    }

    pub fn hidden(&self) -> impl Iterator<Item = &str> {
        self.hidden.values().map(String::as_str)
    }

    pub fn hidden_get(&self, key: &str) -> Option<&str> {
        self.hidden.get(key).map(String::as_str)
    }

    pub fn delete_hidden(&mut self, key: &str) -> bool {
        self.epoch += 1;
        self.hidden.remove(key).is_some()
    }
}

impl crate::workbook::Model {
    pub fn pin_book_level(&mut self, key: &str, s: SheetId) {
        let dead = Some(xlcalc_formula::formula::SheetRef::Sheet(SheetId(0)));
        let map = |root: &xlcalc_formula::formula::Node| {
            let mut changed = false;
            let r = xlcalc_formula::formula::map_node(root, &mut |n| match n {
                xlcalc_formula::formula::Node::Name {
                    key: k,
                    display,
                    sheet: Some(xlcalc_formula::formula::SheetRef::Sheet(x)),
                } if *x == s && &**k == key => {
                    changed = true;
                    Some(xlcalc_formula::formula::Node::Name {
                        key: k.clone(),
                        display: display.clone(),
                        sheet: dead.clone(),
                    })
                }
                _ => None,
            });
            changed.then_some(r)
        };
        let fids: Vec<crate::workbook::FormulaId> = self.formula_ids().collect();
        for fid in fids {
            let f = self.formula(fid).formula.clone();
            if let Some(root) = map(&f.root) {
                self.formula_mut(fid).formula = Arc::new(Formula {
                    root,
                    volatile: f.volatile,
                    dynamic: f.dynamic.clone(),
                    summary: Default::default(),
                });
            }
        }
        let defs: Vec<NameDef> = self.names.iter().cloned().collect();
        for d in defs {
            if let Some(root) = map(&d.formula.root) {
                self.names.insert(NameDef {
                    def_info: None,
                    formula: Arc::new(Formula {
                        root,
                        volatile: d.formula.volatile,
                        dynamic: d.formula.dynamic.clone(),
                        summary: Default::default(),
                    }),
                    ..d
                });
            }
        }
    }
}
