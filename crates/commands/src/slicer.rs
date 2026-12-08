use xlcalc::Workbook;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::SheetId;
use xlcalc_core::dfrtree::xls_qsort;
use xlcalc_core::text::collate_compare;
use xlcalc_model::view::filterfile::picked_values;
use xlcalc_model::view::{FilterSpec, VALUES_SEP};
use xlcalc_model::workbook::slicer_data::*;
use xlcalc_model::workbook::slicer_model::same;
use xlcalc_model::workbook::EditError;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_pivot::slicer::cache_name;

pub fn slicer_cache_add(
    wb: &mut Workbook,
    table: &str,
    field: &str,
    pivot: bool,
) -> Result<usize, SlicerError> {
    let (table, field) = if pivot {
        let p = &&wb.doc().pivots;
        let t = p
            .tables
            .iter()
            .find(|t| same(&t.name, table))
            .ok_or(SlicerError::Invalid)?;
        let c = p.caches.get(t.cache).ok_or(SlicerError::Invalid)?;
        let f = c
            .fields
            .iter()
            .find(|f| same(&f.name, field))
            .ok_or(SlicerError::Invalid)?;
        (t.name.clone(), f.name.clone())
    } else {
        let t = wb
            .model()
            .table_by_name(table)
            .ok_or(SlicerError::Invalid)?;
        let f = t
            .columns
            .iter()
            .find(|c| same(c, field))
            .ok_or(SlicerError::Invalid)?;
        (t.name.clone(), f.clone())
    };
    if let Some(i) = wb.doc().slicer_caches.iter().position(|c| {
        c.pivot == pivot && c.timeline.is_none() && c.table == table && same(&c.field, &field)
    }) {
        return Ok(i);
    }
    let mut name = cache_name(&field);
    let mut n = 0;
    while wb.doc().slicer_caches.iter().any(|c| same(&c.name, &name)) {
        n += 1;
        name = format!("{}{n}", cache_name(&field));
    }
    let table_name = table.clone();
    wb.doc_mut().slicer_caches.push(SlicerCache {
        name,
        table,
        pivot,
        field,
        sort: 2,
        cross: 2,
        manual: false,
        custom_lists: true,
        show_all: true,
        loaded: Loaded::default(),
        off: Vec::new(),
        slicers: Vec::new(),
        timeline: None,
        pivots: if pivot {
            vec![table_name.clone()]
        } else {
            Vec::new()
        },
    });
    let n = wb.doc().slicer_caches[wb.doc().slicer_caches.len() - 1]
        .name
        .clone();
    slicer_name(wb, &n, true);
    let at = wb.doc().slicer_caches.len() - 1;
    wb.doc_mut().slicer_reload(at);
    Ok(at)
}

pub fn slicer_apply(wb: &mut Workbook, i: usize) -> Result<RecalcReport, EditError> {
    let Some(c) = wb.doc().slicer_caches.get(i).cloned() else {
        return Ok(RecalcReport::default());
    };
    let report = slicer_apply_run(wb, i, &c);

    if let Some(own) = wb.doc_mut().slicer_caches.get_mut(i) {
        own.loaded = c.loaded;
    }
    report
}

pub fn slicer_select(
    wb: &mut Workbook,
    i: usize,
    item: &str,
    on: bool,
) -> Result<RecalcReport, EditError> {
    let items = xlcalc_pivot::slicer::slicer_items(wb.book(), i);
    let Some(name) = items.iter().find(|s| same(s, item)).cloned() else {
        return Ok(RecalcReport::default());
    };
    let mut off = wb.model().slicer_off(i);
    off.retain(|o| !same(o, &name));
    if !on {
        off.push(name);
    }
    if items.iter().all(|s| off.iter().any(|o| same(o, s))) {
        off.clear();
    }
    let Some(c) = wb.doc_mut().slicer_caches.get_mut(i) else {
        return Ok(RecalcReport::default());
    };
    c.off = off;
    slicer_apply(wb, i)
}

pub fn slicer_clear(wb: &mut Workbook, i: usize) -> Result<RecalcReport, EditError> {
    if let Some(c) = wb.doc_mut().slicer_caches.get_mut(i) {
        c.off.clear();
    }
    slicer_apply(wb, i)
}

pub fn timeline_cache_add(
    wb: &mut Workbook,
    pivot: &str,
    field: &str,
) -> Result<usize, SlicerError> {
    let t = wb
        .doc()
        .pivots
        .tables
        .iter()
        .find(|t| same(&t.name, pivot))
        .ok_or(SlicerError::Invalid)?;
    let c = wb
        .doc()
        .pivots
        .caches
        .get(t.cache)
        .ok_or(SlicerError::Invalid)?;
    let f = c
        .fields
        .iter()
        .find(|f| same(&f.name, field))
        .ok_or(SlicerError::NotFound)?;
    let (table, field) = (t.name.clone(), f.name.clone());
    if wb
        .doc()
        .slicer_caches
        .iter()
        .any(|c| c.timeline.is_some() && c.table == table && same(&c.field, &field))
    {
        return Err(SlicerError::AppDefined);
    }
    let base = format!(
        "NativeTimeline_{}",
        cache_name(&field).trim_start_matches("Slicer_")
    );
    let table_name = table.clone();
    let mut name = base.clone();
    let mut n = 0;
    while wb.doc().slicer_caches.iter().any(|c| same(&c.name, &name)) {
        n += 1;
        name = format!("{base}{n}");
    }
    wb.doc_mut().slicer_caches.push(SlicerCache {
        name,
        table,
        pivot: true,
        field,
        sort: 2,
        cross: 2,
        manual: false,
        custom_lists: true,
        show_all: true,
        loaded: Loaded::default(),
        off: Vec::new(),
        slicers: Vec::new(),
        timeline: Some(Timeline::default()),
        pivots: vec![table_name],
    });
    let n = wb.doc().slicer_caches[wb.doc().slicer_caches.len() - 1]
        .name
        .clone();
    slicer_name(wb, &n, true);
    let at = wb.doc().slicer_caches.len() - 1;
    wb.doc_mut().slicer_reload(at);
    Ok(at)
}

pub fn timeline_set(wb: &mut Workbook, i: usize, a: Option<f64>, b: Option<f64>) -> i32 {
    let (Some(a), Some(b)) = (a, b) else {
        return 3;
    };
    if b < a {
        return 1;
    }
    let Some(c) = wb.doc_mut().slicer_caches.get_mut(i) else {
        return 3;
    };
    let Some(t) = c.timeline.as_mut() else {
        return 3;
    };
    t.range = Some((a, b));
    let _ = slicer_apply(wb, i);
    0
}

pub fn slicer_pivot_add(wb: &mut Workbook, i: usize, pivot: &str) -> Result<(), SlicerError> {
    let c = wb.doc().slicer_caches.get(i).ok_or(SlicerError::BadIndex)?;
    let main = wb
        .doc()
        .pivots
        .tables
        .iter()
        .find(|t| same(&t.name, &c.table))
        .map(|t| t.cache);
    let t = wb
        .doc()
        .pivots
        .tables
        .iter()
        .find(|t| same(&t.name, pivot))
        .ok_or(SlicerError::Invalid)?;
    if main.is_some_and(|m| m != t.cache) {
        return Err(SlicerError::Invalid);
    }
    let name = t.name.clone();
    let c = &mut wb.doc_mut().slicer_caches[i];
    if !c.pivots.iter().any(|p| same(p, &name)) {
        c.pivots.push(name);
    }
    let _ = slicer_apply(wb, i);
    Ok(())
}

pub fn timeline_clear(wb: &mut Workbook, i: usize) {
    if let Some(t) = wb
        .doc_mut()
        .slicer_caches
        .get_mut(i)
        .and_then(|c| c.timeline.as_mut())
    {
        t.range = None;
    }
    let _ = slicer_apply(wb, i);
}

pub fn slicer_add(
    wb: &mut Workbook,
    i: usize,
    sheet: SheetId,
    name: Option<&str>,
    caption: Option<&str>,
    rect_pt: [f64; 4],
) -> Result<usize, SlicerError> {
    let field = wb
        .doc()
        .slicer_caches
        .get(i)
        .ok_or(SlicerError::BadIndex)?
        .field
        .clone();
    let all_names: Vec<String> = wb
        .doc()
        .slicer_caches
        .iter()
        .flat_map(|c| c.slicers.iter().map(|s| s.name.clone()))
        .collect();
    let name = match name {
        Some(n) if all_names.iter().any(|x| same(x, n)) => return Err(SlicerError::Invalid),
        Some(n) => n.to_string(),
        None => {
            let mut n = field.clone();
            let mut k = 0;
            while all_names.iter().any(|x| same(x, &n)) {
                k += 1;
                n = format!("{field} {k}");
            }
            n
        }
    };
    let timeline = wb.doc().slicer_caches[i].timeline.is_some();
    let (kind, base) = if timeline {
        (xlcalc_model::drawing::ShapeKind::Timeline, "Timeline")
    } else {
        (xlcalc_model::drawing::ShapeKind::Slicer, "Slicer")
    };
    let shape = wb.add_shape(sheet, kind, base, rect_pt);
    if let Some(s) = wb.doc_mut().drawing_mut(sheet).get_mut(shape) {
        s.name = name.clone();
    }
    let c = &mut wb.doc_mut().slicer_caches[i];
    c.slicers.push(Slicer {
        name,
        caption: caption.unwrap_or(&field).to_string(),
        sheet,
        shape,
        columns: 1,
        style: if timeline {
            "TimeSlicerStyleLight1"
        } else {
            "SlicerStyleLight1"
        }
        .into(),
        header: true,
        position_locked: false,
        row_h: DEFAULT_ROW_HEIGHT,
        tv: TimelineView::default(),
    });
    Ok(c.slicers.len() - 1)
}

pub fn slicer_set_item_width(wb: &mut Workbook, i: usize, j: usize, width: i64) {
    let Some(old) = xlcalc_pivot::slicer::slicer_item_width(wb.book(), i, j) else {
        return;
    };
    if old == width {
        return;
    }
    let s = &wb.doc().slicer_caches[i].slicers[j];
    let (sheet, shape, columns) = (s.sheet, s.shape, i64::from(s.columns));
    let Some(sh) = wb.doc().drawing(sheet).and_then(|d| d.get(shape)) else {
        return;
    };
    let (x, y, w, h) = wb.model().shape_rect_emu(sheet, &sh.pos);
    let sheet_w = wb
        .model()
        .col_left_emu(sheet, xlcalc_core::address::MAX_COLS);
    let sheet_h = wb
        .model()
        .row_top_emu(sheet, xlcalc_core::address::MAX_ROWS);
    let w = w.saturating_add((width - old).saturating_mul(columns));
    let (x0, y0) = (x.clamp(0, sheet_w), y.clamp(0, sheet_h));
    let right = x0.saturating_add(w).min(sheet_w).max(x0);
    let bottom = y0.saturating_add(h).min(sheet_h).max(y0);
    wb.set_shape_rect(sheet, shape, (x0, y0, right - x0, bottom - y0));
}

pub fn slicer_delete(wb: &mut Workbook, i: usize, j: usize) {
    let Some(c) = wb.doc_mut().slicer_caches.get_mut(i) else {
        return;
    };
    if let Some(s) = c.slicers.get(j) {
        let (sheet, shape) = (s.sheet, s.shape);
        wb.delete_shape(sheet, shape);
    }
}

pub fn slicer_paste(wb: &mut Workbook, clip: &SlicerClip, sheet: SheetId, shape: u32) {
    let from = &clip.cache;
    let source = if from.pivot {
        wb.doc()
            .pivots
            .tables
            .iter()
            .any(|t| same(&t.name, &from.table))
    } else {
        wb.model().table_by_name(&from.table).is_some()
    };
    let found = wb
        .doc()
        .slicer_caches
        .iter()
        .position(|c| same(&c.name, &from.name));
    let i = match found {
        Some(i) => {
            let c = &wb.doc().slicer_caches[i];
            if c.pivot != from.pivot || !same(&c.table, &from.table) || !same(&c.field, &from.field)
            {
                return;
            }
            i
        }
        None if source => {
            let i = clip.index.min(wb.doc().slicer_caches.len());
            wb.doc_mut().slicer_caches.insert(i, from.clone());
            slicer_name(wb, &from.name, true);
            i
        }
        None => return,
    };
    let mut s = clip.slicer.clone();
    let mut n = 0;
    while wb
        .doc()
        .slicer_caches
        .iter()
        .any(|c| c.slicers.iter().any(|x| same(&x.name, &s.name)))
    {
        n += 1;
        s.name = format!("{} {n}", clip.slicer.name);
    }
    s.sheet = sheet;
    s.shape = shape;
    if let Some(sh) = wb.doc_mut().drawing_mut(sheet).get_mut(shape) {
        sh.name.clone_from(&s.name);
    }
    wb.doc_mut().slicer_caches[i].slicers.push(s);
}

pub fn slicer_cache_delete(wb: &mut Workbook, i: usize) {
    if i < wb.doc().slicer_caches.len() {
        let c = wb.doc_mut().slicer_caches.remove(i);
        slicer_name(wb, &c.name, false);
        for s in c.slicers {
            wb.delete_shape(s.sheet, s.shape);
        }
    }
}

pub fn slicer_cache_rename(wb: &mut Workbook, i: usize, name: &str) -> bool {
    if i >= wb.doc().slicer_caches.len() {
        return false;
    }
    let old = std::mem::replace(&mut wb.doc_mut().slicer_caches[i].name, name.to_string());
    slicer_name(wb, &old, false);
    slicer_name(wb, name, true);
    true
}

pub fn slicer_cache_import(
    wb: &mut Workbook,
    name: &str,
    table: &str,
    field: &str,
    pivot: bool,
) -> Option<usize> {
    let i = slicer_cache_add(wb, table, field, pivot).ok()?;
    let old = std::mem::replace(&mut wb.doc_mut().slicer_caches[i].name, name.to_string());
    slicer_name(wb, &old, false);
    slicer_name(wb, name, true);
    Some(i)
}

pub fn slicer_import(wb: &mut Workbook, files: &[SlicerFile]) {
    for f in files {
        let i = if let Some(range) = f.timeline {
            let Ok(i) = timeline_cache_add(wb, &f.table, &f.field) else {
                continue;
            };
            slicer_cache_rename(wb, i, &f.name);
            for p in &f.pivots {
                let _ = slicer_pivot_add(wb, i, p);
            }
            if let Some((a, b)) = range {
                timeline_set(wb, i, Some(a), Some(b));
            }
            i
        } else {
            let Some(i) = slicer_cache_import(wb, &f.name, &f.table, &f.field, f.pivot) else {
                continue;
            };
            for p in &f.pivots {
                let _ = slicer_pivot_add(wb, i, p);
            }
            if let Some(c) = wb.doc_mut().slicer_cache_mut(i) {
                c.sort = f.sort;
                c.cross = f.cross;
                c.custom_lists = f.custom_lists;
            }
            if f.pivot {
                let shown = xlcalc_pivot::slicer::slicer_items(wb.book(), i);
                let off: Vec<String> = f
                    .off
                    .iter()
                    .map(|l| {
                        let num = l.parse::<f64>().ok();
                        shown
                            .iter()
                            .find(|s| {
                                s.eq_ignore_ascii_case(l)
                                    || num.is_some_and(|n| s.parse::<f64>().ok() == Some(n))
                            })
                            .cloned()
                            .unwrap_or_else(|| l.clone())
                    })
                    .collect();
                if let Some(c) = wb.doc_mut().slicer_cache_mut(i) {
                    c.off = off;
                }
                let _ = slicer_apply(wb, i);
            } else {
                slicer_sync_off(wb, i);
            }
            i
        };
        for s in &f.slicers {
            slicer_attach(wb, i, s.clone(), [100.0, 100.0, 144.0, 206.25]);
        }
    }
}

pub fn slicer_attach(wb: &mut Workbook, i: usize, mut s: Slicer, rect_pt: [f64; 4]) {
    let sheet = s.sheet;
    let found = wb
        .doc()
        .drawing(sheet)
        .and_then(|d| {
            d.shapes.iter().find(|x| {
                matches!(
                    x.kind,
                    xlcalc_model::drawing::ShapeKind::Slicer
                        | xlcalc_model::drawing::ShapeKind::Timeline
                ) && x.name == s.name
            })
        })
        .map(|x| x.id);
    s.shape = match found {
        Some(id) => id,
        None => {
            let kind = if wb
                .doc()
                .slicer_caches
                .get(i)
                .is_some_and(|c| c.timeline.is_some())
            {
                xlcalc_model::drawing::ShapeKind::Timeline
            } else {
                xlcalc_model::drawing::ShapeKind::Slicer
            };
            let id = wb.add_shape(sheet, kind, "Slicer", rect_pt);
            if let Some(x) = wb.doc_mut().drawing_mut(sheet).get_mut(id) {
                x.name = s.name.clone();
            }
            id
        }
    };
    if let Some(c) = wb.doc_mut().slicer_caches.get_mut(i) {
        c.slicers.push(s);
    }
}

pub fn slicer_sync_off(wb: &mut Workbook, i: usize) {
    let Some(c) = wb.doc().slicer_caches.get(i) else {
        return;
    };
    if c.pivot {
        return;
    }
    let Some(t) = wb.model().table_by_name(&c.table) else {
        return;
    };
    let Some(col) = t.columns.iter().position(|x| same(x, &c.field)) else {
        return;
    };
    let (sheet, name) = (t.sheet, t.name.clone());
    let picked = wb
        .model()
        .views
        .get(&sheet)
        .and_then(|v| v.filters.iter().find(|f| f.table.as_deref() == Some(&name)))
        .and_then(|f| f.crit.get(&(col as u32)))
        .and_then(picked_values);
    let Some(picked) = picked else {
        return;
    };
    let on: Vec<String> = picked
        .into_iter()
        .map(|s| if s.is_empty() { "(blank)" } else { s }.to_string())
        .collect();
    let off: Vec<String> = xlcalc_pivot::slicer::slicer_items(wb.book(), i)
        .into_iter()
        .filter(|s| !on.iter().any(|o| same(o, s)))
        .collect();
    wb.doc_mut().slicer_caches[i].off = off;
}

pub fn slicer_name(wb: &mut Workbook, name: &str, add: bool) {
    if add {
        let _ = wb.define_name(name, "=#N/A", None);
    } else {
        let _ = wb.delete_name(name, None);
    }
}

pub fn slicer_apply_run(
    wb: &mut Workbook,
    i: usize,
    c: &SlicerCache,
) -> Result<RecalcReport, EditError> {
    if c.pivot {
        let Some(ti0) = wb
            .doc()
            .pivots
            .tables
            .iter()
            .position(|t| same(&t.name, &c.table))
        else {
            return Ok(RecalcReport::default());
        };
        let cf = wb.doc().pivots.tables[ti0].cache;
        let Some(fi) = wb.doc().pivots.caches[cf]
            .fields
            .iter()
            .position(|f| same(&f.name, &c.field))
        else {
            return Ok(RecalcReport::default());
        };
        let hidden: Vec<usize> = wb.doc().pivots.caches[cf].fields[fi]
            .items
            .iter()
            .enumerate()
            .filter(|(k, it)| {
                match &c.timeline {
                Some(t) => t.range.is_some_and(|(a, b)| {
                    !matches!(&it.value, xlcalc_core::Value::Number(n) if *n >= a && *n <= b)
                }),
                None => {
                    let field = &wb.doc().pivots.caches[cf].fields[fi];
                    let name = wb.model().slicer_item_label(c, field, *k);
                    c.off.iter().any(|o| same(o, &name))
                }
            }
            })
            .map(|(k, _)| k)
            .collect();
        let targets: Vec<usize> = wb
            .doc()
            .pivots
            .tables
            .iter()
            .enumerate()
            .filter(|(_, t)| t.cache == cf && c.pivots.iter().any(|p| same(p, &t.name)))
            .map(|(k, _)| k)
            .collect();
        for ti in targets {
            wb.doc_mut().pivots.tables[ti].fields[fi].hidden = hidden.clone();
            crate::pivot::pivot_update(wb, ti)?;
        }
        return Ok(RecalcReport::default());
    }
    let Some(t) = wb.model().table_by_name(&c.table) else {
        return Ok(RecalcReport::default());
    };
    let (sheet, rect) = (t.sheet, t.rect);
    let field = t
        .columns
        .iter()
        .position(|x| same(x, &c.field))
        .map_or(1, |p| p as u32 + 1);
    let mut on: Vec<String> = xlcalc_pivot::slicer::slicer_items(wb.book(), i)
        .into_iter()
        .filter(|s| !c.off.iter().any(|o| same(o, s)))
        .map(|s| if s == "(blank)" { "=".to_string() } else { s })
        .collect();

    if on.len() > 2 {
        xls_qsort(&mut on, |a, b| match (a == "=", b == "=") {
            (false, false) => collate_compare(a, b),
            (x, y) => x.cmp(&y),
        });
    }
    let joined = on.join(&VALUES_SEP.to_string());
    let spec = if c.off.is_empty() {
        FilterSpec {
            field,
            ..FilterSpec::default()
        }
    } else {
        FilterSpec {
            field,
            criteria1: Some(&joined),
            operator: Some("values"),
            criteria2: None,
            op_code: 7,
            rich: false,
        }
    };
    let clearing = c.off.is_empty();
    let table = c.table.clone();
    wb.doc_mut().slicer_reload_table(&table);
    wb.command(Command::View, |wb| {
        let r = wb.autofilter_run(sheet, rect, Some(&table), spec)?;
        if clearing {
            let _ = wb.refilter(sheet, None, None, None);
        }
        Ok(r)
    })
}
