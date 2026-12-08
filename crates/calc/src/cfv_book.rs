use std::sync::Arc;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::Style;
use xlcalc_core::Value;
use xlcalc_formula::formula::{CRef, Node};
use xlcalc_formula::formula_print::HostDisplay;
use xlcalc_model::cfv::*;
use xlcalc_model::cfv_edit::bbox_tl;

use xlcalc_core::x87;
impl crate::host::BookRef<'_> {
    pub fn cfv_threshold_formula(&self, text: &str, anchor: CellAddr) -> Option<String> {
        let (f, norm) = self
            .model
            .compile_normalized(text.trim_start_matches('='), anchor, self.compile_env())
            .ok()?;
        let mut relative = false;
        xlcalc_formula::formula::walk(&f.root, &mut |n| {
            if let Node::Ref(_, c) = n {
                relative |= match *c {
                    CRef::Cell { row, col } => !row.abs || !col.abs,
                    CRef::Area { r0, c0, r1, c1 } => !(r0.abs && c0.abs && r1.abs && c1.abs),
                    CRef::Cols { c0, c1 } => !(c0.abs && c1.abs),
                    CRef::Rows { r0, r1 } => !(r0.abs && r1.abs),
                };
            }
        });
        (!relative).then(|| {
            format!("={}", {
                let hd = self.calc.host_display();
                norm.into_string(
                    self.model,
                    hd.as_ref().map(|f| f as &HostDisplay),
                    &f.root,
                    anchor,
                )
            })
        })
    }
}
impl crate::host::BookRef<'_> {
    pub fn cfv_bare_area(&self, text: &str, anchor: CellAddr) -> bool {
        self.model
            .compile_normalized(text.trim_start_matches('='), anchor, self.compile_env())
            .is_ok_and(|(f, _)| {
                matches!(
                    f.root,
                    Node::Ref(_, CRef::Area { .. } | CRef::Cols { .. } | CRef::Rows { .. })
                )
            })
    }
}
impl crate::host::BookRef<'_> {
    pub fn cfv_retarget(&self, text: &str, from: CellAddr, to: CellAddr) -> Option<String> {
        let (f, _) = self
            .model
            .compile_normalized(text.trim_start_matches('='), from, self.compile_env())
            .ok()?;

        let wrap = |rc: xlcalc_formula::formula::Rc, host: u32, max: u32| {
            if rc.abs {
                rc
            } else {
                let x = (i64::from(host) + i64::from(rc.v)).rem_euclid(i64::from(max));
                xlcalc_formula::formula::Rc {
                    v: (x - i64::from(host)) as i32,
                    abs: false,
                }
            }
        };
        let (mr, mc) = (
            xlcalc_core::address::MAX_ROWS,
            xlcalc_core::address::MAX_COLS,
        );
        let root = xlcalc_formula::edit_geom::map_refs(&f.root, &mut |_, c| {
            Some(Some(match *c {
                CRef::Cell { row, col } => CRef::Cell {
                    row: wrap(row, to.row, mr),
                    col: wrap(col, to.col, mc),
                },
                CRef::Area { r0, c0, r1, c1 } => CRef::Area {
                    r0: wrap(r0, to.row, mr),
                    c0: wrap(c0, to.col, mc),
                    r1: wrap(r1, to.row, mr),
                    c1: wrap(c1, to.col, mc),
                },
                CRef::Cols { c0, c1 } => CRef::Cols {
                    c0: wrap(c0, to.col, mc),
                    c1: wrap(c1, to.col, mc),
                },
                CRef::Rows { r0, r1 } => CRef::Rows {
                    r0: wrap(r0, to.row, mr),
                    r1: wrap(r1, to.row, mr),
                },
            }))
        });
        Some(format!("={}", self.print_node(&root, to)))
    }
}
impl crate::host::BookRef<'_> {
    pub fn display_style(&self, addr: CellAddr) -> Style {
        let mut style = self.model.cell_style(addr).clone();
        let Some(sh) = self.model.doc().cfv.get(&addr.sheet) else {
            return style;
        };

        let mut blocks: Vec<(i32, Style, DxfMask)> = Vec::new();
        let mut seen: Vec<usize> = Vec::new();
        for rule in &sh.rules {
            let Some(b) = sh.block_of(rule.id) else {
                continue;
            };
            let block = &sh.blocks[b];
            let covers = block.areas.iter().any(|a| a.contains(addr.row, addr.col));
            if !covers || seen.contains(&b) {
                continue;
            }
            seen.push(b);
            let mut first = None;
            let mut s = Style::default();
            let mut taken = DxfMask::default();
            for (i, r) in sh.rules.iter().enumerate() {
                if !block.rules.contains(&r.id) {
                    continue;
                }
                let dxf = match &r.kind {
                    CfKind::ColorScale(crits) => {
                        match self.scale_color(addr, &block.areas, crits) {
                            Some(rgb) => {
                                let mut d = Dxf::default();
                                d.style.fill.pattern = xlcalc_core::style::Pattern::Solid;
                                d.style.fill.color = xlcalc_core::style::CellColor::Rgb(rgb);
                                d.mask.pattern = true;
                                d.mask.fill_color = true;
                                d
                            }
                            None => continue,
                        }
                    }
                    _ if self.cf_holds(addr.sheet, i, addr.row, addr.col) => r.dxf.clone(),
                    _ => continue,
                };
                first.get_or_insert(r.prio);
                dxf.apply_over(&mut s, &mut taken);
                if r.stop && !matches!(r.kind, CfKind::ColorScale(_)) {
                    break;
                }
            }
            if let Some(p) = first {
                blocks.push((p, s, taken));
            }
        }
        blocks.sort_by_key(|b| b.0);
        let mut got = DxfMask::default();
        for (_, s, m) in blocks {
            let font = m.bold || m.italic || m.underline || m.strike || m.font_color;
            if font && !got.bold {
                got.bold = true;
                let d = Dxf {
                    style: s.clone(),
                    mask: DxfMask {
                        bold: m.bold,
                        italic: m.italic,
                        underline: m.underline,
                        strike: m.strike,
                        font_color: m.font_color,
                        ..DxfMask::default()
                    },
                    ..Dxf::default()
                };
                d.apply_over(&mut style, &mut DxfMask::default());
            }
            let fill = m.pattern || m.fill_color || m.pattern_color;
            if fill && !got.pattern {
                got.pattern = true;
                let d = Dxf {
                    style: s.clone(),
                    mask: DxfMask {
                        pattern: m.pattern,
                        fill_color: m.fill_color,
                        pattern_color: m.pattern_color,
                        ..DxfMask::default()
                    },
                    ..Dxf::default()
                };
                d.apply_over(&mut style, &mut DxfMask::default());
            }
            let border = m.left || m.right || m.top || m.bottom;
            if border && !got.left {
                got.left = true;
                let d = Dxf {
                    style: s.clone(),
                    mask: DxfMask {
                        left: m.left,
                        right: m.right,
                        top: m.top,
                        bottom: m.bottom,
                        ..DxfMask::default()
                    },
                    ..Dxf::default()
                };
                d.apply_over(&mut style, &mut DxfMask::default());
            }
            if m.number_format && !got.number_format {
                got.number_format = true;
                style.number_format = s.number_format.clone();
            }
        }
        style
    }
}
impl crate::host::BookRef<'_> {
    fn scale_color(&self, addr: CellAddr, areas: &[Rect], crits: &[ScaleCrit]) -> Option<u32> {
        let Value::Number(v) = self.value(addr) else {
            return None;
        };
        let mut nums: Vec<f64> = Vec::new();
        let used = self.model.used_range(addr.sheet);
        for r in areas {
            let r = match used {
                Some(u) => Rect {
                    r0: r.r0.max(u.r0),
                    c0: r.c0.max(u.c0),
                    r1: r.r1.min(u.r1),
                    c1: r.c1.min(u.c1),
                },
                None => continue,
            };
            if r.r0 > r.r1 || r.c0 > r.c1 {
                continue;
            }
            for row in r.r0..=r.r1 {
                for col in r.c0..=r.c1 {
                    if let Value::Number(n) = self.value(CellAddr::new(addr.sheet, row, col)) {
                        nums.push(n);
                    }
                }
            }
        }
        if nums.is_empty() {
            return None;
        }
        let lo = nums.iter().copied().fold(f64::INFINITY, f64::min);
        let hi = nums.iter().copied().fold(f64::NEG_INFINITY, f64::max);
        let (r0, c0) = bbox_tl(areas);
        let anchor = CellAddr::new(addr.sheet, r0, c0);

        let mut at: Vec<f64> = Vec::with_capacity(crits.len());
        for c in crits {
            let val = match c
                .formula
                .as_deref()
                .map(|f| self.cfv_eval(f, anchor, anchor))
            {
                Some(Value::Number(n)) => n,
                Some(_) => return None,
                None => c.value,
            };
            at.push(match c.ty {
                1 => lo,
                2 => hi,
                3 => x87::add(x87::div(x87::mul(x87::sub(hi, lo), val), 100.0), lo),
                5 => crate::functions::criteria::stats::percentile_inc(&nums, x87::div(val, 100.0))
                    .ok()?,
                _ => val,
            });
        }
        let colors: Vec<u32> = crits.iter().map(|c| c.color).collect();
        Some(xlcalc_model::cfgradient::scale_color(&at, &colors, v))
    }
}
impl crate::host::BookRef<'_> {
    pub fn cf_holds(&self, sheet: SheetId, index: usize, row: u32, col: u32) -> bool {
        let Some(sh) = self.model.doc().cfv.get(&sheet) else {
            return false;
        };
        let Some(rule) = sh.rules.get(index) else {
            return false;
        };
        if !sh.covers(rule.id, row, col) {
            return false;
        }
        let host = CellAddr::new(sheet, row, col);
        let areas = sh.areas(rule.id);
        let mut cond = self.model.cf_condition(sheet, rule, areas);
        let (r0, c0) = bbox_tl(areas);
        if rule.kind == CfKind::NoBlanks {
            let cell = CellAddr::new(sheet, r0, c0).a1();
            cond = format!("=IF(ISERROR({cell}),TRUE,{})", cond.trim_start_matches('='));
        }
        self.cfv_truthy(&cond, CellAddr::new(sheet, r0, c0), host)
    }
}
impl crate::host::BookRef<'_> {
    pub fn dv_value(&self, addr: CellAddr) -> Option<bool> {
        let dv = self.model.dv_at(addr)?;
        let v = self.value(addr);
        if dv.kind == 0 {
            return Some(true);
        }
        if v.is_blank() && dv.ignore_blank {
            return Some(true);
        }
        let (ar, ac) = dv.anchor();
        let anchor = CellAddr::new(addr.sheet, ar, ac);
        let operand = |f: &Option<String>| -> Option<Value> {
            let f = f.as_ref()?;
            if f.starts_with('=') {
                Some(self.cfv_eval(f, anchor, addr))
            } else {
                Some(
                    f.trim()
                        .parse::<f64>()
                        .map(Value::Number)
                        .unwrap_or_else(|_| Value::Text(Arc::from(f.as_str()))),
                )
            }
        };

        let num = |v: &Value| match v {
            Value::Number(n) => Some((0u8, *n)),
            Value::Bool(b) => Some((2u8, f64::from(u8::from(*b)))),
            Value::Blank => Some((0u8, 0.0)),
            _ => None,
        };
        let cmp = |x: (u8, f64)| -> bool {
            let limit = |v: &Value| match v {
                Value::Text(_) => Some((1u8, 0.0)),
                v => num(v),
            };
            let a = operand(&dv.f1).as_ref().and_then(limit);
            let b = operand(&dv.f2).as_ref().and_then(limit);
            let (Some(a), bb) = (a, b) else { return false };
            let ge = |p: (u8, f64), q: (u8, f64)| p.0 > q.0 || (p.0 == q.0 && p.1 >= q.1);
            let gt = |p: (u8, f64), q: (u8, f64)| p.0 > q.0 || (p.0 == q.0 && p.1 > q.1);
            match dv.op {
                1 => bb.is_some_and(|b| ge(x, a) && ge(b, x)),
                2 => bb.is_some_and(|b| !(ge(x, a) && ge(b, x))),
                3 => x == a,
                4 => x != a,
                5 => gt(x, a),
                6 => gt(a, x),
                7 => ge(x, a),
                8 => ge(a, x),
                _ => false,
            }
        };
        Some(match dv.kind {
            1 => num(&v).is_some_and(|x| (x.0 == 2 || x.1 == x.1.trunc()) && cmp(x)),
            2 | 4 | 5 => num(&v).is_some_and(cmp),
            6 => {
                let len = match &v {
                    Value::Text(t) => t.encode_utf16().count() as f64,
                    Value::Blank => 0.0,
                    Value::Error(_) => return Some(false),
                    other => self.model.display_text_of(other).encode_utf16().count() as f64,
                };
                cmp((0, len))
            }
            7 => dv
                .f1
                .as_ref()
                .is_some_and(|f| self.cfv_truthy(f, anchor, addr)),
            _ => self.dv_list_has(dv, addr, &v),
        })
    }
}
impl crate::host::BookRef<'_> {
    pub fn dv_limit_ok(&self, kind: i32, text: &str, anchor: CellAddr) -> bool {
        let n = if text.starts_with('=') {
            match self.cfv_eval(text, anchor, anchor) {
                Value::Number(n) => n,
                Value::Blank => 0.0,
                _ => return true,
            }
        } else if let Some(n) = self.dv_literal(kind, text) {
            n
        } else {
            return true;
        };
        match kind {
            1 if !text.starts_with('=') => n == n.trunc(),
            4 => (1.0..2_958_466.0).contains(&n),
            5 => (0.0..1.0).contains(&n),
            6 => n >= 0.0 && n == n.trunc(),
            _ => true,
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn dv_literal(&self, kind: i32, text: &str) -> Option<f64> {
        if let Ok(n) = text.trim().parse::<f64>() {
            return Some(n);
        }
        if !matches!(kind, 4 | 5) {
            return None;
        }
        let f = format!("=VALUE({})", quote(text));
        match self.cfv_eval(
            &f,
            CellAddr::new(SheetId(0), 0, 0),
            CellAddr::new(SheetId(0), 0, 0),
        ) {
            Value::Number(n) => Some(n),
            _ => None,
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn dv_literal_shown(&self, kind: i32, n: f64) -> String {
        let at = CellAddr::new(SheetId(0), 0, 0);
        let fmt = if kind == 4 {
            "d/mm/yyyy"
        } else {
            "h:mm:ss AM/PM"
        };
        let f = format!("=TEXT({n},\"{fmt}\")");
        match self.cfv_eval(&f, at, at) {
            Value::Text(t) => {
                if kind == 4 {
                    t.to_string()
                } else {
                    t.to_lowercase()
                }
            }
            _ => String::new(),
        }
    }
}
impl crate::host::BookRef<'_> {
    fn dv_list_has(&self, dv: &Dv, addr: CellAddr, v: &Value) -> bool {
        let Some(f1) = dv.f1.as_ref() else {
            return false;
        };
        let shown = self.model.display_text_of(v);
        if let Some(f) = f1.strip_prefix('=') {
            let _ = f;

            let src = self.cfv_eval(f1, dv_anchor(dv, addr), addr);
            let mut items = Vec::new();
            match src {
                Value::Array(a) => {
                    for x in a.data.iter() {
                        items.push(x.clone());
                    }
                }
                other => items.push(other),
            }
            return items.iter().any(|x| match (x, v) {
                (Value::Number(a), Value::Number(b)) => a == b,
                (Value::Text(a), Value::Text(b)) => xlcalc_core::text::eq_ci(a, b),
                (Value::Bool(a), Value::Bool(b)) => a == b,
                _ => false,
            });
        }
        if matches!(v, Value::Error(_)) {
            return false;
        }
        let shown = shown.trim();
        f1.split(',').any(|item| item.trim() == shown)
    }
}
