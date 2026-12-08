use crate::eval::EvalCtx;
use crate::functions::criteria::crit::{Criterion, Flavor, Pattern};
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::style::CellColor;
use xlcalc_core::Value;
use xlcalc_model::view::{date_filter_bounds, ColCrit, VALUES_NONE, VALUES_SEP};

impl crate::host::BookRef<'_> {
    pub fn field_pass(
        &self,
        sheet: SheetId,
        rect: Rect,
        field: u32,
        cc: &ColCrit,
        check_r1: Option<u32>,
    ) -> Option<Vec<bool>> {
        let col = rect.c0 + field;
        let rows = rect.r0 + 1..=rect.r1;
        let vals: Vec<Value> = rows
            .clone()
            .map(|r| self.value(CellAddr::new(sheet, r, col)))
            .collect();
        let op = cc.op.as_deref();

        if op == Some("icon") {
            return Some(vec![true; vals.len()]);
        }

        if op == Some("dategroups") {
            return Some(rows.map(|r| !self.model.row_hidden(sheet, r)).collect());
        }
        if let Some(op @ ("top10" | "bottom10" | "top10pct" | "bottom10pct")) = op {
            let n: f64 = cc.c1.as_deref().and_then(|s| s.trim().parse().ok())?;
            if !(1.0..=500.0).contains(&n) {
                return None;
            }
            let err_at = vals.iter().position(|v| matches!(v, Value::Error(_)));
            if let Some(i) = err_at {
                let row = rect.r0 + 1 + i as u32;
                if check_r1.is_some_and(|c| row <= c) {
                    return None;
                }

                return Some(rows.map(|r| !self.model.row_hidden(sheet, r)).collect());
            }
            let mut nums: Vec<f64> = vals
                .iter()
                .filter_map(|v| {
                    if let Value::Number(x) = v {
                        Some(*x)
                    } else {
                        None
                    }
                })
                .collect();
            let top = op.starts_with("top");
            if top {
                nums.sort_by(|a, b| b.total_cmp(a));
            } else {
                nums.sort_by(|a, b| a.total_cmp(b));
            }
            if nums.is_empty() {
                return None;
            }
            let k = if op.ends_with("pct") {
                ((nums.len() as f64 * n / 100.0).floor() as usize).max(1)
            } else {
                n.floor() as usize
            }
            .min(nums.len());
            let thr = nums[k - 1];
            return Some(
                vals.iter()
                    .map(|v| match v {
                        Value::Number(x) => {
                            if top {
                                *x >= thr
                            } else {
                                *x <= thr
                            }
                        }
                        _ => false,
                    })
                    .collect(),
            );
        }
        if let Some(op @ ("cellcolor" | "fontcolor" | "nofill" | "autofont")) = op {
            let want: Option<u32> = cc
                .c1
                .as_deref()
                .and_then(|s| s.trim().parse::<i64>().ok())
                .map(|bgr| {
                    let b = bgr as u32;
                    (b & 0xff) << 16 | (b & 0xff00) | (b >> 16 & 0xff)
                });
            return Some(
                rows.map(|r| {
                    let style = self.model.cell_style(CellAddr::new(sheet, r, col));
                    let fill = &style.fill;
                    let solid = fill.pattern != xlcalc_core::style::Pattern::None;
                    match op {
                        "cellcolor" => {
                            solid && want.is_some_and(|w| fill.color == CellColor::Rgb(w))
                        }
                        "nofill" => !solid || fill.color == CellColor::Auto,
                        "fontcolor" => want.is_some_and(|w| style.font.color == CellColor::Rgb(w)),
                        _ => style.font.color == xlcalc_core::style::Style::default().font.color,
                    }
                })
                .collect(),
            );
        }
        if op == Some("dynamic") {
            let code: u32 = cc.c1.as_deref().and_then(|s| s.trim().parse().ok())?;
            let nums: Vec<f64> = vals
                .iter()
                .filter_map(|v| {
                    if let Value::Number(x) = v {
                        Some(*x)
                    } else {
                        None
                    }
                })
                .collect();

            let chk = check_r1.map(|c| if c <= rect.r0 { rect.r1 } else { c });
            let err_rows = || {
                vals.iter()
                    .enumerate()
                    .filter(|(_, v)| matches!(v, Value::Error(_)))
                    .map(|(i, _)| rect.r0 + 1 + i as u32)
            };
            let refused = nums.is_empty() || err_rows().any(|r| chk.is_some_and(|c| r <= c));
            return match code {
                33 | 34 if check_r1.is_some() && refused => None,
                33 | 34 => {
                    let mean = if err_rows().next().is_some() {
                        0.0
                    } else {
                        nums.iter().sum::<f64>() / nums.len().max(1) as f64
                    };
                    Some(
                        vals.iter()
                            .map(|v| match v {
                                Value::Number(x) => {
                                    (code == 33 && *x > mean) || (code == 34 && *x < mean)
                                }
                                _ => false,
                            })
                            .collect(),
                    )
                }
                1..=16 => {
                    let sys = self.model.settings.date_system;
                    let now = self
                        .calc
                        .state
                        .fixed_now
                        .unwrap_or_else(xlcalc_model::workbook::current_serial);
                    let (lo, hi) = date_filter_bounds(sys, code, now.floor() as i64)?;
                    Some(
                        vals.iter()
                            .map(|v| matches!(v, Value::Number(x) if *x >= lo as f64 && *x < hi as f64))
                            .collect(),
                    )
                }
                17..=32 => {
                    let sys = self.model.settings.date_system;
                    Some(
                        vals.iter()
                            .enumerate()
                            .map(|(i, v)| match v {
                                Value::Number(x)
                                    if *x >= 0.0
                                        && self.model.cell_is_date(CellAddr::new(
                                            sheet,
                                            rect.r0 + 1 + i as u32,
                                            col,
                                        )) =>
                                {
                                    let (_, m, _) = xlcalc_core::datetime::ymd_from_serial(
                                        sys,
                                        x.floor() as i64,
                                    );
                                    if code <= 20 {
                                        (m - 1) / 3 + 17 == code
                                    } else {
                                        m + 20 == code
                                    }
                                }
                                _ => false,
                            })
                            .collect(),
                    )
                }
                _ => None,
            };
        }
        let host = CellAddr::new(sheet, rect.r0, rect.c0);
        let ctx = EvalCtx::new(*self, host);

        let us = xlcalc_core::locale::Locale::en_us();
        let mut us_ctx = EvalCtx::new(*self, host);
        us_ctx.locale = &us;

        let trim = |s: &str| s.trim_matches(' ').to_string();
        let memo = xlcalc_model::colwidth::FmtMemo::default();

        struct Prep {
            op: &'static str,
            rest: String,
            blank_rest: bool,
            literal_eq: bool,
            parsed: Option<Criterion>,
        }
        let prepared: std::cell::RefCell<std::collections::HashMap<String, std::rc::Rc<Prep>>> =
            Default::default();
        let prepare = |s: &str| -> std::rc::Rc<Prep> {
            if let Some(p) = prepared.borrow().get(s) {
                return p.clone();
            }
            let (op, rest) = ["<=", ">=", "<>", "<", ">", "="]
                .iter()
                .find_map(|p| s.strip_prefix(p).map(|r| (*p, r)))
                .unwrap_or(("=", s.trim_matches(' ')));
            let blank_rest = rest.trim_matches(' ').is_empty();
            let literal_eq = op == "="
                && !Pattern::has_wildcards(rest)
                && (ctx.to_number(&Value::from(rest)).is_ok()
                    || rest.eq_ignore_ascii_case("TRUE")
                    || rest.eq_ignore_ascii_case("FALSE")
                    || rest.starts_with('#'));
            let cctx = if op == "=" || !cc.month_first {
                &ctx
            } else {
                &us_ctx
            };
            let parsed =
                Criterion::parse(cctx, &Value::from(format!("{op}{rest}")), Flavor::Ifs).ok();
            let p = std::rc::Rc::new(Prep {
                op,
                rest: rest.to_string(),
                blank_rest,
                literal_eq,
                parsed,
            });
            prepared.borrow_mut().insert(s.to_string(), p.clone());
            p
        };

        let crit = |p: &Prep, v: &Value, r: u32| -> bool {
            let shown = || trim(&self.filter_text_memo(CellAddr::new(sheet, r, col), &memo));
            if matches!(p.op, "=" | "<>") && p.blank_rest {
                return (v.is_blank() || shown().is_empty()) == (p.op == "=");
            }

            if p.op == "="
                && !Pattern::has_wildcards(&p.rest)
                && (p.literal_eq || !matches!(v, Value::Text(_)))
            {
                return xlcalc_core::text::eq_ci(&shown(), &p.rest);
            }
            let v = match v {
                Value::Text(_) => Value::from(shown().as_str()),
                v => v.clone(),
            };
            let cctx = if p.op == "=" || !cc.month_first {
                &ctx
            } else {
                &us_ctx
            };
            p.parsed.as_ref().is_some_and(|c| c.matches(cctx, &v))
        };
        let (p1, p2) = if op == Some("values") {
            (None, None)
        } else {
            (
                cc.c1.as_deref().map(prepare),
                cc.c2
                    .as_deref()
                    .filter(|_| matches!(op, Some("or" | "and")))
                    .map(prepare),
            )
        };
        let pass = |i: usize, r: u32| -> bool {
            let v = &vals[i];
            if cc.rich && matches!(v, Value::Number(_)) {
                return false;
            }
            if op == Some("values") {
                let list = cc.c1.as_deref().unwrap_or("");
                if list == VALUES_NONE {
                    return false;
                }
                return list.split(VALUES_SEP).any(|item| {
                    let item = item.trim_matches(' ');
                    if item.is_empty() || item == "=" {
                        return v.is_blank()
                            || trim(&self.filter_text_memo(CellAddr::new(sheet, r, col), &memo))
                                .is_empty();
                    }
                    if item.starts_with(['=', '<', '>']) || item.contains(['*', '?']) {
                        return crit(&prepare(item), v, r);
                    }
                    let shown = trim(&self.filter_text_memo(CellAddr::new(sheet, r, col), &memo));
                    xlcalc_core::text::eq_ci(&shown, item)
                });
            }
            let a = p1.as_ref().is_none_or(|p| crit(p, v, r));
            match (op, &p2) {
                (Some("or"), Some(p2)) => a || crit(p2, v, r),
                (Some("and"), Some(p2)) => a && crit(p2, v, r),
                _ => a,
            }
        };
        Some(rows.enumerate().map(|(i, r)| pass(i, r)).collect())
    }
}
