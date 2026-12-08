use xlcalc_core::address::SheetId;

use crate::workbook::{EditError, FormulaId, NameDef, Sheet, SheetState};
use xlcalc_core::text;
use xlcalc_formula::formula::{self, remap_sheet, Formula, Node, SheetRef};

pub const DEAD: SheetId = SheetId(0);

pub const MAX_SHEET_NAME: usize = 31;
impl crate::workbook::Model {
    pub fn check_sheet_name(&self, name: &str, except: Option<SheetId>) -> Result<(), EditError> {
        let bad = name.is_empty()
            || text::utf16_len(name) > MAX_SHEET_NAME
            || name.chars().any(|c| ":\\/?*[]".contains(c))
            || name.starts_with('\'')
            || name.ends_with('\'')
            || text::eq_sheet_name(name, "History");
        if bad {
            return Err(EditError::BadName(name.to_string()));
        }
        if self
            .sheets
            .iter()
            .any(|s| Some(s.id) != except && text::eq_sheet_name(&s.name, name))
        {
            return Err(EditError::DuplicateSheet(name.to_string()));
        }
        Ok(())
    }
}
impl crate::workbook::Model {
    pub fn positions(&self) -> Vec<SheetId> {
        self.sheets.iter().map(|s| s.id).collect()
    }
}
impl crate::workbook::Model {
    pub fn normalize_spans(&self, f: Formula) -> Formula {
        let mut fix = |sr: &SheetRef| match sr {
            SheetRef::Span(a, b) => match (self.sheet_position(*a), self.sheet_position(*b)) {
                (Some(x), Some(y)) if x > y => Some(SheetRef::Span(*b, *a)),
                _ => None,
            },
            _ => None,
        };

        if self.sheets.len() < 2 {
            return f;
        }
        let mut any = false;
        formula::walk(&f.root, &mut |n| any |= remap_sheet(n, &mut fix).is_some());
        if !any {
            return f;
        }
        let mut changed = false;
        let root = formula::map_node(&f.root, &mut |n| {
            let r = remap_sheet(n, &mut fix);
            changed |= r.is_some();
            r
        });
        if changed {
            Formula {
                root,
                volatile: f.volatile,
                dynamic: f.dynamic.clone(),
                summary: Default::default(),
            }
        } else {
            f
        }
    }
}
impl crate::workbook::Model {
    pub fn sheet_after_delete(&self, id: SheetId) -> Option<SheetId> {
        let pos = self.sheet_position(id)?;
        let shown = |s: &&Sheet| s.state == SheetState::Visible;
        self.sheets[pos + 1..]
            .iter()
            .find(shown)
            .or_else(|| self.sheets[..pos].iter().rev().find(shown))
            .or_else(|| self.sheets.get(pos + 1))
            .or_else(|| self.sheets.get(pos.wrapping_sub(1)))
            .map(|s| s.id)
    }
}
impl crate::workbook::Model {
    pub fn copy_name(&self, src: &str) -> Result<String, EditError> {
        let inner = src.strip_suffix(')').and_then(|s| {
            s.rfind('(')
                .map(|i| (&s[..i], s[i + 1..].trim_matches(' ')))
        });
        let mut parsed = None;
        if let Some((b, n)) = inner {
            let neg = n.strip_prefix('-');
            let digits = neg.unwrap_or(n);
            let ok = !digits.is_empty()
                && digits
                    .chars()
                    .all(|c| c.is_ascii_digit() || ('\u{660}'..='\u{669}').contains(&c));
            if ok && neg.is_some() {
                return Err(EditError::BadName(src.to_string()));
            }
            if ok {
                let v = digits.chars().try_fold(0u64, |a, c| {
                    let d = if c.is_ascii_digit() {
                        c as u32 - 48
                    } else {
                        c as u32 - 0x660
                    };
                    a.checked_mul(10)?.checked_add(d as u64)
                });
                parsed = v.filter(|v| *v <= 32767).map(|v| (b, v + 1));
            }
        }
        let (base, start, sep) = match parsed {
            Some((b, n)) => {
                let t = b.trim_end_matches(' ');
                (t, n, if t.len() == b.len() { "" } else { " " })
            }
            None => (src, 2, " "),
        };
        for k in start.. {
            let suffix = format!("{sep}({k})");
            let room = MAX_SHEET_NAME.saturating_sub(suffix.len());
            let mut cut = text::utf16_slice(base, 0, room);

            if cut.ends_with('\u{fffd}') && !base.contains('\u{fffd}') {
                cut.pop();
            }
            let name = format!("{cut}{suffix}");
            if self.sheet_by_name(&name).is_none() {
                return Ok(name);
            }
        }
        unreachable!()
    }

    pub fn copy_table_name(&self, base: &str) -> String {
        let up = base.to_ascii_uppercase();
        let reserved = {
            let t = up.trim_end_matches('_');
            matches!(t, "R" | "C" | "RC")
        };
        let digits = |s: &str| !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit());
        let r1c1 = {
            let (r, rest) = match up.strip_prefix('R') {
                Some(rest) => {
                    let k = rest
                        .find(|c: char| !c.is_ascii_digit())
                        .unwrap_or(rest.len());
                    (Some(rest[..k].to_string()), &rest[k..])
                }
                None => (None, up.as_str()),
            };
            let (c, tail) = match rest.strip_prefix('C') {
                Some(rest) => {
                    let k = rest
                        .find(|c: char| !c.is_ascii_digit())
                        .unwrap_or(rest.len());
                    (Some(rest[..k].to_string()), &rest[k..])
                }
                None => (None, rest),
            };
            tail.is_empty()
                && (r.is_some() || c.is_some())
                && (r.as_deref().is_some_and(digits) || c.as_deref().is_some_and(digits))
        };
        let cell = !r1c1 && xlcalc_core::address::parse_a1_cell(base).is_some();
        let stem = if r1c1 {
            format!("_{base}")
        } else if reserved || cell {
            format!("{base}_")
        } else {
            base.to_string()
        };
        let sep = if stem.chars().count() < 4 { "_" } else { "" };
        let mut n = self.tables_made + 2;
        loop {
            let name = format!("{stem}{sep}{n}");
            if self.table_by_name(&name).is_none() {
                return name;
            }
            n += 1;
        }
    }
}

#[derive(Default)]
pub struct RewritePlan {
    pub formulas: Vec<(FormulaId, Node, bool)>,
    pub names: Vec<(NameDef, Node)>,
}

pub fn span_ends(sr: &SheetRef, order: &[SheetId]) -> Option<(usize, usize)> {
    match sr {
        SheetRef::Span(a, b) => {
            let pa = order.iter().position(|s| s == a)?;
            let pb = order.iter().position(|s| s == b)?;
            Some((pa.min(pb), pa.max(pb)))
        }
        _ => None,
    }
}

pub fn span_without(sr: &SheetRef, order: &[SheetId], gone: SheetId) -> Option<SheetRef> {
    let (lo, hi) = span_ends(sr, order)?;
    let (slo, shi) = (order[lo], order[hi]);
    let (a, b) = if gone == slo {
        (order[lo + 1], shi)
    } else if gone == shi {
        (slo, order[hi - 1])
    } else {
        return None;
    };
    Some(if a == b {
        SheetRef::Sheet(a)
    } else {
        SheetRef::Span(a, b)
    })
}

pub fn span_after_move(
    sr: &SheetRef,
    old: &[SheetId],
    new: &[SheetId],
    moved: SheetId,
) -> Option<SheetRef> {
    let (lo, hi) = span_ends(sr, old)?;
    let (slo, shi) = (old[lo], old[hi]);
    if moved != slo && moved != shi {
        return None;
    }
    let (nlo, nhi) = (
        new.iter().position(|&s| s == slo)?,
        new.iter().position(|&s| s == shi)?,
    );
    if nlo < nhi {
        return None;
    }
    let (a, b) = if moved == slo {
        (old[lo + 1], shi)
    } else {
        (slo, old[hi - 1])
    };
    Some(if a == b {
        SheetRef::Sheet(a)
    } else {
        SheetRef::Span(a, b)
    })
}
