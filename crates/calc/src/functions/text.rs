use super::args::*;
use super::text_fast;
use super::{args, scalar, FnDef, MANY, MANY254};
use crate::eval::EvalCtx;
use xlcalc_core::text::{utf16_len, utf16_slice, Wildcard};
use xlcalc_core::{Text, Value, XlError, MAX_TEXT_LEN};
use xlcalc_fnlib::coerce;
use xlcalc_fnlib::types::Operand;

pub const DEFS: &[FnDef] = &[
    scalar("LEN", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| Value::Number(utf16_len(&s) as f64)))
    }),
    scalar("LEFT", 1, 2, |c, a| left_right(c, a, true)),
    scalar("RIGHT", 1, 2, |c, a| left_right(c, a, false)),
    scalar("MID", 3, 3, mid),
    scalar("UPPER", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| {
            text_fast::upper_lower(&s, true).unwrap_or_else(|| Value::from(map_case(&s, true)))
        }))
    }),
    scalar("LOWER", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| {
            text_fast::upper_lower(&s, false).unwrap_or_else(|| Value::from(map_case(&s, false)))
        }))
    }),
    scalar("PROPER", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| Value::from(proper(&s))))
    }),
    scalar("TRIM", 1, 1, |_, a| {
        val(text(&a[0])
            .map(|s| text_fast::trim(&s).unwrap_or_else(|| Value::from(trim_general(&s)))))
    }),
    scalar("CLEAN", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| {
            Value::from(
                s.chars()
                    .filter(|&c| c as u32 >= 32 && !(0x80..=0x9F).contains(&(c as u32)))
                    .collect::<String>(),
            )
        }))
    }),
    scalar("CONCATENATE", 1, MANY, concatenate),
    args("CONCAT", 1, MANY254, "R", concat),
    args("TEXTJOIN", 3, MANY254, "RVR", textjoin),
    scalar("REPT", 2, 2, rept),
    scalar("EXACT", 2, 2, |_, a| {
        val((|| Ok(Value::Bool(text(&a[0])? == text(&a[1])?)))())
    }),
    scalar("SUBSTITUTE", 3, 4, substitute),
    scalar("REPLACE", 4, 4, replace),
    scalar("FIND", 2, 3, |c, a| find(c, a, false)),
    scalar("SEARCH", 2, 3, |c, a| find(c, a, true)),
    scalar("VALUE", 1, 1, value),
    scalar("NUMBERVALUE", 1, 3, numbervalue),
    scalar("CHAR", 1, 1, char_fn),
    scalar("CODE", 1, 1, code),
    scalar("UNICHAR", 1, 1, unichar),
    scalar("UNICODE", 1, 1, unicode),
    scalar("ASC", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| Value::Text(s.into_owned())))
    }),
    scalar("DBCS", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| Value::Text(s.into_owned())))
    }),
    scalar("ENCODEURL", 1, 1, encodeurl),
    scalar("HYPERLINK", 1, 2, hyperlink),
    scalar("THAINUMSOUND", 1, 1, locale_stub),
    scalar("THAINUMSTRING", 1, 1, locale_stub),
    scalar("ROUNDBAHTDOWN", 1, 1, locale_stub),
    scalar("ROUNDBAHTUP", 1, 1, locale_stub),
    scalar("THAIDAYOFWEEK", 1, 1, locale_stub),
    scalar("THAIMONTHOFYEAR", 1, 1, locale_stub),
    scalar("THAIYEAR", 1, 1, locale_stub),
    scalar("THAIDIGIT", 1, 1, locale_stub),
    scalar("ISTHAIDIGIT", 1, 1, locale_stub),
    scalar("THAISTRINGLENGTH", 1, 1, locale_stub),
    scalar("DATESTRING", 1, 1, na_stub),
    scalar("NUMBERSTRING", 2, 2, na_stub),
    args("T", 1, 1, "R", |c, o| {
        first_cell_or_lift(c, &o[0], |v| match v {
            Value::Text(s) => Value::Text(s.clone()),
            Value::Error(e) => Value::Error(*e),
            Value::Lambda(_) => Value::Error(XlError::VALUE),
            _ => Value::empty_text(),
        })
    }),
];

fn checked(s: String) -> Value {
    if utf16_len(&s) > MAX_TEXT_LEN {
        err(XlError::VALUE)
    } else {
        Value::from(xlcalc_core::text::wide::join_halves(s))
    }
}

fn count_arg(ctx: &EvalCtx, a: &[Value], i: usize, default: f64) -> R<usize> {
    let n = opt_num(ctx, a, i, default)?;
    if n < 0.0 {
        return Err(XlError::VALUE);
    }
    Ok(ifuzz(n).min(1e9) as usize)
}

pub fn left_right(ctx: &mut EvalCtx, a: &[Value], left: bool) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let n = count_arg(ctx, a, 1, 1.0)?;

        if let Some(v) = text_fast::left_right(&s, n, left) {
            return Ok(v);
        }
        Ok(left_right_general(&s, n, left))
    })())
}

pub fn left_right_general(s: &str, n: usize, left: bool) -> Value {
    let total = s.chars().count();
    Value::from(if left {
        s.chars().take(n).collect::<String>()
    } else {
        s.chars().skip(total.saturating_sub(n)).collect::<String>()
    })
}

pub fn mid(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let start = num(ctx, &a[1])?.trunc();
        let n = num(ctx, &a[2])?;
        if start < 1.0 || n < 0.0 || start > 2147483648.0 || n >= 2147483648.0 {
            return Err(XlError::VALUE);
        }
        let n = n.trunc();
        let start = (start as usize).saturating_sub(1).min(usize::MAX / 2);
        let n = n.min(1e9) as usize;
        if let Some(v) = text_fast::mid(&s, start, n) {
            return Ok(v);
        }
        Ok(mid_general(&s, start, n))
    })())
}

pub fn mid_general(s: &str, start: usize, n: usize) -> Value {
    Value::from(utf16_slice(s, start, n))
}

use super::{casemap, casemap_letters};
use xlcalc_fnlib::args::boolean;
use xlcalc_fnlib::args::err;
use xlcalc_fnlib::args::ifuzz;
use xlcalc_fnlib::args::num;
use xlcalc_fnlib::args::opt_num;
use xlcalc_fnlib::args::text;
use xlcalc_fnlib::args::val;
use xlcalc_fnlib::args::R;

fn map_unit(f: impl Fn(u16) -> u16, c: char) -> char {
    let n = c as u32;
    if n > 0xFFFF {
        return c;
    }
    char::from_u32(u32::from(f(n as u16))).unwrap_or(c)
}

const SIGMA_FINAL_BEFORE: &str = ".,;?!:/\\|{}[]-_'\"<>@#$%&+= \t\r\n";

pub fn map_case(s: &str, upper: bool) -> String {
    let mut out = String::with_capacity(s.len());
    let mut it = s.chars().peekable();
    while let Some(c) = it.next() {
        if !upper && c == '\u{3A3}' {
            let fin = it.peek().is_none_or(|n| SIGMA_FINAL_BEFORE.contains(*n));
            out.push(if fin { '\u{3C2}' } else { '\u{3C3}' });
            continue;
        }
        out.push(if upper {
            map_unit(casemap::upper_unit, c)
        } else {
            map_unit(|u| casemap::lower_plain(u, 0), c)
        });
    }
    out
}

fn xl_letter(c: char) -> bool {
    let n = c as u32;
    if n < 0x80 {
        return (n | 0x20).wrapping_sub(0x61) <= 25;
    }
    if n > 0xFFFF {
        return false;
    }
    let n = n as u16;
    let i = casemap_letters::LETTERS.partition_point(|r| r.1 < n);
    i < casemap_letters::LETTERS.len() && casemap_letters::LETTERS[i].0 <= n
}

fn proper(s: &str) -> String {
    let lowered = map_case(s, false);
    let mut out = String::with_capacity(s.len());
    let mut prev_letter = false;
    for (orig, c) in s.chars().zip(lowered.chars()) {
        let letter = xl_letter(orig);
        if letter && !prev_letter {
            out.push(map_unit(|u| casemap::upper_plain(u, 0), c));
        } else {
            out.push(c);
        }
        prev_letter = letter;
    }
    out
}

pub fn trim_general(s: &str) -> String {
    s.split(' ')
        .filter(|w| !w.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
}

fn concatenate(_: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let mut parts = Vec::with_capacity(a.len());
        let mut size = 0;
        for v in a {
            let t = text(v)?;
            size += t.len();
            parts.push(t);
        }

        let mut out = String::with_capacity(size);
        for t in &parts {
            out.push_str(t);
        }
        let out = xlcalc_core::text::wide::join_halves(out);

        Ok(Value::from(if utf16_len(&out) > MAX_TEXT_LEN {
            utf16_slice(&out, 0, MAX_TEXT_LEN)
        } else {
            out
        }))
    })())
}

fn each_text(ctx: &mut EvalCtx, op: &Operand, mut f: impl FnMut(&str, bool)) -> R<()> {
    let mut failure = None;
    match op {
        Operand::Missing => f("", true),
        Operand::Val(Value::Array(a)) => {
            for v in &a.data {
                f(&coerce::to_text_ref(v)?, v.is_blank());
            }
        }
        Operand::Val(v) => f(&coerce::to_text_ref(v)?, v.is_blank()),
        Operand::Ref(r) => {
            for area in r.areas() {
                let area = *area;
                let arr = ctx.area_array(&area);
                let vals: &[Value] = match &arr {
                    Value::Array(a) => &a.data,
                    v => std::slice::from_ref(v),
                };
                for v in vals {
                    match coerce::to_text_ref(v) {
                        Ok(s) => f(&s, v.is_blank()),
                        Err(e) => {
                            failure = Some(e);
                            break;
                        }
                    }
                }
            }
        }
    }
    failure.map_or(Ok(()), Err)
}

fn text_error(v: &Value) -> Option<XlError> {
    match v {
        Value::Error(e) => Some(*e),
        Value::Array(_) | Value::Lambda(_) => Some(XlError::VALUE),
        _ => None,
    }
}

fn each_value(ctx: &mut EvalCtx, op: &Operand, mut f: impl FnMut(&Value) -> bool) -> R<bool> {
    static BLANK: Value = Value::Blank;
    let live = std::cell::Cell::new(true);
    let mut feed = |v: &Value| -> Option<XlError> {
        if live.get() {
            live.set(f(v));
            if !live.get() {
                return None;
            }
        }
        text_error(v)
    };
    match op {
        Operand::Missing => {
            feed(&BLANK);
        }
        Operand::Val(Value::Array(a)) => {
            for v in &a.data {
                if let Some(e) = feed(v) {
                    return Err(e);
                }
                if !live.get() {
                    break;
                }
            }
        }
        Operand::Val(v) => {
            if let Some(e) = feed(v) {
                return Err(e);
            }
        }
        Operand::Ref(r) => {
            let mut failure = None;
            for area in r.areas() {
                let area = *area;
                let cells = area.rect.rows() as u64 * area.rect.cols() as u64;
                if area.sheet == crate::eval::refs::GHOST_SHEET
                    || area.rect.is_cell()
                    || cells > xlcalc_model::workbook::MAX_ARRAY_CELLS
                {
                    let arr = ctx.area_array(&area);
                    let vals: &[Value] = match &arr {
                        Value::Array(a) => &a.data,
                        v => std::slice::from_ref(v),
                    };
                    for v in vals {
                        if let Some(e) = feed(v) {
                            failure = Some(e);
                            break;
                        }
                        if !live.get() {
                            break;
                        }
                    }
                } else {
                    let cols = area.rect.cols() as u64;
                    let mut next = 0u64;
                    let mut found = None;
                    ctx.visit_area_lazy(
                        &area,
                        |_, _| true,
                        |r, c, v| {
                            let at = r as u64 * cols + c as u64;
                            while next < at && live.get() {
                                feed(&BLANK);
                                next += 1;
                            }
                            next = at + 1;
                            if live.get() {
                                found = feed(v);
                            }
                            found.is_none() && live.get()
                        },
                    );
                    if found.is_some() {
                        failure = found;
                    } else {
                        while next < cells && live.get() {
                            feed(&BLANK);
                            next += 1;
                        }
                    }
                }
                if !live.get() {
                    break;
                }
            }
            if let Some(e) = failure {
                return Err(e);
            }
        }
    }
    Ok(!live.get())
}

#[inline]
fn with_value_text<T>(v: &Value, f: impl FnOnce(&str) -> T) -> T {
    match v {
        Value::Text(s) => f(s),
        Value::Number(n) => match xlcalc_core::number::general_int(*n) {
            Some(i) => {
                let mut buf = [0u8; 20];
                f(int_text(i, &mut buf))
            }
            None => f(&xlcalc_core::number::format_general(*n)),
        },
        Value::Bool(b) => f(if *b { "TRUE" } else { "FALSE" }),
        _ => f(""),
    }
}

fn int_text(i: i64, buf: &mut [u8; 20]) -> &str {
    let mut k = buf.len();
    let mut u = i.unsigned_abs();
    loop {
        k -= 1;
        buf[k] = b'0' + (u % 10) as u8;
        u /= 10;
        if u == 0 {
            break;
        }
    }
    if i < 0 {
        k -= 1;
        buf[k] = b'-';
    }
    std::str::from_utf8(&buf[k..]).expect("ASCII digits")
}

fn checked_join(b: &[u8]) -> Value {
    let s = std::str::from_utf8(b).expect("joined UTF-8 parts");
    if s.len() > MAX_TEXT_LEN && utf16_len(s) > MAX_TEXT_LEN {
        err(XlError::VALUE)
    } else if xlcalc_core::text::wide::has_halves(s) {
        Value::from(xlcalc_core::text::wide::join_halves(s.to_string()))
    } else {
        Value::from(s)
    }
}

fn concat(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    for op in ops {
        if let Operand::Val(Value::Error(e)) = op {
            return Operand::err(*e);
        }
    }
    let mut out = smallvec::SmallVec::<[u8; 256]>::new();
    let mut len = 0usize;
    let mut over = false;
    for op in ops {
        let r = each_value(ctx, op, |v| {
            if v.is_blank() {
                return true;
            }
            with_value_text(v, |s| {
                len += utf16_len(s);
                if len > MAX_TEXT_LEN {
                    over = true;
                    return false;
                }
                out.extend_from_slice(s.as_bytes());
                true
            })
        });
        if let Err(e) = r {
            return Operand::err(e);
        }
        if over {
            let array = matches!(op, Operand::Val(Value::Array(_)));
            return Operand::err(if array { XlError::VALUE } else { XlError::CALC });
        }
    }
    Operand::Val(checked_join(&out))
}

fn textjoin(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Operand::Val(Value::Error(e)) = &ops[0] {
        return Operand::err(*e);
    }
    let ignore_empty = match &ops[1] {
        Operand::Val(v) => match boolean(v) {
            Ok(b) => b,
            Err(e) => return Operand::err(e),
        },

        Operand::Missing => true,
        _ => false,
    };

    for op in &ops[2..] {
        if let Operand::Val(Value::Error(e)) = op {
            return Operand::err(*e);
        }
    }

    let one: Option<std::borrow::Cow<'_, xlcalc_core::Text>> = match &ops[0] {
        Operand::Val(v) if !matches!(v, Value::Array(_)) => match coerce::to_text_ref(v) {
            Ok(t) => Some(t),
            Err(e) => return Operand::err(e),
        },
        _ => None,
    };
    let mut delims: Vec<String> = Vec::new();
    if one.is_none() {
        if let Err(e) = each_text(ctx, &ops[0], |s, _| delims.push(s.to_string())) {
            return Operand::err(e);
        }
        if delims.is_empty() {
            delims.push(String::new());
        }
    }
    let delim_lens: Vec<usize> = delims.iter().map(|d| utf16_len(d)).collect();
    let one_len = one.as_deref().map_or(0, |t| utf16_len(t));
    let ndelims = if one.is_some() { 1 } else { delims.len() };
    let delim_at = |i: usize| -> &str {
        match &one {
            Some(t) => t,
            None => &delims[i % ndelims],
        }
    };
    let delim_len_at = |i: usize| -> usize {
        if one.is_some() {
            one_len
        } else {
            delim_lens[i % ndelims]
        }
    };

    let mut out = smallvec::SmallVec::<[u8; 256]>::new();
    let mut nparts = 0usize;

    let (mut all_n, mut total) = (0usize, 0usize);
    let mut over = false;
    for op in &ops[2..] {
        let r = each_value(ctx, op, |v| {
            if ignore_empty && v.is_blank() {
                return true;
            }
            with_value_text(v, |s| {
                if all_n > 0 {
                    total += delim_len_at(all_n - 1);
                }
                all_n += 1;
                total += utf16_len(s);
                if total > MAX_TEXT_LEN {
                    over = true;
                    return false;
                }
                if !(ignore_empty && s.is_empty()) {
                    if nparts > 0 {
                        out.extend_from_slice(delim_at(nparts - 1).as_bytes());
                    }
                    out.extend_from_slice(s.as_bytes());
                    nparts += 1;
                }
                true
            })
        });
        if let Err(e) = r {
            return Operand::err(e);
        }
        if over {
            let array = matches!(op, Operand::Val(Value::Array(_)));
            return Operand::err(if array { XlError::VALUE } else { XlError::CALC });
        }
    }
    Operand::Val(checked_join(&out))
}

fn rept(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let n = num(ctx, &a[1])?;
        if n < 0.0 {
            return Err(XlError::VALUE);
        }
        let n = n.trunc();
        if utf16_len(&s) as f64 * n > MAX_TEXT_LEN as f64 {
            return Err(XlError::VALUE);
        }
        Ok(Value::from(xlcalc_core::text::wide::join_halves(
            s.repeat(n as usize),
        )))
    })())
}

fn nth_overlapping(s: &str, old: &str, k: usize) -> Option<usize> {
    let mut from = 0;
    let mut n = 0;
    while let Some(p) = s[from..].find(old) {
        let i = from + p;
        n += 1;
        if n == k {
            return Some(i);
        }
        from = i + s[i..].chars().next()?.len_utf8();
    }
    None
}

fn substitute(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let old = text(&a[1])?;
        let new = text(&a[2])?;

        let k = match a.get(3) {
            None => None,
            Some(Value::Bool(_)) => return Err(XlError::VALUE),
            Some(v) => {
                let k = ifuzz(num(ctx, v)?);
                if k < 1.0 || k >= 2147483647.0 {
                    return Err(XlError::VALUE);
                }
                Some(k as usize)
            }
        };
        if let Some(v) = text_fast::substitute(&s, &old, &new, k) {
            return Ok(v);
        }
        Ok(substitute_general(&s, &old, &new, k))
    })())
}

pub fn substitute_general(s: &Text, old: &str, new: &str, k: Option<usize>) -> Value {
    if old.is_empty() {
        return Value::Text(s.clone());
    }
    if xlcalc_core::text::wide::has_halves(old) {
        return substitute_units(s, old, new, k);
    }
    match k {
        None => checked(s.replace(old, new)),
        Some(k) => match nth_overlapping(s, old, k) {
            Some(i) => {
                let mut out = String::with_capacity(s.len());
                out.push_str(&s[..i]);
                out.push_str(new);
                out.push_str(&s[i + old.len()..]);
                checked(out)
            }
            None => Value::Text(s.clone()),
        },
    }
}

fn substitute_units(s: &str, old: &str, new: &str, k: Option<usize>) -> Value {
    let units = |t: &str| xlcalc_core::text::wide::units(t).collect::<Vec<u16>>();
    let (s, old, new) = (units(s), units(old), units(new));
    let mut out = Vec::with_capacity(s.len());
    let (mut i, mut n, mut copied) = (0, 0, 0);
    while i + old.len() <= s.len() {
        if s[i..i + old.len()] != old[..] {
            i += 1;
            continue;
        }
        n += 1;
        if k.is_none_or(|k| k == n) {
            out.extend_from_slice(&s[copied..i]);
            out.extend_from_slice(&new);
            copied = i + old.len();
        }

        i += if k.is_none() { old.len() } else { 1 };
        if k == Some(n) {
            break;
        }
    }
    out.extend_from_slice(&s[copied..]);
    checked(xlcalc_core::text::wide::from_units(&out))
}

pub fn replace(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let start = ifuzz(num(ctx, &a[1])?);
        let n = num(ctx, &a[2])?;
        let new = text(&a[3])?;
        if start < 1.0 || n < 0.0 || start > 32767.0 || n > 32767.0 {
            return Err(XlError::VALUE);
        }
        let n = ifuzz(n);

        let est = utf16_len(&new) as i64 - n as i64 + utf16_len(&s) as i64;
        if est > 0xffff {
            return Err(XlError::VALUE);
        }
        let start = (start as usize - 1).min(utf16_len(&s));
        let mut out = utf16_slice(&s, 0, start);
        out.push_str(&new);
        out.push_str(&utf16_slice(
            &s,
            start.saturating_add(n as usize),
            usize::MAX / 2,
        ));
        Ok(checked(out))
    })())
}

pub fn find(ctx: &mut EvalCtx, a: &[Value], search: bool) -> Value {
    val((|| {
        let needle = text(&a[0])?;
        let hay = text(&a[1])?;
        let start = ifuzz(opt_num(ctx, a, 2, 1.0)?);
        let len = utf16_len(&hay);

        if start < 1.0
            || start as usize > len + 1
            || (start as usize > len && (search || !needle.is_empty()))
        {
            return Err(XlError::VALUE);
        }
        let start = start as usize - 1;
        if needle.is_empty() {
            return Ok(Value::Number(start as f64 + 1.0));
        }
        if let Some(r) = text_fast::find(&needle, &hay, start, search) {
            return r;
        }
        find_tail(&needle, &hay, start, search)
    })())
}

pub fn find_tail(needle: &str, hay: &str, start: usize, search: bool) -> R<Value> {
    {
        if !search && xlcalc_core::text::wide::has_halves(needle) {
            let units = |t: &str| xlcalc_core::text::wide::units(t).collect::<Vec<u16>>();
            let (hay, needle) = (units(hay), units(needle));
            let at = (start..hay.len()).find(|&i| hay[i..].starts_with(&needle));
            return at
                .map(|i| Value::Number(i as f64 + 1.0))
                .ok_or(XlError::VALUE);
        }

        let unit_start = start;
        let start = {
            let mut units = 0;
            let mut idx = 0;
            for c in hay.chars() {
                if units >= start {
                    break;
                }
                units += xlcalc_core::text::wide::char_units(c);
                idx += 1;
            }
            idx
        };
        if search {
            let pos = Wildcard::new(needle)
                .find(hay, unit_start)
                .ok_or(XlError::VALUE)?;
            return Ok(Value::Number(pos as f64 + 1.0));
        }
        let pos = {
            let byte_start = hay.char_indices().nth(start).map_or(hay.len(), |(i, _)| i);
            hay[byte_start..]
                .find(needle)
                .map(|b| start + hay[byte_start..byte_start + b].chars().count())
        };
        let pos = pos.ok_or(XlError::VALUE)?;

        let units: usize = hay
            .chars()
            .take(pos)
            .map(xlcalc_core::text::wide::char_units)
            .sum();
        Ok(Value::Number(units as f64 + 1.0))
    }
}

fn value(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    match &a[0] {
        Value::Number(n) => Value::Number(*n),
        Value::Blank => Value::Number(0.0),
        Value::Text(s) => val(xlcalc_fnlib::coerce::parse_number_text(s, ctx.parse_env())
            .map(|p| Value::Number(p.value))
            .ok_or(XlError::VALUE)),
        Value::Error(e) => Value::Error(*e),
        _ => err(XlError::VALUE),
    }
}

fn numbervalue(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let env = ctx.parse_env();
        let first = |v: &Value| -> Result<u16, XlError> {
            xlcalc_core::text::wide::units(&text(v)?)
                .next()
                .ok_or(XlError::VALUE)
        };
        let ldec = env.locale.decimal_sep as u16;
        let dec = match a.get(1) {
            Some(v) => first(v)?,
            None => ldec,
        };
        let mut group = match a.get(2) {
            Some(v) => first(v)?,
            None => env.locale.thousands_sep as u16,
        };
        if dec == group {
            if a.len() != 2 {
                return Err(XlError::VALUE);
            }
            group = ldec;
        }
        let mut cleaned = smallvec::SmallVec::<[u16; 64]>::new();
        let mut seen_dec = false;
        for c in xlcalc_core::text::wide::units(&s) {
            if cleaned.len() >= 255 {
                return Err(XlError::VALUE);
            }
            if matches!(c, 9 | 10 | 13 | 32) || (!seen_dec && c == group) {
                continue;
            }
            if c == dec {
                seen_dec = true;
                cleaned.push(ldec);
            } else {
                cleaned.push(c);
            }
        }
        let mut pct = 0;
        while cleaned.last() == Some(&(b'%' as u16)) {
            cleaned.pop();
            pct += 1;
        }
        if cleaned.is_empty() {
            return Ok(Value::Number(0.0));
        }

        let ascii = cleaned.iter().all(|&c| c < 0x80);
        let plain = if ascii {
            let bytes: smallvec::SmallVec<[u8; 64]> = cleaned.iter().map(|&c| c as u8).collect();
            let body = std::str::from_utf8(&bytes).expect("ASCII");
            coerce::parse_plain_number(body, env.locale)
        } else {
            None
        };
        let mut n = match plain {
            Some(n) => n,
            None => {
                let mut loc = env.locale.clone();
                loc.date_order = xlcalc_core::locale::DateOrder::DMY;
                let body = xlcalc_core::text::wide::from_units(&cleaned);
                coerce::parse_number_text(
                    &body,
                    coerce::ParseEnv {
                        locale: &loc,
                        ..env
                    },
                )
                .ok_or(XlError::VALUE)?
                .value
            }
        };
        for _ in 0..pct {
            n = xlcalc_core::x87::div(n, 100.0);
        }
        Ok(Value::num(n))
    })())
}

const CP1252_HIGH: [u32; 32] = [
    0x20AC, 0x81, 0x201A, 0x0192, 0x201E, 0x2026, 0x2020, 0x2021, 0x02C6, 0x2030, 0x0160, 0x2039,
    0x0152, 0x8D, 0x017D, 0x8F, 0x90, 0x2018, 0x2019, 0x201C, 0x201D, 0x2022, 0x2013, 0x2014,
    0x02DC, 0x2122, 0x0161, 0x203A, 0x0153, 0x9D, 0x017E, 0x0178,
];

fn char_fn(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let n = ifuzz(num(ctx, &a[0])?);
        if !(1.0..=255.0).contains(&n) {
            return Err(XlError::VALUE);
        }
        let n = n as u32;
        let cp = if (128..160).contains(&n) {
            CP1252_HIGH[(n - 128) as usize]
        } else {
            n
        };
        Ok(Value::from(char::from_u32(cp).unwrap_or('?').to_string()))
    })())
}

fn code(_: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let c = s.chars().next().ok_or(XlError::VALUE)? as u32;
        let code = if c < 128
            || (128..160).contains(&c) && !CP1252_HIGH.contains(&c)
            || (160..256).contains(&c)
        {
            c
        } else {
            CP1252_HIGH
                .iter()
                .position(|&x| x == c)
                .map_or(63, |i| 128 + i as u32)
        };
        Ok(Value::Number(code as f64))
    })())
}

fn unichar(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let n = num(ctx, &a[0])?;
        if n < 1.0 {
            return Err(XlError::VALUE);
        }
        let u = if n.trunc() >= 2147483648.0 {
            0x8000_0000u32
        } else {
            n.trunc() as u32
        };
        if (0xD800..0xE000).contains(&u) || (0xFDD0..0xFDF0).contains(&u) || (u & 0xFFFE) == 0xFFFE
        {
            return Err(XlError::NA);
        }
        if u > 0x10FFFF {
            return Err(XlError::VALUE);
        }
        let c = char::from_u32(u).ok_or(XlError::VALUE)?;
        Ok(Value::from(c.to_string()))
    })())
}

fn unicode(_: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;

        let mut u = xlcalc_core::text::wide::units(&s);
        let first = u.next().ok_or(XlError::VALUE)?;
        let pair = [Some(first), u.next()].into_iter().flatten();
        let code = match char::decode_utf16(pair).next() {
            Some(Ok(c)) => c as u32,
            _ if !(0xD800..0xDC00).contains(&first) => u32::from(first),
            _ => return Err(XlError::VALUE),
        };
        Ok(Value::Number(f64::from(code)))
    })())
}

fn encodeurl(_: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let s = text(&a[0])?;
        let mut out = String::with_capacity(s.len());
        for b in s.bytes() {
            if b.is_ascii_alphanumeric() || matches!(b, b'-' | b'_' | b'.') {
                out.push(b as char);
            } else {
                out.push_str(&format!("%{b:02X}"));
            }
        }
        if utf16_len(&out) > MAX_TEXT_LEN {
            return Err(XlError::VALUE);
        }
        Ok(Value::from(out))
    })())
}

fn hyperlink(_: &mut EvalCtx, a: &[Value]) -> Value {
    let link = match text(&a[0]) {
        Ok(t) => t,
        Err(e) => return Value::Error(e),
    };

    if link.chars().count() > 255 {
        return Value::Error(XlError::VALUE);
    }
    match a.get(1) {
        None => Value::Text(link.into_owned()),
        Some(Value::Blank) => Value::Number(0.0),
        Some(v) => v.clone(),
    }
}

fn locale_stub(_: &mut EvalCtx, a: &[Value]) -> Value {
    a.iter()
        .find(|v| v.is_error())
        .cloned()
        .unwrap_or(err(XlError::VALUE))
}

fn na_stub(c: &mut EvalCtx, a: &[Value]) -> Value {
    for v in a {
        if let Err(e) = num(c, v) {
            return Value::Error(e);
        }
    }
    err(XlError::NA)
}

#[cfg(test)]
mod case_tests {
    use super::map_case;

    #[test]
    fn upper_lower_branches() {
        assert_eq!(map_case("abc\u{e9}", true), "ABC\u{c9}");
        assert_eq!(map_case("\u{101}\u{13a}", true), "\u{100}\u{139}");
        assert_eq!(map_case("\u{100}\u{139}", false), "\u{101}\u{13a}");
        assert_eq!(map_case("\u{3ac}\u{3c2}", true), "\u{391}\u{3a3}");
        assert_eq!(map_case("\u{1f00}", true), "\u{1f00}");
        assert_eq!(map_case("\u{3a3}a \u{3a3}", false), "\u{3c3}a \u{3c2}");
        assert_eq!(map_case("\u{10428}", true), "\u{10428}");
        assert_eq!(map_case("I", false), "i");
    }
}

#[cfg(test)]
mod join_old {
    use super::*;

    fn each_text_old(ctx: &mut EvalCtx, op: &Operand, mut f: impl FnMut(&str, bool)) -> R<()> {
        let mut failure = None;
        match op {
            Operand::Missing => f("", true),
            Operand::Val(Value::Array(a)) => {
                for v in &a.data {
                    f(&coerce::to_text_ref(v)?, v.is_blank());
                }
            }
            Operand::Val(v) => f(&coerce::to_text_ref(v)?, v.is_blank()),
            Operand::Ref(r) => {
                for area in r.areas() {
                    let area = *area;
                    let arr = ctx.area_array(&area);
                    let vals: &[Value] = match &arr {
                        Value::Array(a) => &a.data,
                        v => std::slice::from_ref(v),
                    };
                    for v in vals {
                        match coerce::to_text_ref(v) {
                            Ok(s) => f(&s, v.is_blank()),
                            Err(e) => {
                                failure = Some(e);
                                break;
                            }
                        }
                    }
                }
            }
        }
        failure.map_or(Ok(()), Err)
    }

    pub(super) fn concat_old(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
        for op in ops {
            if let Operand::Val(Value::Error(e)) = op {
                return Operand::err(*e);
            }
        }
        let mut out = String::with_capacity(ops.len() * 8);
        for op in ops {
            if let Err(e) = each_text_old(ctx, op, |s, _| out.push_str(s)) {
                return Operand::err(e);
            }
        }
        if utf16_len(&out) > MAX_TEXT_LEN {
            return Operand::err(XlError::CALC);
        }
        Operand::Val(Value::from(xlcalc_core::text::wide::join_halves(out)))
    }

    pub(super) fn textjoin_old(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
        if let Operand::Val(Value::Error(e)) = &ops[0] {
            return Operand::err(*e);
        }
        let ignore_empty = match &ops[1] {
            Operand::Val(v) => match boolean(v) {
                Ok(b) => b,
                Err(e) => return Operand::err(e),
            },

            Operand::Missing => true,
            _ => false,
        };

        for op in &ops[2..] {
            if let Operand::Val(Value::Error(e)) = op {
                return Operand::err(*e);
            }
        }

        let mut delims: Vec<String> = Vec::new();
        if let Err(e) = each_text_old(ctx, &ops[0], |s, _| delims.push(s.to_string())) {
            return Operand::err(e);
        }
        if delims.is_empty() {
            delims.push(String::new());
        }

        let mut out = String::new();
        let mut nparts = 0usize;

        let (mut all_n, mut all_len) = (0usize, 0usize);
        for op in &ops[2..] {
            if let Err(e) = each_text_old(ctx, op, |s, blank| {
                if ignore_empty && blank {
                    return;
                }
                all_n += 1;
                all_len += utf16_len(s);
                if !(ignore_empty && s.is_empty()) {
                    if nparts > 0 {
                        out.push_str(&delims[(nparts - 1) % delims.len()]);
                    }
                    out.push_str(s);
                    nparts += 1;
                }
            }) {
                return Operand::err(e);
            }
        }
        let gaps: usize = (0..all_n.saturating_sub(1))
            .map(|i| utf16_len(&delims[i % delims.len()]))
            .sum();
        if all_len + gaps > MAX_TEXT_LEN {
            return Operand::err(XlError::CALC);
        }
        Operand::Val(checked(out))
    }
}

#[cfg(test)]
mod join_tests {
    use super::*;
    use crate::test_support::{Rng, TestBook};
    use xlcalc_core::Array;
    use xlcalc_fnlib::types::Reference;

    fn cell(g: &mut Rng, big: bool) -> Option<Value> {
        let sz = |g: &mut Rng, n: u32| {
            if big {
                g.next(n) as usize
            } else {
                g.next(4) as usize
            }
        };
        Some(match g.next(16) {
            0 | 1 => return None,
            2 => Value::Number(g.next(100000) as f64 / 8.0),
            3 => Value::Number(-1e300 * g.next(5) as f64),
            4 => Value::Bool(g.next(2) == 0),
            5 => Value::from(""),
            6 => Value::from("12"),
            7 => Value::from("h\u{e9}llo \u{1F600}"),
            8 => Value::from("x".repeat(sz(g, 9000)).as_str()),
            9 => Value::from("\u{4e2d}\u{6587}".repeat(sz(g, 6000)).as_str()),
            10 => Value::from("\u{1F600}".repeat(sz(g, 5000)).as_str()),
            11 if g.next(6) == 0 => Value::Error(XlError::NA),

            12 => Value::Number(match g.next(4) {
                0 => g.next(2_000_000) as f64 - 1e6,
                1 => 999_999_999_999_999.0,
                2 => -1e15,
                _ => -0.0,
            }),
            _ => Value::from(format!("t{}", g.next(1000)).as_str()),
        })
    }

    fn lit(t: &str) -> Operand {
        Operand::Val(Value::from(t))
    }

    fn num(x: f64) -> Operand {
        Operand::Val(Value::Number(x))
    }

    fn array(rows: u32, cols: u32, data: Vec<Value>) -> Operand {
        Operand::Val(Value::Array(std::sync::Arc::new(Array::new(
            rows, cols, data,
        ))))
    }

    #[test]
    fn join_matches_the_build_everything_versions() {
        let mut over = 0;
        for seed in 0..120u64 {
            let mut g = Rng(seed * 7919 + 13);
            let big = seed % 3 == 0;
            let rows = 3 + g.next(40);
            let mut tb = TestBook::new();
            for c in 0..3u32 {
                for r in 0..rows {
                    if let Some(v) = cell(&mut g, big) {
                        tb.put(r, c, v);
                    }
                }
            }

            tb.put(1, 0, Value::from(""));
            tb.put(2, 1, Value::Number(1.0 / 3.0));
            if seed % 5 == 0 {
                tb.put(rows / 2, 2, Value::Error(XlError::DIV0));
            }
            let a = tb.area(0, 0, rows - 1, 0);
            let ac = tb.area(0, 0, rows - 1, 2);
            let tail = tb.area(rows / 2, 2, rows - 1, 2);
            let colon = tb.area(0, 3, 1999, 3);
            let multi = |areas: &[(u32, u32, u32, u32)]| {
                Operand::Ref(Reference::Multi(
                    areas
                        .iter()
                        .map(|&(r0, c0, r1, c1)| tb.area_of(r0, c0, r1, c1))
                        .collect::<Vec<_>>()
                        .into(),
                ))
            };
            let text = |s: &str| Value::from(s);
            let tj = [
                vec![lit(","), Operand::Val(Value::Bool(true)), a.clone()],
                vec![lit(","), Operand::Val(Value::Bool(false)), a.clone()],
                vec![lit("--"), Operand::Missing, ac.clone()],
                vec![
                    lit(""),
                    Operand::Val(Value::Bool(false)),
                    ac.clone(),
                    tail.clone(),
                ],
                vec![
                    array(
                        2,
                        2,
                        vec![text("a"), text("bb"), text(""), text("\u{1F600}")],
                    ),
                    Operand::Val(Value::Bool(true)),
                    ac.clone(),
                ],
                vec![
                    tb.area(0, 1, 2, 1),
                    Operand::Val(Value::Bool(false)),
                    ac.clone(),
                ],
                vec![
                    lit("-"),
                    Operand::Val(Value::Bool(true)),
                    a.clone(),
                    array(
                        1,
                        3,
                        vec![Value::Number(1.0), Value::Number(2.0), Value::Number(3.0)],
                    ),
                    lit("zz"),
                    tb.area(0, 0, 0, 1),
                    num(1.5),
                ],
                vec![
                    lit("-"),
                    Operand::Val(Value::Bool(false)),
                    a.clone(),
                    colon.clone(),
                ],
                vec![
                    lit("-"),
                    Operand::Val(Value::Bool(true)),
                    multi(&[(0, 0, 2, 0), (0, 2, 2, 2)]),
                ],
            ];
            let cc = [
                vec![a.clone()],
                vec![
                    ac.clone(),
                    tail.clone(),
                    lit("q"),
                    array(1, 2, vec![Value::Number(1.0), Value::Number(2.0)]),
                    num(5.0),
                ],
                vec![
                    tb.area(0, 0, rows - 1, 1),
                    Operand::Val(Value::Bool(true)),
                    tb.area(0, 3, 49, 3),
                ],
                vec![multi(&[(0, 0, 2, 0), (0, 1, 2, 1)]), a.clone()],
                vec![],
            ];
            let book = tb.0.book();
            let mut ctx = EvalCtx::new(book, tb.host());
            let mut run = |what: &str, i: usize, new: Operand, old: Operand| {
                let (n, o) = (format!("{new:?}"), format!("{old:?}"));

                let late_error = o.contains("Error") && !o.contains("Calc") && n.contains("Calc");
                if !late_error {
                    assert_eq!(n, o, "seed {seed}: {what} {i}");
                }
                if o.contains("Calc") {
                    over += 1;
                }
            };
            for (i, ops) in tj.iter().enumerate() {
                let (new, old) = (
                    textjoin(&mut ctx, ops),
                    join_old::textjoin_old(&mut ctx, ops),
                );
                run("TEXTJOIN", i, new, old);
            }
            for (i, ops) in cc.iter().enumerate() {
                let (new, old) = (concat(&mut ctx, ops), join_old::concat_old(&mut ctx, ops));
                run("CONCAT", i, new, old);
            }
        }
        assert!(over > 20, "only {over} over-the-limit cases");
    }
}
