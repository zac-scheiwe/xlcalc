use super::text::{find, left_right, map_case, mid, replace};
use super::{args, scalar, FnDef};
use crate::eval::EvalCtx;
use xlcalc_core::number::ffuzz;
use xlcalc_core::number::format_general;
use xlcalc_core::number::sfix;
use xlcalc_core::text::utf16_len;
use xlcalc_core::{Array, Value, XlError, MAX_TEXT_LEN};
use xlcalc_fnlib::args::boolean;
use xlcalc_fnlib::args::err;
use xlcalc_fnlib::args::ifuzz;
use xlcalc_fnlib::args::lfix;
use xlcalc_fnlib::args::num;
use xlcalc_fnlib::args::opval;
use xlcalc_fnlib::args::text;
use xlcalc_fnlib::args::val;
use xlcalc_fnlib::args::R;
use xlcalc_fnlib::types::Operand;
use xlcalc_numfmt::decimal::Dec;
use xlcalc_numfmt::{typed_elapsed_ok, FixedDigits, NumberFormat};

pub const DEFS: &[FnDef] = &[
    scalar("TEXT", 2, 2, text_fn),
    args("FIXED", 1, 3, "VVV", |c, o| {
        let vals: smallvec::SmallVec<[Value; 3]> = o
            .iter()
            .enumerate()
            .map(|(i, op)| match op {
                Operand::Val(v) => v.clone(),
                _ if i == 1 => Value::Number(2.0),
                _ => Value::Blank,
            })
            .collect();
        Operand::Val(fixed(c, &vals))
    }),
    scalar("DOLLAR", 1, 2, dollar),
    scalar("USDOLLAR", 1, 2, dollar),
    scalar("VALUETOTEXT", 1, 2, valuetotext),
    args("ARRAYTOTEXT", 1, 2, "MV", arraytotext),
    args("TEXTBEFORE", 2, 6, "VRVVVV", |c, o| {
        before_after(c, o, true)
    }),
    args("TEXTAFTER", 2, 6, "VRVVVV", |c, o| {
        before_after(c, o, false)
    }),
    args("TEXTSPLIT", 2, 6, "VRRVVR", textsplit),
    scalar("BAHTTEXT", 1, 1, bahttext),
    scalar("LENB", 1, 1, |_, a| {
        val(text(&a[0]).map(|s| Value::Number(utf16_len(&s) as f64)))
    }),
    scalar("LEFTB", 1, 2, |c, a| left_right(c, a, true)),
    scalar("RIGHTB", 1, 2, |c, a| left_right(c, a, false)),
    scalar("MIDB", 3, 3, midb),
    scalar("FINDB", 2, 3, |c, a| find(c, a, false)),
    scalar("SEARCHB", 2, 3, |c, a| find(c, a, true)),
    scalar("REPLACEB", 4, 4, replace),
];

const MAX_FORMATTED: usize = 255;

fn limited_bytes(b: &[u8]) -> Value {
    let s = std::str::from_utf8(b).expect("UTF-8 digits, separators and currency");
    if s.len() > MAX_FORMATTED && utf16_len(s) > MAX_FORMATTED {
        err(XlError::VALUE)
    } else {
        Value::from(s)
    }
}

fn limited(s: String, max: usize, e: XlError) -> Value {
    if s.len() > max && utf16_len(&s) > max {
        err(e)
    } else {
        Value::from(s)
    }
}

fn compile_text_format(code: &str) -> Result<NumberFormat, XlError> {
    NumberFormat::parse(code)
        .and_then(|f| typed_elapsed_ok(code).then_some(f).ok_or(XlError::VALUE))
}

type Compiled = Result<std::sync::Arc<NumberFormat>, XlError>;

#[derive(Default)]
pub struct FormatCache {
    map: std::collections::HashMap<String, Compiled>,

    last: Option<(String, Compiled)>,

    pub lits: crate::eval::lit::LitCopies,
}

impl FormatCache {
    fn get(&mut self, code: &str) -> Compiled {
        if let Some((_, f)) = self.last.as_ref().filter(|(k, _)| k == code) {
            return f.clone();
        }
        let out = match self.map.get(code) {
            Some(hit) => hit.clone(),
            None => {
                let out = compile_text_format(code).map(std::sync::Arc::new);
                if self.map.len() >= 256 {
                    self.map.clear();
                }
                self.map.insert(code.to_string(), out.clone());
                out
            }
        };
        self.last = Some((code.to_string(), out.clone()));
        out
    }
}

#[derive(Default)]
pub struct TextFormats(std::sync::Mutex<FormatCache>);

fn cached_format(local: Option<&mut FormatCache>, shared: &TextFormats, code: &str) -> Compiled {
    match local {
        Some(cache) => cache.get(code),
        None => shared.0.lock().unwrap_or_else(|e| e.into_inner()).get(code),
    }
}

pub fn text_of_number(
    wb: crate::host::BookRef<'_>,
    local: Option<&mut FormatCache>,
    n: f64,
    code: &str,
) -> Option<Value> {
    let f = cached_format(local, &wb.calc.text_formats, code).ok()?;
    let r = f
        .format(
            &Value::Number(n),
            &wb.model.locale,
            wb.model.settings.date_system,
        )
        .ok()?;
    (utf16_len(&r.text) <= MAX_FORMATTED).then(|| Value::from(r.text))
}

fn text_fn(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    let v = match &a[0] {
        Value::Error(e) => return err(*e),
        Value::Text(s) if utf16_len(s) > MAX_FORMATTED => return err(XlError::VALUE),
        Value::Text(s) => match ctx.to_number(&a[0]) {
            Ok(n) => Value::Number(n),
            Err(_) => Value::Text(s.clone()),
        },
        other => other.clone(),
    };
    let f = match &a[1] {
        Value::Text(s) => cached_format(ctx.formats.as_mut(), &ctx.wb.calc.text_formats, s),
        Value::Number(n) => compile_text_format(&format_general(*n)).map(std::sync::Arc::new),
        Value::Blank => compile_text_format("").map(std::sync::Arc::new),
        Value::Error(e) => return err(*e),
        _ => return err(XlError::VALUE),
    };
    let f = match f {
        Ok(f) => f,
        Err(e) => return err(e),
    };
    match f.format(&v, ctx.locale, ctx.wb.model.settings.date_system) {
        Ok(r) => limited(r.text, MAX_FORMATTED, XlError::VALUE),
        Err(e) => err(e),
    }
}

fn decimals_arg(ctx: &EvalCtx, a: &[Value], blank_default: f64) -> R<i32> {
    let d = match a.get(1) {
        None => 2.0,
        Some(Value::Blank) => blank_default,
        Some(v) => ifuzz(num(ctx, v)?),
    };
    if d > 127.0 {
        return Err(XlError::VALUE);
    }
    Ok(d.max(-400.0) as i32)
}

fn fixed(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;

        if let Some(v) = a.get(1) {
            if !matches!(v, Value::Blank) {
                num(ctx, v)?;
            }
        }
        let d = decimals_arg(ctx, a, 0.0);
        let no_commas = match a.get(2) {
            None | Some(Value::Blank) => false,
            Some(v) => boolean(v)?,
        };
        let d = d?;
        let f = FixedDigits::new(x, d);
        let mut out = smallvec::SmallVec::<[u8; 64]>::new();
        if x < 0.0 && !f.is_zero() {
            out.push(b'-');
        }
        f.write(d, !no_commas, ctx.locale, &mut out);
        Ok(limited_bytes(&out))
    })())
}

fn dollar(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let d = decimals_arg(ctx, a, 0.0)?;
        let loc = ctx.locale;
        let f = FixedDigits::new(x, d);

        let negative = x < 0.0 && !(d < 0 && f.is_zero());
        let mut out = smallvec::SmallVec::<[u8; 64]>::new();
        if negative {
            out.push(b'-');
        }
        out.extend_from_slice(loc.currency.as_bytes());
        f.write(d, true, loc, &mut out);
        Ok(limited_bytes(&out))
    })())
}

fn strict_arg(ctx: &EvalCtx, v: Option<&Value>) -> R<bool> {
    let f = match v {
        None | Some(Value::Blank) => 0.0,
        Some(v) => sfix(num(ctx, v)?) as f64,
    };
    match f as i64 {
        0 => Ok(false),
        1 => Ok(true),
        _ => Err(XlError::VALUE),
    }
}

fn quote(s: &str) -> String {
    format!("\"{}\"", s.replace('"', "\"\""))
}

fn value_text(v: &Value, strict: bool) -> String {
    match v {
        Value::Text(s) => {
            if strict {
                quote(s)
            } else {
                s.to_string()
            }
        }
        Value::Number(n) => format_general(*n),
        Value::Bool(b) => if *b { "TRUE" } else { "FALSE" }.to_string(),
        Value::Error(e) => e.as_str().to_string(),
        Value::Blank => String::new(),
        Value::Array(_) | Value::Lambda(_) => XlError::VALUE.as_str().to_string(),
    }
}

fn valuetotext(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    let strict = match strict_arg(ctx, a.get(1)) {
        Ok(s) => s,
        Err(e) => return err(e),
    };
    limited(value_text(&a[0], strict), MAX_TEXT_LEN, XlError::CALC)
}

fn arraytotext(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    let strict = match ops.get(1) {
        None | Some(Operand::Missing) => false,
        Some(Operand::Val(v)) => match strict_arg(ctx, Some(v)) {
            Ok(s) => s,
            Err(e) => return Operand::err(e),
        },
        Some(_) => return Operand::err(XlError::VALUE),
    };
    let grid = match xlcalc_fnlib::args::Grid::from_operand(&ops[0]) {
        Ok(g) => g,
        Err(e) => return Operand::err(e),
    };
    let (rows, cols) = (grid.rows(), grid.cols());
    if rows == 1 && cols == 1 {
        match grid.get(ctx, 0, 0) {
            Value::Error(e) if !matches!(grid, xlcalc_fnlib::args::Grid::Array(_)) => {
                return Operand::err(e)
            }
            Value::Blank if !matches!(grid, xlcalc_fnlib::args::Grid::Scalar(_)) => {
                return Operand::err(XlError::VALUE)
            }
            _ => {}
        }
    }
    let mut out = String::new();
    if strict {
        out.push('{');
    }
    for r in 0..rows {
        for c in 0..cols {
            if r > 0 || c > 0 {
                if !strict {
                    out.push_str(", ");
                } else if c == 0 {
                    out.push(';');
                } else {
                    out.push(',');
                }
            }
            let v = grid.get(ctx, r, c);
            out.push_str(&value_text(&v, strict));
        }
        if utf16_len(&out) > MAX_TEXT_LEN {
            return Operand::err(XlError::CALC);
        }
    }
    if strict {
        out.push('}');
    }
    Operand::Val(limited(out, MAX_TEXT_LEN, XlError::CALC))
}

fn lower_chars(t: &[char]) -> Vec<char> {
    map_case(&t.iter().collect::<String>(), false)
        .chars()
        .collect()
}

fn scalar_like(op: &Operand) -> bool {
    match op {
        Operand::Val(Value::Array(_)) => false,
        Operand::Ref(r) => r.single().is_some_and(|a| a.rect.is_cell()),
        _ => true,
    }
}

fn scalar_error(ctx: &mut EvalCtx, op: &Operand) -> Option<XlError> {
    if !scalar_like(op) {
        return None;
    }
    match op {
        Operand::Val(Value::Error(e)) => Some(*e),
        Operand::Ref(_) => match ctx.deref(op.clone()) {
            Value::Error(e) => Some(e),
            _ => None,
        },
        _ => None,
    }
}

fn delimiters(ctx: &mut EvalCtx, op: &Operand, forbid_empty: bool) -> R<Vec<Vec<char>>> {
    let grid = xlcalc_fnlib::args::Grid::from_operand(op)?;
    let mut out = Vec::new();
    for r in 0..grid.rows() {
        for c in 0..grid.cols() {
            let v = grid.get(ctx, r, c);
            let t: Vec<char> = text(&v)?.chars().collect();
            if forbid_empty && t.is_empty() {
                return Err(XlError::VALUE);
            }
            out.push(t);
        }
    }
    Ok(out)
}

struct Matcher {
    delims: Vec<Vec<char>>,
    fold: bool,
}

impl Matcher {
    fn new(delims: Vec<Vec<char>>, fold: bool) -> Matcher {
        let delims = if fold {
            delims.iter().map(|d| lower_chars(d)).collect()
        } else {
            delims
        };
        Matcher { delims, fold }
    }

    fn view(&self, t: &[char]) -> Vec<char> {
        if self.fold {
            lower_chars(t)
        } else {
            t.to_vec()
        }
    }

    fn longest_at(&self, t: &[char], p: usize, end: usize) -> Option<usize> {
        let mut best: Option<usize> = None;
        for d in &self.delims {
            if d.is_empty() || p + d.len() > end {
                continue;
            }
            if d[..] == t[p..p + d.len()] && best.is_none_or(|b| d.len() > b) {
                best = Some(d.len());
            }
        }
        best
    }
}

fn flag_value(ctx: &EvalCtx, op: Option<&Operand>) -> R<Option<f64>> {
    match op {
        None | Some(Operand::Missing) => Ok(None),
        Some(Operand::Val(v)) => Ok(Some(num(ctx, v)?.floor())),
        Some(_) => Err(XlError::VALUE),
    }
}

fn int_flag(ctx: &EvalCtx, op: Option<&Operand>) -> R<bool> {
    flag_bool(flag_value(ctx, op)?)
}

fn flag_bool(x: Option<f64>) -> R<bool> {
    match x {
        None => Ok(false),
        Some(0.0) => Ok(false),
        Some(1.0) => Ok(true),
        Some(_) => Err(XlError::VALUE),
    }
}

fn before_after_simple(ops: &[Operand], before: bool) -> Option<Operand> {
    let [Operand::Val(v), Operand::Val(Value::Text(d))] = ops else {
        return None;
    };
    if d.is_empty() {
        return None;
    }
    let t = text(v).ok()?;
    Some(match t.find(&**d) {
        Some(p) => Operand::Val(Value::from(if before {
            &t[..p]
        } else {
            &t[p + d.len()..]
        })),
        None => Operand::err(XlError::NA),
    })
}

fn before_after(ctx: &mut EvalCtx, ops: &[Operand], before: bool) -> Operand {
    if let Some(r) = before_after_simple(ops, before) {
        return r;
    }
    opval((|| {
        let t: Vec<char> = match &ops[0] {
            Operand::Val(v) => text(v)?.chars().collect(),
            _ => Vec::new(),
        };

        if let Some(e) = scalar_error(ctx, &ops[1]) {
            return Err(e);
        }
        let explicit = matches!(ops.get(2), Some(Operand::Val(_)));
        let n = match ops.get(2) {
            None | Some(Operand::Missing) => 1.0,
            Some(Operand::Val(v)) => ffuzz(num(ctx, v)?),
            Some(_) => return Err(XlError::VALUE),
        };

        let (fold, match_end) = (flag_value(ctx, ops.get(3))?, flag_value(ctx, ops.get(4))?);
        let (fold, match_end) = (flag_bool(fold)?, flag_bool(match_end)?);
        let not_found = match ops.get(5) {
            None | Some(Operand::Missing) => None,
            Some(Operand::Val(v)) => Some(v.clone()),
            Some(_) => return Err(XlError::VALUE),
        };
        let delims = match &ops[1] {
            Operand::Missing => vec![Vec::new()],
            op => delimiters(ctx, op, false)?,
        };
        if n == 0.0 {
            return Err(XlError::VALUE);
        }
        let slice =
            |a: usize, b: usize| -> Value { Value::from(t[a..b].iter().collect::<String>()) };
        let len = t.len();

        if delims.iter().any(|d| d.is_empty()) {
            let one_char = t
                .iter()
                .map(|&c| xlcalc_core::text::wide::char_units(c))
                .sum::<usize>()
                == 1;
            let at = if n > 0.0 && !one_char { 0 } else { len };
            return Ok(if before { slice(0, at) } else { slice(at, len) });
        }

        let u16len = |s: &[char]| {
            s.iter()
                .map(|&c| xlcalc_core::text::wide::char_units(c))
                .sum::<usize>()
        };
        let min_len = delims.iter().map(|d| u16len(d)).min().unwrap_or(0) as f64;
        let max_instance = u16len(&t) as f64 - min_len + 1.0;
        if explicit && n.abs() > max_instance {
            return Err(XlError::VALUE);
        }
        let fits = max_instance >= 1.0;
        let m = Matcher::new(delims, fold);
        let tv = m.view(&t);
        let want = n.abs() as usize;
        let mut count = 0usize;
        let mut found: Option<(usize, usize)> = None;
        if n > 0.0 {
            let mut p = 0;
            while p < len {
                if let Some(l) = m.longest_at(&tv, p, len) {
                    count += 1;
                    if count == want {
                        found = Some((p, l));
                        break;
                    }
                    p += l;
                } else {
                    p += 1;
                }
            }
        } else {
            let mut end = len;
            let mut p = len;
            while p > 0 {
                p -= 1;
                if let Some(l) = m.longest_at(&tv, p, end) {
                    count += 1;
                    if count == want {
                        found = Some((p, l));
                        break;
                    }
                    end = p;
                }
            }
        }
        if found.is_none() && match_end && fits && count + 1 == want {
            found = Some(if n > 0.0 { (len, 0) } else { (0, 0) });
        }
        match found {
            Some((p, l)) => Ok(if before {
                slice(0, p)
            } else {
                slice(p + l, len)
            }),
            None => match not_found {
                Some(v) => Ok(Value::Text(text(&v)?.into_owned())),
                None => Err(XlError::NA),
            },
        }
    })())
}

fn split_delims(ctx: &mut EvalCtx, op: Option<&Operand>) -> R<Option<Vec<Vec<char>>>> {
    match op {
        None | Some(Operand::Missing) => Ok(None),
        Some(op) => Ok(Some(delimiters(ctx, op, true)?)),
    }
}

fn textsplit_simple(ops: &[Operand]) -> Option<Operand> {
    let [Operand::Val(v), Operand::Val(Value::Text(d))] = ops else {
        return None;
    };
    if d.is_empty() {
        return None;
    }
    let t = text(v).ok()?;
    if t.is_empty() {
        return None;
    }
    let data: Vec<Value> = t.split(&**d).map(Value::from).collect();
    Some(Operand::Val(
        Array::new(1, data.len() as u32, data).into_value(),
    ))
}

fn textsplit(ctx: &mut EvalCtx, ops: &[Operand]) -> Operand {
    if let Some(r) = textsplit_simple(ops) {
        return r;
    }
    let r = (|| -> R<Value> {
        let t: Vec<char> = match &ops[0] {
            Operand::Val(v) => text(v)?.chars().collect(),
            _ => Vec::new(),
        };
        for op in &ops[1..ops.len().min(3)] {
            if let Some(e) = scalar_error(ctx, op) {
                return Err(e);
            }
        }
        let ignore_empty = match ops.get(3) {
            None | Some(Operand::Missing) => false,
            Some(Operand::Val(v)) => boolean(v)?,
            Some(_) => return Err(XlError::VALUE),
        };
        let fold = int_flag(ctx, ops.get(4))?;
        let pad = match ops.get(5) {
            None => Value::Error(XlError::NA),
            Some(Operand::Missing) => Value::Blank,
            Some(Operand::Ref(r)) if r.single().is_none() => Value::Error(XlError::VALUE),
            Some(Operand::Val(Value::Array(_))) => return Err(XlError::VALUE),
            Some(op) => match xlcalc_fnlib::args::Grid::from_operand(op)? {
                g if g.rows() == 1 && g.cols() == 1 => g.get(ctx, 0, 0),
                _ => return Err(XlError::VALUE),
            },
        };
        let col = split_delims(ctx, ops.get(1));
        let row = split_delims(ctx, ops.get(2));

        if t.is_empty() && (col.is_err() || row.is_err()) {
            return Err(XlError::VALUE);
        }
        let (col, row) = (col?, row?);
        if col.is_none() && row.is_none() {
            return Err(XlError::VALUE);
        }
        if t.is_empty() {
            return Err(XlError::VALUE);
        }
        let cm = Matcher::new(col.unwrap_or_default(), fold);
        let rm = Matcher::new(row.unwrap_or_default(), fold);
        let tv = cm.view(&t);
        let len = t.len();
        let mut rows: Vec<Vec<String>> = vec![Vec::new()];
        let (mut start, mut p) = (0usize, 0usize);
        while p < len {
            if let Some(l) = cm.longest_at(&tv, p, len) {
                rows.last_mut().unwrap().push(t[start..p].iter().collect());
                p += l;
                start = p;
            } else if let Some(l) = rm.longest_at(&tv, p, len) {
                rows.last_mut().unwrap().push(t[start..p].iter().collect());
                rows.push(Vec::new());
                p += l;
                start = p;
            } else {
                p += 1;
            }
        }
        rows.last_mut().unwrap().push(t[start..].iter().collect());
        if ignore_empty {
            rows = rows
                .into_iter()
                .map(|r| r.into_iter().filter(|s| !s.is_empty()).collect::<Vec<_>>())
                .filter(|r| !r.is_empty())
                .collect();
        }
        if rows.is_empty() {
            return Err(XlError::CALC);
        }
        let width = rows.iter().map(Vec::len).max().unwrap_or(1);
        let nrows = rows.len();
        let mut data = Vec::with_capacity(nrows * width);
        for r in rows {
            let k = r.len();
            data.extend(r.into_iter().map(Value::from));
            data.extend(std::iter::repeat_n(pad.clone(), width - k));
        }
        Ok(Array::new(nrows as u32, width as u32, data).into_value())
    })();
    opval(r)
}

const THAI_DIGITS: [&str; 10] = [
    "ศูนย์",
    "หนึ่ง",
    "สอง",
    "สาม",
    "สี่",
    "ห้า",
    "หก",
    "เจ็ด",
    "แปด",
    "เก้า",
];
const THAI_UNITS: [&str; 6] = ["", "สิบ", "ร้อย", "พัน", "หมื่น", "แสน"];

fn thai_group(digits: &[u8], higher: bool, out: &mut String) {
    let n = digits.len();
    for (i, &d) in digits.iter().enumerate() {
        let pos = n - 1 - i;
        if d == 0 {
            continue;
        }
        let any_before = higher || digits[..i].iter().any(|&x| x != 0);
        match pos {
            0 => out.push_str(if d == 1 && any_before {
                "เอ็ด"
            } else {
                THAI_DIGITS[d as usize]
            }),
            1 => {
                match d {
                    1 => {}
                    2 => out.push_str("ยี่"),
                    _ => out.push_str(THAI_DIGITS[d as usize]),
                }
                out.push_str(THAI_UNITS[1]);
            }
            _ => {
                out.push_str(THAI_DIGITS[d as usize]);
                out.push_str(THAI_UNITS[pos]);
            }
        }
    }
}

fn thai_number(digits: &[u8], out: &mut String) {
    let first = digits.iter().position(|&d| d != 0);
    let Some(first) = first else { return };
    let digits = &digits[first..];
    let n = digits.len();
    let groups = n.div_ceil(6);
    let head = n - (groups - 1) * 6;
    let mut start = 0;
    for g in 0..groups {
        let len = if g == 0 { head } else { 6 };
        let group = &digits[start..start + len];
        thai_group(
            group,
            start > 0 && digits[..start].iter().any(|&x| x != 0),
            out,
        );
        start += len;
        if g + 1 < groups {
            out.push_str("ล้าน");
        }
    }
}

fn bahttext(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    val((|| {
        let x = num(ctx, &a[0])?;
        let d = Dec::from_f64(x).round_to(2);
        let baht = d.int_digits();
        let satang = d.frac_digits(2);
        let mut out = String::new();
        if x < 0.0 {
            out.push_str("ลบ");
        }
        let has_baht = baht.iter().any(|&b| b != 0);
        let has_satang = satang.iter().any(|&b| b != 0);
        if has_baht {
            thai_number(&baht, &mut out);
            out.push_str("บาท");
        } else if !has_satang {
            out.push_str("ศูนย์บาท");
        }
        if has_satang {
            thai_number(&satang, &mut out);
            out.push_str("สตางค์");
        } else {
            out.push_str("ถ้วน");
        }
        Ok(Value::from(out))
    })())
}

fn midb(ctx: &mut EvalCtx, a: &[Value]) -> Value {
    let chk = (|| {
        text(&a[0])?;
        let start = lfix(num(ctx, &a[1])?);
        let n = lfix(num(ctx, &a[2])?);
        if start < 1 || n < 0 {
            return Err(XlError::VALUE);
        }
        Ok(())
    })();
    match chk {
        Ok(()) => mid(ctx, a),
        Err(e) => err(e),
    }
}

#[cfg(test)]
mod format_cache_tests {
    use super::*;

    #[test]
    fn cached_format_equals_a_fresh_compile() {
        let codes = [
            "0.00",
            "0.00",
            "#,##0",
            "yyyy-mm-dd",
            "0.00",
            "",
            "@",
            "0.0%",
            "[h]:mm",
            "bogus\"",
            "0.00E+00",
            "0.00",
            "[>5]0;0.0",
            "bogus\"",
            "General",
        ];
        let mut formats = FormatCache::default();
        for _ in 0..3 {
            for code in codes {
                let hit = cached_format(Some(&mut formats), &TextFormats::default(), code);
                let fresh = compile_text_format(code);
                match (hit, fresh) {
                    (Ok(a), Ok(b)) => assert_eq!(format!("{a:?}"), format!("{b:?}"), "{code}"),
                    (Err(a), Err(b)) => assert_eq!(a, b, "{code}"),
                    _ => panic!("{code}"),
                }
            }
        }
    }
}
