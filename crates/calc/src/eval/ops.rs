use std::cmp::Ordering;
use std::sync::Arc;

use super::EvalCtx;
use xlcalc_core::number;
use xlcalc_core::text;
use xlcalc_core::{Array, Value, XlError};
use xlcalc_parser::ast::{BinOp, UnaryOp};

fn map_array(a: Arc<Array>, mut g: impl FnMut(&Value) -> Value) -> Value {
    match Arc::try_unwrap(a) {
        Ok(mut a) => {
            for x in a.data.iter_mut() {
                *x = g(x);
            }
            Array::new(a.rows, a.cols, a.data).into_value()
        }
        Err(a) => Array::new(a.rows, a.cols, a.data.iter().map(&mut g).collect()).into_value(),
    }
}

pub fn map1(v: Value, f: impl FnMut(&Value) -> Value) -> Value {
    match v {
        Value::Array(a) => map_array(a, f),
        other => {
            let mut f = f;
            f(&other)
        }
    }
}

pub fn map2(a: Value, b: Value, mut f: impl FnMut(&Value, &Value) -> Value) -> Value {
    match (a, b) {
        (Value::Array(x), Value::Array(y)) => {
            if x.rows == y.rows && x.cols == y.cols {
                return match Arc::try_unwrap(x) {
                    Ok(mut x) => {
                        for (p, q) in x.data.iter_mut().zip(y.data.iter()) {
                            *p = f(p, q);
                        }
                        Array::new(x.rows, x.cols, x.data).into_value()
                    }
                    Err(x) => {
                        let data = x.data.iter().zip(y.data.iter()).map(|(p, q)| f(p, q));
                        Array::new(x.rows, x.cols, data.collect()).into_value()
                    }
                };
            }
            let rows = x.rows.max(y.rows);
            let cols = x.cols.max(y.cols);

            let index = |a: &Array, r: u32, c: u32| {
                let rr = if a.rows == 1 { 0 } else { r };
                let cc = if a.cols == 1 { 0 } else { c };
                (rr < a.rows && cc < a.cols).then(|| (rr * a.cols + cc) as usize)
            };
            Array::from_fn(rows, cols, |r, c| {
                match (index(&x, r, c), index(&y, r, c)) {
                    (Some(i), Some(j)) => f(&x.data[i], &y.data[j]),
                    _ => Value::Error(XlError::NA),
                }
            })
            .into_value()
        }
        (Value::Array(x), b) => map_array(x, |p| f(p, &b)),
        (a, Value::Array(y)) => map_array(y, |q| f(&a, q)),
        (a, b) => f(&a, &b),
    }
}

pub fn unary(ctx: &EvalCtx, op: UnaryOp, v: Value) -> Value {
    if op == UnaryOp::Plus {
        return v;
    }
    map1(v, |x| match ctx.to_number(x) {
        Ok(n) => Value::Number(number::normalize(-n)),
        Err(e) => Value::Error(e),
    })
}

pub fn percent(ctx: &EvalCtx, v: Value) -> Value {
    map1(v, |x| match ctx.to_number(x) {
        Ok(n) => Value::num(xlcalc_core::x87::div(n, 100.0)),
        Err(e) => Value::Error(e),
    })
}

pub fn arith(op: BinOp, a: f64, b: f64) -> Value {
    use xlcalc_core::x87;
    let r = match op {
        BinOp::Add => x87::add(a, b),
        BinOp::Sub => x87::sub(a, b),
        BinOp::Mul => number::flush_subnormal(x87::mul(a, b)),
        BinOp::Div => {
            if b == 0.0 {
                return Value::Error(XlError::DIV0);
            }
            number::flush_subnormal(x87::div(a, b))
        }
        BinOp::Pow => return power(a, b),
        _ => unreachable!(),
    };
    Value::num(r)
}

pub fn power(a: f64, b: f64) -> Value {
    if a == 0.0 {
        if b == 0.0 {
            return Value::Error(XlError::NUM);
        }
        if b < 0.0 {
            return Value::Error(XlError::DIV0);
        }
        return Value::Number(0.0);
    }
    if a < 0.0 && b.fract() != 0.0 {
        let k = number::round15(xlcalc_core::x87::div(1.0, b.abs()));
        if k.fract() == 0.0 && k < 2147483647.0 && k % 2.0 != 0.0 {
            return Value::num(-xlcalc_core::xmath::pow(-a, b));
        }
        return Value::Error(XlError::NUM);
    }

    if a < 0.0 && b.abs() >= 4294967295.0 {
        return Value::Error(XlError::NUM);
    }
    if b < 0.0 {
        let den = xlcalc_core::xmath::pow(a, -b);
        if den.is_finite() && number::flush_subnormal(den) == 0.0 {
            return Value::Error(XlError::DIV0);
        }
    }
    let r = xlcalc_core::xmath::pow(a, b);
    if r.is_finite() {
        Value::Number(number::normalize(number::flush_subnormal(r)))
    } else {
        Value::Error(XlError::NUM)
    }
}

pub fn num_binary(op: BinOp, x: f64, y: f64, snap: bool) -> Value {
    let v = arith(op, x, y);
    if snap {
        if let Value::Number(r) = v {
            let y2 = if op == BinOp::Sub { -y } else { y };
            return Value::Number(number::normalize(number::snap_add(x, y2, r)));
        }
    }
    v
}

fn concat_operand(v: &Value) -> Result<std::borrow::Cow<'_, str>, xlcalc_core::XlError> {
    use std::borrow::Cow;
    match v {
        Value::Text(s) => Ok(Cow::Borrowed(s)),
        Value::Number(n) => Ok(Cow::Owned(xlcalc_core::number::format_general(*n))),
        Value::Bool(b) => Ok(Cow::Borrowed(if *b { "TRUE" } else { "FALSE" })),
        Value::Blank => Ok(Cow::Borrowed("")),
        Value::Error(e) => Err(*e),
        Value::Array(_) | Value::Lambda(_) => Err(xlcalc_core::XlError::VALUE),
    }
}

pub fn concat_values(a: &Value, b: &Value) -> Value {
    let x = match concat_operand(a) {
        Ok(x) => x,
        Err(e) => return Value::Error(e),
    };
    let y = match concat_operand(b) {
        Ok(y) => y,
        Err(e) => return Value::Error(e),
    };
    let len = x.len() + y.len();

    if len > 0
        && len <= xlcalc_core::MAX_TEXT_LEN
        && !text::wide::has_halves(&x)
        && !text::wide::has_halves(&y)
    {
        let mut buf = smallvec::SmallVec::<[u8; 256]>::new();
        buf.extend_from_slice(x.as_bytes());
        buf.extend_from_slice(y.as_bytes());
        if let Ok(joined) = std::str::from_utf8(&buf) {
            return Value::Text(std::sync::Arc::from(joined));
        }
    }
    let mut s = String::with_capacity(len);
    s.push_str(&x);
    s.push_str(&y);
    s = text::wide::join_halves(s);

    if text::utf16_len(&s) > xlcalc_core::MAX_TEXT_LEN {
        s = text::utf16_slice(&s, 0, xlcalc_core::MAX_TEXT_LEN);
    }
    if s.is_empty() && (a.is_cell_empty() || b.is_cell_empty()) {
        return Value::Text(xlcalc_core::cell_empty());
    }
    Value::from(s)
}

pub type ConcatParts = smallvec::SmallVec<[Value; 8]>;

pub fn concat_chain(ctx: &mut EvalCtx, vals: ConcatParts) -> Value {
    if !vals.iter().any(|v| matches!(v, Value::Array(_))) {
        if let Some(v) = concat_flat(&vals) {
            return v;
        }
    }
    let mut it = vals.into_iter();
    let first = it.next().unwrap_or(Value::Blank);
    it.fold(first, |acc, v| binary(ctx, BinOp::Concat, acc, v))
}

fn concat_flat(vals: &[Value]) -> Option<Value> {
    let mut buf = smallvec::SmallVec::<[u8; 256]>::new();
    for v in vals {
        match v {
            Value::Text(s) => buf.extend_from_slice(s.as_bytes()),
            Value::Number(n) => match number::general_int(*n) {
                Some(i) => push_int(&mut buf, i),
                None => buf.extend_from_slice(number::format_general(*n).as_bytes()),
            },
            Value::Bool(b) => buf.extend_from_slice(if *b { b"TRUE" } else { b"FALSE" }),
            Value::Blank => {}
            Value::Error(e) => return Some(Value::Error(*e)),
            Value::Array(_) | Value::Lambda(_) => return Some(Value::Error(XlError::VALUE)),
        }
    }
    if buf.is_empty() || buf.len() > xlcalc_core::MAX_TEXT_LEN {
        return None;
    }
    let s = std::str::from_utf8(&buf).ok()?;
    if text::wide::has_halves(s) {
        return None;
    }
    Some(Value::Text(std::sync::Arc::from(s)))
}

fn push_int(buf: &mut smallvec::SmallVec<[u8; 256]>, i: i64) {
    let mut tmp = [0u8; 20];
    let mut k = tmp.len();
    let mut u = i.unsigned_abs();
    loop {
        k -= 1;
        tmp[k] = b'0' + (u % 10) as u8;
        u /= 10;
        if u == 0 {
            break;
        }
    }
    if i < 0 {
        buf.push(b'-');
    }
    buf.extend_from_slice(&tmp[k..]);
}

fn scalar_binary(ctx: &EvalCtx, op: BinOp, a: &Value, b: &Value, snap: bool) -> Value {
    match op {
        BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Pow => {
            let x = match ctx.to_number(a) {
                Ok(x) => x,
                Err(e) => return Value::Error(e),
            };
            let y = match ctx.to_number(b) {
                Ok(y) => y,
                Err(e) => return Value::Error(e),
            };
            num_binary(op, x, y, snap)
        }
        BinOp::Concat => concat_values(a, b),
        BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
            if let Value::Error(e) = a {
                return Value::Error(*e);
            }
            if let Value::Error(e) = b {
                return Value::Error(*e);
            }
            if matches!(a, Value::Lambda(_)) || matches!(b, Value::Lambda(_)) {
                return Value::Error(XlError::VALUE);
            }
            let ord = compare(a, b);
            Value::Bool(match op {
                BinOp::Eq => ord == Ordering::Equal,
                BinOp::Ne => ord != Ordering::Equal,
                BinOp::Lt => ord == Ordering::Less,
                BinOp::Le => ord != Ordering::Greater,
                BinOp::Gt => ord == Ordering::Greater,
                BinOp::Ge => ord != Ordering::Less,
                _ => unreachable!(),
            })
        }
        BinOp::Range | BinOp::Intersect | BinOp::Union => Value::Error(XlError::VALUE),
    }
}

fn pair_too_big(ctx: &mut EvalCtx, a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Array(x), Value::Array(y)) => {
            ctx.shape_too_big(x.rows.max(y.rows), x.cols.max(y.cols))
        }
        _ => false,
    }
}

pub fn binary(ctx: &mut EvalCtx, op: BinOp, a: Value, b: Value) -> Value {
    if pair_too_big(ctx, &a, &b) {
        return Value::Error(XlError::NUM);
    }
    map2(a, b, |x, y| scalar_binary(ctx, op, x, y, false))
}

pub fn binary_snapped(ctx: &mut EvalCtx, op: BinOp, a: Value, b: Value) -> Value {
    if pair_too_big(ctx, &a, &b) {
        return Value::Error(XlError::NUM);
    }
    map2(a, b, |x, y| scalar_binary(ctx, op, x, y, true))
}

fn type_rank(v: &Value) -> u8 {
    match v {
        Value::Number(_) => 0,
        Value::Text(_) => 1,
        Value::Bool(_) => 2,
        _ => 3,
    }
}

pub fn compare(a: &Value, b: &Value) -> Ordering {
    match (a, b) {
        (Value::Blank, Value::Blank) => Ordering::Equal,
        (Value::Blank, Value::Text(y)) => text::compare_ci("", y),
        (Value::Text(x), Value::Blank) => text::compare_ci(x, ""),
        (Value::Blank, Value::Bool(y)) => false.cmp(y),
        (Value::Bool(x), Value::Blank) => x.cmp(&false),
        (Value::Blank, Value::Number(y)) => number::cmp_numbers(0.0, *y),
        (Value::Number(x), Value::Blank) => number::cmp_numbers(*x, 0.0),

        (Value::Blank, _) => 0.cmp(&type_rank(b)),
        (_, Value::Blank) => type_rank(a).cmp(&0),
        (Value::Number(x), Value::Number(y)) => number::cmp_numbers(*x, *y),
        (Value::Text(x), Value::Text(y)) => text::compare_ci(x, y),
        (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
        _ => type_rank(a).cmp(&type_rank(b)),
    }
}

#[cfg(test)]
mod concat_tests {
    use super::*;
    use xlcalc_fnlib::coerce;

    fn concat_reference(a: &Value, b: &Value) -> Value {
        let x = match coerce::to_text(a) {
            Ok(x) => x,
            Err(e) => return Value::Error(e),
        };
        let y = match coerce::to_text(b) {
            Ok(y) => y,
            Err(e) => return Value::Error(e),
        };
        let mut s = String::with_capacity(x.len() + y.len());
        s.push_str(&x);
        s.push_str(&y);
        s = text::wide::join_halves(s);
        if text::utf16_len(&s) > xlcalc_core::MAX_TEXT_LEN {
            s = text::utf16_slice(&s, 0, xlcalc_core::MAX_TEXT_LEN);
        }
        if s.is_empty() && (a.is_cell_empty() || b.is_cell_empty()) {
            return Value::Text(xlcalc_core::cell_empty());
        }
        Value::from(s)
    }

    fn same(a: &Value, b: &Value) -> bool {
        match (a, b) {
            (Value::Text(x), Value::Text(y)) => {
                x == y && xlcalc_core::is_cell_empty(x) == xlcalc_core::is_cell_empty(y)
            }
            (Value::Number(x), Value::Number(y)) => x.to_bits() == y.to_bits(),
            (Value::Error(x), Value::Error(y)) => x == y,
            (Value::Bool(x), Value::Bool(y)) => x == y,
            _ => false,
        }
    }

    #[test]
    fn push_int_matches_format_general() {
        let mut xs = vec![
            0.0,
            -0.0,
            1.0,
            -1.0,
            9.0,
            10.0,
            -10.0,
            999_999_999_999_999.0,
        ];
        xs.push(-999_999_999_999_999.0);
        let mut seed = 7u64;
        for _ in 0..20_000 {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            let i = (seed >> 14) as i64 % 1_000_000_000_000_000;
            xs.push(if seed & 1 == 0 { i as f64 } else { -(i as f64) });
            xs.push(((seed >> 40) % 100_000) as f64);
        }
        for x in xs {
            let mut buf = smallvec::SmallVec::<[u8; 256]>::new();
            push_int(&mut buf, number::general_int(x).unwrap());
            assert_eq!(
                std::str::from_utf8(&buf).unwrap(),
                number::format_general(x)
            );
        }
    }

    #[test]
    fn concat_matches_the_reference() {
        let mut seed = 0x1234_5678_9abc_def1u64;
        let mut next = move || {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            seed
        };
        let long: String = "ab".repeat(20_000);
        let wide: String = "\u{1F600}".repeat(9_000);
        let hi = text::wide::from_units(&[0xD83D]);
        let lo = text::wide::from_units(&[0xDE00]);
        let pool: Vec<Value> = vec![
            Value::Blank,
            Value::Number(0.0),
            Value::Number(-1.5),
            Value::Number(1e300),
            Value::Number(1.0 / 3.0),
            Value::Bool(true),
            Value::Bool(false),
            Value::Error(XlError::NA),
            Value::Error(XlError::DIV0),
            Value::Text(Arc::from("")),
            Value::Text(xlcalc_core::cell_empty()),
            Value::Text(Arc::from("x")),
            Value::Text(Arc::from("h\u{e9}llo \u{4e16}\u{754c}")),
            Value::Text(Arc::from(long.as_str())),
            Value::Text(Arc::from(wide.as_str())),
            Value::Text(Arc::from(hi.as_str())),
            Value::Text(Arc::from(lo.as_str())),
            Value::Text(Arc::from(format!("a{hi}").as_str())),
            Value::Text(Arc::from(format!("{lo}b").as_str())),
        ];
        for i in 0..pool.len() {
            for j in 0..pool.len() {
                let (a, b) = (&pool[i], &pool[j]);
                assert!(
                    same(&concat_values(a, b), &concat_reference(a, b)),
                    "{i} {j}"
                );
            }
        }
        for _ in 0..20_000 {
            let a = Value::Text(Arc::from(
                "q\u{e9}\u{1F600}z".repeat((next() % 5) as usize).as_str(),
            ));
            let b = pool[(next() % pool.len() as u64) as usize].clone();
            assert!(same(&concat_values(&a, &b), &concat_reference(&a, &b)));
            assert!(same(&concat_values(&b, &a), &concat_reference(&b, &a)));
        }
    }
}

#[cfg(test)]
mod compare_tests {
    use super::*;

    fn compare_reference(a: &Value, b: &Value) -> Ordering {
        let blank_like = |other: &Value| match other {
            Value::Number(_) | Value::Blank => Value::Number(0.0),
            Value::Text(_) => Value::empty_text(),
            Value::Bool(_) => Value::Bool(false),
            _ => Value::Number(0.0),
        };
        let (a, b) = match (a, b) {
            (Value::Blank, Value::Blank) => return Ordering::Equal,
            (Value::Blank, _) => (blank_like(b), b.clone()),
            (_, Value::Blank) => (a.clone(), blank_like(a)),
            _ => (a.clone(), b.clone()),
        };
        match (&a, &b) {
            (Value::Number(x), Value::Number(y)) => number::cmp_numbers(*x, *y),
            (Value::Text(x), Value::Text(y)) => text::compare_ci(x, y),
            (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
            _ => type_rank(&a).cmp(&type_rank(&b)),
        }
    }

    #[test]
    fn compare_matches_the_cloning_reference() {
        let vals = [
            Value::Blank,
            Value::Number(0.0),
            Value::Number(-0.0),
            Value::Number(1e-300),
            Value::Number(-2.5),
            Value::Number(0.1 + 0.2),
            Value::Number(0.3),
            Value::from(""),
            Value::from("k5"),
            Value::from("K5"),
            Value::from("k50"),
            Value::from("co-op"),
            Value::from("\u{ad}"),
            Value::from("-"),
            Value::Bool(false),
            Value::Bool(true),
            Value::Error(XlError::NA),
            Value::Error(XlError::DIV0),
        ];
        for a in &vals {
            for b in &vals {
                assert_eq!(compare(a, b), compare_reference(a, b), "{a:?} vs {b:?}");
            }
        }
    }
}
