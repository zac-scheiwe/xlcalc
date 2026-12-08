use xlcalc_core::address::{col_to_letters, MAX_COLS, MAX_ROWS};

#[derive(Clone, Copy, PartialEq)]
enum Part {
    Abs(u32),
    Rel(i64),
}

fn is_word(c: u8) -> bool {
    c.is_ascii_alphanumeric() || c == b'_' || c == b'.' || c == 92 || c == b'$' || c >= 0x80
}

fn part(s: &[u8], i: usize, l: u8) -> Option<(Option<Part>, bool, usize)> {
    if i >= s.len() || s[i].to_ascii_uppercase() != l {
        return None;
    }
    let mut j = i + 1;
    if j < s.len() && s[j] == b'[' {
        let mut k = j + 1;
        let mut neg = false;
        if k < s.len() && (s[k] == b'-' || s[k] == b'+') {
            neg = s[k] == b'-';
            k += 1;
        }
        let st = k;
        while k < s.len() && s[k].is_ascii_digit() {
            k += 1;
        }
        if k >= s.len() || s[k] != b']' {
            return None;
        }
        let n: i64 = if k == st {
            0
        } else {
            std::str::from_utf8(&s[st..k]).ok()?.parse().ok()?
        };
        j = k + 1;
        return Some((Some(Part::Rel(if neg { -n } else { n })), true, j));
    }
    let st = j;
    while j < s.len() && s[j].is_ascii_digit() {
        j += 1;
    }
    if j == st {
        return Some((Some(Part::Rel(0)), false, j));
    }
    let n: u64 = std::str::from_utf8(&s[st..j]).ok()?.parse().ok()?;
    if n == 0 {
        return None;
    }
    Some((Some(Part::Abs(n as u32)), false, j))
}

fn resolve(p: Part, host: u32, max: u32) -> Option<(u32, bool)> {
    match p {
        Part::Abs(n) => (n >= 1 && n <= max).then_some((n - 1, true)),
        Part::Rel(d) => {
            if d.unsigned_abs() >= max as u64 {
                return None;
            }
            Some(((host as i64 + d).rem_euclid(max as i64) as u32, false))
        }
    }
}

pub fn forced_name(word: &str) -> bool {
    if xlcalc_core::address::parse_a1_cell(word).is_some() {
        return true;
    }
    let b = word.as_bytes();
    b.len() > 1
        && matches!(b[0], b'R' | b'r' | b'C' | b'c')
        && b[1..]
            .iter()
            .all(|c| c.is_ascii_digit() || matches!(c, b'R' | b'r' | b'C' | b'c'))
        && b[1..].iter().any(u8::is_ascii_digit)
}

pub fn rewrite(src: &str, row: u32, col: u32) -> Result<String, String> {
    rewrite_cow(src, row, col).map(std::borrow::Cow::into_owned)
}

pub fn rewrite_cow(src: &str, row: u32, col: u32) -> Result<std::borrow::Cow<'_, str>, String> {
    if !may_hold_r1c1(src) {
        return Ok(std::borrow::Cow::Borrowed(src));
    }
    rewrite_full(src, row, col).map(std::borrow::Cow::Owned)
}

fn rewrite_full(src: &str, row: u32, col: u32) -> Result<String, String> {
    let bound = binders(src)?;
    let (_, changed) = pass(src, row, col, false, &bound, None)?;
    if !changed {
        return Ok(src.to_string());
    }

    let mut a1_fails = false;
    let a1 = pass(src, row, col, false, &bound, Some(&mut a1_fails))?;
    if !a1_fails {
        return Ok(a1.0);
    }
    Ok(pass(src, row, col, true, &bound, None)?.0)
}

fn may_hold_r1c1(src: &str) -> bool {
    let s = src.as_bytes();
    s.iter().enumerate().any(|(i, &c)| {
        matches!(c, b'R' | b'r' | b'C' | b'c')
            && !(i > 0 && (is_word(s[i - 1]) && s[i - 1] != b'.' || s[i - 1] == 1))
            && s.get(i + 1).is_none_or(|&n| {
                !(n.is_ascii_alphabetic() && !matches!(n, b'C' | b'c') || n == b'_')
            })
    })
}

fn binders(src: &str) -> Result<Vec<String>, String> {
    let s = src.as_bytes();
    let lower = src.to_ascii_lowercase();
    let mut out = Vec::new();
    for (kw, is_let) in [("let(", true), ("lambda(", false)] {
        let mut from = 0;
        while let Some(at) = lower[from..].find(kw).map(|p| p + from) {
            from = at + kw.len();

            if at > 0
                && (is_word(s[at - 1]) || s[at - 1] == b'!')
                && !lower[..at].ends_with("_xlfn.")
            {
                continue;
            }
            let mut args: Vec<(usize, usize)> = Vec::new();
            let (mut depth, mut start, mut j) = (0usize, from, from);
            while j < s.len() {
                match s[j] {
                    b'"' | 39 => {
                        let q = s[j];
                        j += 1;
                        while j < s.len() && s[j] != q {
                            j += 1;
                        }
                    }
                    b'(' | b'{' | b'[' => depth += 1,
                    b')' | b'}' | b']' if depth > 0 => depth -= 1,
                    b')' => {
                        args.push((start, j));
                        break;
                    }
                    b',' if depth == 0 => {
                        args.push((start, j));
                        start = j + 1;
                    }
                    _ => {}
                }
                j += 1;
            }
            let n = args.len();
            for (k, (a, b)) in args.into_iter().enumerate() {
                if k + 1 == n || (is_let && k % 2 == 1) {
                    continue;
                }
                let mut w = src[a..b].trim();

                if !is_let {
                    if let Some(inner) = w.strip_prefix('[').and_then(|x| x.strip_suffix(']')) {
                        w = inner.trim();
                    }
                }
                if !w.is_empty() && w.bytes().all(|c| is_word(c) && c != b'$') {
                    let bare = if w.len() > 6 && w.as_bytes()[..6].eq_ignore_ascii_case(b"_xlpm.") {
                        &w[6..]
                    } else {
                        w
                    };
                    out.push(bare.to_uppercase());
                } else if w.contains('[') && matches!(w.as_bytes()[0], b'R' | b'r' | b'C' | b'c') {
                    return Err("a name cannot read as a reference".into());
                }
            }
        }
    }
    Ok(out)
}

fn pass(
    src: &str,
    row: u32,
    col: u32,
    names: bool,
    bound: &[String],
    mut a1_fails: Option<&mut bool>,
) -> Result<(String, bool), String> {
    let s = src.as_bytes();
    let mut out = String::with_capacity(src.len());
    let mut i = 0;
    let mut changed = false;
    while i < s.len() {
        let c = s[i];
        if c == b'"' || c == b'\'' || c == b'[' {
            let close = if c == b'[' { b']' } else { c };
            let mut j = i + 1;

            let mut depth = 1;
            while j < s.len() {
                if c == b'[' {
                    if s[j] == b'\'' {
                        j += 2;
                        continue;
                    }
                    if s[j] == b'[' {
                        depth += 1;
                    } else if s[j] == b']' {
                        depth -= 1;
                        if depth == 0 {
                            break;
                        }
                    }
                    j += 1;
                    continue;
                }
                if s[j] == close {
                    if j + 1 < s.len() && s[j + 1] == close {
                        j += 2;
                        continue;
                    }
                    break;
                }
                j += 1;
            }
            let end = (j + 1).min(s.len());
            out.push_str(&src[i..end]);
            i = end;
            continue;
        }
        let prev_word = i > 0 && (is_word(s[i - 1]) && s[i - 1] != b'.' || s[i - 1] == 1);
        if !prev_word && matches!(c, b'R' | b'r' | b'C' | b'c') && !bound.is_empty() {
            let mut j = i;
            while j < s.len() && is_word(s[j]) {
                j += 1;
            }
            if bound.contains(&src[i..j].to_uppercase()) {
                out.push_str(&src[i..j]);
                i = j;
                continue;
            }
        }
        if (c == b'R' || c == b'r') && !prev_word && !(i > 0 && s[i - 1] == b'$') {
            if let Some((text, next)) = token(s, i, row, col)? {
                if let Some(fails) = a1_fails.as_deref_mut() {
                    if a1_name_word(s, i, next) {
                        out.push('\u{1}');
                        out.push_str(&src[i..next]);
                        i = next;
                        changed = true;
                        continue;
                    }
                    *fails = true;
                }
                out.push_str(&text);
                i = next;
                changed = true;
                continue;
            }
        }
        if (c == b'C' || c == b'c') && !prev_word && !(i > 0 && s[i - 1] == b'$') {
            if let Some((text, next)) = line(s, i, col, MAX_COLS, b'C', |n| col_to_letters(n - 1))?
            {
                if let Some(fails) = a1_fails.as_deref_mut() {
                    if a1_name_word(s, i, next) {
                        out.push('\u{1}');
                        out.push_str(&src[i..next]);
                        i = next;
                        changed = true;
                        continue;
                    }
                    *fails = true;
                }
                out.push_str(&text);
                i = next;
                changed = true;
                continue;
            }
        }

        if names && !prev_word && c.is_ascii_digit() && s.get(i.wrapping_sub(1)) != Some(&b'.') {
            let mut j = i;
            while j < s.len() && s[j].is_ascii_digit() {
                j += 1;
            }
            let mut k = j + 1;
            while s.get(j) == Some(&b':') && k < s.len() && s[k].is_ascii_digit() {
                k += 1;
            }
            if s.get(j) == Some(&b':') && k > j + 1 && s.get(k).is_none_or(|&b| !is_word(b)) {
                return Err("a bare row range is invalid in R1C1 mode".into());
            }
        }
        if names && !prev_word && (c.is_ascii_alphabetic() || c == b'$') {
            let mut j = i;
            while j < s.len() && is_word(s[j]) {
                j += 1;
            }
            let w = &src[i..j];
            if w.contains('$') {
                return Err("$ references are invalid in R1C1 mode".into());
            }
            let colon = s.get(j) == Some(&b':') || (i > 0 && s[i - 1] == b':');
            let col_word =
                colon && w.len() <= 3 && xlcalc_core::address::letters_to_col(w).is_some();

            if (forced_name(w) || col_word) && !matches!(s.get(j), Some(&b'(') | Some(&b'!')) {
                out.push('\u{1}');
            }
            out.push_str(w);
            i = j;
            continue;
        }

        let len = src[i..].chars().next().map_or(1, char::len_utf8);
        out.push_str(&src[i..i + len]);
        i += len;
    }
    Ok((if changed { out } else { src.to_string() }, changed))
}

fn a1_name_word(s: &[u8], i: usize, next: usize) -> bool {
    s.get(next) == Some(&b':')
        && !(i > 0 && s[i - 1] == b'!')
        && s[i..next].iter().all(u8::is_ascii_alphanumeric)
}

fn token(s: &[u8], i: usize, row: u32, col: u32) -> Result<Option<(String, usize)>, String> {
    let Some((rp, rbr, j)) = part(s, i, b'R') else {
        return Ok(None);
    };
    let rp = rp.unwrap();
    let after = |j: usize| j >= s.len() || !(is_word(s[j]) && s[j] != b'.');
    let bang_follows = |j: usize| j < s.len() && s[j] == b'!';

    if let Some((cp, _, k)) = part(s, j, b'C') {
        let cp = cp.unwrap();

        if matches!(cp, Part::Abs(_)) && matches!(rp, Part::Rel(0)) && !rbr && s[j] != b'[' {
            return Ok(None);
        }

        if matches!(rp, Part::Rel(0))
            && matches!(cp, Part::Rel(0))
            && !rbr
            && s[j] != b'['
            && k == i + 2
            && letters_across_colon(s, i, k)
        {
            return Ok(None);
        }
        if after(k) && !bang_follows(k) {
            if matches!(rp, Part::Abs(_)) && resolve(rp, row, MAX_ROWS).is_none() {
                return Ok(None);
            }
            let (r, ra) = resolve(rp, row, MAX_ROWS).ok_or("R1C1 row out of range")?;
            let (c, ca) = resolve(cp, col, MAX_COLS).ok_or("R1C1 column out of range")?;

            if s.get(k) == Some(&b'.') && !s.get(k + 1).is_some_and(|&b| is_word(b)) {
                if matches!((rp, cp), (Part::Rel(0), Part::Rel(0))) && !rbr && s[j] != b'[' {
                    return Ok(None);
                }
                return Err("a reference cannot be followed by a bare dot".into());
            }
            let text = format!(
                "{}{}{}{}",
                if ca { "$" } else { "" },
                col_to_letters(c),
                if ra { "$" } else { "" },
                r + 1
            );
            return Ok(Some((text, k)));
        }
        return Ok(None);
    }

    if matches!(rp, Part::Abs(_))
        && resolve(rp, row, MAX_ROWS).is_some()
        && j < s.len()
        && s[j].eq_ignore_ascii_case(&b'C')
    {
        let mut k = j + 1;
        while k < s.len() && s[k] == b'0' {
            k += 1;
        }
        if k > j + 1 && after(k) && !bang_follows(k) {
            return Err("R1C1 column out of range".into());
        }
    }

    line(s, i, row, MAX_ROWS, b'R', |n| n.to_string())
}

fn letters_across_colon(s: &[u8], i: usize, k: usize) -> bool {
    if s.get(k) == Some(&b':') {
        let mut j = k + 1;
        if j < s.len() && s[j] == b'$' {
            j += 1;
        }
        let st = j;
        while j < s.len() && s[j].is_ascii_alphabetic() {
            j += 1;
        }
        if j > st && (j >= s.len() || !is_word(s[j])) {
            return true;
        }
    }
    if i > 0 && s[i - 1] == b':' {
        let mut j = i - 1;
        let end = j;
        while j > 0 && s[j - 1].is_ascii_alphabetic() {
            j -= 1;
        }
        if j > 0 && s[j - 1] == b'$' {
            j -= 1;
        }
        let _ = end;
        if j < i - 1 && (j == 0 || !is_word(s[j - 1])) {
            return true;
        }
    }
    false
}

fn line(
    s: &[u8],
    i: usize,
    host: u32,
    max: u32,
    l: u8,
    name: impl Fn(u32) -> String,
) -> Result<Option<(String, usize)>, String> {
    let ok = |j: usize| (j >= s.len() || !is_word(s[j])) && !(j < s.len() && s[j] == b'!');
    let Some((Some(p), br, j)) = part(s, i, l) else {
        return Ok(None);
    };
    if matches!(p, Part::Abs(_)) || !ok(j) {
        return Ok(None);
    }
    let (a, _) = resolve(p, host, max).ok_or("R1C1 reference out of range")?;
    if j < s.len() && s[j] == b':' {
        if let Some((Some(q), br2, k)) = part(s, j + 1, l) {
            if !matches!(q, Part::Abs(_)) && ok(k) {
                if !br && !br2 {
                    return Ok(None);
                }
                let (b, _) = resolve(q, host, max).ok_or("R1C1 reference out of range")?;
                return Ok(Some((format!("{}:{}", name(a + 1), name(b + 1)), k)));
            }
        }
    }
    if i > 0 && s[i - 1] == b':' && letters_across_colon(s, i, i) {
        return Ok(None);
    }

    if !br && j < s.len() && s[j] == b':' {
        return Ok(None);
    }
    Ok(Some((format!("{0}:{0}", name(a + 1)), j)))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gate_skips_only_unchanged_text() {
        let alphabet: Vec<char> = "RrCc[]-0123456789:!.$_AbZ(),+ '\"=LETMDlet\u{1}\u{e9}"
            .chars()
            .collect();
        let mut seed = 0x2545f4914f6cdd1du64;
        let mut skipped = 0;
        for _ in 0..200_000 {
            let mut s = String::new();
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            for _ in 0..1 + (seed >> 60) as usize % 9 {
                seed = seed
                    .wrapping_mul(6364136223846793005)
                    .wrapping_add(1442695040888963407);
                s.push(alphabet[(seed >> 33) as usize % alphabet.len()]);
            }
            if may_hold_r1c1(&s) {
                continue;
            }
            skipped += 1;
            let bound = binders(&s).unwrap();
            let (out, changed) = pass(&s, 4, 4, false, &bound, None).unwrap();
            assert!(!changed && out == s, "{s}");
            assert_eq!(rewrite_full(&s, 4, 4).as_deref(), Ok(s.as_str()), "{s}");
        }
        assert!(skipped > 1000);
    }
}
