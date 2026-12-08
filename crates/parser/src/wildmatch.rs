#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Pat {
    Lit(char),
    One,
    Star,
}

pub fn compile(what: &str) -> Vec<Pat> {
    let cs: Vec<char> = what.chars().collect();
    let mut out = Vec::new();
    let mut i = 0;
    while i < cs.len() {
        match cs[i] {
            '~' => {
                if i + 1 < cs.len() {
                    out.push(Pat::Lit(cs[i + 1]));
                }
                i += 1;
            }
            '*' => out.push(Pat::Star),
            '?' => out.push(Pat::One),
            c => out.push(Pat::Lit(c)),
        }
        i += 1;
    }
    out
}

fn same(a: char, b: char, match_case: bool) -> bool {
    a == b || (!match_case && a.to_lowercase().eq(b.to_lowercase()))
}

pub fn match_at(p: &[Pat], t: &[char], ti: usize, mc: bool, need_end: bool) -> Option<usize> {
    let Some((first, rest)) = p.split_first() else {
        return (!need_end || ti == t.len()).then_some(ti);
    };
    match *first {
        Pat::Lit(c) => (ti < t.len() && same(c, t[ti], mc))
            .then(|| match_at(rest, t, ti + 1, mc, need_end))
            .flatten(),
        Pat::One => (ti < t.len())
            .then(|| match_at(rest, t, ti + 1, mc, need_end))
            .flatten(),
        Pat::Star if rest.is_empty() => Some(t.len()),
        Pat::Star => (ti..=t.len()).find_map(|k| match_at(rest, t, k, mc, need_end)),
    }
}

pub fn text_matches(text: &str, what: &str, whole: bool, match_case: bool) -> bool {
    let p = compile(what);
    let t: Vec<char> = text.chars().collect();
    if whole {
        return match_at(&p, &t, 0, match_case, true).is_some();
    }
    (0..=t.len()).any(|i| match_at(&p, &t, i, match_case, false).is_some())
}
