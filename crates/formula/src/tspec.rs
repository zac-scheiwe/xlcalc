#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Default)]
pub struct Items {
    pub headers: bool,

    pub data: bool,

    pub totals: bool,

    pub this_row: bool,
}

impl Items {
    pub const DATA: Items = Items {
        headers: false,
        data: true,
        totals: false,
        this_row: false,
    };

    pub const ALL: Items = Items {
        headers: true,
        data: true,
        totals: true,
        this_row: false,
    };
}

pub fn escape_column(name: &str) -> String {
    let mut s = String::with_capacity(name.len());
    for c in name.chars() {
        if matches!(c, '[' | ']' | '#' | '\'') {
            s.push('\'');
        }
        s.push(c);
    }
    s
}

fn needs_brackets(name: &str) -> bool {
    name.chars()
        .any(|c| c.is_ascii() && !(c.is_ascii_alphanumeric() || c == '|'))
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Spec {
    pub items: Items,

    pub explicit_data: bool,

    pub cols: Option<(String, String)>,

    pub range: bool,

    pub pad: (String, String),
}

pub fn parse_spec(inner: &str) -> Result<Spec, String> {
    let s = inner.trim();
    let mut spec = Spec::default();

    if !s.is_empty() && !s.contains('[') && !s.starts_with(['@', '#']) {
        let lead = inner.len() - inner.trim_start().len();
        let trail = inner.len() - inner.trim_end().len();
        spec.pad = (
            inner[..lead].to_string(),
            inner[inner.len() - trail..].to_string(),
        );
        spec.items = Items::DATA;
        let n = unescape(s);
        spec.cols = Some((n.clone(), n));
        return Ok(spec);
    }
    if !s.is_empty() && !s.starts_with('@') {
        let lead = inner.len() - inner.trim_start().len();
        let trail = inner.len() - inner.trim_end().len();
        spec.pad = (
            inner[..lead].to_string(),
            inner[inner.len() - trail..].to_string(),
        );
    }
    if s.is_empty() {
        spec.items = Items::DATA;
        return Ok(spec);
    }

    let parts = split_top(s, ',');
    let mut col_parts: Vec<String> = Vec::new();
    let mut any_item = false;
    let (mut all, mut named) = (false, 0);
    for (i, part) in parts.iter().enumerate() {
        let p = part.trim();
        if i == 0 && p.starts_with('@') {
            spec.items.this_row = true;
            any_item = true;
            let rest = p[1..].trim();

            let mut depth = 0;
            let bare_punct = rest.chars().any(|c| {
                match c {
                    '[' => depth += 1,
                    ']' => depth -= 1,
                    _ if depth == 0 => {
                        return c.is_ascii_punctuation() && !matches!(c, ':' | '|' | '\'');
                    }
                    _ => {}
                }
                false
            });
            if bare_punct {
                return Err("a column after '@' with punctuation needs brackets".into());
            }
            if !rest.is_empty() {
                col_parts.push(rest.to_string());
            }
            continue;
        }
        let bare = strip_brackets(p);
        if let Some(item) = bare.strip_prefix('#') {
            any_item = true;
            if item.eq_ignore_ascii_case("all") {
                all = true;
            } else {
                named += 1;
            }
            match item.to_ascii_lowercase().as_str() {
                "all" => {
                    spec.items = Items {
                        headers: true,
                        data: true,
                        totals: true,
                        ..spec.items
                    }
                }
                "data" => {
                    spec.items.data = true;
                    spec.explicit_data = true;
                }
                "headers" => spec.items.headers = true,
                "totals" => spec.items.totals = true,
                "this row" => spec.items.this_row = true,
                other => return Err(format!("unknown item #{other}")),
            }
        } else {
            col_parts.push(p.to_string());
        }
    }
    if !any_item {
        spec.items = Items::DATA;
    }

    let it = spec.items;
    if all && named > 0
        || it.this_row && (named > 1 || all || spec.items.headers || spec.items.totals)
        || it.headers && it.totals && !it.data
    {
        return Err("invalid combination of items".into());
    }
    match col_parts.len() {
        0 => {}
        1 => {
            let range = split_top(&col_parts[0], ':');
            let names: Vec<String> = range
                .iter()
                .map(|x| unescape(strip_brackets(x.trim())))
                .collect();
            if names.iter().any(|n| n == "@") {
                return Err("'@' is not a column".into());
            }
            spec.range = names.len() == 2;
            spec.cols = match names.as_slice() {
                [a] => Some((a.clone(), a.clone())),
                [a, b] => Some((a.clone(), b.clone())),
                _ => return Err("bad column range".into()),
            };
        }
        _ => return Err("too many column specifiers".into()),
    }
    Ok(spec)
}

fn strip_brackets(s: &str) -> &str {
    let s = s.trim();
    if s.starts_with('[') && s.ends_with(']') && s.len() >= 2 {
        &s[1..s.len() - 1]
    } else {
        s
    }
}

fn unescape(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut it = s.chars();
    while let Some(c) = it.next() {
        if c == '\'' {
            if let Some(n) = it.next() {
                out.push(n);
            }
        } else {
            out.push(c);
        }
    }
    out
}

fn split_top(s: &str, sep: char) -> Vec<String> {
    let mut parts = Vec::new();
    let mut depth = 0i32;
    let mut cur = String::new();
    let mut escape = false;
    for c in s.chars() {
        if escape {
            cur.push(c);
            escape = false;
            continue;
        }
        match c {
            '\'' => {
                escape = true;
                cur.push(c);
            }
            '[' => {
                depth += 1;
                cur.push(c);
            }
            ']' => {
                depth -= 1;
                cur.push(c);
            }
            c if c == sep && depth == 0 => parts.push(std::mem::take(&mut cur)),
            c => cur.push(c),
        }
    }
    parts.push(cur);
    parts
}

pub fn spec_text(table: Option<&str>, spec: &Spec) -> String {
    let mut s = String::new();
    if let Some(t) = table {
        s.push_str(t);
    }
    let it = spec.items;
    let item_list: Vec<&str> = if it.this_row {
        vec![]
    } else if it.headers && it.data && it.totals {
        vec!["#All"]
    } else {
        let mut v = Vec::new();
        if it.headers {
            v.push("#Headers");
        }
        if it.data && (it.headers || it.totals || spec.explicit_data) {
            v.push("#Data");
        }
        if it.totals {
            v.push("#Totals");
        }
        v
    };
    let col_text = |a: &str, b: &str, force: bool| -> String {
        if a == b && !force && !spec.range {
            if needs_brackets(a) {
                format!("[{}]", escape_column(a))
            } else {
                escape_column(a)
            }
        } else if a == b && !spec.range {
            format!("[{}]", escape_column(a))
        } else {
            format!("[{}]:[{}]", escape_column(a), escape_column(b))
        }
    };
    s.push('[');
    if it.this_row {
        s.push('@');
        if let Some((a, b)) = &spec.cols {
            s.push_str(&col_text(a, b, false));
        }
    } else if item_list.is_empty() {
        if let Some((a, b)) = &spec.cols {
            if a == b && !spec.range && a.trim() == a {
                s.push_str(&spec.pad.0);
                s.push_str(&escape_column(a));
                s.push_str(&spec.pad.1);
            } else {
                s.push_str(&col_text(a, b, true));
            }
        } else if table.is_some() {
            s.pop();
            return s;
        }
    } else if spec.cols.is_none() && item_list.len() == 1 {
        s.push_str(item_list[0]);
    } else {
        let mut parts: Vec<String> = item_list.iter().map(|i| format!("[{i}]")).collect();
        if let Some((a, b)) = &spec.cols {
            parts.push(col_text(a, b, true));
        }
        s.push_str(&parts.join(","));
    }
    s.push(']');
    s
}
