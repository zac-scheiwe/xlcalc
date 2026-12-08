use xlcalc_core::address::CellAddr;
use xlcalc_model::legacy::*;
use xlcalc_parser::parse;
use xlcalc_parser::print::print;
impl crate::host::BookRef<'_> {
    pub fn legacy_formula_text(&self, addr: CellAddr) -> Option<String> {
        let t = self.formula_text(addr)?;

        if self.model.array_at(addr).is_some() {
            return Some(t);
        }
        match parse(&mark_quoted_names(&t)) {
            Ok(e) => {
                let out = marks_to_quotes(&format!("={}", print(&strip_at(e))));
                if out != t && legacy_loses_marks(self.model, addr, &out, &t) {
                    Some(t)
                } else {
                    Some(out)
                }
            }
            Err(_) => Some(t),
        }
    }
}
impl crate::host::BookRef<'_> {
    pub fn legacy_formula_text_r1c1(&self, addr: CellAddr) -> Option<String> {
        let r1c1 = self.formula_text_r1c1(addr)?;
        let shown = self.formula_text(addr)?;
        let legacy = self.legacy_formula_text(addr)?;

        let marks = |t: &str| -> Vec<usize> {
            let (mut quote, mut out) = (None::<char>, Vec::new());
            for (i, c) in t.char_indices() {
                match (quote, c) {
                    (Some(q), c) if c == q => quote = None,
                    (Some(_), _) => {}
                    (None, '"' | '\'') => quote = Some(c),
                    (None, '@') => out.push(i),
                    _ => {}
                }
            }
            out
        };
        let (ms, ml, mr) = (marks(&shown), marks(&legacy), marks(&r1c1));
        if ms.len() != mr.len() || ml.len() > ms.len() {
            return Some(r1c1);
        }

        let (sb, lb) = (shown.as_bytes(), legacy.as_bytes());
        let (mut i, mut j, mut k) = (0, 0, 0);
        let mut drop = Vec::new();
        while i < sb.len() {
            if ms.get(k) == Some(&i) {
                if j < lb.len() && lb[j] == b'@' && ml.contains(&j) {
                    j += 1;
                } else {
                    drop.push(mr[k]);
                }
                k += 1;
                i += 1;
            } else if j < lb.len() && sb[i] == lb[j] {
                i += 1;
                j += 1;
            } else {
                return Some(r1c1);
            }
        }
        let mut out = r1c1;
        for at in drop.into_iter().rev() {
            out.remove(at);
        }
        Some(out)
    }
}
