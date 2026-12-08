#[derive(Debug, Default)]
pub struct SourceName {
    pub locals: Vec<(String, bool)>,
    pub global: Option<bool>,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Bound {
    Book,

    Sheet,
}

#[derive(Clone, Copy)]
pub enum Found {
    Global { defined: bool },
    Local,
}
pub fn order(a: &str, b: &str) -> std::cmp::Ordering {
    a.to_uppercase().cmp(&b.to_uppercase())
}
impl SourceName {
    pub fn add(&mut self, sheet: Option<&str>, defined: bool) {
        let Some(sheet) = sheet else {
            self.global = Some(defined || self.global == Some(true));
            return;
        };
        match self.locals.binary_search_by(|(s, _)| order(s, sheet)) {
            Ok(i) => self.locals[i].1 |= defined,
            Err(i) => self.locals.insert(i, (sheet.to_string(), defined)),
        }
    }

    pub fn find(&self, context: &str, prefer_global: bool) -> Option<Found> {
        let mut context_undefined = false;
        for (sheet, defined) in &self.locals {
            match order(sheet, context) {
                std::cmp::Ordering::Less => {}
                std::cmp::Ordering::Equal => {
                    if (!prefer_global && *defined) || self.global.is_none() {
                        return Some(Found::Local);
                    }
                    context_undefined = !defined;
                }
                std::cmp::Ordering::Greater => {
                    if !self.global.is_some_and(|d| d || context_undefined) {
                        return None;
                    }
                }
            }
        }
        self.global.map(|defined| Found::Global { defined })
    }

    pub fn bind_qualified(&self, sheet: &str) -> Bound {
        match self.find(sheet, false) {
            Some(Found::Global { .. }) => Bound::Book,
            _ => Bound::Sheet,
        }
    }

    pub fn bind_unqualified(&self, first_sheet: &str) -> Bound {
        let found = match self.find(first_sheet, true) {
            Some(Found::Global { defined: false }) => self
                .find(first_sheet, false)
                .or(Some(Found::Global { defined: false })),
            f => f,
        };
        match found {
            Some(Found::Local) => Bound::Sheet,
            _ => Bound::Book,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn name(entries: &[(Option<&str>, bool)]) -> SourceName {
        let mut n = SourceName::default();
        for (s, d) in entries {
            n.add(*s, *d);
        }
        n
    }

    #[test]
    fn the_walk_gives_what_excel_read_back() {
        use Bound::{Book, Sheet};

        let x = name(&[(Some("Bb"), true), (None, true), (Some("Aa"), true)]);
        assert_eq!(x.bind_unqualified("Aa"), Book);
        assert_eq!(x.bind_qualified("Cc"), Book);
        assert_eq!(x.bind_qualified("Bb"), Sheet);
        assert_eq!(x.bind_qualified("Aa"), Sheet);
        let y = name(&[(Some("Bb"), true), (Some("Cc"), true)]);
        assert_eq!(y.bind_unqualified("Aa"), Book);

        let z = name(&[(Some("Cc"), true), (None, false)]);
        assert_eq!(z.bind_qualified("Aa"), Sheet);
        assert_eq!(z.bind_unqualified("Aa"), Book);
        assert_eq!(z.bind_qualified("Cc"), Sheet);

        assert_eq!(name(&[(Some("Aa"), false)]).bind_unqualified("Aa"), Sheet);

        let s = name(&[(Some("Zz"), true), (Some("Mm"), true), (Some("Aa"), true)]);
        assert_eq!(s.bind_unqualified("Zz"), Sheet);
        let t = name(&[(Some("Mm"), true), (Some("Aa"), true)]);
        assert_eq!(t.bind_unqualified("Zz"), Book);
        let g = name(&[(Some("Zz"), true), (None, true)]);
        assert_eq!(g.bind_unqualified("Zz"), Book);
        assert_eq!(g.bind_qualified("Zz"), Sheet);
    }
}
