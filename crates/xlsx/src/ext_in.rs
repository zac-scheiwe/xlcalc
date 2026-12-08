use crate::xml::Node;
use xlcalc_core::{Value, XlError};
use xlcalc_model::workbook::ext::{ExtName, ExtSheetData};

#[derive(Clone, Debug, Default)]
pub struct FileLink {
    pub target: String,

    pub absolute: Option<String>,

    pub missing: bool,

    pub rooted: bool,

    pub sheets: Vec<ExtSheetData>,

    pub names: Vec<ExtName>,

    pub table: Vec<(String, Option<String>)>,

    pub part: String,
}

impl FileLink {
    pub fn refused_name(&self) -> Option<&str> {
        let mut sheetless = std::collections::HashSet::new();
        for (name, sheet) in &self.table {
            let key = name.to_uppercase();
            if sheetless.contains(&key) {
                return Some(name);
            }
            if sheet.is_none() {
                sheetless.insert(key);
            }
        }
        None
    }

    pub fn key(&self) -> String {
        self.target.clone()
    }
}

fn unfile(t: &str) -> String {
    let t = t.strip_prefix("file:///").unwrap_or(t);
    t.replace('/', "\\").replace("%20", " ").replace("%25", "%")
}

pub fn read_link(part: &str, root: &Node, rels: &[(String, String, String)]) -> Option<FileLink> {
    let book = root.child("externalBook")?;
    let rel = |id: &str| rels.iter().find(|r| r.0 == id);
    let main = book.attr("id").and_then(rel)?;
    let mut link = FileLink {
        target: main.2.clone(),
        missing: main.1.ends_with("xlPathMissing"),
        part: part.to_string(),
        ..Default::default()
    };
    if link.target.contains(':') || link.target.starts_with("file:") {
        link.rooted = true;
        link.target = unfile(&link.target);
    } else {
        link.target = link.target.replace("%20", " ").replace("%25", "%");
    }

    if let Some(alt) = book.child("alternateUrls") {
        if let Some(a) = alt.child("absoluteUrl").and_then(|a| a.attr("id")) {
            link.absolute = rel(a).map(|r| unfile(&r.2));
        }
    }

    if link.target.starts_with('\\') {
        if let Some(a) = link.absolute.clone() {
            link.target = a;
            link.rooted = true;
        }
    }
    let names: Vec<String> = book
        .child("sheetNames")
        .map(|s| {
            s.children("sheetName")
                .map(|n| n.attr("val").unwrap_or("").to_string())
                .collect()
        })
        .unwrap_or_default();
    let mut sheets: Vec<ExtSheetData> = names
        .iter()
        .map(|n| ExtSheetData {
            name: n.clone(),
            cells: Vec::new(),
        })
        .collect();
    if let Some(set) = book.child("sheetDataSet") {
        for sd in set.children("sheetData") {
            let Some(i) = sd.attr("sheetId").and_then(|s| s.parse::<usize>().ok()) else {
                continue;
            };
            let Some(sh) = sheets.get_mut(i) else {
                continue;
            };
            for row in sd.children("row") {
                for c in row.children("cell") {
                    let Some((r, col)) = c.attr("r").and_then(crate::parse_cell) else {
                        continue;
                    };
                    let v = c.child("v").map(|v| v.text.as_str()).unwrap_or("");
                    let val = match c.attr("t").unwrap_or("n") {
                        "str" => Value::from(crate::ftext::unescape_xstring(v).as_str()),
                        "b" => Value::Bool(matches!(v.trim(), "1" | "true")),
                        "e" => Value::Error(XlError::parse(v.trim()).unwrap_or(XlError::VALUE)),
                        _ => match crate::file_number(v) {
                            Some(x) => x,
                            None => continue,
                        },
                    };
                    sh.cells.push((r, col, val));
                }
            }
        }
    }
    for n in book
        .child("definedNames")
        .into_iter()
        .flat_map(|d| d.children("definedName"))
    {
        let Some(name) = n.attr("name") else {
            continue;
        };

        let scope = n
            .attr("sheetId")
            .and_then(|s| s.parse::<usize>().ok())
            .and_then(|i| names.get(i).cloned());
        link.table.push((name.to_string(), scope.clone()));
        if let Some(mut def) = n.attr("refersTo").and_then(|r| ExtName::parse(name, r)) {
            def.scope = scope;
            link.names.push(def);
        }
    }
    link.sheets = sheets;
    Some(link)
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_model::workbook::ext::{ExtEntry, ExtLink};

    #[test]
    fn scoped_name_round_trips_through_sheet_id() {
        let link = ExtLink {
            path: "src.xlsx".into(),
            ..Default::default()
        };
        let mut local = ExtName::parse("loc", "='A1.x'!$A$1").unwrap();
        local.scope = Some("A1.x".into());
        let global = ExtName::parse("gn", "='Data'!$A$2").unwrap();
        let sheets: Vec<ExtSheetData> = ["Data", "A1.x"]
            .iter()
            .map(|n| ExtSheetData {
                name: n.to_string(),
                cells: Vec::new(),
            })
            .collect();
        let entry = |d: &ExtName| ExtEntry {
            name: d.name.clone(),
            sheet_id: d.scope.clone(),
            def: Some(d.clone()),
        };
        let entries = [entry(&local), entry(&global)];
        let part = crate::ext_out::link_part(&link, &sheets, &entries, "");
        let xml = String::from_utf8(part.xml).unwrap();
        assert!(
            xml.contains("<definedName name=\"loc\" sheetId=\"1\""),
            "{xml}"
        );
        assert!(xml.contains("<definedName name=\"gn\" refersTo"), "{xml}");
        let root = crate::xml::parse(xml.as_bytes()).unwrap();
        let rels = vec![("rId1".to_string(), String::new(), "src.xlsx".to_string())];
        let back = read_link("externalLink1.xml", &root, &rels).unwrap();
        assert_eq!(back.names.len(), 2);
        assert_eq!(back.names[0].scope.as_deref(), Some("A1.x"));
        assert_eq!(back.names[0], local);
        assert_eq!(back.names[1].scope, None);
        assert_eq!(back.names[1], global);
        assert_eq!(back.refused_name(), None);
    }

    #[test]
    fn refused_name_is_found() {
        let refused = |entries: &str| {
            let xml = format!(
                "<externalLink><externalBook id=\"rId1\"><sheetNames><sheetName val=\"Aa\"/>\
                 </sheetNames><definedNames>{entries}</definedNames></externalBook></externalLink>"
            );
            let root = crate::xml::parse(xml.as_bytes()).unwrap();
            let rels = vec![("rId1".to_string(), String::new(), "src.xlsx".to_string())];
            let link = read_link("externalLink1.xml", &root, &rels).unwrap();
            link.refused_name().map(String::from)
        };
        let global = "<definedName name=\"q\"/>";
        let local = |i: u32| format!("<definedName name=\"q\" sheetId=\"{i}\"/>");
        let q = Some("q".to_string());
        assert_eq!(refused(&format!("{global}{global}")), q);
        assert_eq!(refused(&format!("{global}{}", local(0))), q);
        assert_eq!(refused(&format!("{}{global}", local(0))), None);
        assert_eq!(refused(&format!("{}{}", local(0), local(0))), None);
        assert_eq!(refused(global), None);
    }
}
