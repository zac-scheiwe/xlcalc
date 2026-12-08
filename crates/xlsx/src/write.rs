use crate::lines;
use crate::package::{dir_of, parse_rels, relative, rels_name, resolve, write_rels, Package, Rel};
use crate::rawxml::{self, escape_attr, escape_text, xstring, Tag};
use crate::richerr::RichErrors;
use crate::scenarios;
use crate::styles::StyleWriter;
use crate::ui::{self, SheetUi, ViewWrite};
use rustc_hash::FxHashMap;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::io::Write;
use std::sync::Arc;
use xlcalc_core::address::{col_to_letters, CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::fileform::FileFormulaKind;
use xlcalc_model::workbook::{CalcMode, SheetKind, SheetState};
use xlcalc_model::{workbook::Model, SaveData};
use xlcalc_numfmt::{NumberFormat, StrictDate};

const NEW_CHARTSHEET: &str = concat!(
    "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\r\n",
    "<chartsheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">",
    "<sheetViews><sheetView workbookViewId=\"0\"/></sheetViews>",
    "<pageMargins left=\"0.7\" right=\"0.7\" top=\"0.75\" bottom=\"0.75\" header=\"0.3\" footer=\"0.3\"/>",
    "</chartsheet>"
);

const NS_MAIN: &str = "http://schemas.openxmlformats.org/spreadsheetml/2006/main";
const NS_REL: &str = "http://schemas.openxmlformats.org/officeDocument/2006/relationships";
const REL: &str = "http://schemas.openxmlformats.org/officeDocument/2006/relationships/";
const REL_PKG: &str = "http://schemas.openxmlformats.org/package/2006/relationships/";
const CT: &str = "application/vnd.openxmlformats-officedocument.spreadsheetml.";

pub const CALC_ID: &str = "191029";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FileKind {
    Xlsx,

    Xlsm,

    Xltx,
}

#[derive(Clone, Debug, Default)]
pub struct SaveOptions {
    pub kind: Option<FileKind>,

    pub created: Option<String>,

    pub fresh_styles: bool,

    pub vba: Option<VbaWrite>,

    pub controls: Vec<(SheetId, Vec<crate::ctrlprops::Control>)>,

    pub dir: String,

    pub read_only_recommended: bool,

    pub ui: Vec<(SheetId, SheetUi)>,

    pub properties: Option<[String; 5]>,

    pub protection: Option<Protection>,

    pub compat: bool,

    pub via_xlsx: bool,
}

#[derive(Clone, Debug, Default)]
pub struct Protection {
    pub book: Option<String>,
    pub sheets: Vec<(SheetId, Option<String>, Option<String>)>,
}

#[derive(Clone, Debug)]
pub struct VbaWrite {
    pub project: Vec<u8>,

    pub workbook_code_name: String,

    pub sheet_code_names: Vec<String>,
}

pub struct Saved {
    pub bytes: Vec<u8>,

    pub warnings: Vec<String>,
}

const SHEET_ORDER: &[&str] = &[
    "sheetPr",
    "dimension",
    "sheetViews",
    "sheetFormatPr",
    "cols",
    "sheetData",
    "sheetCalcPr",
    "sheetProtection",
    "protectedRanges",
    "scenarios",
    "autoFilter",
    "sortState",
    "dataConsolidate",
    "customSheetViews",
    "mergeCells",
    "phoneticPr",
    "conditionalFormatting",
    "dataValidations",
    "hyperlinks",
    "printOptions",
    "pageMargins",
    "pageSetup",
    "headerFooter",
    "rowBreaks",
    "colBreaks",
    "customProperties",
    "cellWatches",
    "ignoredErrors",
    "smartTags",
    "drawing",
    "legacyDrawing",
    "legacyDrawingHF",
    "drawingHF",
    "picture",
    "oleObjects",
    "controls",
    "webPublishItems",
    "tableParts",
    "extLst",
];

const POSITIONAL: &[&str] = &[
    "sortState",
    "conditionalFormatting",
    "ignoredErrors",
    "drawing",
    "legacyDrawing",
    "protectedRanges",
    "scenarios",
];

const BOOK_ORDER: &[&str] = &[
    "fileVersion",
    "fileSharing",
    "workbookPr",
    "AlternateContent",
    "revisionPtr",
    "workbookProtection",
    "bookViews",
    "sheets",
    "functionGroups",
    "externalReferences",
    "definedNames",
    "calcPr",
    "oleSize",
    "customWorkbookViews",
    "pivotCaches",
    "smartTagPr",
    "smartTagTypes",
    "webPublishing",
    "fileRecoveryPr",
    "webPublishObjects",
    "extLst",
];

const TABLE_ORDER: &[&str] = &[
    "autoFilter",
    "sortState",
    "tableColumns",
    "tableStyleInfo",
    "extLst",
];

const NEW_BOOK: &str = concat!(
    "<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" ",
    "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">",
    "<workbookPr/><bookViews><workbookView/></bookViews><sheets/></workbook>"
);

const NEW_MACROSHEET: &str = concat!(
    "<xm:macrosheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" ",
    "xmlns:xm=\"http://schemas.microsoft.com/office/excel/2006/main\" ",
    "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">",
    "<sheetViews><sheetView showFormulas=\"1\" workbookViewId=\"0\"/></sheetViews>",
    "<sheetFormatPr defaultRowHeight=\"15\"/>",
    "<pageMargins left=\"0.7\" right=\"0.7\" top=\"0.75\" bottom=\"0.75\" header=\"0.3\" footer=\"0.3\"/>",
    "</xm:macrosheet>"
);

const NEW_INTLMACROSHEET: &str = concat!(
    "<xm:intlmacrosheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" ",
    "xmlns:xm=\"http://schemas.microsoft.com/office/excel/2006/main\" ",
    "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">",
    "<sheetViews><sheetView showFormulas=\"1\" workbookViewId=\"0\"/></sheetViews>",
    "<sheetFormatPr defaultRowHeight=\"15\"/>",
    "<pageMargins left=\"0.7\" right=\"0.7\" top=\"0.75\" bottom=\"0.75\" header=\"0.3\" footer=\"0.3\"/>",
    "</xm:intlmacrosheet>"
);

const NEW_SHEET: &str = concat!(
    "<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" ",
    "xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\">",
    "<sheetViews><sheetView workbookViewId=\"0\"/></sheetViews>",
    "<sheetFormatPr defaultRowHeight=\"15\"/>",
    "<pageMargins left=\"0.7\" right=\"0.7\" top=\"0.75\" bottom=\"0.75\" header=\"0.3\" footer=\"0.3\"/>",
    "</worksheet>"
);

pub(crate) fn number_text(n: f64) -> String {
    use std::fmt::Write;
    let mut plain = String::with_capacity(24);
    let _ = write!(plain, "{n}");

    if plain.len() <= 4 && !plain.ends_with("00") {
        return plain;
    }
    let mut exp = String::with_capacity(24);
    let _ = write!(exp, "{n:E}");
    if exp.len() < plain.len() {
        exp
    } else {
        plain
    }
}

fn push_u32(out: &mut String, mut n: u32) {
    let mut buf = [0u8; 10];
    let mut i = buf.len();
    loop {
        i -= 1;
        buf[i] = b'0' + (n % 10) as u8;
        n /= 10;
        if n == 0 {
            break;
        }
    }
    out.push_str(std::str::from_utf8(&buf[i..]).unwrap_or(""));
}

fn a1(r: u32, c: u32) -> String {
    format!("{}{}", col_to_letters(c), r + 1)
}

pub(crate) fn rect_text(r: &Rect) -> String {
    if r.r0 == r.r1 && r.c0 == r.c1 {
        a1(r.r0, r.c0)
    } else {
        format!("{}:{}", a1(r.r0, r.c0), a1(r.r1, r.c1))
    }
}

fn formula_xml(text: &str) -> String {
    escape_text(&formula_plain(text))
}

fn formula_plain(text: &str) -> String {
    let text = text
        .replace(crate::ftext::ALIAS, "[0]!")
        .replace(crate::ftext::BARE_TABLE, "");
    xlcalc_parser::print::stored_formula_text(&text)
}

fn formula_read_back(text: &str) -> String {
    crate::eol(&formula_plain(text)).trim().to_string()
}

struct Out {
    parts: BTreeMap<String, Vec<u8>>,

    types: HashMap<String, String>,

    copied: BTreeSet<String>,
    warnings: Vec<String>,
}

impl Out {
    fn put(&mut self, name: &str, bytes: Vec<u8>, ty: Option<&str>) {
        self.parts.insert(name.to_string(), bytes);
        if let Some(t) = ty {
            self.types.insert(name.to_string(), t.to_string());
        }
    }
}

fn fresh_id(used: &mut BTreeSet<String>) -> String {
    let mut i = 1;
    loop {
        let id = format!("rId{i}");
        if used.insert(id.clone()) {
            return id;
        }
        i += 1;
    }
}

#[allow(clippy::too_many_arguments)]
fn write_notes(
    md: &Model,
    id: SheetId,
    source_part: Option<&str>,
    part: &str,
    rp: &str,
    (src, out): (&Package, &mut Out),
    (split, sheet_rels, used): (&mut rawxml::Split, &mut Vec<Rel>, &mut BTreeSet<String>),
    index: usize,
) {
    use crate::notesxml;
    let model = notesxml::from_model(md, id);
    let src_rels = source_part.map(|p| src.rels(p)).unwrap_or_default();
    let dir = source_part.map_or("", dir_of);
    let comments_rel = src_rels.iter().find(|r| r.kind() == "comments").cloned();
    let ld_id = split.kid("legacyDrawing").and_then(|k| {
        k.raw
            .split(":id=\"")
            .nth(1)
            .and_then(|r| r.split('"').next())
            .map(str::to_string)
    });
    let vml_rel = ld_id
        .as_deref()
        .and_then(|i| {
            src_rels
                .iter()
                .find(|r| r.id == i && r.kind() == "vmlDrawing")
        })
        .cloned();
    let before = comments_rel
        .as_ref()
        .and_then(|r| src.part(&resolve(dir, &r.target)))
        .and_then(|b| crate::xml::parse(b).ok())
        .map(|c| {
            let vml = vml_rel
                .as_ref()
                .and_then(|r| src.part(&resolve(dir, &r.target)))
                .map(|b| String::from_utf8_lossy(b).into_owned());
            notesxml::parse(&c, vml.as_deref())
        })
        .unwrap_or_default();
    if before == model {
        return;
    }

    let cur_rel = split
        .kid("legacyDrawing")
        .and_then(|k| {
            k.raw
                .split(":id=\"")
                .nth(1)
                .and_then(|r| r.split('"').next())
                .map(str::to_string)
        })
        .and_then(|i| {
            sheet_rels
                .iter()
                .find(|r| r.id == i && r.kind() == "vmlDrawing")
                .cloned()
        });
    let cur_path = cur_rel.as_ref().map(|r| resolve(dir_of(part), &r.target));
    let cur_text = cur_path.as_ref().and_then(|p| {
        out.parts
            .get(p)
            .map(|b| String::from_utf8_lossy(b).into_owned())
            .or_else(|| src.part(p).map(|b| String::from_utf8_lossy(b).into_owned()))
    });
    let merged = notesxml::merge_vml(cur_text.as_deref(), &model, index as u32 + 1);
    if model.is_empty() {
        sheet_rels.retain(|r| r.kind() != "comments");
        match (merged, cur_rel, cur_path) {
            (Some(text), Some(_), Some(path)) => {
                out.put(
                    &path,
                    text.into_bytes(),
                    Some("application/vnd.openxmlformats-officedocument.vmlDrawing"),
                );
            }
            (_, Some(r), _) => {
                sheet_rels.retain(|x| x.id != r.id);
                split.put("legacyDrawing", None, SHEET_ORDER);
            }
            _ => {}
        }
        return;
    }
    let text = merged.unwrap_or_default();
    let cpart = match &comments_rel {
        Some(r) => resolve(dir, &r.target),
        None => fresh_part(out, src, "xl/comments#.xml"),
    };
    out.put(
        &cpart,
        notesxml::comments_xml(&model).into_bytes(),
        Some(&format!("{CT}comments+xml")),
    );
    if comments_rel.is_none() {
        sheet_rels.push(Rel {
            id: fresh_id(used),
            ty: format!("{REL}comments"),
            target: relative(dir_of(part), &cpart),
            external: false,
        });
    }
    let vpart = match cur_path {
        Some(p) => p,
        None => fresh_part(out, src, "xl/drawings/vmlDrawing#.vml"),
    };
    out.put(
        &vpart,
        text.into_bytes(),
        Some("application/vnd.openxmlformats-officedocument.vmlDrawing"),
    );
    if cur_rel.is_none() {
        let rid = fresh_id(used);
        sheet_rels.push(Rel {
            id: rid.clone(),
            ty: format!("{REL}vmlDrawing"),
            target: relative(dir_of(part), &vpart),
            external: false,
        });
        split.put(
            "legacyDrawing",
            Some(format!("<legacyDrawing {rp}:id=\"{rid}\"/>")),
            SHEET_ORDER,
        );
    }
}

fn part_text(out: &Out, src: &Package, path: &str) -> Option<String> {
    out.parts
        .get(path)
        .map(|b| String::from_utf8_lossy(b).into_owned())
        .or_else(|| {
            src.part(path)
                .map(|b| String::from_utf8_lossy(b).into_owned())
        })
}

fn strict_note_shapes(
    out: &mut Out,
    src: &Package,
    part: &str,
    rp: &str,
    (split, sheet_rels, used): (&mut rawxml::Split, &mut Vec<Rel>, &mut BTreeSet<String>),
) {
    let dir = dir_of(part);
    let target = |kind: &str, rels: &[Rel]| {
        rels.iter()
            .find(|r| r.kind() == kind && !r.external)
            .map(|r| resolve(dir, &r.target))
    };
    let (Some(cpart), Some(vpart)) = (
        target("comments", sheet_rels),
        target("vmlDrawing", sheet_rels),
    ) else {
        return;
    };
    let (Some(comments), Some(vml)) = (part_text(out, src, &cpart), part_text(out, src, &vpart))
    else {
        return;
    };
    let dpart = target("drawing", sheet_rels);
    let existing = dpart.as_ref().and_then(|p| part_text(out, src, p));
    if dpart.is_some() && existing.is_none() {
        return;
    }
    let Some(built) = crate::strict_notes::build(&comments, &vml, existing.is_some()) else {
        return;
    };
    out.put(
        &cpart,
        built.comments.into_bytes(),
        Some(&format!("{CT}comments+xml")),
    );
    match (dpart, existing) {
        (Some(p), Some(text)) => {
            let text = crate::strict_notes::strip_shapes(&text);
            if let Some(t) = crate::strict_notes::add_shapes(&text, &built.shapes) {
                out.put(&p, t.into_bytes(), Some(crate::drawings::CT_DRAWING));
            }
        }
        _ => {
            let p = fresh_part(out, src, "xl/drawings/drawing#.xml");
            out.put(
                &p,
                crate::strict_notes::fresh_drawing(&built.shapes).into_bytes(),
                Some(crate::drawings::CT_DRAWING),
            );
            let rid = fresh_id(used);
            sheet_rels.push(Rel {
                id: rid.clone(),
                ty: format!("{REL}drawing"),
                target: relative(dir, &p),
                external: false,
            });
            split.put(
                "drawing",
                Some(format!("<drawing {rp}:id=\"{}\"/>", escape_attr(&rid))),
                SHEET_ORDER,
            );
        }
    }
}

fn fresh_part(out: &Out, src: &Package, pattern: &str) -> String {
    let mut i = 1;
    loop {
        let p = pattern.replace('#', &i.to_string());
        if !out.parts.contains_key(&p) && src.part(&p).is_none() {
            return p;
        }
        i += 1;
    }
}

fn default_col_width_fmt(
    md: &Model,
    sheet: SheetId,
    src: Option<&str>,
) -> Result<Option<String>, String> {
    let px = md.sheet_std_px(sheet);
    let custom = px != md.standard_px();
    let height = md.standard_height(sheet);
    let mut tag = match src {
        Some(raw) => Tag::parse(raw)?,
        None if custom || (height - 15.0).abs() > 0.05 => {
            let mut t = Tag::new("sheetFormatPr");
            t.empty = true;
            t.set("defaultRowHeight", Some("15"));
            t
        }
        None => return Ok(None),
    };
    let mut changed = false;
    let have_h = tag
        .get("defaultRowHeight")
        .and_then(|h| h.parse::<f64>().ok());
    if have_h.is_none_or(|h| (h - height).abs() > 0.05) {
        tag.set("defaultRowHeight", Some(&height.to_string()));
        changed = true;
    }
    let have = tag
        .get("defaultColWidth")
        .and_then(|w| w.parse::<f64>().ok())
        .map(xlcalc_model::colwidth::file_width_to_px);
    let want = custom.then_some(px);
    if have.filter(|&p| p != md.standard_px()) != want {
        let text = want.map(|p| xlcalc_model::colwidth::px_to_file_width(p).to_string());
        tag.set("defaultColWidth", text.as_deref());
        changed = true;
    }

    if tag.get("baseColWidth").is_some_and(|w| w != "8") {
        tag.set("baseColWidth", None);
        changed = true;
    }

    let rest = src
        .filter(|_| !tag.empty)
        .and_then(|raw| raw.find('>').map(|i| &raw[i + 1..]))
        .unwrap_or("");
    Ok(changed.then(|| format!("{}{rest}", tag.write())))
}

fn refers(text: &str, what: &str) -> bool {
    if what == "phoneticPr" {
        return text.contains("<phoneticPr");
    }
    if !text.contains("dxfId=\"") {
        return text.contains("DxfId=\"");
    }
    let rules = text
        .match_indices("cfRule ")
        .filter(|(i, _)| {
            let tail = &text[*i..];
            tail[..tail.find('>').unwrap_or(tail.len())].contains("dxfId=\"")
        })
        .count();
    text.contains("DxfId=\"") || text.matches("dxfId=\"").count() > rules
}

fn refers_bytes(b: &[u8], what: &str) -> bool {
    let needle: &[u8] = if what == "phoneticPr" {
        b"<phoneticPr"
    } else {
        b"xfId=\""
    };
    rawxml::contains(b, needle) && std::str::from_utf8(b).is_ok_and(|x| refers(x, what))
}

fn src_refers(src: &Package, what: &str) -> bool {
    src.part_names()
        .any(|name| src.part(name).is_some_and(|b| refers_bytes(b, what)))
}

fn has_text(xml: &[u8], needle: &str) -> bool {
    rawxml::contains(xml, needle.as_bytes()) && std::str::from_utf8(xml).is_ok()
}

fn renumber(
    xml: &[u8],
    elements: &[&str],
    attr: &str,
    mut new: impl FnMut(usize) -> usize,
) -> Vec<u8> {
    let Ok(text) = std::str::from_utf8(xml) else {
        return xml.to_vec();
    };
    let attr = format!(" {attr}=\"");
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(i) = rest.find('<') {
        let (head, tail) = rest.split_at(i);
        out.push_str(head);
        let end = tail.find('>').map_or(tail.len(), |e| e + 1);
        let tag = &tail[..end];
        let name = tag[1..].split([' ', '/', '>']).next().unwrap_or("");
        let name = name.rsplit(':').next().unwrap_or(name);
        let found = elements.contains(&name).then(|| {
            let from = tag.find(&attr)? + attr.len();
            let to = from + tag[from..].find('"')?;
            Some((from, to, tag[from..to].parse().ok()?))
        });
        match found.flatten() {
            Some((from, to, old)) => {
                out.push_str(&tag[..from]);
                out.push_str(&new(old).to_string());
                out.push_str(&tag[to..]);
            }
            None => out.push_str(tag),
        }
        rest = &tail[end..];
    }
    out.push_str(rest);
    out.into_bytes()
}

fn renumber_par(
    xml: &[u8],
    elements: &[&str],
    attr: &str,
    new: impl Fn(usize) -> usize + Sync,
) -> Vec<u8> {
    use rayon::prelude::*;
    const PIECE: usize = 1 << 20;
    if xml.len() < 2 * PIECE || std::str::from_utf8(xml).is_err() {
        return renumber(xml, elements, attr, new);
    }
    let mut cuts = vec![0];
    let mut at = PIECE;
    while at < xml.len() {
        match memchr::memmem::find(&xml[at..], b"><") {
            Some(i) => {
                cuts.push(at + i + 1);
                at += i + 1 + PIECE;
            }
            None => break,
        }
    }
    cuts.push(xml.len());
    let pieces: Vec<Vec<u8>> = cuts
        .par_windows(2)
        .map(|w| renumber(&xml[w[0]..w[1]], elements, attr, &new))
        .collect();
    let mut out = Vec::with_capacity(pieces.iter().map(Vec::len).sum());
    for p in pieces {
        out.extend_from_slice(&p);
    }
    out
}

#[derive(Clone, Default, Debug, PartialEq)]
pub(crate) struct SourceCells {
    pub(crate) style: FxHashMap<(u32, u32), u32>,

    pub(crate) rows: BTreeMap<u32, Vec<(String, String)>>,
}

fn parse_cell(s: &str) -> Option<(u32, u32)> {
    let letters = s.chars().take_while(|c| c.is_ascii_alphabetic()).count();
    let col = xlcalc_core::address::letters_to_col(&s[..letters])?;
    let row: u32 = s[letters..].parse().ok()?;
    Some((row.checked_sub(1)?, col))
}

pub(crate) fn source_cells(sheet_data: &str) -> SourceCells {
    const PIECE: usize = 2 << 20;
    if sheet_data.len() >= 2 * PIECE && !sheet_data.contains("<![CDATA[") {
        let mut cuts = vec![0usize];
        let mut at = PIECE;
        while at < sheet_data.len() {
            match sheet_data[at..].find("<row ") {
                Some(i) => {
                    cuts.push(at + i);
                    at += i + PIECE;
                }
                None => break,
            }
        }
        cuts.push(sheet_data.len());
        if cuts.len() > 2 {
            use rayon::prelude::*;
            let pieces: Vec<(SourceCells, bool)> = cuts
                .windows(2)
                .collect::<Vec<_>>()
                .par_iter()
                .map(|w| source_cells_pass(&sheet_data[w[0]..w[1]]))
                .collect();
            if pieces.iter().all(|p| p.1) {
                let mut out = SourceCells::default();
                for (p, _) in pieces {
                    out.style.extend(p.style);
                    out.rows.extend(p.rows);
                }
                return out;
            }
        }
    }
    source_cells_pass(sheet_data).0
}

fn source_cells_pass(sheet_data: &str) -> (SourceCells, bool) {
    match source_cells_plain(sheet_data) {
        Some(p) => {
            debug_assert!(p == source_cells_xml(sheet_data), "the plain scan differs");
            p
        }
        None => source_cells_xml(sheet_data),
    }
}

fn is_xml_space(c: u8) -> bool {
    matches!(c, b' ' | b'\t' | b'\r' | b'\n')
}

fn plain_attrs(mut rest: &str) -> Option<Vec<(&str, &str)>> {
    let mut out: Vec<(&str, &str)> = Vec::new();
    loop {
        let trimmed = rest.trim_start_matches([' ', '\t', '\r', '\n']);
        if trimmed.is_empty() {
            return Some(out);
        }
        if trimmed.len() == rest.len() {
            return None;
        }
        let eq = trimmed.find('=')?;
        let key = &trimmed[..eq];
        if key.is_empty()
            || key
                .bytes()
                .any(|c| is_xml_space(c) || matches!(c, b'"' | b'\'' | b'<' | b'>' | b'/' | b'&'))
            || out.iter().any(|(k, _)| *k == key)
        {
            return None;
        }
        let after = &trimmed[eq + 1..];
        let q = *after.as_bytes().first()?;
        if q != b'"' && q != b'\'' {
            return None;
        }
        let end = 1 + after[1..].find(q as char)?;
        let value = &after[1..end];
        if value.contains(['<', '&']) {
            return None;
        }
        out.push((key, value));
        rest = &after[end + 1..];
    }
}

fn source_cells_plain(text: &str) -> Option<(SourceCells, bool)> {
    let b = text.as_bytes();
    if memchr::memmem::find(b, b"<!").is_some() || memchr::memmem::find(b, b"<?").is_some() {
        return None;
    }
    let bad_name = |n: &str| {
        n.is_empty()
            || n.bytes().any(|c| {
                is_xml_space(c) || matches!(c, b'"' | b'\'' | b'<' | b'>' | b'/' | b'=' | b'&')
            })
            || n.matches(':').count() > 1
    };
    let mut out = SourceCells::default();
    let mut independent = true;
    let mut row = 0u32;
    let mut in_row = false;
    let mut next_col = 0u32;
    let mut open: Vec<&str> = Vec::new();
    let mut i = 0usize;
    while let Some(lt) = memchr::memchr(b'<', &b[i..]) {
        let start = i + lt + 1;
        if b.get(start) == Some(&b'/') {
            let gt = start + memchr::memchr(b'>', &b[start..])?;
            let name = &text[start + 1..gt];
            if bad_name(name) {
                return None;
            }

            if open.pop().is_some_and(|o| o != name) {
                return None;
            }
            i = gt + 1;
            continue;
        }

        let mut j = start;
        let mut quote = 0u8;
        loop {
            let c = *b.get(j)?;
            if c == b'<' {
                return None;
            }
            if quote != 0 {
                if c == quote {
                    quote = 0;
                }
            } else if c == b'"' || c == b'\'' {
                quote = c;
            } else if c == b'>' {
                break;
            }
            j += 1;
        }
        let empty = j > start && b[j - 1] == b'/';
        let inner = &text[start..if empty { j - 1 } else { j }];
        i = j + 1;
        let name_end = inner.bytes().position(is_xml_space).unwrap_or(inner.len());
        let name = &inner[..name_end];
        if bad_name(name) {
            return None;
        }
        if !empty {
            open.push(name);
        }
        let local = name.split_once(':').map_or(name, |(_, l)| l);
        match local {
            "row" => {
                let mut attrs = Vec::new();
                let mut r = None;
                for (k, v) in plain_attrs(&inner[name_end..])? {
                    match k {
                        "r" => r = v.parse::<u32>().ok(),
                        "spans" | "hidden" | "ht" | "customHeight" | "outlineLevel"
                        | "collapsed" => {}
                        _ => attrs.push((k.to_string(), v.to_string())),
                    }
                }
                independent &= r.is_some();
                in_row = true;
                row = r.unwrap_or(row + 1);
                next_col = 0;
                if !attrs.is_empty() {
                    out.rows.insert(row - 1, attrs);
                }
            }
            "c" => {
                let mut at = None;
                let mut s = None;
                for (k, v) in plain_attrs(&inner[name_end..])? {
                    match k {
                        "r" => at = parse_cell(v),
                        "s" => s = v.parse::<u32>().ok(),
                        _ => {}
                    }
                }
                independent &= at.is_some() && in_row;
                let (r, c) = at.unwrap_or((row.saturating_sub(1), next_col));
                next_col = c + 1;
                if let Some(s) = s.filter(|&s| s != 0) {
                    out.style.insert((r, c), s);
                }
            }
            _ => {}
        }
    }
    Some((out, independent))
}

fn source_cells_xml(sheet_data: &str) -> (SourceCells, bool) {
    use quick_xml::events::Event;
    let mut out = SourceCells::default();
    let mut independent = true;
    let mut rd = quick_xml::Reader::from_str(sheet_data);
    rd.config_mut().allow_unmatched_ends = true;
    let mut row = 0u32;
    let mut in_row = false;
    let mut next_col = 0u32;
    loop {
        let e = match rd.read_event() {
            Ok(Event::Start(e)) | Ok(Event::Empty(e)) => e,
            Ok(Event::Eof) | Err(_) => break,
            _ => continue,
        };
        match e.local_name().as_ref() {
            "row" => {
                let mut attrs = Vec::new();
                let mut r = None;
                for a in e.attributes().flatten() {
                    let k = a.key.as_ref().to_string();
                    match k.as_str() {
                        "r" => r = a.value.parse::<u32>().ok(),
                        "spans" | "hidden" | "ht" | "customHeight" | "outlineLevel"
                        | "collapsed" => {}
                        _ => attrs.push((k, a.value.to_string())),
                    }
                }
                independent &= r.is_some();
                in_row = true;
                row = r.unwrap_or(row + 1);
                next_col = 0;
                if !attrs.is_empty() {
                    out.rows.insert(row - 1, attrs);
                }
            }
            "c" => {
                let mut at = None;
                let mut s = None;
                for a in e.attributes().flatten() {
                    match a.key.as_ref() {
                        "r" => at = parse_cell(&a.value),
                        "s" => s = a.value.parse::<u32>().ok(),
                        _ => {}
                    }
                }
                independent &= at.is_some() && in_row;
                let (r, c) = at.unwrap_or((row.saturating_sub(1), next_col));
                next_col = c + 1;
                if let Some(s) = s.filter(|&s| s != 0) {
                    out.style.insert((r, c), s);
                }
            }
            _ => {}
        }
    }
    (out, independent)
}

struct Strings {
    index: FxHashMap<String, u32>,

    rich: HashMap<String, u32>,
    items: Vec<String>,
    source: HashMap<String, String>,
}

pub(crate) fn string_t(s: &str) -> String {
    let space =
        s.starts_with(char::is_whitespace) || s.ends_with(char::is_whitespace) || s.contains('\n');
    format!(
        "<t{}>{}</t>",
        if space { " xml:space=\"preserve\"" } else { "" },
        escape_text(&xstring(s))
    )
}

impl Strings {
    fn new(src: Option<&[u8]>) -> Strings {
        let mut source = HashMap::new();
        if let Some(split) = src.and_then(|b| rawxml::split(b).ok()) {
            for k in split.kids.iter().filter(|k| k.name == "si") {
                if let Ok(n) = crate::xml::parse(k.raw.as_bytes()) {
                    if n.child("r").is_none() && crate::rst::phonetic_of(&n).is_none() {
                        source
                            .entry(crate::si_text(&n))
                            .or_insert_with(|| k.raw.clone());
                    }
                }
            }
        }
        Strings {
            index: FxHashMap::default(),
            rich: HashMap::new(),
            items: Vec::new(),
            source,
        }
    }

    fn get_rich(
        &mut self,
        text: &str,
        pieces: Option<&[(String, Option<xlcalc_model::rich::RunFont>)]>,
        phonetic: &str,
    ) -> u32 {
        let mut raw = String::from("<si>");
        match pieces {
            Some(pieces) => {
                for (text, font) in pieces {
                    raw.push_str("<r>");
                    if let Some(f) = font {
                        raw.push_str(&crate::styles::run_properties_xml(f));
                    }
                    raw.push_str(&string_t(text));
                    raw.push_str("</r>");
                }
            }
            None => raw.push_str(&string_t(text)),
        }
        raw.push_str(phonetic);
        raw.push_str("</si>");
        if let Some(&i) = self.rich.get(&raw) {
            return i;
        }
        let i = self.items.len() as u32;
        self.items.push(raw.clone());
        self.rich.insert(raw, i);
        i
    }

    fn get(&mut self, s: &str) -> u32 {
        if let Some(&i) = self.index.get(s) {
            return i;
        }
        let raw = self
            .source
            .get(s)
            .cloned()
            .unwrap_or_else(|| format!("<si>{}</si>", string_t(s)));
        let i = self.items.len() as u32;
        self.items.push(raw);
        self.index.insert(s.to_string(), i);
        i
    }
}

struct SourceTable {
    sheet_part: String,
    rel_id: String,
    part: String,
    bytes: Vec<u8>,
    id: u32,
}

pub fn save(
    md: &Model,
    calc: &SaveData,
    pkg: Option<&Package>,
    opts: &SaveOptions,
) -> Result<Saved, String> {
    let (parts, warnings, _) = save_parts(md, calc, pkg, opts, false)?;
    let listed: Vec<(&str, &[u8])> = parts
        .iter()
        .map(|(n, b)| (n.as_str(), b.as_slice()))
        .collect();
    let bytes = match crate::zipout::write_zip(&listed)? {
        Some(bytes) => bytes,
        None => {
            let mut zw = zip::ZipWriter::new(std::io::Cursor::new(Vec::new()));
            let o = zip::write::SimpleFileOptions::default()
                .compression_method(zip::CompressionMethod::Deflated);
            for (name, bytes) in &listed {
                zw.start_file(*name, o).map_err(|e| e.to_string())?;
                zw.write_all(bytes).map_err(|e| e.to_string())?;
            }
            zw.finish().map_err(|e| e.to_string())?.into_inner()
        }
    };
    Ok(Saved { bytes, warnings })
}

pub fn save_package(
    md: &Model,
    calc: &SaveData,
    pkg: Option<&Package>,
    opts: &SaveOptions,
) -> Result<(Package, Vec<String>), String> {
    let (parts, warnings, _) = save_parts(md, calc, pkg, opts, false)?;
    Ok((Package::from_parts(parts)?, warnings))
}

pub fn save_xlsb(
    md: &Model,
    calc: &SaveData,
    pkg: Option<&Package>,
    opts: &SaveOptions,
) -> Result<Saved, String> {
    let (bytes, more, mut warnings) = if opts.via_xlsx {
        let (pkg, warnings) = save_package(md, calc, pkg, opts)?;
        let (bytes, more) = crate::package_to_xlsb(&pkg)?;
        (bytes, more, warnings)
    } else {
        let (parts, warnings, cells) = save_parts(md, calc, pkg, opts, true)?;
        let pkg = Package::from_parts(parts)?;
        let (bytes, more) = crate::xlsb_write::package_to_xlsb_with(&pkg, cells)?;
        (bytes, more, warnings)
    };
    warnings.extend(more);
    Ok(Saved { bytes, warnings })
}

type Parts = Vec<(String, Vec<u8>)>;

fn save_parts(
    md: &Model,
    calc: &SaveData,
    pkg: Option<&Package>,
    opts: &SaveOptions,
    bin: bool,
) -> Result<(Parts, Vec<String>, crate::xlsb_write::CellsOut), String> {
    let mut cells_out: crate::xlsb_write::CellsOut = Vec::new();
    let empty = Package::default();
    let src = pkg.unwrap_or(&empty);
    let new_book = pkg.is_none();
    let book_part = "xl/workbook.xml";
    let src_book_rels = src.rels(book_part);
    let src_vba = src_book_rels.iter().any(|r| r.kind() == "vbaProject")
        || src.part("xl/vbaProject.bin").is_some();
    let kind = opts.kind.unwrap_or(if src_vba {
        FileKind::Xlsm
    } else {
        FileKind::Xlsx
    });
    let mut out = Out {
        parts: BTreeMap::new(),
        types: HashMap::new(),
        copied: BTreeSet::new(),
        warnings: Vec::new(),
    };

    let mut owned: BTreeSet<String> = BTreeSet::new();
    for p in [
        "[Content_Types].xml",
        book_part,
        "docProps/app.xml",
        "_rels/.rels",
    ] {
        owned.insert(p.to_lowercase());
    }
    owned.insert(rels_name(book_part).to_lowercase());
    for r in &src_book_rels {
        if r.kind() == "externalLink" && !r.external {
            let p = resolve("xl", &r.target);
            owned.insert(rels_name(&p).to_lowercase());
            owned.insert(p.to_lowercase());
        }
    }
    for r in &src_book_rels {
        if matches!(
            r.kind(),
            "worksheet" | "sharedStrings" | "styles" | "calcChain" | "sheetMetadata"
        ) && !r.external
        {
            let p = resolve("xl", &r.target);
            owned.insert(rels_name(&p).to_lowercase());
            owned.insert(p.to_lowercase());
        }
    }
    let src_part = |kind: &str| -> Option<String> {
        src_book_rels
            .iter()
            .find(|r| r.kind() == kind && !r.external)
            .map(|r| resolve("xl", &r.target))
    };

    let mut src_tables: HashMap<String, SourceTable> = HashMap::new();
    let mut max_table_id = 0;
    for s in &src.sheets {
        for r in src.rels(&s.part) {
            if r.kind() != "table" || r.external {
                continue;
            }
            let p = resolve(dir_of(&s.part), &r.target);
            owned.insert(p.to_lowercase());
            let Some(b) = src.part(&p) else { continue };
            let Ok(sp) = rawxml::split(b) else { continue };
            let name = sp
                .root
                .value("displayName")
                .or(sp.root.value("name"))
                .unwrap_or_default();
            let id = sp.root.get("id").and_then(|i| i.parse().ok()).unwrap_or(0);
            max_table_id = max_table_id.max(id);
            src_tables.insert(
                name.to_lowercase(),
                SourceTable {
                    sheet_part: s.part.clone(),
                    rel_id: r.id.clone(),
                    part: p,
                    bytes: b.to_vec(),
                    id,
                },
            );
        }
    }

    let mut used_ids: BTreeSet<String> = src_book_rels
        .iter()
        .filter(|r| r.kind() != "externalLink")
        .map(|r| r.id.clone())
        .collect();
    let mut book_rels: Vec<Rel> = src_book_rels
        .iter()
        .filter(|r| match r.kind() {
            "worksheet" | "chartsheet" | "sharedStrings" | "styles" | "calcChain"
            | "sheetMetadata" => r.external,
            "pivotCacheDefinition" => r.external,
            "vbaProject" => kind == FileKind::Xlsm,
            "externalLink" | "slicerCache" | "timelineCache" => false,
            _ => true,
        })
        .cloned()
        .collect();

    let orphan_vba = if src_book_rels.iter().any(|r| r.kind() == "vbaProject") {
        None
    } else {
        src.part("xl/vbaProject.bin").map(|b| b.to_vec())
    };
    let vba_bytes = opts.vba.as_ref().map(|v| v.project.clone()).or(orphan_vba);
    if let Some(project) = vba_bytes.filter(|_| kind == FileKind::Xlsm) {
        {
            let existing = src_book_rels
                .iter()
                .find(|r| r.kind() == "vbaProject" && !r.external);
            let name = match existing {
                Some(r) => resolve("xl", &r.target),
                None if src.part("xl/vbaProject.bin").is_some() => "xl/vbaProject.bin".to_string(),
                None => fresh_part(&out, src, "xl/vbaProject.bin"),
            };
            if existing.is_none() {
                book_rels.push(Rel {
                    id: fresh_id(&mut used_ids),
                    ty: "http://schemas.microsoft.com/office/2006/relationships/vbaProject".into(),
                    target: relative("xl", &name),
                    external: false,
                });
            }
            owned.insert(name.to_lowercase());
            out.put(&name, project, Some("application/vnd.ms-office.vbaProject"));
        }
    }

    let mut styles = StyleWriter::new(
        src_part("styles").and_then(|p| src.part(&p)),
        md,
        calc,
        opts.fresh_styles,
    )?;

    for (style, quote) in md.cell_formats_in_table_order() {
        styles.add_xf(style, quote, None);
    }
    styles.stamp_source_dxfs(md);

    let mut sheet_parts: Vec<String> = Vec::new();
    let mut strings = Strings::new(src_part("sharedStrings").and_then(|p| src.part(&p)));
    let dyn_cm = 1u32;
    let mut rich = RichErrors::default();

    for name in src.part_names() {
        let l = name.to_lowercase();
        if l.starts_with("xl/pivottables/")
            || l.starts_with("xl/pivotcache/")
            || l.starts_with("xl/slicers/")
            || l.starts_with("xl/slicercaches/")
            || l.starts_with("xl/timelines/")
            || l.starts_with("xl/timelinecaches/")
        {
            owned.insert(l);
        }
    }
    let mut cache_parts: Vec<(usize, String)> = Vec::new();
    let mut pivot_caches_xml = String::new();
    for ci in 0..md.doc().pivots.caches.len() {
        if !md.doc().pivots.tables.iter().any(|t| t.cache == ci) {
            continue;
        }
        let def = format!("xl/pivotCache/pivotCacheDefinition{}.xml", ci + 1);
        let rec = format!("xl/pivotCache/pivotCacheRecords{}.xml", ci + 1);
        let (dx, rx) = crate::pivot::cache_xml(md, ci, "rId1");
        out.put(
            &def,
            format!("{}{dx}", rawxml::DECL).into_bytes(),
            Some(&format!("{CT}pivotCacheDefinition+xml")),
        );
        out.put(
            &rec,
            format!("{}{rx}", rawxml::DECL).into_bytes(),
            Some(&format!("{CT}pivotCacheRecords+xml")),
        );
        out.put(
            &rels_name(&def),
            write_rels(&[Rel {
                id: "rId1".into(),
                ty: format!("{REL}pivotCacheRecords"),
                target: relative(dir_of(&def), &rec),
                external: false,
            }]),
            None,
        );
        let rid = fresh_id(&mut used_ids);
        book_rels.push(Rel {
            id: rid.clone(),
            ty: format!("{REL}pivotCacheDefinition"),
            target: relative("xl", &def),
            external: false,
        });
        pivot_caches_xml.push_str(&format!(
            "<pivotCache cacheId=\"{}\" r:id=\"{rid}\"/>",
            ci + 1
        ));
        cache_parts.push((ci, def));
    }

    let mut sheet_ids: BTreeSet<u32> = src.sheets.iter().map(|s| s.sheet_id).collect();
    let mut sheet_entries: Vec<String> = Vec::new();
    let r_prefix = |t: &Tag| t.prefix_of(NS_REL);
    let mut used_tables: BTreeSet<String> = BTreeSet::new();
    let mut table_ids: BTreeSet<u32> = src_tables.values().map(|t| t.id).collect();
    let mut table_id_of: BTreeMap<String, u32> = BTreeMap::new();
    let mut sheet_id_of: BTreeMap<SheetId, u32> = BTreeMap::new();
    for (sheet_pos, sheet) in md.sheets().enumerate() {
        let id = sheet.id;

        let macro_kind = match sheet.kind {
            SheetKind::Macro if kind == FileKind::Xlsm => 1,
            SheetKind::MacroIntl if kind == FileKind::Xlsm => 2,
            _ => 0,
        };
        let plain_macro = sheet.kind.is_macro() && macro_kind == 0;
        let source = src.source_sheet(id).filter(|_| !plain_macro);
        let (part, rel_id, sheet_id) = match source {
            Some(s) => (s.part.clone(), s.rel_id.clone(), s.sheet_id),
            None => {
                let p = fresh_part(
                    &out,
                    src,
                    if sheet.kind == SheetKind::Chart {
                        "xl/chartsheets/sheet#.xml"
                    } else if macro_kind > 0 {
                        "xl/macrosheets/sheet#.xml"
                    } else {
                        "xl/worksheets/sheet#.xml"
                    },
                );
                let rid = fresh_id(&mut used_ids);
                let mut n = 1;
                while sheet_ids.contains(&n) {
                    n += 1;
                }
                sheet_ids.insert(n);
                (p, rid, n)
            }
        };
        sheet_id_of.insert(id, sheet_id);
        book_rels.push(Rel {
            id: rel_id.clone(),
            ty: match macro_kind {
                1 => "http://schemas.microsoft.com/office/2006/relationships/xlMacrosheet"
                    .to_string(),
                2 => "http://schemas.microsoft.com/office/2006/relationships/xlIntlMacrosheet"
                    .to_string(),
                _ => format!(
                    "{REL}{}",
                    if sheet.kind == SheetKind::Chart {
                        "chartsheet"
                    } else {
                        "worksheet"
                    }
                ),
            },
            target: relative("xl", &part),
            external: false,
        });
        let mut st = Tag::new("sheet");
        st.set("name", Some(&sheet.name))
            .set("sheetId", Some(&sheet_id.to_string()));
        match sheet.state {
            SheetState::Visible => {}
            SheetState::Hidden => {
                st.set("state", Some("hidden"));
            }
            SheetState::VeryHidden => {
                st.set("state", Some("veryHidden"));
            }
        }
        st.set("r:id", Some(&rel_id));
        sheet_entries.push(st.empty());

        if sheet.kind == SheetKind::Chart {
            let src_bytes = source.and_then(|s| src.part(&s.part));
            let mut split = rawxml::split(src_bytes.unwrap_or(NEW_CHARTSHEET.as_bytes()))?;
            let rp = match r_prefix(&split.root) {
                Some(p) if !p.is_empty() => p,
                _ => {
                    split.root.set("xmlns:r", Some(NS_REL));
                    "r".to_string()
                }
            };
            let src_rels = source.map(|s| src.rels(&s.part)).unwrap_or_default();
            let mut sheet_used: BTreeSet<String> = src_rels.iter().map(|r| r.id.clone()).collect();
            let mut sheet_rels = src_rels;
            apply_drawing(
                md,
                calc,
                id,
                pkg,
                src,
                &mut out,
                SheetBits {
                    part: &part,
                    prefix: &rp,
                    rels: &mut sheet_rels,
                    used: &mut sheet_used,
                    split: &mut split,
                },
            );
            out.put(&part, split.write(), Some(&format!("{CT}chartsheet+xml")));
            if !sheet_rels.is_empty() {
                out.put(&rels_name(&part), write_rels(&sheet_rels), None);
            }
            continue;
        }
        let src_bytes = source.and_then(|s| src.part(&s.part));

        let (mut split, src_data) = rawxml::split_leaving(
            src_bytes.unwrap_or(match macro_kind {
                1 => NEW_MACROSHEET.as_bytes(),
                2 => NEW_INTLMACROSHEET.as_bytes(),
                _ => NEW_SHEET.as_bytes(),
            }),
            "sheetData",
        )?;
        let cells = match source.and_then(|s| s.cells.as_deref()) {
            Some(c) => std::borrow::Cow::Borrowed(c),
            None => std::borrow::Cow::Owned(src_data.map(source_cells).unwrap_or_default()),
        };
        let cols = lines::cols_xml(md, id, split.kid("cols").map(|k| &*k.raw), &mut styles)?;
        split.put("cols", cols, SHEET_ORDER);
        if let Some(raw) =
            default_col_width_fmt(md, id, split.kid("sheetFormatPr").map(|k| &*k.raw))?
        {
            split.put("sheetFormatPr", Some(raw), SHEET_ORDER);
        }
        if let Some(raw) =
            lines::outline_depths(md, id, split.kid("sheetFormatPr").map(|k| &*k.raw))?
        {
            split.put("sheetFormatPr", Some(raw), SHEET_ORDER);
        }
        let code_name = opts
            .vba
            .as_ref()
            .and_then(|v| v.sheet_code_names.get(sheet_pos));
        let filter_mode = md.filter_mode_to_save(id);
        let raw = split.kid("sheetPr").map(|k| k.raw.clone());
        let had_mode = raw.as_deref().is_some_and(|r| r.contains("filterMode"));
        if code_name.is_some() || filter_mode || had_mode {
            let name = code_name.map(String::as_str);
            split.put(
                "sheetPr",
                Some(sheet_pr(raw.as_deref(), name, filter_mode)?),
                SHEET_ORDER,
            );
        }
        let filter = md
            .range_filter_file(id)
            .map(|f| crate::afilter::write(&f, &mut styles));
        split.put("autoFilter", filter, SHEET_ORDER);
        let rp = match r_prefix(&split.root) {
            Some(p) if !p.is_empty() => p,
            _ => {
                split.root.set("xmlns:r", Some(NS_REL));
                "r".to_string()
            }
        };

        let src_rels = source.map(|s| src.rels(&s.part)).unwrap_or_default();

        let mut sheet_used: BTreeSet<String> = src_rels
            .iter()
            .filter(|r| r.kind() != "hyperlink")
            .map(|r| r.id.clone())
            .collect();
        let mut sheet_rels: Vec<Rel> = src_rels
            .iter()
            .filter(|r| {
                (r.kind() != "table" || r.external)
                    && r.kind() != "pivotTable"
                    && r.kind() != "slicer"
                    && r.kind() != "timeline"
                    && r.kind() != "hyperlink"
            })
            .cloned()
            .collect();
        let mut table_parts: Vec<String> = Vec::new();
        for t in md.tables().iter().filter(|t| t.sheet == id) {
            let matched = src_tables
                .get(&t.name.to_lowercase())
                .filter(|s| !used_tables.contains(&s.part));
            let (tpart, trel, tid, base) = match matched {
                Some(s) => {
                    used_tables.insert(s.part.clone());
                    let rid =
                        if s.sheet_part == part && !sheet_rels.iter().any(|r| r.id == s.rel_id) {
                            s.rel_id.clone()
                        } else {
                            fresh_id(&mut sheet_used)
                        };
                    (s.part.clone(), rid, s.id, Some(s.bytes.as_slice()))
                }
                None => {
                    let p = fresh_part(&out, src, "xl/tables/table#.xml");
                    let mut n = max_table_id + 1;
                    while table_ids.contains(&n) {
                        n += 1;
                    }
                    table_ids.insert(n);
                    (p, fresh_id(&mut sheet_used), n, None)
                }
            };
            table_id_of.insert(t.name.to_lowercase(), tid);
            let bytes = table_xml(md, calc, t, tid, base, &mut styles)?;
            out.put(&tpart, bytes, Some(&format!("{CT}table+xml")));
            sheet_rels.push(Rel {
                id: trel.clone(),
                ty: format!("{REL}table"),
                target: relative(dir_of(&part), &tpart),
                external: false,
            });
            table_parts.push(format!("<tablePart {rp}:id=\"{}\"/>", escape_attr(&trel)));
        }
        for (ti, t) in md
            .doc()
            .pivots
            .tables
            .iter()
            .enumerate()
            .filter(|(ti, _)| md.pivot_layouts[*ti].sheet == id)
        {
            let Some((_, def)) = cache_parts.iter().find(|(c, _)| *c == t.cache) else {
                continue;
            };
            for pf in &t.fields {
                if pf.filter.is_some() {
                    out.warnings
                        .push(format!("pivot table {}: filters are not saved", t.name));
                    break;
                }
            }
            let pp = format!("xl/pivotTables/pivotTable{}.xml", ti + 1);
            out.put(
                &pp,
                format!(
                    "{}{}",
                    rawxml::DECL,
                    crate::pivot::table_xml(md, ti, (t.cache + 1) as u32, &mut styles)
                )
                .into_bytes(),
                Some(&format!("{CT}pivotTable+xml")),
            );
            out.put(
                &rels_name(&pp),
                write_rels(&[Rel {
                    id: "rId1".into(),
                    ty: format!("{REL}pivotCacheDefinition"),
                    target: relative(dir_of(&pp), def),
                    external: false,
                }]),
                None,
            );
            sheet_rels.push(Rel {
                id: fresh_id(&mut sheet_used),
                ty: format!("{REL}pivotTable"),
                target: relative(dir_of(&part), &pp),
                external: false,
            });
        }
        let tp = (!table_parts.is_empty()).then(|| {
            format!(
                "<tableParts count=\"{}\">{}</tableParts>",
                table_parts.len(),
                table_parts.concat()
            )
        });
        split.put("tableParts", tp, SHEET_ORDER);
        split.put(
            "scenarios",
            scenarios::write(md.doc().scenarios(id)),
            SHEET_ORDER,
        );
        split.put("mergeCells", crate::merges::write(md, id), SHEET_ORDER);
        split.put("dataValidations", crate::dvs::write(md, id), SHEET_ORDER);
        if let Some(prot) = &opts.protection {
            let (sp, pr) = prot
                .sheets
                .iter()
                .find(|x| x.0 == id)
                .map(|x| (x.1.clone(), x.2.clone()))
                .unwrap_or_default();
            split.put("sheetProtection", sp, SHEET_ORDER);
            split.put("protectedRanges", pr, SHEET_ORDER);
        }
        let cf_src: Vec<crate::xml::Node> = split
            .kids
            .iter()
            .filter(|k| k.name == "conditionalFormatting")
            .filter_map(|k| crate::xml::parse(k.raw.as_bytes()).ok())
            .collect();
        if let Some(cf) = crate::cfs::write(md, id, &cf_src, &mut styles) {
            split.put("conditionalFormatting", cf, SHEET_ORDER);
        }
        split.put(
            "hyperlinks",
            crate::hyperlinks::write(md, id, &rp, &mut sheet_rels, &mut sheet_used, fresh_id),
            SHEET_ORDER,
        );
        let mut new_ext: Vec<String> = crate::sparks::write(md, id).into_iter().collect();
        if let Some(xml) = crate::slicers_xml::sheet_part(md, id) {
            let sp = fresh_part(&out, src, "xl/slicers/slicer#.xml");
            out.put(
                &sp,
                format!("{}{xml}", rawxml::DECL).into_bytes(),
                Some(crate::slicers_xml::CT_SLICER),
            );
            let rid = fresh_id(&mut sheet_used);
            sheet_rels.push(Rel {
                id: rid.clone(),
                ty: crate::slicers_xml::REL_SLICER.into(),
                target: relative(dir_of(&part), &sp),
                external: false,
            });
            new_ext.push(crate::slicers_xml::sheet_ext(&rid, &rp));
        }
        if let Some(xml) = crate::slicers_xml::timeline_part(md, id) {
            let sp = fresh_part(&out, src, "xl/timelines/timeline#.xml");
            out.put(
                &sp,
                format!("{}{xml}", rawxml::DECL).into_bytes(),
                Some(crate::slicers_xml::CT_TL),
            );
            let rid = fresh_id(&mut sheet_used);
            sheet_rels.push(Rel {
                id: rid.clone(),
                ty: crate::slicers_xml::REL_TL.into(),
                target: relative(dir_of(&part), &sp),
                external: false,
            });
            new_ext.push(crate::slicers_xml::timeline_ext(&rid, &rp));
        }
        let old_ext = split.kid("extLst").map(|k| k.raw.clone());
        split.put(
            "extLst",
            crate::sparks::merge_uris(
                old_ext.as_deref(),
                &[
                    crate::sparks::URI,
                    crate::slicers_xml::URI_LIST,
                    crate::slicers_xml::URI_TL_SHEET,
                ],
                new_ext,
            ),
            SHEET_ORDER,
        );
        if let Some((_, list)) = opts.controls.iter().find(|(s, _)| *s == id) {
            let env = crate::ctrlprops::Env {
                src,
                source_part: source.map(|s| s.part.as_str()),
                part: &part,
                rp: &rp,
            };
            let taken = |p: &str| out.parts.contains_key(p) || src.part(p).is_some();
            let new = crate::ctrlprops::write_sheet(
                &env,
                list,
                &mut split,
                &mut sheet_rels,
                &mut sheet_used,
                &taken,
                SHEET_ORDER,
            )?;
            for (name, bytes, ty) in new {
                out.put(&name, bytes, Some(ty));
            }
        }

        write_notes(
            md,
            id,
            source.map(|s| s.part.as_str()),
            &part,
            &rp,
            (src, &mut out),
            (&mut split, &mut sheet_rels, &mut sheet_used),
            sheet_pos,
        );

        let (data, dim) = if plain_macro {
            (String::from("<sheetData/>"), String::from("A1"))
        } else {
            let (data, rows, dim) = sheet_data(
                md,
                calc,
                id,
                &cells,
                &mut styles,
                &mut strings,
                dyn_cm,
                &mut rich,
                bin,
            );
            if bin {
                cells_out.push((part.clone(), rows));
            }
            (data, dim)
        };
        split.put("sheetData", Some(data), SHEET_ORDER);
        split.put(
            "dimension",
            Some(format!("<dimension ref=\"{dim}\"/>")),
            SHEET_ORDER,
        );
        if pkg.is_some_and(|p| p.structurally_edited(id)) {
            let stale: Vec<&str> = split
                .kids
                .iter()
                .map(|k| k.name.as_str())
                .filter(|n| POSITIONAL.contains(n))
                .collect();
            if !stale.is_empty() {
                out.warnings.push(format!(
                    "{}: kept as it was in the source file, references not adjusted after the structural edit: {}",
                    sheet.name,
                    stale.join(", ")
                ));
            }
        }
        write_sheet_state(md, id, &mut split, src, opts)?;
        apply_drawing(
            md,
            calc,
            id,
            pkg,
            src,
            &mut out,
            SheetBits {
                part: &part,
                prefix: &rp,
                rels: &mut sheet_rels,
                used: &mut sheet_used,
                split: &mut split,
            },
        );
        if !md.date_compat() {
            strict_note_shapes(
                &mut out,
                src,
                &part,
                &rp,
                (&mut split, &mut sheet_rels, &mut sheet_used),
            );
        }
        let ct = match macro_kind {
            1 => "application/vnd.ms-excel.macrosheet+xml".to_string(),
            2 => "application/vnd.ms-excel.intlmacrosheet+xml".to_string(),
            _ => format!("{CT}worksheet+xml"),
        };
        out.put(&part, split.write(), Some(&ct));
        sheet_parts.push(part.clone());
        if !sheet_rels.is_empty() {
            out.put(&rels_name(&part), write_rels(&sheet_rels), None);
        }
    }

    let mut slicer_rids: Vec<(usize, String)> = Vec::new();
    {
        let ids = crate::slicers_xml::Ids {
            tables: &table_id_of,
            sheets: &sheet_id_of,
        };
        for (i, _) in crate::slicers_xml::live(md) {
            let xml = crate::slicers_xml::cache_part(md, i, &ids);
            let tl = md.doc().slicer_caches()[i].timeline.is_some();
            let cp = if tl {
                fresh_part(&out, src, "xl/timelineCaches/timelineCache#.xml")
            } else {
                fresh_part(&out, src, "xl/slicerCaches/slicerCache#.xml")
            };
            out.put(
                &cp,
                format!("{}{xml}", rawxml::DECL).into_bytes(),
                Some(if tl {
                    crate::slicers_xml::CT_TL_CACHE
                } else {
                    crate::slicers_xml::CT_CACHE
                }),
            );
            let rid = fresh_id(&mut used_ids);
            book_rels.push(Rel {
                id: rid.clone(),
                ty: if tl {
                    crate::slicers_xml::REL_TL_CACHE
                } else {
                    crate::slicers_xml::REL_CACHE
                }
                .into(),
                target: relative("xl", &cp),
                external: false,
            });
            slicer_rids.push((i, rid));
        }
    }

    let sst_part = src_part("sharedStrings").unwrap_or("xl/sharedStrings.xml".into());
    if !strings.items.is_empty() {
        let mut s = String::from(rawxml::DECL);
        s.push_str(&format!(
            "<sst xmlns=\"{NS_MAIN}\" count=\"{}\" uniqueCount=\"{}\">",
            strings.items.len(),
            strings.items.len()
        ));
        s.push_str(&strings.items.concat());
        s.push_str("</sst>");
        out.put(
            &sst_part,
            s.into_bytes(),
            Some(&format!("{CT}sharedStrings+xml")),
        );
        book_rels.push(owned_rel(
            &src_book_rels,
            &mut used_ids,
            "sharedStrings",
            &sst_part,
        ));
    }
    let others = src_refers(src, "dxfId") || out.parts.values().any(|x| refers_bytes(x, "dxfId"));
    if !others {
        let mut used = BTreeSet::new();
        for x in sheet_parts
            .iter()
            .filter_map(|p| out.parts.get(p))
            .filter(|x| has_text(x, "cfRule"))
        {
            renumber(x, &["cfRule"], "dxfId", |old| {
                used.insert(old);
                old
            });
        }
        let map = styles.order_dxfs(&used);
        for p in &sheet_parts {
            if let Some(x) = out.parts.get_mut(p).filter(|x| has_text(x, "cfRule")) {
                *x = renumber_par(x, &["cfRule"], "dxfId", |old| {
                    map.get(old).copied().unwrap_or(old)
                });
            }
        }
    }
    let phonetic = strings.items.iter().any(|s| s.contains("phoneticPr"));

    let notes = out.parts.keys().any(|p| p.contains("comments"));
    let map = styles.compact(phonetic || notes || src_refers(src, "phoneticPr"));
    if map.iter().enumerate().any(|(i, &n)| i != n as usize) {
        for p in &sheet_parts {
            if let Some(x) = out.parts.get_mut(p) {
                let new = |old: usize| map.get(old).map_or(old, |&n| n as usize);
                let cells = renumber_par(x, &["c", "row"], "s", new);
                *x = renumber_par(&cells, &["col"], "style", new);
            }
        }

        let new = |old: u32| map.get(old as usize).map_or(old, |&n| n);
        for row in cells_out.iter_mut().flat_map(|(_, rows)| rows.iter_mut()) {
            if row.plain_s {
                if let Some(s) = row.s.filter(|s| *s >= 0.0 && s.fract() == 0.0) {
                    row.s = Some(f64::from(new(s as u32)));
                }
            }
            for c in row.cells.iter_mut().filter(|c| c.xf != 0) {
                c.xf = new(c.xf);
            }
        }
    }
    let styles_part = src_part("styles").unwrap_or("xl/styles.xml".into());
    out.put(
        &styles_part,
        styles.write(),
        Some(&format!("{CT}styles+xml")),
    );
    book_rels.push(owned_rel(
        &src_book_rels,
        &mut used_ids,
        "styles",
        &styles_part,
    ));
    if rich.dynamic || !rich.is_empty() {
        let p = src_part("sheetMetadata").unwrap_or("xl/metadata.xml".into());
        out.put(
            &p,
            rich.metadata_xml().into_bytes(),
            Some(&format!("{CT}sheetMetadata+xml")),
        );
        book_rels.push(owned_rel(
            &src_book_rels,
            &mut used_ids,
            "sheetMetadata",
            &p,
        ));
    }

    if !rich.is_empty() {
        for (kind, def, text, ct) in [
            (
                "rdRichValue",
                "xl/richData/rdrichvalue.xml",
                rich.values_xml(),
                "application/vnd.ms-excel.rdrichvalue+xml",
            ),
            (
                "rdRichValueStructure",
                "xl/richData/rdrichvaluestructure.xml",
                rich.structure_xml(),
                "application/vnd.ms-excel.rdrichvaluestructure+xml",
            ),
            (
                "rdRichValueTypes",
                "xl/richData/rdRichValueTypes.xml",
                RichErrors::types_xml().to_string(),
                "application/vnd.ms-excel.rdrichvaluetypes+xml",
            ),
        ] {
            let p = src_part(kind).unwrap_or(def.into());
            if kind == "rdRichValueTypes" && src_part(kind).is_some() {
                continue;
            }
            out.put(&p, text.into_bytes(), Some(ct));

            book_rels.retain(|r| r.kind() != kind);
            book_rels.push(Rel {
                id: src_book_rels
                    .iter()
                    .find(|r| r.kind() == kind && !r.external)
                    .map(|r| r.id.clone())
                    .unwrap_or_else(|| fresh_id(&mut used_ids)),
                ty: format!("http://schemas.microsoft.com/office/2017/06/relationships/{kind}"),
                target: relative("xl", &p),
                external: false,
            });
        }
    }

    let mut book = rawxml::split(src.part(book_part).unwrap_or(NEW_BOOK.as_bytes()))?;
    let rp = match r_prefix(&book.root) {
        Some(p) if !p.is_empty() => p,
        _ => {
            book.root.set("xmlns:r", Some(NS_REL));
            "r".to_string()
        }
    };
    let sheets_xml = format!(
        "<sheets>{}</sheets>",
        sheet_entries
            .iter()
            .map(|s| s.replacen(" r:id=", &format!(" {rp}:id="), 1))
            .collect::<String>()
    );
    book.put("sheets", Some(sheets_xml), BOOK_ORDER);
    if let Some(prot) = &opts.protection {
        book.put("workbookProtection", prot.book.clone(), BOOK_ORDER);
    }
    let sharing = book.kids.iter().find(|k| k.name == "fileSharing");
    if opts.read_only_recommended {
        if !sharing.is_some_and(|k| k.raw.contains("readOnlyRecommended")) {
            book.put(
                "fileSharing",
                Some("<fileSharing readOnlyRecommended=\"1\"/>".to_string()),
                BOOK_ORDER,
            );
        }
    } else if sharing.is_some_and(|k| k.raw.contains("readOnlyRecommended")) {
        book.put("fileSharing", None, BOOK_ORDER);
    }
    let ext_links = md.ext_file_links();
    let ext_xml = if ext_links.is_empty() {
        None
    } else {
        let mut refs = String::from("<externalReferences>");
        for (n, (li, link)) in ext_links.iter().enumerate() {
            let part = format!("xl/externalLinks/externalLink{}.xml", n + 1);
            let lp = crate::ext_out::link_part(
                link,
                calc.ext_data_read(*li),
                calc.ext_link_table(*li),
                &opts.dir,
            );
            out.put(&part, lp.xml, Some(&format!("{CT}externalLink+xml")));
            out.put(&rels_name(&part), lp.rels, None);
            let id = fresh_id(&mut used_ids);
            book_rels.push(Rel {
                id: id.clone(),
                ty: format!("{REL}externalLink"),
                target: relative("xl", &part),
                external: false,
            });
            refs.push_str(&format!("<externalReference {rp}:id=\"{id}\"/>"));
        }
        refs.push_str("</externalReferences>");
        Some(refs)
    };
    book.put("externalReferences", ext_xml, BOOK_ORDER);
    let pc = (!pivot_caches_xml.is_empty()).then(|| {
        format!(
            "<pivotCaches>{}</pivotCaches>",
            pivot_caches_xml.replace("r:id=", &format!("{rp}:id="))
        )
    });
    book.put("pivotCaches", pc, BOOK_ORDER);
    let pr = workbook_pr(
        md,
        book.kid("workbookPr").map(|k| k.raw.as_str()),
        opts.vba.as_ref().map(|v| v.workbook_code_name.as_str()),
    )?;
    book.put("workbookPr", Some(pr), BOOK_ORDER);
    book.root
        .set("conformance", (!md.date_compat()).then_some("strict"));
    if let Some(bv) = book.kid("bookViews").map(|k| k.raw.clone()) {
        book.put("bookViews", Some(book_views(md, src, &bv)?), BOOK_ORDER);
    }
    let names = defined_names(
        md,
        src,
        book.kid("definedNames").map(|k| k.raw.as_str()),
        kind == FileKind::Xlsm,
    )?;
    let names = crate::slicers_xml::names(md, names);
    book.put("definedNames", names, BOOK_ORDER);
    let (e14, e15, e_tl) = crate::slicers_xml::book_exts(md, &slicer_rids, &rp);

    let source_book = crate::xml::parse(src.part(book_part).unwrap_or(NEW_BOOK.as_bytes()))?;
    let version = crate::calcprops::file_version(
        &source_book,
        book.kid("fileVersion").map(|k| k.raw.as_str()),
    )?;
    book.put("fileVersion", Some(version), BOOK_ORDER);
    let pending = calc.load_pending;
    let features = (pending.is_none() && crate::calcprops::needs_calc(&source_book))
        .then(|| crate::calcprops::features_ext(&source_book));
    let ask_full = match book.kids.iter().find(|k| k.name == "definedNames") {
        Some(k) if opts.compat => crate::calcprops::compat_full_calc(&k.raw)?,
        _ => false,
    };
    let old_book_ext = book.kid("extLst").map(|k| k.raw.clone());
    let mut replaced = vec![
        crate::slicers_xml::URI_BOOK14,
        crate::slicers_xml::URI_BOOK15,
        crate::slicers_xml::URI_TL_BOOK,
    ];
    if features.is_some() || pending == Some(0) {
        replaced.push(crate::calcprops::URI_FEATURES);
    }
    book.put(
        "extLst",
        crate::sparks::merge_uris(
            old_book_ext.as_deref(),
            &replaced,
            e14.into_iter()
                .chain(e15)
                .chain(e_tl)
                .chain(features)
                .collect(),
        ),
        BOOK_ORDER,
    );
    let calc = calc_pr(
        md,
        calc,
        book.kid("calcPr").map(|k| k.raw.as_str()),
        ask_full,
    )?;
    book.put("calcPr", Some(calc), BOOK_ORDER);
    let main = match kind {
        FileKind::Xlsx => format!("{CT}sheet.main+xml"),
        FileKind::Xlsm => "application/vnd.ms-excel.sheet.macroEnabled.main+xml".to_string(),
        FileKind::Xltx => format!("{CT}template.main+xml"),
    };
    out.put(book_part, book.write(), Some(&main));
    out.put(&rels_name(book_part), write_rels(&book_rels), None);

    let mut root_rels = src.rels("");
    if root_rels.is_empty() {
        root_rels = parse_rels(src.part("_rels/.rels").unwrap_or_default()).unwrap_or_default();
    }
    if !root_rels.iter().any(|r| r.kind() == "officeDocument") {
        root_rels.push(Rel {
            id: "rId1".into(),
            ty: format!("{REL}officeDocument"),
            target: book_part.into(),
            external: false,
        });
    }
    if new_book {
        root_rels.push(Rel {
            id: "rId2".into(),
            ty: format!("{REL_PKG}metadata/core-properties"),
            target: "docProps/core.xml".into(),
            external: false,
        });
        root_rels.push(Rel {
            id: "rId3".into(),
            ty: format!("{REL}extended-properties"),
            target: "docProps/app.xml".into(),
            external: false,
        });
        out.put(
            "docProps/core.xml",
            core_xml(opts.created.as_deref()),
            Some("application/vnd.openxmlformats-package.core-properties+xml"),
        );
    }
    out.put("_rels/.rels", write_rels(&root_rels), None);
    if let Some(values) = &opts.properties {
        let core = "docProps/core.xml";
        let had = out
            .parts
            .get(core)
            .map(|b| b.to_vec())
            .or_else(|| src.part(core).map(<[u8]>::to_vec));
        if let Some(had) = had {
            if let Some(new) = ui::core_xml(&had, values)? {
                out.put(
                    core,
                    new,
                    Some("application/vnd.openxmlformats-package.core-properties+xml"),
                );
            }
        }
    }
    if new_book || src.part("docProps/app.xml").is_some() {
        out.put(
            "docProps/app.xml",
            app_xml(md, src.part("docProps/app.xml"))?,
            Some("application/vnd.openxmlformats-officedocument.extended-properties+xml"),
        );
    }

    for name in src.part_names() {
        if owned.contains(&name.to_lowercase()) || out.parts.contains_key(name) {
            continue;
        }
        if let Some(b) = src.part(name) {
            out.parts.insert(name.to_string(), b.to_vec());
            out.copied.insert(name.to_string());
        }
    }
    collect_garbage(&mut out);

    if !md.date_compat() {
        let names: Vec<String> = out.parts.keys().cloned().collect();
        for n in names {
            let ty = out
                .types
                .get(&n)
                .map(String::as_str)
                .or_else(|| src.content_type(&n));
            let b = crate::strict::to_strict(&n, ty, &out.parts[&n]);
            out.parts.insert(n, b);
        }
    }

    let ct = content_types(&out, src);
    out.parts.remove("[Content_Types].xml");
    let order = part_order(&out, src);
    let mut parts: Parts = vec![("[Content_Types].xml".to_string(), ct)];
    for name in order {
        let bytes = match out.parts.remove(&name) {
            Some(b) => b,

            None => parts
                .iter()
                .find(|(n, _)| *n == name)
                .map(|(_, b)| b.clone())
                .unwrap_or_default(),
        };
        parts.push((name, bytes));
    }
    Ok((parts, out.warnings, cells_out))
}

struct SheetBits<'a> {
    part: &'a str,
    prefix: &'a str,
    rels: &'a mut Vec<Rel>,
    used: &'a mut BTreeSet<String>,
    split: &'a mut rawxml::Split,
}

fn apply_drawing(
    md: &Model,
    calc: &SaveData,
    id: SheetId,
    pkg: Option<&Package>,
    src: &Package,
    out: &mut Out,
    bits: SheetBits<'_>,
) {
    let SheetBits {
        part,
        prefix: rp,
        rels: sheet_rels,
        used: sheet_used,
        split,
    } = bits;
    let mut taken: Vec<String> = Vec::new();
    let mut rel_n = 100u32;
    let mut warns: Vec<String> = Vec::new();
    let planned = {
        let outr = &*out;
        let mut np = |pat: &str| {
            let mut i = 1;
            loop {
                let p = pat.replace('#', &i.to_string());
                if !outr.parts.contains_key(&p) && src.part(&p).is_none() && !taken.contains(&p) {
                    taken.push(p.clone());
                    return p;
                }
                i += 1;
            }
        };
        let mut nr = || {
            rel_n += 1;
            format!("rId{rel_n}")
        };
        let mut ns = || fresh_id(sheet_used);
        let mut namer = crate::drawings_out::Namer {
            part: &mut np,
            rel: &mut nr,
            sheet_rel: &mut ns,
        };
        crate::drawings_out::plan(md, calc, id, pkg, part, &mut namer, &mut warns)
    };
    out.warnings.append(&mut warns);
    match planned {
        None => {}
        Some(None) => {
            sheet_rels.retain(|r| r.kind() != "drawing");
            split.put("drawing", None, SHEET_ORDER);
        }
        Some(Some(b)) => {
            out.put(
                &b.part,
                b.xml.into_bytes(),
                Some(crate::drawings::CT_DRAWING),
            );
            out.put(&rels_name(&b.part), write_rels(&b.rels), None);
            for (cp, cx) in b.charts {
                out.put(&cp, cx.into_bytes(), Some(crate::drawings::CT_CHART));
            }
            for (arith, bytes) in b.media {
                let ct = match arith.rsplit_once('.').map_or("", |(_, e)| e) {
                    "png" => "image/png",
                    "jpg" | "jpeg" => "image/jpeg",
                    "gif" => "image/gif",
                    "bmp" => "image/bmp",
                    "tif" | "tiff" => "image/tiff",
                    "emf" => "image/x-emf",
                    "wmf" => "image/x-wmf",
                    _ => "application/octet-stream",
                };
                out.put(&arith, bytes, Some(ct));
            }
            if b.new {
                sheet_rels.push(Rel {
                    id: b.rel_id.clone(),
                    ty: format!("{REL}drawing"),
                    target: relative(dir_of(part), &b.part),
                    external: false,
                });
                split.put(
                    "drawing",
                    Some(format!("<drawing {rp}:id=\"{}\"/>", escape_attr(&b.rel_id))),
                    SHEET_ORDER,
                );
            }
        }
    }
}
fn owned_rel(src: &[Rel], used: &mut BTreeSet<String>, kind: &str, part: &str) -> Rel {
    let id = src
        .iter()
        .find(|r| r.kind() == kind && !r.external)
        .map(|r| r.id.clone())
        .unwrap_or_else(|| fresh_id(used));
    Rel {
        id,
        ty: format!("{REL}{kind}"),
        target: relative("xl", part),
        external: false,
    }
}

fn collect_garbage(out: &mut Out) {
    let mut reached: BTreeSet<String> = BTreeSet::new();
    let mut queue = vec![String::new()];
    while let Some(p) = queue.pop() {
        let rn = rels_name(&p);
        let rn = if p.is_empty() {
            "_rels/.rels".into()
        } else {
            rn
        };
        let Some(b) = out.parts.get(&rn) else {
            continue;
        };
        reached.insert(rn.clone());
        for r in parse_rels(b).unwrap_or_default() {
            if r.external {
                continue;
            }
            let t = resolve(dir_of(&p), &r.target);
            let t = out
                .parts
                .keys()
                .find(|k| k.eq_ignore_ascii_case(&t))
                .cloned()
                .unwrap_or(t);
            if reached.insert(t.clone()) {
                queue.push(t);
            }
        }
    }
    let drop: Vec<String> = out
        .copied
        .iter()
        .filter(|p| !reached.contains(*p))
        .cloned()
        .collect();
    for p in drop {
        out.parts.remove(&p);
        out.copied.remove(&p);
    }
}

fn content_types(out: &Out, src: &Package) -> Vec<u8> {
    let mut defaults: BTreeMap<String, String> = src.defaults().clone();
    defaults
        .entry("rels".into())
        .or_insert_with(|| "application/vnd.openxmlformats-package.relationships+xml".into());
    defaults
        .entry("xml".into())
        .or_insert_with(|| "application/xml".into());
    let mut overrides: Vec<(String, String)> = Vec::new();
    for name in out.parts.keys() {
        let ty = match out.types.get(name) {
            Some(t) => Some(t.clone()),
            None => src.content_type(name).map(str::to_string),
        };
        let ext = name
            .rsplit_once('.')
            .map(|(_, e)| e.to_lowercase())
            .unwrap_or_default();
        match (ty, defaults.get(&ext)) {
            (Some(t), Some(d)) if t == *d => {}
            (Some(t), _) => overrides.push((name.clone(), t)),
            (None, _) => {}
        }
    }
    let mut s = String::from(rawxml::DECL);
    s.push_str("<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">");
    for (e, t) in &defaults {
        s.push_str(&format!(
            "<Default Extension=\"{}\" ContentType=\"{}\"/>",
            escape_attr(e),
            escape_attr(t)
        ));
    }
    for (p, t) in &overrides {
        s.push_str(&format!(
            "<Override PartName=\"/{}\" ContentType=\"{}\"/>",
            escape_attr(p),
            escape_attr(t)
        ));
    }
    s.push_str("</Types>");
    s.into_bytes()
}

fn part_order(out: &Out, src: &Package) -> Vec<String> {
    let mut order: Vec<String> = Vec::new();
    if out.parts.contains_key("_rels/.rels") {
        order.push("_rels/.rels".into());
    }
    for n in src.part_names() {
        if out.parts.contains_key(n) && !order.iter().any(|o| o == n) {
            order.push(n.to_string());
        }
    }
    for n in out.parts.keys() {
        if !order.contains(n) {
            order.push(n.clone());
        }
    }
    order
}

fn strict_date(
    md: &Model,
    addr: CellAddr,
    x: f64,
    kinds: &mut HashMap<Arc<str>, Option<StrictDate>>,
) -> Option<String> {
    if md.date_compat() {
        return None;
    }
    let code = &md.cell_style(addr).number_format;
    let kind = *kinds.entry(code.clone()).or_insert_with(|| {
        NumberFormat::parse_stored(code)
            .ok()
            .and_then(|f| f.strict_date())
    });
    let d1904 = matches!(
        md.settings().date_system,
        xlcalc_core::datetime::DateSystem::D1904
    );
    crate::strict::iso_cell(x, kind?, d1904)
}

enum PreKind {
    Done,

    Val(crate::xlsb_write::V),

    Str(Arc<str>),

    Defer(bool),
}

struct Pre<'a> {
    cr: u32,
    cc: u32,
    cs: &'a xlcalc_core::style::Style,
    ap: bool,
    hint: Option<u32>,

    drop_blank: bool,

    head: (u32, u32),
    tail: (u32, u32),
    kind: PreKind,
}

struct Chunk<'a> {
    buf: String,
    pre: Vec<Pre<'a>>,

    sid: Vec<u32>,
    texts: usize,
}

enum Tail {
    Done,
    Str(Arc<str>),
    Defer,
}

#[allow(clippy::too_many_arguments)]
fn cell_tail(
    md: &Model,
    calc: &SaveData,
    addr: CellAddr,
    value: &Value,
    is_const: bool,
    f: Option<&String>,
    in_cm: bool,
    dyn_cm: u32,
    date_kinds: &mut HashMap<Arc<str>, Option<StrictDate>>,
    mut tables: Option<(&mut StyleWriter, &mut Strings, &mut RichErrors)>,
    body: &mut String,
) -> Tail {
    let mut vm = None;
    let mut shared: Option<Arc<str>> = None;
    let (t, v) = match value {
        Value::Number(n) => match strict_date(md, addr, *n, date_kinds) {
            Some(iso) => (Some("d"), Some(iso)),
            None => (None, Some(number_text(*n))),
        },
        Value::Text(x) if is_const => {
            let pieces = calc.rich_segments(addr);
            let phonetic = calc.rich_phonetic(addr);
            match tables.as_mut() {
                None if pieces.is_none() && phonetic.is_none() => {
                    shared = Some(x.clone());
                    (Some("s"), None)
                }
                None => return Tail::Defer,
                Some((styles, strings, _)) => {
                    let phonetic = phonetic.map_or_else(String::new, |p| {
                        let font_id = styles.font_id(&p.font, p.font_id);
                        let ph = crate::rst::PhRef {
                            runs: p.runs.clone(),
                            font_id,
                            kind: p.kind,
                            align: p.align,
                        };
                        ph.xml()
                    });
                    let i = if pieces.is_none() && phonetic.is_empty() {
                        strings.get(x)
                    } else {
                        strings.get_rich(x, pieces.map(Vec::as_slice), &phonetic)
                    };
                    (Some("s"), Some(i.to_string()))
                }
            }
        }
        Value::Text(x) => (Some("str"), Some(escape_text(&xstring(x)))),
        Value::Bool(b) => (Some("b"), Some(if *b { "1" } else { "0" }.to_string())),
        Value::Error(e) => match tables.as_mut() {
            None => return Tail::Defer,
            Some((_, _, rich)) => match rich.vm(*e) {
                Some(n) => {
                    vm = Some(n);
                    (Some("e"), Some("#VALUE!".to_string()))
                }
                None => (Some("e"), Some(e.to_string())),
            },
        },
        Value::Blank => (None, None),
        _ => (Some("e"), Some("#CALC!".to_string())),
    };
    if let Some(t) = t {
        body.push_str(" t=\"");
        body.push_str(t);
        body.push('"');
    }
    if in_cm {
        body.push_str(&format!(" cm=\"{dyn_cm}\""));
    }
    if let Some(n) = vm {
        body.push_str(&format!(" vm=\"{n}\""));
    }
    if f.is_none() && v.is_none() && shared.is_none() {
        body.push_str("/>");
        return Tail::Done;
    }
    body.push('>');
    if let Some(f) = f {
        body.push_str(f);
    }
    if let Some(x) = shared {
        body.push_str("<v>");
        return Tail::Str(x);
    }
    if let Some(v) = v {
        let space = v.starts_with(char::is_whitespace) || v.ends_with(char::is_whitespace);
        let attr = if space { " xml:space=\"preserve\"" } else { "" };
        body.push_str("<v");
        body.push_str(attr);
        body.push('>');
        body.push_str(&v);
        body.push_str("</v>");
    }
    body.push_str("</c>");
    Tail::Done
}

enum BinTail {
    Done(crate::xlsb_write::V),
    Str(Arc<str>),
    Defer,
}

fn error_v(text: &str) -> crate::xlsb_write::V {
    use crate::xlsb_write::V;
    match crate::xlsb_enc::error_byte(text.trim()) {
        Some(b) => V::Err(b),
        None => V::BadErr(text.to_string()),
    }
}

fn bin_tail(
    md: &Model,
    calc: &SaveData,
    addr: CellAddr,
    value: &Value,
    is_const: bool,
    date_kinds: &mut HashMap<Arc<str>, Option<StrictDate>>,
    mut tables: Option<(&mut StyleWriter, &mut Strings, &mut RichErrors)>,
) -> BinTail {
    use crate::xlsb_write::V;
    BinTail::Done(match value {
        Value::Number(n) => match strict_date(md, addr, *n, date_kinds) {
            Some(_) => V::None,

            None if n.is_finite() => V::Num(*n),
            None => number_text(*n).parse::<f64>().map_or(V::None, V::Num),
        },
        Value::Text(x) if is_const => {
            let pieces = calc.rich_segments(addr);
            let phonetic = calc.rich_phonetic(addr);
            match tables.as_mut() {
                None if pieces.is_none() && phonetic.is_none() => {
                    return BinTail::Str(x.clone());
                }
                None => return BinTail::Defer,
                Some((styles, strings, _)) => {
                    let phonetic = phonetic.map_or_else(String::new, |p| {
                        let font_id = styles.font_id(&p.font, p.font_id);
                        let ph = crate::rst::PhRef {
                            runs: p.runs.clone(),
                            font_id,
                            kind: p.kind,
                            align: p.align,
                        };
                        ph.xml()
                    });
                    V::Sst(if pieces.is_none() && phonetic.is_empty() {
                        strings.get(x)
                    } else {
                        strings.get_rich(x, pieces.map(Vec::as_slice), &phonetic)
                    })
                }
            }
        }
        Value::Text(x) => V::Str(crate::ftext::unescape_xstring(&crate::eol(&xstring(x)))),
        Value::Bool(b) => V::Bool(*b),
        Value::Error(e) => match tables.as_mut() {
            None => return BinTail::Defer,
            Some((_, _, rich)) => match rich.vm(*e) {
                Some(_) => error_v("#VALUE!"),
                None => error_v(&e.to_string()),
            },
        },
        Value::Blank => V::None,
        _ => error_v("#CALC!"),
    })
}

enum FEnt {
    Xml(String),
    Bin(crate::xlsb_write::FormOut),
}

impl FEnt {
    fn xml(&self) -> Option<&String> {
        match self {
            FEnt::Xml(x) => Some(x),
            FEnt::Bin(_) => None,
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn sheet_data(
    md: &Model,
    calc: &SaveData,
    id: SheetId,
    src: &SourceCells,
    styles: &mut StyleWriter,
    strings: &mut Strings,
    dyn_cm: u32,
    rich: &mut RichErrors,
    bin: bool,
) -> (String, Vec<crate::xlsb_write::RowOut>, String) {
    use crate::xlsb_write::{CellOut, FormOut, RowOut, V};
    let Some(sheet) = md.sheet(id) else {
        return ("<sheetData/>".into(), Vec::new(), "A1".into());
    };

    let mut cells: Vec<((u32, u32), bool)> = Vec::new();

    let mut formulas: Vec<((u32, u32), FEnt)> = Vec::new();
    let mut cm: BTreeSet<(u32, u32)> = BTreeSet::new();
    let entries: Vec<(u32, u32, bool)> = sheet
        .entries()
        .map(|(r, c, e)| (r, c, matches!(e, xlcalc_model::workbook::Entry::Const(_))))
        .collect();

    let macro_sheet = sheet.kind.is_macro();
    let printed: Vec<Option<(FEnt, Option<Rect>, bool)>> = {
        use rayon::prelude::*;
        entries
            .par_iter()
            .map(|&(r, c, is_const)| {
                if is_const {
                    return None;
                }
                let f = calc.file_formula(CellAddr::new(id, r, c))?;
                if bin {
                    let text = formula_read_back(&f.text);
                    let normal = |t: String| {
                        if t.is_empty() {
                            FormOut::Other
                        } else {
                            FormOut::Normal(t)
                        }
                    };
                    let array = |t: String, b: &Rect| {
                        if t.is_empty() {
                            FormOut::Other
                        } else {
                            FormOut::Array(t, crate::parse_rect(&rect_text(b)))
                        }
                    };
                    return Some(if macro_sheet {
                        (FEnt::Bin(normal(text)), None, false)
                    } else {
                        match f.kind {
                            FileFormulaKind::Plain => (FEnt::Bin(normal(text)), None, false),
                            FileFormulaKind::Dynamic { spill } => {
                                (FEnt::Bin(array(text, &spill)), Some(spill), true)
                            }
                            FileFormulaKind::Array(rect) => {
                                (FEnt::Bin(array(text, &rect)), Some(rect), false)
                            }
                        }
                    });
                }
                let body = formula_xml(&f.text);

                if macro_sheet {
                    return Some((FEnt::Xml(format!("<f ca=\"1\">{body}</f>")), None, false));
                }
                Some(match f.kind {
                    FileFormulaKind::Plain => {
                        let mut xml = String::with_capacity(body.len() + 7);
                        xml.push_str("<f>");
                        xml.push_str(&body);
                        xml.push_str("</f>");
                        (FEnt::Xml(xml), None, false)
                    }
                    FileFormulaKind::Dynamic { spill } => (
                        FEnt::Xml(format!(
                            "<f t=\"array\" ref=\"{}\">{body}</f>",
                            rect_text(&spill)
                        )),
                        Some(spill),
                        true,
                    ),
                    FileFormulaKind::Array(rect) => (
                        FEnt::Xml(format!(
                            "<f t=\"array\" ref=\"{}\">{body}</f>",
                            rect_text(&rect)
                        )),
                        Some(rect),
                        false,
                    ),
                })
            })
            .collect()
    };
    formulas.reserve(printed.len() / 2);
    cells.reserve(entries.len());
    for ((r, c, is_const), printed) in entries.into_iter().zip(printed) {
        cells.push(((r, c), is_const));
        let Some((xml, block, dynamic)) = printed else {
            continue;
        };
        if dynamic {
            cm.insert((r, c));
            rich.dynamic = true;
        }
        formulas.push(((r, c), xml));
        if let Some(b) = block {
            for rr in b.r0..=b.r1 {
                for cc in b.c0..=b.c1 {
                    cells.push(((rr, cc), false));
                }
            }
        }
    }
    for t in md.data_tables().iter().filter(|t| t.sheet == id) {
        let i = t.interior();
        let top = CellAddr::new(id, i.r0, i.c0);
        let args = calc
            .formula_text(top)
            .and_then(|f| {
                f.strip_prefix("=TABLE(")
                    .and_then(|x| x.strip_suffix(')'))
                    .map(str::to_string)
            })
            .unwrap_or_default();
        let (row_in, col_in) = args.split_once(',').unwrap_or((&args, ""));
        let mut tag = Tag::new("f");
        tag.set("t", Some("dataTable"))
            .set("ref", Some(&rect_text(&i)));
        let two = !row_in.is_empty() && !col_in.is_empty();
        let (r1, r2) = match row_in.is_empty() {
            true => (col_in, ""),
            false => (row_in, col_in),
        };
        tag.set("dt2D", Some(if two { "1" } else { "0" }))
            .set("dtr", Some(if row_in.is_empty() { "0" } else { "1" }));

        let inputs = [("del1", "r1", r1), ("del2", "r2", r2)];
        for (del, _, a) in inputs {
            if a == "#REF!" {
                tag.set(del, Some("1"));
            }
        }
        for (_, r, a) in inputs {
            if !a.is_empty() {
                tag.set(r, Some(if a == "#REF!" { "XFD65536" } else { a }));
            }
        }
        formulas.retain(|x| x.0 != (i.r0, i.c0));
        let ent = if bin {
            let mut fl = 0u8;
            if !row_in.is_empty() {
                fl |= 1;
            }
            if two {
                fl |= 2;
            }
            if r1 == "#REF!" {
                fl |= 4;
            }
            if r2 == "#REF!" {
                fl |= 8;
            }
            let at = |a: &str| {
                (!a.is_empty())
                    .then(|| crate::parse_cell(if a == "#REF!" { "XFD65536" } else { a }))
                    .flatten()
            };
            FEnt::Bin(FormOut::DataTable {
                rect: crate::parse_rect(&rect_text(&i)),
                r1: at(r1),
                r2: at(r2).unwrap_or((0, 0)),
                fl,
            })
        } else {
            FEnt::Xml(tag.empty())
        };
        formulas.push(((i.r0, i.c0), ent));
        for rr in i.r0..=i.r1 {
            for cc in i.c0..=i.c1 {
                cells.push(((rr, cc), false));
            }
        }
    }
    formulas.sort_unstable_by_key(|x| x.0);
    let formula_at = |at: (u32, u32)| {
        formulas
            .binary_search_by_key(&at, |x| x.0)
            .ok()
            .map(|i| &formulas[i].1)
    };

    let mut deferred_bin: Vec<V> = Vec::new();
    for (r, c) in md.formatted_cells(id) {
        cells.push(((r, c), false));
    }
    for at in md.row_column_crossings(id) {
        cells.push((at, false));
    }
    let row_formats = md.row_formats(id);
    for &(r, c) in src.style.keys() {
        cells.push(((r, c), false));
    }

    cells.sort_unstable_by_key(|x| x.0);
    cells.dedup_by(|b, a| {
        if a.0 == b.0 {
            a.1 |= b.1;
            true
        } else {
            false
        }
    });
    let mut date_kinds: HashMap<Arc<str>, Option<StrictDate>> = HashMap::new();
    let hidden: BTreeSet<u32> = md.hidden_rows(id).into_iter().collect();

    let mut rows: Vec<u32> = Vec::new();
    for k in &cells {
        if rows.last() != Some(&k.0 .0) {
            rows.push(k.0 .0);
        }
    }
    rows.extend(&hidden);

    let kept: BTreeMap<u32, &Vec<(String, String)>> = md
        .doc()
        .line_origins(id, true)
        .into_iter()
        .filter_map(|(r, o)| src.rows.get(&o).map(|a| (r, a)))
        .collect();
    rows.extend(kept.keys());
    let levels: BTreeMap<u32, u32> = md.doc().outlined_lines(id, true).into_iter().collect();
    let collapsed: BTreeSet<u32> = md.collapsed_lines(id, true).into_iter().collect();
    rows.extend(levels.keys());
    rows.extend(&collapsed);
    let heights: std::collections::BTreeMap<u32, u32> =
        md.row_custom_heights(id).into_iter().collect();
    rows.extend(heights.keys());
    rows.extend(row_formats.keys());
    rows.sort_unstable();
    rows.dedup();

    let default_h8 = md.row_h8(id, 1_048_574);

    type XfKey = (usize, bool, Option<u32>);
    let mut xf_cache: HashMap<XfKey, u32> = HashMap::new();
    let mut xf_memo: Option<(XfKey, u32)> = None;
    let mut bounds: Option<Rect> = None;

    let fitted: HashMap<u32, u32> = {
        use rayon::prelude::*;
        let has_cells = |r: u32| {
            cells
                .binary_search_by_key(&(r, 0), |x| x.0)
                .map_or_else(|i| cells.get(i).is_some_and(|x| x.0 .0 == r), |_| true)
        };
        let need: Vec<u32> = rows
            .iter()
            .copied()
            .filter(|r| !heights.contains_key(r) && !hidden.contains(r) && has_cells(*r))
            .collect();
        need.par_iter().map(|&r| (r, md.row_h8(id, r))).collect()
    };

    let chunks: Vec<Chunk> = {
        use rayon::prelude::*;
        let mut bounds_at = vec![0usize];
        let mut i = 4096;
        while i < cells.len() {
            let r = cells[i].0 .0;
            i += cells[i..].partition_point(|x| x.0 .0 == r);
            bounds_at.push(i.min(cells.len()));
        }
        if *bounds_at.last().unwrap_or(&0) != cells.len() {
            bounds_at.push(cells.len());
        }
        bounds_at
            .windows(2)
            .collect::<Vec<_>>()
            .par_iter()
            .map(|w| {
                let mut kinds: HashMap<Arc<str>, Option<StrictDate>> = HashMap::new();
                let mut ch = Chunk {
                    buf: String::with_capacity((w[1] - w[0]) * 32),
                    pre: Vec::with_capacity(w[1] - w[0]),
                    sid: Vec::new(),
                    texts: 0,
                };

                let mut fi = formulas.partition_point(|x| x.0 < cells[w[0]].0);
                for &((cr, cc), is_const) in &cells[w[0]..w[1]] {
                    let addr = CellAddr::new(id, cr, cc);
                    let cs = md.cell_style(addr);
                    let ap = md.has_apostrophe(addr);
                    let hint = src.style.get(&(cr, cc)).copied();
                    let value = md.value(addr);
                    while formulas.get(fi).is_some_and(|x| x.0 < (cr, cc)) {
                        fi += 1;
                    }
                    let f = formulas.get(fi).filter(|x| x.0 == (cr, cc)).map(|x| &x.1);
                    let drop_blank =
                        f.is_none() && matches!(value, Value::Blank) && !md.line_formatted(addr);
                    if bin {
                        let kind =
                            match bin_tail(md, calc, addr, &value, is_const, &mut kinds, None) {
                                BinTail::Done(v) => PreKind::Val(v),
                                BinTail::Str(x) => PreKind::Str(x),
                                BinTail::Defer => PreKind::Defer(is_const),
                            };
                        ch.pre.push(Pre {
                            cr,
                            cc,
                            cs,
                            ap,
                            hint,
                            drop_blank,
                            head: (0, 0),
                            tail: (0, 0),
                            kind,
                        });
                        continue;
                    }
                    let f = f.and_then(FEnt::xml);
                    let h0 = ch.buf.len();
                    ch.buf.push_str("<c r=\"");
                    xlcalc_core::address::push_col_letters(cc, &mut ch.buf);
                    push_u32(&mut ch.buf, cr + 1);
                    ch.buf.push('"');
                    let t0 = ch.buf.len();
                    let r = cell_tail(
                        md,
                        calc,
                        addr,
                        &value,
                        is_const,
                        f,
                        cm.contains(&(cr, cc)),
                        dyn_cm,
                        &mut kinds,
                        None,
                        &mut ch.buf,
                    );
                    let kind = match r {
                        Tail::Done => PreKind::Done,
                        Tail::Str(x) => PreKind::Str(x),
                        Tail::Defer => PreKind::Defer(is_const),
                    };
                    let (h1, t1) = (t0 as u32, ch.buf.len() as u32);
                    ch.pre.push(Pre {
                        cr,
                        cc,
                        cs,
                        ap,
                        hint,
                        drop_blank,
                        head: (h0 as u32, h1),
                        tail: (t0 as u32, t1),
                        kind,
                    });
                }
                let mut seen: FxHashMap<&str, u32> = FxHashMap::default();
                let sid = ch
                    .pre
                    .iter()
                    .map(|p| match &p.kind {
                        PreKind::Str(x) => {
                            let n = seen.len() as u32;
                            *seen.entry(&**x).or_insert(n)
                        }
                        _ => u32::MAX,
                    })
                    .collect();
                ch.texts = seen.len();
                drop(seen);
                ch.sid = sid;
                ch
            })
            .collect()
    };

    let mut row_xf: FxHashMap<u32, u32> = FxHashMap::default();
    let mut fin: Vec<Vec<(u32, u32)>> = chunks
        .iter()
        .map(|ch| Vec::with_capacity(ch.pre.len()))
        .collect();
    let mut deferred = String::new();
    let mut deferred_at: Vec<(u32, u32)> = Vec::new();
    let mut has_body = vec![false; rows.len()];
    let mut block_spans: FxHashMap<u32, (u32, u32)> = FxHashMap::default();
    {
        let mut it = chunks
            .iter()
            .enumerate()
            .flat_map(|(k, ch)| ch.pre.iter().enumerate().map(move |(j, p)| (k, j, p)))
            .peekable();

        let mut text_k = usize::MAX;
        let mut text_ix: Vec<u32> = Vec::new();
        for (ri, &r) in rows.iter().enumerate() {
            if let Some(style) = row_formats.get(&r) {
                let source = kept.get(&r).map_or(&[][..], |a| a.as_slice());
                let hint = source.iter().find(|(k, _)| k == "s");
                let xf = styles.xf(style, false, hint.and_then(|(_, v)| v.parse().ok()));
                row_xf.insert(r, xf);
            }
            let mut span: Option<(u32, u32)> = None;
            while let Some(&(k, j, p)) = it.peek() {
                if p.cr != r {
                    break;
                }
                it.next();
                let (cr, cc) = (p.cr, p.cc);

                let key = (std::ptr::from_ref(p.cs) as usize, p.ap, p.hint);
                let xf = match xf_memo {
                    Some((k, xf)) if k == key => xf,
                    _ => *xf_cache
                        .entry(key)
                        .or_insert_with(|| styles.xf(p.cs, p.ap, p.hint)),
                };
                xf_memo = Some((key, xf));

                if p.drop_blank && xf == 0 {
                    fin[k].push((u32::MAX, 0));
                    continue;
                }
                let b = Rect::new(cr, cc, cr, cc);
                bounds = Some(bounds.map_or(b, |x| x.union_bounds(&b)));
                span = Some(span.map_or((cc, cc), |(lo, hi)| (lo.min(cc), hi.max(cc))));
                let aux = match &p.kind {
                    PreKind::Done | PreKind::Val(_) => 0,
                    PreKind::Str(x) => {
                        if text_k != k {
                            text_k = k;
                            text_ix.clear();
                            text_ix.resize(chunks[k].texts, u32::MAX);
                        }
                        let t = &mut text_ix[chunks[k].sid[j] as usize];
                        if *t == u32::MAX {
                            *t = strings.get(x);
                        }
                        *t
                    }
                    PreKind::Defer(is_const) if bin => {
                        let addr = CellAddr::new(id, cr, cc);
                        let value = md.value(addr);
                        let t = bin_tail(
                            md,
                            calc,
                            addr,
                            &value,
                            *is_const,
                            &mut date_kinds,
                            Some((styles, strings, rich)),
                        );
                        debug_assert!(matches!(t, BinTail::Done(_)));

                        let v = match t {
                            BinTail::Done(v) => v,
                            BinTail::Str(_) | BinTail::Defer => V::None,
                        };
                        deferred_bin.push(v);
                        deferred_bin.len() as u32 - 1
                    }
                    PreKind::Defer(is_const) => {
                        let addr = CellAddr::new(id, cr, cc);
                        let value = md.value(addr);
                        let f = formula_at((cr, cc)).and_then(FEnt::xml);
                        let d0 = deferred.len() as u32;
                        let t = cell_tail(
                            md,
                            calc,
                            addr,
                            &value,
                            *is_const,
                            f,
                            cm.contains(&(cr, cc)),
                            dyn_cm,
                            &mut date_kinds,
                            Some((styles, strings, rich)),
                            &mut deferred,
                        );
                        debug_assert!(matches!(t, Tail::Done));
                        deferred_at.push((d0, deferred.len() as u32));
                        deferred_at.len() as u32 - 1
                    }
                };
                fin[k].push((xf, aux));
            }
            if let Some((lo, hi)) = span {
                has_body[ri] = true;
                let e = block_spans.entry(r / 16).or_insert((lo, hi));
                *e = (e.0.min(lo), e.1.max(hi));
            }
        }
    }

    let seg_start: Vec<usize> = (0..chunks.len().max(1))
        .map(|k| match (k, chunks.get(k).and_then(|ch| ch.pre.first())) {
            (0, _) | (_, None) => 0,
            (_, Some(p)) => rows.partition_point(|&x| x < p.cr),
        })
        .collect();
    let pieces: Vec<(String, Vec<RowOut>)> = {
        use rayon::prelude::*;
        (0..seg_start.len())
            .into_par_iter()
            .map(|k| {
                let end = seg_start.get(k + 1).copied().unwrap_or(rows.len());
                let ch = chunks.get(k);
                let fk = fin.get(k);
                let mut ci = 0usize;
                let mut out =
                    String::with_capacity(ch.map_or(0, |c| c.buf.len() + c.buf.len() / 4));
                let mut rows_out: Vec<RowOut> = Vec::new();
                for ri in seg_start[k]..end {
                    let r = rows[ri];
                    let mut tag = Tag::new("row");
                    tag.set("r", Some(&(r + 1).to_string()));
                    let source = kept.get(&r).map_or(&[][..], |a| a.as_slice());
                    if let Some(xf) = row_xf.get(&r) {
                        if *xf != 0 {
                            tag.set("s", Some(&xf.to_string()));
                        }
                        tag.set("customFormat", Some("1"));
                    }
                    for (k, v) in source {
                        if k != "s" && k != "customFormat" {
                            tag.attrs.push((k.clone(), v.clone()));
                        }
                    }
                    if let Some(h8) = heights.get(&r) {
                        tag.set("ht", Some(&(f64::from(*h8) / 8.0).to_string()));
                        tag.set("customHeight", Some("1"));
                    } else if let Some(&h8) = fitted.get(&r) {
                        if h8 != default_h8 {
                            tag.set("ht", Some(&(f64::from(h8) / 8.0).to_string()));
                        }
                    }
                    if hidden.contains(&r) {
                        tag.set("hidden", Some("1"));
                    }
                    let mut outline = Vec::new();
                    if let Some(l) = levels.get(&r) {
                        outline.push(("outlineLevel".to_string(), (l - 1).to_string()));
                    }
                    if collapsed.contains(&r) {
                        outline.push(("collapsed".to_string(), "1".to_string()));
                    }

                    let at = tag
                        .attrs
                        .iter()
                        .position(|(k, _)| {
                            matches!(k.as_str(), "thickTop" | "thickBot" | "ph") || k.contains(':')
                        })
                        .unwrap_or(tag.attrs.len());
                    tag.attrs.splice(at..at, outline);

                    let first = ci;
                    if let Some(ch) = ch {
                        while ch.pre.get(ci).is_some_and(|p| p.cr == r) {
                            ci += 1;
                        }
                    }
                    if !has_body[ri] && tag.attrs.len() == 1 {
                        continue;
                    }

                    if let Some((lo, hi)) = block_spans.get(&(r / 16)) {
                        tag.attrs
                            .insert(1, ("spans".to_string(), format!("{}:{}", lo + 1, hi + 1)));
                    }
                    if bin {
                        let mut row = RowOut::from_attrs(r, &tag.attrs);
                        if let (Some(ch), Some(fk), true) = (ch, fk, has_body[ri]) {
                            for (p, &(xf, aux)) in ch.pre[first..ci].iter().zip(&fk[first..ci]) {
                                if xf == u32::MAX {
                                    continue;
                                }
                                let val = match &p.kind {
                                    PreKind::Val(v) => v.clone(),
                                    PreKind::Str(_) => V::Sst(aux),
                                    PreKind::Defer(_) => deferred_bin[aux as usize].clone(),
                                    PreKind::Done => V::None,
                                };
                                let f = match formula_at((p.cr, p.cc)) {
                                    Some(FEnt::Bin(f)) => f.clone(),
                                    Some(FEnt::Xml(_)) | None => FormOut::None,
                                };
                                row.cells.push(CellOut {
                                    col: p.cc,
                                    xf,
                                    val,
                                    cm: cm.contains(&(p.cr, p.cc)).then_some(dyn_cm),
                                    f,
                                });
                            }
                        }
                        rows_out.push(row);
                        continue;
                    }
                    if !has_body[ri] {
                        out.push_str(&tag.empty());
                        continue;
                    }
                    out.push_str(&tag.open());
                    if let (Some(ch), Some(fk)) = (ch, fk) {
                        for (p, &(xf, aux)) in ch.pre[first..ci].iter().zip(&fk[first..ci]) {
                            if xf == u32::MAX {
                                continue;
                            }
                            out.push_str(&ch.buf[p.head.0 as usize..p.head.1 as usize]);
                            if xf != 0 {
                                out.push_str(" s=\"");
                                push_u32(&mut out, xf);
                                out.push('"');
                            }
                            match &p.kind {
                                PreKind::Done | PreKind::Val(_) => {
                                    out.push_str(&ch.buf[p.tail.0 as usize..p.tail.1 as usize])
                                }
                                PreKind::Str(_) => {
                                    out.push_str(&ch.buf[p.tail.0 as usize..p.tail.1 as usize]);
                                    push_u32(&mut out, aux);
                                    out.push_str("</v></c>");
                                }
                                PreKind::Defer(_) => {
                                    let (d0, d1) = deferred_at[aux as usize];
                                    out.push_str(&deferred[d0 as usize..d1 as usize]);
                                }
                            }
                        }
                    }
                    out.push_str("</row>");
                }
                (out, rows_out)
            })
            .collect()
    };
    let dim = bounds.map_or("A1".into(), |b| rect_text(&b));
    if bin {
        let rows_out: Vec<RowOut> = pieces.into_iter().flat_map(|p| p.1).collect();
        {
            use rayon::prelude::*;
            rayon::spawn(move || drop((formulas, fin, deferred_bin)));
            chunks.into_par_iter().for_each(drop);
        }
        return ("<sheetData/>".into(), rows_out, dim);
    }
    let mut s = String::with_capacity(pieces.iter().map(|p| p.0.len()).sum::<usize>() + 32);
    s.push_str("<sheetData>");
    for p in &pieces {
        s.push_str(&p.0);
    }
    s.push_str("</sheetData>");

    {
        use rayon::prelude::*;
        rayon::spawn(move || drop((pieces, formulas, fin, deferred)));
        chunks.into_par_iter().for_each(drop);
    }
    (s, Vec::new(), dim)
}

fn table_xml(
    md: &Model,
    calc: &SaveData,
    t: &xlcalc_model::workbook::tables::Table,
    id: u32,
    base: Option<&[u8]>,
    styles: &mut StyleWriter,
) -> Result<Vec<u8>, String> {
    let rect = rect_text(&t.rect);
    let mut split = match base {
        Some(b) => rawxml::split(b)?,
        None => {
            let mut s = rawxml::split(
                format!(
                    "<table xmlns=\"{NS_MAIN}\"><tableStyleInfo name=\"TableStyleMedium2\" showFirstColumn=\"0\" showLastColumn=\"0\" showRowStripes=\"1\" showColumnStripes=\"0\"/></table>"
                )
                .as_bytes(),
            )?;
            s.root.set("id", Some(&id.to_string()));
            s
        }
    };
    let src_cols: Vec<(String, String)> = split
        .kid("tableColumns")
        .and_then(|k| rawxml::split(k.raw.as_bytes()).ok())
        .map(|s| {
            s.kids
                .into_iter()
                .filter_map(|k| {
                    let name = Tag::parse(&k.raw).ok()?.value("name").unwrap_or_default();
                    Some((crate::ftext::unescape_xstring(&name), k.raw))
                })
                .collect()
        })
        .unwrap_or_default();

    let filter = md.table_filter_file(&t.name);
    let had = base
        .map(crate::xml::parse)
        .transpose()?
        .and_then(|n| crate::afilter::read(&n, &styles.dxf_elements()));
    let colour = filter.as_ref().is_some_and(|f| {
        f.columns.iter().any(|c| {
            matches!(
                c.crit,
                Some(xlcalc_model::view::filterfile::FileCrit::Color { .. })
            )
        })
    });
    let same_filter = !colour && had == filter;
    let header = if t.headers { None } else { Some("0") };
    let totals = if t.totals { Some("1") } else { None };
    let display = display_name(&t.name);
    let unchanged = base.is_some()
        && same_filter
        && split.root.get("ref") == Some(rect.as_str())
        && split.root.get("headerRowCount") == header
        && split.root.get("totalsRowCount") == totals
        && split.root.value("displayName").as_deref() == Some(display.as_str())
        && src_cols.len() == t.columns.len()
        && src_cols.iter().zip(&t.columns).all(|(a, b)| a.0 == *b);
    if unchanged {
        return Ok(base.unwrap_or_default().to_vec());
    }
    split
        .root
        .set("name", Some(&t.name))
        .set("displayName", Some(&display))
        .set("ref", Some(&rect))
        .set("headerRowCount", header)
        .set("totalsRowCount", totals);
    if !t.totals && split.root.get("totalsRowShown").is_none() {
        split.root.set("totalsRowShown", Some("0"));
    }
    if !same_filter {
        let af = filter.map(|f| crate::afilter::write(&f, styles));
        split.put("autoFilter", af, TABLE_ORDER);
    }

    let look = {
        let mut si = Tag::new("tableStyleInfo");
        si.set("name", t.style.as_deref());
        for (k, on) in [
            ("showFirstColumn", t.stripes[2]),
            ("showLastColumn", t.stripes[3]),
            ("showRowStripes", t.stripes[0]),
            ("showColumnStripes", t.stripes[1]),
        ] {
            si.set(k, Some(if on { "1" } else { "0" }));
        }
        si.empty()
    };
    split.put("tableStyleInfo", Some(look), TABLE_ORDER);
    let mut next_id = src_cols
        .iter()
        .filter_map(|(_, raw)| Tag::parse(raw).ok()?.get("id")?.parse::<u32>().ok())
        .max()
        .unwrap_or(0);
    let mut cols = String::new();
    for (ci, name) in t.columns.iter().enumerate() {
        let found = src_cols
            .iter()
            .find(|(n, _)| n.eq_ignore_ascii_case(name))
            .map(|(_, raw)| raw.clone());
        let attr = escape_attr(&xstring(name));
        match found {
            Some(raw) => {
                let head_end = rawxml::head_len(&raw).unwrap_or(raw.len());
                let mut tag = Tag::parse(&raw)?;
                tag.attrs
                    .iter_mut()
                    .filter(|(k, _)| k == "name")
                    .for_each(|(_, v)| *v = attr.clone());
                if tag.get("id").is_none() {
                    next_id += 1;
                    tag.attrs.insert(0, ("id".to_string(), next_id.to_string()));
                }
                let has_totals =
                    tag.get("totalsRowFunction").is_some() || tag.get("totalsRowLabel").is_some();
                if t.totals && !has_totals && raw[head_end..].is_empty() {
                    let (attrs, child) = totals_column(md, calc, t, ci);
                    for (k, v) in attrs {
                        tag.set(k, Some(&v));
                    }
                    if child.is_empty() {
                        cols.push_str(&tag.write());
                    } else {
                        cols.push_str(&format!("{}{child}</tableColumn>", tag.open()));
                    }
                } else {
                    cols.push_str(&tag.write());
                    cols.push_str(&raw[head_end..]);
                }
            }
            None => {
                next_id += 1;
                let (attrs, child) = if t.totals {
                    totals_column(md, calc, t, ci)
                } else {
                    (Vec::new(), String::new())
                };
                let extra: String = attrs.iter().map(|(k, v)| format!(" {k}=\"{v}\"")).collect();
                if child.is_empty() {
                    cols.push_str(&format!(
                        "<tableColumn id=\"{next_id}\" name=\"{attr}\"{extra}/>"
                    ));
                } else {
                    cols.push_str(&format!(
                        "<tableColumn id=\"{next_id}\" name=\"{attr}\"{extra}>{child}</tableColumn>"
                    ));
                }
            }
        }
    }
    split.put(
        "tableColumns",
        Some(format!(
            "<tableColumns count=\"{}\">{cols}</tableColumns>",
            t.columns.len()
        )),
        TABLE_ORDER,
    );
    Ok(split.write())
}

fn totals_column(
    md: &Model,
    calc: &SaveData,
    t: &xlcalc_model::workbook::tables::Table,
    ci: usize,
) -> (Vec<(&'static str, String)>, String) {
    let addr = CellAddr::new(t.sheet, t.rect.r1, t.rect.c0 + ci as u32);
    if let Some(f) = calc.file_formula(addr) {
        let text = f.text.trim_start_matches('=');
        let func = text
            .strip_prefix("SUBTOTAL(")
            .and_then(|r| r.split_once(','))
            .and_then(|(n, rest)| {
                let code = n.trim().parse::<u32>().ok()?;

                let arg = rest.strip_suffix(')')?;
                let simple = arg.starts_with(&format!("{}[", display_name(&t.name)))
                    && arg.ends_with(']')
                    && arg.matches('[').count() == 1;
                let name = match code {
                    101 => "average",
                    102 => "countNums",
                    103 => "count",
                    104 => "max",
                    105 => "min",
                    107 => "stdDev",
                    109 => "sum",
                    110 => "var",
                    _ => return None,
                };
                simple.then_some(name)
            });
        return match func {
            Some(n) => (vec![("totalsRowFunction", n.to_string())], String::new()),
            None => (
                vec![("totalsRowFunction", "custom".to_string())],
                format!("<totalsRowFormula>{}</totalsRowFormula>", formula_xml(text)),
            ),
        };
    }
    match md.value(addr) {
        Value::Text(x) => (
            vec![("totalsRowLabel", escape_attr(&xstring(&x)))],
            String::new(),
        ),
        _ => (Vec::new(), String::new()),
    }
}

fn sheet_pr(
    raw: Option<&str>,
    code_name: Option<&str>,
    filter_mode: bool,
) -> Result<String, String> {
    let (mut tag, rest) = match raw {
        Some(r) => {
            let s = rawxml::split(r.as_bytes())?;
            let body: String = s.kids.iter().map(|k| k.raw.as_str()).collect();
            (s.root, body)
        }
        None => (Tag::new("sheetPr"), String::new()),
    };
    if code_name.is_some() {
        tag.set("codeName", code_name);
    }
    tag.set("filterMode", filter_mode.then_some("1"));
    Ok(if rest.is_empty() {
        tag.empty()
    } else {
        format!("{}{rest}</{}>", tag.open(), tag.name)
    })
}

fn workbook_pr(md: &Model, raw: Option<&str>, code_name: Option<&str>) -> Result<String, String> {
    let (mut tag, rest) = match raw {
        Some(r) => {
            let s = rawxml::split(r.as_bytes())?;
            let body: String = s.kids.iter().map(|k| k.raw.as_str()).collect();
            (s.root, body)
        }
        None => (Tag::new("workbookPr"), String::new()),
    };
    let d1904 = matches!(
        md.settings().date_system,
        xlcalc_core::datetime::DateSystem::D1904
    );
    tag.set("date1904", d1904.then_some("1"));

    if !md.date_compat() {
        tag.set("dateCompatibility", Some("0"));
    }
    if code_name.is_some() {
        tag.set("codeName", code_name);
    }
    Ok(if rest.is_empty() {
        tag.empty()
    } else {
        format!("{}{rest}</{}>", tag.open(), tag.name)
    })
}

fn book_views(md: &Model, src: &Package, raw: &str) -> Result<String, String> {
    let mut s = rawxml::split(raw.as_bytes())?;

    let tab = active_tab(md, src);
    let active = md.sheet_position(tab).unwrap_or(0);
    let n = md.sheet_count();
    let mut out = s.root.open();
    for k in &mut s.kids {
        if k.name != "workbookView" {
            out.push_str(&k.raw);
            continue;
        }
        let v = rawxml::split(k.raw.as_bytes())?;
        let mut t = v.root;
        let s_active = (active != 0).then(|| active.to_string());
        t.set("activeTab", s_active.as_deref());
        if t.get("firstSheet")
            .and_then(|f| f.parse::<usize>().ok())
            .is_some_and(|f| f >= n)
        {
            t.set("firstSheet", None);
        }
        let body: String = v.kids.iter().map(|x| x.raw.as_str()).collect();
        if body.is_empty() {
            out.push_str(&t.empty());
        } else {
            out.push_str(&format!("{}{body}</{}>", t.open(), t.name));
        }
    }
    out.push_str(&format!("</{}>", s.root.name));
    Ok(out)
}

fn active_tab(md: &Model, src: &Package) -> SheetId {
    let tab = src.active_sheet(md.active_sheet());
    match md.sheet_state(tab) {
        Some(SheetState::Visible) => tab,
        _ => md.active_sheet(),
    }
}

fn write_sheet_state(
    md: &Model,
    id: SheetId,
    split: &mut rawxml::Split,
    src: &Package,
    opts: &SaveOptions,
) -> Result<(), String> {
    let was = ui::read_split(split);
    let now = opts.ui.iter().find(|u| u.0 == id).map(|u| &u.1);
    lines::write_breaks(md, id, split, SHEET_ORDER)?;
    lines::write_outline_pr(md, id, split, SHEET_ORDER)?;
    if let Some(now) = now {
        ui::write_tab(split, SHEET_ORDER, now, &was)?;
        ui::write_page(split, SHEET_ORDER, now, &was)?;
    }

    let tab = active_tab(md, src);
    let grouped = || {
        src.source_sheet(tab)
            .and_then(|s| src.part(&s.part))
            .is_some_and(|p| memchr::memmem::find(p, b"tabSelected=\"1\"").is_some())
    };
    let selected = if id == tab {
        Some(true)
    } else if grouped() {
        None
    } else {
        Some(false)
    };
    let selection = lines::changed_selection(md, id, split);
    ui::write_view(
        split,
        SHEET_ORDER,
        ViewWrite {
            ui: now.map(|n| (n, &was)),
            selected,
            selection,
        },
    )
}

fn is_print_name(name: &str) -> bool {
    name.eq_ignore_ascii_case("print_area") || name.eq_ignore_ascii_case("print_titles")
}

fn is_filter_name(name: &str) -> bool {
    ["_FilterDatabase", "Criteria", "Extract"]
        .iter()
        .any(|n| name.eq_ignore_ascii_case(n))
}

fn defined_names(
    md: &Model,
    src: &Package,
    raw: Option<&str>,
    macros: bool,
) -> Result<Option<String>, String> {
    let mut source: Vec<(String, Option<SheetId>, Tag, String)> = Vec::new();
    if let Some(r) = raw {
        for k in rawxml::split(r.as_bytes())?.kids {
            let s = rawxml::split(k.raw.as_bytes())?;
            let text: String = s.kids.iter().map(|x| x.raw.as_str()).collect();
            let text = if text.is_empty() {
                let open = k.raw.find('>').map_or(0, |i| i + 1);
                let close = k.raw.rfind("</").unwrap_or(k.raw.len());
                if open <= close {
                    k.raw[open..close].to_string()
                } else {
                    String::new()
                }
            } else {
                text
            };
            let scope = s
                .root
                .get("localSheetId")
                .and_then(|i| i.parse::<usize>().ok())
                .map(|i| src.sheets.get(i).map(|x| x.id));
            let scope = match scope {
                Some(None) => continue,
                Some(Some(id)) => Some(id),
                None => None,
            };
            let name = s.root.value("name").unwrap_or_default();
            source.push((name.to_lowercase(), scope, s.root, text));
        }
    }

    let mut items: Vec<(String, bool, String, String)> = Vec::new();
    let local = |scope: Option<SheetId>| scope.and_then(|id| md.sheet_position(id));
    for d in md.names().iter() {
        if d.name.starts_with(crate::ftext::ALIAS) {
            continue;
        }
        if d.scope.is_some() && local(d.scope).is_none() {
            continue;
        }

        if !macros
            && matches!(
                md.names().macro_type(&d.name.to_uppercase(), d.scope),
                Some(1 | 2)
            )
        {
            continue;
        }
        let mut tag = source
            .iter()
            .find(|(n, s, _, _)| *n == d.name.to_lowercase() && *s == d.scope)
            .map(|x| x.2.clone())
            .unwrap_or_else(|| Tag::new("definedName"));
        tag.empty = false;
        let auto = matches!(
            d.name.to_lowercase().as_str(),
            "auto_open" | "auto_close" | "auto_activate" | "auto_deactivate"
        ) || d.scope.is_some() && (is_print_name(&d.name) || is_filter_name(&d.name));
        let file_name = if auto {
            format!("_xlnm.{}", d.name)
        } else {
            d.name.clone()
        };
        tag.set("name", Some(&file_name));
        let ls = local(d.scope).map(|i| i.to_string());
        tag.set("localSheetId", ls.as_deref());
        let mt = md.names().macro_type(&d.name.to_uppercase(), d.scope);
        tag.set(
            "hidden",
            (!md.names().is_visible(&d.name.to_uppercase(), d.scope)).then_some("1"),
        );
        tag.set("function", (mt == Some(1)).then_some("1"));
        tag.set("xlm", matches!(mt, Some(1 | 2)).then_some("1"));
        tag.set("functionGroupId", matches!(mt, Some(1 | 2)).then_some("14"));
        let text = formula_xml(&xlcalc_model::fileform::to_file(md, &d.refers_to, None));
        items.push((
            file_name.to_lowercase(),
            d.scope.is_none(),
            d.scope
                .and_then(|s| md.sheet(s))
                .map(|s| s.name.to_lowercase())
                .unwrap_or_default(),
            format!("{}{text}</definedName>", tag.open()),
        ));
    }
    for (n, scope, tag, text) in &source {
        if !n.starts_with("_xlnm.")
            || n.strip_prefix("_xlnm.").is_some_and(is_print_name)
            || scope.is_some() && n.strip_prefix("_xlnm.").is_some_and(is_filter_name)
            || items.iter().any(|(m, ..)| m == n && scope.is_none())
        {
            continue;
        }
        if scope.is_some() && local(*scope).is_none() {
            continue;
        }
        let mut tag = tag.clone();
        tag.empty = false;
        let ls = local(*scope).map(|i| i.to_string());
        tag.set("localSheetId", ls.as_deref());
        items.push((
            n.clone(),
            scope.is_none(),
            String::new(),
            format!("{}{text}</definedName>", tag.open()),
        ));
    }
    if items.is_empty() {
        return Ok(None);
    }
    items.sort_by(|a, b| (&a.0, a.1, &a.2).cmp(&(&b.0, b.1, &b.2)));
    Ok(Some(format!(
        "<definedNames>{}</definedNames>",
        items.into_iter().map(|x| x.3).collect::<String>()
    )))
}

fn calc_pr(
    md: &Model,
    calc: &SaveData,
    raw: Option<&str>,
    ask_full: bool,
) -> Result<String, String> {
    let mut t = match raw {
        Some(r) => rawxml::split(r.as_bytes())?.root,
        None => Tag::new("calcPr"),
    };
    let s = md.settings();
    let mode = if s.mode == CalcMode::Manual {
        Some("manual")
    } else if s.except_tables {
        Some("autoNoTable")
    } else {
        None
    };
    let count = s.max_iterations.to_string();
    let delta = number_text(s.max_change);
    t.set("calcId", Some(CALC_ID))
        .set("calcMode", mode)
        .set("fullCalcOnLoad", ask_full.then_some("1"))
        .set("iterate", s.iteration.then_some("1"))
        .set(
            "iterateCount",
            (s.max_iterations != 100).then_some(count.as_str()),
        )
        .set(
            "iterateDelta",
            (s.max_change != 0.001).then_some(delta.as_str()),
        )
        .set("fullPrecision", md.precision_as_displayed().then_some("0"))
        .set("calcCompleted", calc.load_pending.map(|_| "0"))
        .set("calcOnSave", (!md.doc().calc_on_save).then_some("0"));
    if let Some(id) = calc.load_pending {
        t.set("calcId", Some(&id.to_string()));
    }
    Ok(t.empty())
}

fn app_xml(md: &Model, src: Option<&[u8]>) -> Result<Vec<u8>, String> {
    let mut split = rawxml::split(src.unwrap_or(
        concat!(
            "<Properties xmlns=\"http://schemas.openxmlformats.org/officeDocument/2006/extended-properties\" ",
            "xmlns:vt=\"http://schemas.openxmlformats.org/officeDocument/2006/docPropsVTypes\">",
            "<Application>xlcalc</Application><DocSecurity>0</DocSecurity><ScaleCrop>false</ScaleCrop>",
            "<LinksUpToDate>false</LinksUpToDate><SharedDoc>false</SharedDoc>",
            "<HyperlinksChanged>false</HyperlinksChanged></Properties>"
        )
        .as_bytes(),
    ))?;
    let vt = split
        .root
        .prefix_of("http://schemas.openxmlformats.org/officeDocument/2006/docPropsVTypes")
        .unwrap_or_else(|| {
            split.root.set(
                "xmlns:vt",
                Some("http://schemas.openxmlformats.org/officeDocument/2006/docPropsVTypes"),
            );
            "vt".into()
        });
    let names: Vec<String> = md.sheets().map(|s| s.name.clone()).collect();
    let order = [
        "Template",
        "Manager",
        "Company",
        "Pages",
        "Words",
        "Characters",
        "PresentationFormat",
        "Lines",
        "Paragraphs",
        "Slides",
        "Notes",
        "TotalTime",
        "HiddenSlides",
        "MMClips",
        "ScaleCrop",
        "HeadingPairs",
        "TitlesOfParts",
    ];

    split.put(
        "HeadingPairs",
        Some(format!(
            "<HeadingPairs><{vt}:vector size=\"2\" baseType=\"variant\"><{vt}:variant><{vt}:lpstr>Worksheets</{vt}:lpstr></{vt}:variant><{vt}:variant><{vt}:i4>{}</{vt}:i4></{vt}:variant></{vt}:vector></HeadingPairs>",
            names.len()
        )),
        &order,
    );
    let titles: String = names
        .iter()
        .map(|n| format!("<{vt}:lpstr>{}</{vt}:lpstr>", escape_text(n)))
        .collect();
    split.put(
        "TitlesOfParts",
        Some(format!(
            "<TitlesOfParts><{vt}:vector size=\"{}\" baseType=\"lpstr\">{titles}</{vt}:vector></TitlesOfParts>",
            names.len()
        )),
        &order,
    );
    Ok(split.write())
}

fn core_xml(created: Option<&str>) -> Vec<u8> {
    let mut s = String::from(rawxml::DECL);
    s.push_str(concat!(
        "<cp:coreProperties xmlns:cp=\"http://schemas.openxmlformats.org/package/2006/metadata/core-properties\" ",
        "xmlns:dc=\"http://purl.org/dc/elements/1.1/\" xmlns:dcterms=\"http://purl.org/dc/terms/\" ",
        "xmlns:dcmitype=\"http://purl.org/dc/dcmitype/\" xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\">"
    ));
    if let Some(t) = created {
        let t = escape_text(t);
        s.push_str(&format!(
            "<dcterms:created xsi:type=\"dcterms:W3CDTF\">{t}</dcterms:created><dcterms:modified xsi:type=\"dcterms:W3CDTF\">{t}</dcterms:modified>"
        ));
    }
    s.push_str("</cp:coreProperties>");
    s.into_bytes()
}

#[cfg(test)]
mod tests {
    use super::number_text;

    #[test]
    fn plain_source_scan_agrees_with_the_xml_reader() {
        use super::{source_cells_plain, source_cells_xml};
        let same = [
            r#"<sheetData><row r="1" spans="1:3" x14ac:dyDescent="0.25"><c r="A1" s="3"><v>1</v></c><c r="B1" t="s"><v>0</v></c><c r="C1" s="0"/></row></sheetData>"#,
            r#"<row r="5" customFormat="1" s="2" ht="20" customHeight="1"><c r="A5" s='7'><f>A1*2</f><v>2</v></c></row><row r="6"/></sheetData>"#,
            "<row r=\"2\"
	thickTop=\"1\" ><c r=\"Z2\" s=\"9\" /><c s=\"4\"/></row>",
            r#"<row><c><v>1</v></c><c s="2"><is><t>x > y</t></is></c></row><row><c s="5"/></row>"#,
            r#"<x:row r="3" x:a="b"><x:c r="B3" s="6"><x:v>1</x:v></x:c></x:row>"#,
            r#"<row r="1"><c r="A1" s="1" t="str"><f>"a>b"</f><v>a&gt;b</v></c></row>"#,
            "",
        ];
        for t in same {
            let p = source_cells_plain(t).unwrap_or_else(|| panic!("plain scan refused {t}"));
            assert!(p == source_cells_xml(t), "{t}");
        }

        for t in [
            r#"<row r="1"><!-- <c r="A1" s="3"/> --><c r="B1" s="2"/></row>"#,
            r#"<row r="1"><c r="A1" s="3"><f><![CDATA[x]]></f></c></row>"#,
            r#"<?pi x?><row r="1"/>"#,
            r#"<row r="1"><c r="A1" s="3"></row></c>"#,
            r#"<row r="1" r="2"/>"#,
            r#"<row r=1/>"#,
            r#"<row r="1"a="2"/>"#,
            r#"<row r="1" a="&amp;"/>"#,
            r#"<row r="1"><c r="A1" s="3""#,
            r#"<row r = "1"/>"#,
        ] {
            assert!(source_cells_plain(t).is_none(), "{t}");
        }
    }

    fn number_text_by_both(n: f64) -> String {
        let plain = format!("{n}");
        let exp = format!("{n:e}").replace('e', "E");
        if exp.len() < plain.len() {
            exp
        } else {
            plain
        }
    }

    #[test]
    fn number_text_short_cut_agrees_with_both_forms() {
        let mut x = 0x9E37_79B9_7F4A_7C15u64;
        let mut next = || {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            x
        };
        let mut samples: Vec<f64> = vec![0.0, -0.0, 1.0, 10.0, 100.0, 1000.0, 1e5, -1e5, 0.01, 0.5];
        for _ in 0..200_000 {
            let r = next();
            samples.push((r % 2_000_000) as f64 - 1_000_000.0);
            samples.push((r % 100_000) as f64 / 7.0);
            samples.push(((r % 1000) as f64) * 10f64.powi((r >> 32) as i32 % 12 - 6));
            samples.push(f64::from_bits(r));
        }
        for n in samples.into_iter().filter(|n| n.is_finite()) {
            assert_eq!(number_text(n), number_text_by_both(n), "{n:e}");
        }
    }

    #[test]
    fn numbers() {
        assert_eq!(number_text(0.085), "0.085");
        assert_eq!(number_text(1e-7), "1E-7");
        assert_eq!(number_text(1e21), "1E21");
        assert_eq!(number_text(123456.0), "123456");
        assert_eq!(number_text(-0.0), "-0");
        for x in [
            0.1 + 0.2,
            1.0 / 3.0,
            5e-324,
            f64::MAX,
            2.0f64.powi(60) + 1.0,
        ] {
            assert_eq!(
                number_text(x).parse::<f64>().unwrap().to_bits(),
                x.to_bits()
            );
        }
    }
}

pub(crate) fn display_name(name: &str) -> String {
    xlcalc_model::workbook::tables::table_display_name(name)
}

pub(crate) fn is_cell_like(name: &str) -> bool {
    let u = name.to_ascii_uppercase();
    let letters = u.bytes().take_while(u8::is_ascii_alphabetic).count();
    let digits = &u[letters..];
    if (1..=3).contains(&letters)
        && !digits.is_empty()
        && digits.bytes().all(|b| b.is_ascii_digit())
    {
        let col = u[..letters]
            .bytes()
            .fold(0u32, |c, b| c * 26 + u32::from(b - b'A' + 1));
        let row: u64 = digits.parse().unwrap_or(0);
        if col <= 16384 && (1..=1_048_576).contains(&row) {
            return true;
        }
    }

    let rc = |s: &str, k: char| -> Option<usize> {
        let rest = s.strip_prefix(k)?;
        Some(rest.bytes().take_while(u8::is_ascii_digit).count() + 1)
    };
    let mut at = 0;
    if let Some(n) = rc(&u, 'R') {
        at = n;
    }
    if let Some(n) = rc(&u[at..], 'C') {
        at += n;
    }
    at > 0 && at == u.len()
}

#[cfg(test)]
mod display_name_tests {
    use super::{display_name, is_cell_like};

    #[test]
    fn cell_like_names_get_an_underscore() {
        for n in ["Tbl1", "a1", "XFD1048576", "R", "c", "R1C1", "r2", "C3"] {
            assert!(is_cell_like(n), "{n}");
        }
        for n in ["Table1", "XFE1", "A0", "A1048577", "Rate", "R1C1x", "Tbl"] {
            assert!(!is_cell_like(n), "{n}");
        }
        assert_eq!(display_name("Tbl1"), "Tbl1_");
        assert_eq!(display_name("Sales"), "Sales");
    }
}

#[cfg(test)]
mod renumber_tests {
    use super::{renumber, renumber_par};

    #[test]
    fn renumber_in_pieces_matches_renumber() {
        let mut x = String::from("<?xml version=\"1.0\"?><worksheet><cols>");
        for i in 0..50 {
            x.push_str(&format!(
                "<col min=\"{i}\" max=\"{i}\" style=\"{}\"/>",
                i % 7
            ));
        }
        x.push_str("</cols><sheetData>");
        for r in 0..60_000 {
            x.push_str(&format!("<row r=\"{r}\" s=\"{}\">", r % 5));
            for c in 0..3 {
                match (r + c) % 9 {
                    0 => x.push_str(&format!("<x:c r=\"A{r}\" s=\"{}\"><v>1</v></x:c>", c + 2)),
                    1 => x.push_str("<c r=\"B1\"><is><t>a &gt; b > c</t></is></c>"),
                    2 => x.push_str("<!-- a < b --><c s=\"3\"/>"),
                    3 => x.push_str("<c s=\"x\"/>"),
                    _ => x.push_str(&format!("<c r=\"C{r}\" s=\"{}\"><v>2</v></c>", r % 11)),
                }
            }
            x.push_str("</row>");
        }
        x.push_str("</sheetData></worksheet>");
        assert!(x.len() > 4 << 20);
        let new = |old: usize| old * 3 + 1;
        for (els, attr) in [(&["c", "row"][..], "s"), (&["col"][..], "style")] {
            assert_eq!(
                renumber_par(x.as_bytes(), els, attr, new),
                renumber(x.as_bytes(), els, attr, new)
            );
        }
    }
}
