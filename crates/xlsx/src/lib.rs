mod afilter;
mod bigparts;
mod calcprops;
mod cfs;
mod check;
mod ctrlprops;
mod drawings;
mod drawings_out;
mod drawings_text;
mod dvs;
mod ext_in;
mod ext_out;
mod extras;
mod ftext;
mod hyperlinks;
mod lines;
mod merges;
mod notesxml;
mod package;
mod pivot;
mod protect;
mod rawxml;
mod richerr;
mod rst;
mod scenarios;
mod serfmt_xml;
mod sheetrows;
mod slicers_xml;
mod sparks;
mod strict;
mod strict_notes;
mod styles;
mod ui;
mod write;
mod xls;
mod xlsb;
mod xlsb_cfdv;
mod xlsb_dxf;
mod xlsb_enc;
mod xlsb_filter;
mod xlsb_ftab;
mod xlsb_pivot;
mod xlsb_rec;
mod xlsb_sheet;
mod xlsb_slicer;
mod xlsb_spark;
mod xlsb_styles;
mod xlsb_write;
mod xml;
mod zipout;

pub use check::{canonical_xml, check_package};

pub fn function_name(id: u16) -> Option<&'static str> {
    xlsb_ftab::ftab(id).map(|(name, _)| name)
}
pub use ctrlprops::{read_controls, Control, ControlKind};
pub use ext_in::FileLink;
pub use extras::extras_summary;
pub use package::{Package, Rel, SourceSheet};
pub use protect::{
    book_protection_xml, legacy_hash, protected_ranges_xml, read_book_protection,
    read_sheet_protection, sheet_protection_xml, EditRangeDef, PassHash, SheetProtection,
};
pub use ui::{core_property, read_sheet_ui, PageUi, SheetUi, TabColor, ViewUi};
pub use write::{
    save, save_package, save_xlsb, FileKind, Protection, SaveOptions, Saved, VbaWrite,
};
pub use xls::{package_to_xls_of, xlsx_to_xls, xlsx_to_xls_of};
pub use xlsb_write::{package_to_xlsb, xlsx_to_xlsb};

use package::{rels_name, resolve};
use std::collections::{BTreeMap, HashMap};
use std::io::Read;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::datetime::DateSystem;
use xlcalc_core::style::Style;
use xlcalc_core::{Value, XlError};
use xlcalc_model::datatable::TableInput;
use xlcalc_model::workbook::{SheetKind, SheetState};
use xlcalc_model::{Built, DataTableSpec, FormulaKind, Iterate, ModelBuilder, NameSpec, TableSpec};
use xml::Node;

const SHEET_ROWS: u32 = 1_048_576;

#[derive(Clone, Debug, Default)]
pub struct ReadOptions {
    pub no_shared: bool,

    pub via_xlsx: bool,
}

pub struct Loaded {
    pub built: Built,

    pub deferred: Deferred,

    pub warnings: Vec<String>,

    pub vba: Option<VbaPart>,

    pub sheet_code_names: Vec<(String, Option<String>)>,

    pub package: Package,

    pub ext_links: Vec<FileLink>,
}

pub struct Deferred {
    ids: Vec<SheetId>,
    defs: Vec<pivot::PivotDef>,
    styles: styles::Styles,
}

pub fn adopt_pivots(
    model: &mut xlcalc_model::workbook::Model,
    deferred: &Deferred,
    warnings: &mut Vec<String>,
) {
    pivot::adopt(
        model,
        &deferred.ids,
        &deferred.defs,
        &deferred.styles,
        warnings,
    );
}

#[derive(Debug)]
pub struct VbaPart {
    pub raw: Vec<u8>,

    pub project: Result<xlcalc_vbaproject::VbaProject, xlcalc_vbaproject::VbaError>,

    pub workbook_code_name: Option<String>,

    pub sheet_code_names: Vec<(String, Option<String>)>,
}

struct Zip {
    zip: bigparts::Archive,
    bytes: bigparts::Shared,
    big: bigparts::BigParts,
}

impl Zip {
    fn new(bytes: Vec<u8>) -> Result<Zip, String> {
        let bytes = bigparts::Shared(std::sync::Arc::new(bytes));
        let zip =
            zip::ZipArchive::new(std::io::Cursor::new(bytes.clone())).map_err(|e| e.to_string())?;
        Ok(Zip {
            zip,
            bytes,
            big: Default::default(),
        })
    }
}

fn part(zip: &mut Zip, name: &str) -> Option<Vec<u8>> {
    let name = name.trim_start_matches('/');
    if let Some(got) = zip.big.take_bytes(&mut zip.zip, name) {
        let (i, v) = got.ok()?;
        let own = v.clone();
        zip.big.give_back(i, v);
        return Some(own);
    }
    let mut f = zip.zip.by_name(name).ok()?;

    let mut v = Vec::with_capacity(f.size().min(1 << 28) as usize);
    f.read_to_end(&mut v).ok()?;
    Some(v)
}

fn tree(zip: &mut Zip, name: &str) -> Result<Option<Node>, String> {
    if let Some(got) = zip
        .big
        .take_bytes(&mut zip.zip, name.trim_start_matches('/'))
    {
        let (i, v) = got?;
        let t = xml::parse_big(&v);
        zip.big.give_back(i, v);
        return t.map(Some).map_err(|e| format!("{name}: {e}"));
    }
    match part(zip, name) {
        Some(b) => xml::parse_big(&b)
            .map(Some)
            .map_err(|e| format!("{name}: {e}")),
        None => Ok(None),
    }
}

fn rels(zip: &mut Zip, owner: &str) -> Result<Vec<(String, String, String)>, String> {
    let dir = owner.rsplit_once('/').map_or("", |(d, _)| d).to_string();
    let Some(n) = tree(zip, &rels_name(owner))? else {
        return Ok(Vec::new());
    };
    Ok(n.children("Relationship")
        .map(|r| {
            (
                r.attr("Id").unwrap_or("").to_string(),
                r.attr("Type").unwrap_or("").to_string(),
                resolve(&dir, r.attr("Target").unwrap_or("")),
            )
        })
        .collect())
}

fn read_notes(zip: &mut Zip, path: &str, sheet: &Node) -> Vec<notesxml::NoteDef> {
    let Ok(all) = rels(zip, path) else {
        return Vec::new();
    };
    let Some(comments) = all
        .iter()
        .find(|r| r.1.ends_with("/comments"))
        .and_then(|r| tree(zip, &r.2).ok().flatten())
    else {
        return Vec::new();
    };
    let vml_id = sheet.child("legacyDrawing").and_then(|l| l.attr("id"));
    let vml = vml_id
        .and_then(|id| all.iter().find(|r| r.0 == id))
        .and_then(|r| part(zip, &r.2))
        .map(|b| String::from_utf8_lossy(&b).into_owned());
    notesxml::parse(&comments, vml.as_deref())
}

fn external_targets(zip: &mut Zip, owner: &str) -> HashMap<String, String> {
    let Ok(Some(n)) = tree(zip, &rels_name(owner)) else {
        return HashMap::new();
    };
    n.children("Relationship")
        .filter(|r| r.attr("TargetMode") == Some("External"))
        .filter_map(|r| Some((r.attr("Id")?.to_string(), r.attr("Target")?.to_string())))
        .collect()
}

pub(crate) fn file_number(t: &str) -> Option<Value> {
    Some(number_value(t.trim().parse::<f64>().ok()?))
}

fn number_value(x: f64) -> Value {
    if x.is_infinite() {
        Value::Error(XlError::NULL)
    } else if x != 0.0 && x.abs() < f64::MIN_POSITIVE {
        Value::Number(0.0)
    } else {
        Value::Number(x)
    }
}

fn parse_cell(s: &str) -> Option<(u32, u32)> {
    let letters = s.chars().take_while(|c| c.is_ascii_alphabetic()).count();
    let col = xlcalc_core::address::letters_to_col(&s[..letters])?;
    let row: u32 = s[letters..].parse().ok()?;
    let row = row.checked_sub(1)?;
    (row < xlcalc_core::address::MAX_ROWS).then_some((row, col))
}

fn parse_rect(s: &str) -> Option<Rect> {
    let (a, b) = s.split_once(':').unwrap_or((s, s));
    let (r0, c0) = parse_cell(a)?;
    let (r1, c1) = parse_cell(b)?;
    Some(Rect::new(r0, c0, r1, c1))
}

pub(crate) fn si_text(n: &Node) -> String {
    let mut s = String::new();
    for k in &n.kids {
        match k.name.as_str() {
            "t" => s.push_str(&k.text),
            "r" => {
                if let Some(t) = k.child("t") {
                    s.push_str(&t.text);
                }
            }
            _ => {}
        }
    }
    ftext::unescape_xstring(&s)
}

type Runs = Vec<(usize, usize, Option<xlcalc_model::rich::RunFont>)>;

#[derive(Clone, Default)]
struct Rich {
    runs: Runs,
    phonetic: Option<rst::PhRef>,
}

impl Rich {
    fn is_plain(&self) -> bool {
        self.runs.is_empty() && self.phonetic.is_none()
    }
}

fn si_rich(n: &Node) -> Rich {
    let mut at = 0;
    let mut runs = Runs::new();
    for k in n.children("r") {
        let len = k.child("t").map_or(0, |t| {
            xlcalc_core::text::wide::units(&ftext::unescape_xstring(&t.text)).count()
        });
        runs.push((at, at + len, k.child("rPr").map(styles::run_font)));
        at += len;
    }
    if runs.iter().all(|r| r.2.is_none()) {
        runs.clear();
    }
    Rich {
        runs,
        phonetic: rst::phonetic_of(n),
    }
}

struct SharedMaster {
    raw: String,

    form: usize,

    plain: bool,

    has_members: bool,
}

fn shared_plain(text: &str) -> bool {
    text.bytes().all(|b| {
        b.is_ascii_alphanumeric()
            || matches!(
                b,
                b'$' | b'+'
                    | b'-'
                    | b'*'
                    | b'/'
                    | b'^'
                    | b'&'
                    | b'='
                    | b'<'
                    | b'>'
                    | b'('
                    | b')'
                    | b','
                    | b':'
                    | b'%'
                    | b' '
                    | b'.'
            )
    })
}

#[derive(Clone)]
enum Form {
    Plain(String),

    Member { master: usize, dr: i64, dc: i64 },

    Dynamic(String),

    Array(Rect, String),
}

fn mem_errors(attr: &str) -> Vec<(usize, XlError)> {
    attr.split(',')
        .filter_map(|e| {
            let (at, code) = e.split_once(':')?;
            let error = XlError::parse(xlsb::error_name(code.parse().ok()?)?)?;
            Some((at.parse().ok()?, error))
        })
        .collect()
}

type TableInputDef = (u32, u32, bool);

type DataTableDef = (Rect, Option<TableInputDef>, Option<TableInputDef>);

type MemErrDef = (u32, u32, Vec<(usize, XlError)>);

#[derive(Default)]
struct SheetData {
    name: String,

    chart: bool,

    macro_kind: u8,
    consts: Vec<(u32, u32, Value)>,

    forms: Vec<(u32, u32, Form, Option<Value>)>,

    shared: Vec<SharedMaster>,

    mem_errs: Vec<MemErrDef>,
    styles: Vec<(u32, u32, u32)>,
    hidden_rows: Vec<u32>,

    row_heights: Vec<(u32, u32)>,

    cols: Vec<(u32, u32, Option<u32>, bool, bool, bool)>,

    col_styles: Vec<(u32, u32, u32)>,

    row_styles: BTreeMap<u32, u32>,

    default_col_px: Option<u32>,

    base_col_width: Option<u32>,

    lines: Option<lines::LineState>,

    uncached_arrays: Vec<(u32, u32)>,

    data_tables: Vec<DataTableDef>,

    auto_filter: Option<xlcalc_model::view::filterfile::RangeFilterFile>,
    filter_mode: bool,

    scenarios: Option<xlcalc_model::scenarios::SheetScenarios>,

    sparks: Option<xml::Node>,

    links: Vec<hyperlinks::LinkDef>,

    merged: Vec<xlcalc_core::address::Rect>,

    dvs: Vec<dvs::DvDef>,

    cfs: Vec<cfs::CfDef>,

    notes: Vec<notesxml::NoteDef>,

    rich: Vec<(u32, u32, Rich)>,

    source_cells: Option<std::sync::Arc<write::SourceCells>>,
}

impl SheetData {
    fn line_styled(&self, r: u32, c: u32) -> bool {
        self.row_styles.contains_key(&r)
            || self
                .col_styles
                .iter()
                .any(|&(a, b, _)| (a..=b).contains(&c))
    }
}

struct TableDef {
    filter: Option<xlcalc_model::view::filterfile::RangeFilterFile>,
    name: String,
    sheet: usize,
    rect: Rect,
    totals: bool,

    style: Option<(Option<String>, [bool; 4])>,

    columns: Vec<String>,
    headers: bool,
}

struct CellCtx<'a> {
    date1904: bool,
    compat: bool,
    shared: &'a [(String, Rich)],
    dynamic_cm: &'a [bool],
    name: &'a str,
}

fn read_sheet(
    n: &Node,
    dc: Option<&xlsb::DirectCells>,
    cx: &CellCtx<'_>,
    warnings: &mut Vec<String>,
) -> SheetData {
    let name = cx.name;
    let mut sd = sheet_head(n, cx);
    let mut array_rects: Vec<Rect> = Vec::new();
    let mut raw: Vec<(u32, u32, Value)> = Vec::new();
    let Some(data) = n.child("sheetData") else {
        return sd;
    };
    if let Some(dc) = dc {
        direct_cells(&mut sd, dc, cx, (&mut raw, &mut array_rects), warnings);
        keep_constants(&mut sd, raw, &array_rects);
        return sd;
    }

    let rows: Vec<&Node> = data.children("row").collect();
    let mut ixs: Vec<Option<u32>> = Vec::with_capacity(rows.len());
    let mut row_ix: u32 = 0;
    for row in &rows {
        row_ix = match row.attr("r") {
            Some(r) => match r.parse::<u32>() {
                Ok(r) if r > 0 => r,
                _ => {
                    ixs.push(None);
                    continue;
                }
            },
            None => row_ix + 1,
        };
        ixs.push(Some(row_ix));
    }
    let mut st = SharedState::default();
    let mut out = (&mut raw, &mut array_rects);

    let cells: usize = rows.iter().map(|r| r.kids.len()).sum();
    let increasing = ixs.iter().flatten().is_sorted_by(|a, b| a < b);
    let mut done = false;
    if increasing && cells >= 4096 && rayon::current_num_threads() > 1 {
        use rayon::prelude::*;
        let saved = (
            sd.row_styles.clone(),
            sd.hidden_rows.len(),
            sd.row_heights.len(),
        );
        for (row, ix) in rows.iter().zip(&ixs) {
            if let Some(ix) = *ix {
                row_attrs(&mut sd, *row, ix);
            }
        }
        let sdr = &sd;
        let read: Option<Vec<Vec<XCell>>> = rows
            .par_chunks(256)
            .zip(ixs.par_chunks(256))
            .map(|(rs, is)| {
                let mut v = Vec::new();
                for (row, ix) in rs.iter().zip(is) {
                    let Some(ix) = *ix else { continue };
                    let mut next_col = 0;
                    for c in row.children("c") {
                        if let Some(x) = x_cell(c, ix, &mut next_col, sdr, cx) {
                            if x.r != ix - 1 {
                                return None;
                            }
                            v.push(x);
                        }
                    }
                }
                Some(v)
            })
            .collect();
        match read {
            Some(parts) => {
                for x in parts.into_iter().flatten() {
                    put_cell(&mut sd, x, &mut st, &mut out, warnings, name);
                }
                done = true;
            }
            None => {
                sd.row_styles = saved.0;
                sd.hidden_rows.truncate(saved.1);
                sd.row_heights.truncate(saved.2);
            }
        }
    }
    if !done {
        for (row, ix) in rows.iter().zip(&ixs) {
            let Some(ix) = *ix else { continue };
            row_attrs(&mut sd, *row, ix);
            let mut next_col: u32 = 0;
            for c in row.children("c") {
                if let Some(x) = x_cell(c, ix, &mut next_col, &sd, cx) {
                    put_cell(&mut sd, x, &mut st, &mut out, warnings, name);
                }
            }
        }
    }
    keep_constants(&mut sd, raw, &array_rects);
    sd
}

fn fill_rows(sx: &mut Node, rows: &[&str]) -> Result<(), String> {
    use rayon::prelude::*;
    let parsed: Vec<Node> = rows
        .par_iter()
        .map(|r| xml::parse(r.as_bytes()))
        .collect::<Result<_, _>>()?;
    if let Some(data) = sx.kids.iter_mut().find(|k| k.name == "sheetData") {
        data.kids.extend(parsed);
    }
    Ok(())
}

fn read_sheet_rows(
    n: &Node,
    rows: &[&str],
    cx: &CellCtx<'_>,
    warnings: &mut Vec<String>,
) -> Option<SheetData> {
    let mut sd = sheet_head(n, cx);
    n.child("sheetData")?;

    if rayon::current_num_threads() > 1 {
        let mut rr = RowReader::new(&sd);
        match rr.feed(rows, cx, 0.0) {
            Ok(()) => return Some(rr.finish(sd, warnings)),
            Err(Halt::Refused) => return None,
            Err(Halt::Unordered) => {}
        }
    }
    let cells = vec![file_order_cells(&mut sd, rows, cx)?];
    let mut array_rects: Vec<Rect> = Vec::new();
    let mut raw: Vec<(u32, u32, Value)> = Vec::new();

    let (mut values, mut styled) = (0, 0);
    for x in cells.iter().flatten() {
        values += usize::from(matches!(x.kind, XKind::Value(Some(_))));
        styled += usize::from(x.styled.is_some());
    }
    let count: usize = cells.iter().map(Vec::len).sum();
    raw.reserve(values);
    sd.styles.reserve(styled);
    sd.forms.reserve(count - values);
    let mut st = SharedState::default();
    let mut out = (&mut raw, &mut array_rects);
    for x in cells.into_iter().flatten() {
        put_cell(&mut sd, x, &mut st, &mut out, warnings, cx.name);
    }
    keep_constants(&mut sd, raw, &array_rects);
    Some(sd)
}

type Streamed = (Node, SheetData, Vec<String>);

fn stream_sheet(
    st: &bigparts::Stream,
    cx: &CellCtx<'_>,
    read_rows: bool,
) -> Result<(Vec<u8>, Option<Streamed>), String> {
    let full: Vec<u8> = Vec::with_capacity(st.size);
    if !read_rows || rayon::current_num_threads() <= 1 {
        return Ok((st.rest(full)?, None));
    }
    let mut full = full;
    let mut phase = Phase::Head;
    loop {
        match st.next() {
            bigparts::Msg::Piece(p) => full.extend_from_slice(&p),
            bigparts::Msg::End => break,
            bigparts::Msg::Fail(e) => return Err(e),
        }
        phase = phase.advance(&full, st.size, cx, false);
    }
    phase = phase.advance(&full, st.size, cx, true);
    let read = phase.finish(&full, cx);
    Ok((full, read))
}

fn utf8_prefix(bytes: &[u8], last: bool) -> Option<&str> {
    match std::str::from_utf8(bytes) {
        Ok(s) => Some(s),
        Err(e) if !last && e.error_len().is_none() => {
            std::str::from_utf8(&bytes[..e.valid_up_to()]).ok()
        }
        Err(_) => None,
    }
}

enum Phase {
    Head,

    Rows(Box<RowsPhase>),

    Off,
}

struct RowsPhase {
    at: usize,
    split: rawxml::SplitState,
    seen: usize,
    ended: bool,
    col_styles: Vec<(u32, u32, u32)>,
    rr: RowReader,
}

impl Phase {
    fn advance(self, full: &[u8], size: usize, cx: &CellCtx<'_>, last: bool) -> Phase {
        match self {
            Phase::Head => {
                let Some(text) = utf8_prefix(full, last) else {
                    return Phase::Off;
                };
                let mut st = rawxml::SplitState::new(text);
                match rawxml::split_more(text, 0, &mut st, last, Some("sheetData")) {
                    Ok(rawxml::Step::Stopped(at)) => {
                        let Some(head) = st.ranges().and_then(|r| {
                            xml::tree_of_split(text, &r, false, &|raw| rawxml::split_ranges(raw))
                                .ok()
                        }) else {
                            return Phase::Off;
                        };
                        let head = sheet_head(&head.0, cx);
                        Phase::Rows(Box::new(RowsPhase {
                            at,
                            split: rawxml::SplitState::at(at),
                            seen: 0,
                            ended: false,
                            rr: RowReader::new(&head),
                            col_styles: head.col_styles,
                        }))
                        .advance(full, size, cx, last)
                    }
                    Ok(rawxml::Step::More) if full.len() < 8 << 20 => Phase::Head,
                    _ => Phase::Off,
                }
            }
            Phase::Rows(mut p) if !p.ended => {
                let base = p.split.base();
                let Some(text) = utf8_prefix(&full[base..], last) else {
                    return Phase::Off;
                };
                match rawxml::split_more(text, base, &mut p.split, last, None) {
                    Ok(rawxml::Step::Done) => p.ended = true,

                    Ok(rawxml::Step::More) if full.len() - p.split.base() < 16 << 20 => {}
                    _ => return Phase::Off,
                }
                let rows: Vec<&str> = p.split.kids[p.seen..]
                    .iter()
                    .filter(|(n, _)| n == "row")
                    .map(|(_, r)| &text[r.start - base..r.end - base])
                    .collect();
                p.seen = p.split.kids.len();

                let done = (p.split.base() - base).max(1) as f64;
                let rest = size.saturating_sub(p.split.base()) as f64 / done;
                if !rows.is_empty() && p.rr.feed(&rows, cx, rest).is_err() {
                    return Phase::Off;
                }
                Phase::Rows(p)
            }
            other => other,
        }
    }

    fn finish(self, full: &[u8], cx: &CellCtx<'_>) -> Option<Streamed> {
        let Phase::Rows(p) = self else {
            return None;
        };
        let RowsPhase {
            at,
            split: inner,
            ended,
            col_styles,
            rr,
            ..
        } = *p;
        let end = inner.end?;
        if !ended || rr.rows == 0 || full.len() < xml::BIG {
            return None;
        }
        let text = std::str::from_utf8(full).ok()?;
        let split = rawxml::split_ranges(text).ok()?;

        let mut data = split.kids.iter().filter(|(n, _)| n == "sheetData");
        let range = data.next()?.1.clone();
        if data.next().is_some() || range != (at..end) || range.len() < xml::BIG {
            return None;
        }
        let mut inner = inner.into_ranges().ok()?;
        for k in &mut inner.kids {
            k.1 = k.1.start - at..k.1.end - at;
        }
        let place = text[at..].as_ptr() as usize;
        let (sx, _, out) = xml::tree_of_split(text, &split, true, &|raw| {
            if raw.as_ptr() as usize == place && raw.len() == range.len() {
                Ok(inner.clone())
            } else {
                rawxml::split_ranges(raw)
            }
        })
        .ok()?;
        sx.child("sheetData")?;
        let sd = sheet_head(&sx, cx);
        if !out || sd.col_styles != col_styles {
            return None;
        }
        let mut warnings = Vec::new();
        let sd = rr.finish(sd, &mut warnings);
        Some((sx, sd, warnings))
    }
}

fn row_numbers(tags: &[sheetrows::AttrList<'_>], row_ix: &mut u32) -> Vec<Option<u32>> {
    let mut ixs: Vec<Option<u32>> = Vec::with_capacity(tags.len());
    for t in tags {
        *row_ix = match t.attr("r") {
            Some(r) => match r.parse::<u32>() {
                Ok(r) if r > 0 => r,
                _ => {
                    ixs.push(None);
                    continue;
                }
            },
            None => *row_ix + 1,
        };
        ixs.push(Some(*row_ix));
    }
    ixs
}

fn row_level(t: &sheetrows::AttrList<'_>) -> u32 {
    t.attr("outlineLevel")
        .and_then(|v| v.parse::<u32>().ok())
        .unwrap_or(0)
}

enum Halt {
    Refused,

    Unordered,
}

struct RowReader {
    fmt: SheetData,

    out: Put,

    pending: Vec<Vec<XCell>>,

    lines: Vec<(u32, u32)>,
    row_ix: u32,
    last: Option<u32>,
    rows: usize,
}

#[derive(Default)]
struct Put {
    sd: SheetData,
    st: SharedState,
    raw: Vec<(u32, u32, Value)>,
    array_rects: Vec<Rect>,
    warnings: Vec<String>,
}

impl Put {
    fn put(&mut self, cells: Vec<Vec<XCell>>, rest: f64, name: &str) {
        let (mut values, mut styled) = (0, 0);
        for x in cells.iter().flatten() {
            values += usize::from(matches!(x.kind, XKind::Value(Some(_))));
            styled += usize::from(x.styled.is_some());
        }
        let count: usize = cells.iter().map(Vec::len).sum();
        let room = |v: usize| v + (v as f64 * rest) as usize;
        fn reserve<T>(v: &mut Vec<T>, n: usize, room: usize) {
            if v.capacity() - v.len() < n {
                v.reserve(room);
            }
        }
        reserve(&mut self.raw, values, room(values));
        reserve(&mut self.sd.styles, styled, room(styled));
        reserve(&mut self.sd.forms, count - values, room(count - values));
        let mut out = (&mut self.raw, &mut self.array_rects);
        for x in cells.into_iter().flatten() {
            put_cell(
                &mut self.sd,
                x,
                &mut self.st,
                &mut out,
                &mut self.warnings,
                name,
            );
        }
    }
}

impl RowReader {
    fn new(head: &SheetData) -> RowReader {
        RowReader {
            fmt: SheetData {
                col_styles: head.col_styles.clone(),
                ..SheetData::default()
            },
            out: Put::default(),
            pending: Vec::new(),
            lines: Vec::new(),
            row_ix: 0,
            last: None,
            rows: 0,
        }
    }

    fn feed(&mut self, rows: &[&str], cx: &CellCtx<'_>, rest: f64) -> Result<(), Halt> {
        use rayon::prelude::*;
        let tags: Vec<sheetrows::AttrList<'_>> = rows
            .par_iter()
            .map(|r| sheetrows::row_tag(r))
            .collect::<Result<_, _>>()
            .map_err(|_| Halt::Refused)?;
        let ixs = row_numbers(&tags, &mut self.row_ix);
        for &ix in ixs.iter().flatten() {
            if self.last.is_some_and(|l| ix <= l) {
                return Err(Halt::Unordered);
            }
            self.last = Some(ix);
        }
        self.rows += rows.len();
        for (t, ix) in tags.iter().zip(&ixs) {
            if let Some(ix) = *ix {
                self.lines.push((ix - 1, row_level(t)));
                row_attrs(&mut self.fmt, t, ix);
            }
        }
        let fmt = &self.fmt;
        let pending = std::mem::take(&mut self.pending);
        let out = &mut self.out;

        let (read, ()) = rayon::join(
            || {
                rows.par_chunks(256)
                    .zip(ixs.par_chunks(256))
                    .map(|(rs, is)| {
                        let mut v = Vec::new();
                        let mut cell = sheetrows::RawCell::default();
                        for (row, ix) in rs.iter().zip(is) {
                            let Some(ix) = *ix else { continue };
                            let mut next_col = 0;
                            let mut outside = false;
                            sheetrows::row_cells(row, &mut cell, |c| {
                                if let Some(x) = x_cell(c, ix, &mut next_col, fmt, cx) {
                                    outside |= x.r != ix - 1;
                                    v.push(x);
                                }
                            })
                            .map_err(|_| true)?;
                            if outside {
                                return Err(false);
                            }
                        }
                        Ok(v)
                    })
                    .collect::<Result<Vec<Vec<XCell>>, bool>>()
            },
            || out.put(pending, rest + 1.0, cx.name),
        );
        self.pending = match read {
            Ok(c) => c,
            Err(true) => return Err(Halt::Refused),
            Err(false) => return Err(Halt::Unordered),
        };
        Ok(())
    }

    fn finish(mut self, mut sd: SheetData, warnings: &mut Vec<String>) -> SheetData {
        let pending = std::mem::take(&mut self.pending);
        self.out.put(pending, 0.0, &sd.name);
        if let Some(lines) = sd.lines.as_mut() {
            for (r, level) in self.lines {
                lines.push_row(r, level);
            }
        }
        sd.row_styles = self.fmt.row_styles;
        sd.hidden_rows = self.fmt.hidden_rows;
        sd.row_heights = self.fmt.row_heights;
        let Put {
            sd: cells,
            raw,
            array_rects,
            warnings: w,
            ..
        } = self.out;
        sd.styles = cells.styles;
        sd.rich = cells.rich;
        sd.mem_errs = cells.mem_errs;
        sd.forms = cells.forms;
        sd.shared = cells.shared;
        sd.uncached_arrays = cells.uncached_arrays;
        sd.data_tables = cells.data_tables;
        warnings.extend(w);
        keep_constants(&mut sd, raw, &array_rects);
        sd
    }
}

fn file_order_cells(sd: &mut SheetData, rows: &[&str], cx: &CellCtx<'_>) -> Option<Vec<XCell>> {
    use rayon::prelude::*;
    let tags: Vec<sheetrows::AttrList<'_>> = rows
        .par_iter()
        .map(|r| sheetrows::row_tag(r))
        .collect::<Result<_, _>>()
        .ok()?;
    let ixs = row_numbers(&tags, &mut 0);

    if let Some(lines) = sd.lines.as_mut() {
        for (t, ix) in tags.iter().zip(&ixs) {
            if let Some(ix) = *ix {
                lines.push_row(ix - 1, row_level(t));
            }
        }
    }
    let mut v = Vec::new();
    let mut cell = sheetrows::RawCell::default();
    for ((row, t), ix) in rows.iter().zip(&tags).zip(&ixs) {
        let Some(ix) = *ix else { continue };
        row_attrs(sd, t, ix);
        let mut next_col: u32 = 0;
        let sdr = &*sd;
        sheetrows::row_cells(row, &mut cell, |c| {
            if let Some(x) = x_cell(c, ix, &mut next_col, sdr, cx) {
                v.push(x);
            }
        })
        .ok()?;
    }
    Some(v)
}

fn sheet_head(n: &Node, cx: &CellCtx<'_>) -> SheetData {
    let name = cx.name;
    let mut sd = SheetData {
        name: name.to_string(),
        ..SheetData::default()
    };
    sd.scenarios = scenarios::read(n);
    sd.lines = Some(lines::LineState::read(n));
    sd.sparks = sparks::find(n);
    sd.default_col_px = n
        .child("sheetFormatPr")
        .and_then(|f| f.attr("defaultColWidth"))
        .and_then(|w| w.parse::<f64>().ok())
        .filter(|w| *w > 0.0)
        .map(xlcalc_model::colwidth::file_width_to_px);
    sd.base_col_width = n
        .child("sheetFormatPr")
        .and_then(|f| f.attr("baseColWidth"))
        .and_then(|w| w.parse::<u32>().ok());
    if let Some(cols) = n.child("cols") {
        for c in cols.children("col") {
            let num = |k: &str| c.attr(k).and_then(|v| v.parse::<f64>().ok());
            let (Some(min), Some(max)) = (num("min"), num("max")) else {
                continue;
            };
            if min < 1.0 || max < min {
                continue;
            }
            let on = |k: &str| matches!(c.attr(k), Some("1" | "true"));
            let (first, last) = (min as u32 - 1, (max as u32).min(16_384) - 1);
            sd.cols.push((
                first,
                last,
                num("width").map(xlcalc_model::colwidth::file_width_to_px),
                on("customWidth"),
                on("bestFit"),
                on("hidden"),
            ));

            if let Some(s) = num("style").map(|s| s as u32).filter(|&s| s != 0) {
                sd.col_styles.push((first, last, s));
            }
        }
    }
    sd
}

fn row_attrs(sd: &mut SheetData, row: &impl Attr, row_ix: u32) {
    if matches!(row.attr("customFormat"), Some("1" | "true")) {
        let s = row
            .attr("s")
            .and_then(|s| s.parse::<u32>().ok())
            .unwrap_or(0);
        sd.row_styles.insert(row_ix - 1, s);
    }
    if row.attr("hidden") == Some("1") {
        sd.hidden_rows.push(row_ix - 1);
    }
    if matches!(row.attr("customHeight"), Some("1" | "true")) {
        if let Some(h) = row.attr("ht").and_then(|h| h.parse::<f64>().ok()) {
            if (0.0..=409.5).contains(&h) {
                sd.row_heights.push((row_ix - 1, (h * 8.0).round() as u32));
            }
        }
    }
}

struct XCell {
    r: u32,
    col: u32,

    styled: Option<u32>,
    extra: Option<Box<XExtra>>,
    kind: XKind,
}

#[derive(Default)]
struct XExtra {
    rich: Option<Rich>,
    warns: Vec<String>,
    mem: Option<MemErrDef>,
}

enum XKind {
    Value(Option<Value>),

    Plain(String, Option<Value>),

    Shared(Box<(String, String, Option<Value>)>),

    Array(Box<(Rect, bool, String, bool)>),

    DataTable(Option<Box<DataTableDef>>, Option<Value>),
}

#[derive(Default)]
struct SharedState {
    masters: HashMap<String, (u32, u32, String)>,
    plain_masters: HashMap<String, usize>,
}

trait Attr {
    fn attr(&self, key: &str) -> Option<&str>;
}

impl Attr for Node {
    fn attr(&self, key: &str) -> Option<&str> {
        Node::attr(self, key)
    }
}

impl Attr for sheetrows::AttrList<'_> {
    fn attr(&self, key: &str) -> Option<&str> {
        sheetrows::get(self, key)
    }
}

trait CellSrc: Attr {
    fn v(&self) -> Option<&str>;
    fn inline(&self) -> Option<&Node>;
    fn formula(&self) -> Option<&str>;
    fn f_attr(&self, key: &str) -> Option<&str>;
}

impl CellSrc for Node {
    fn v(&self) -> Option<&str> {
        self.child("v").map(|v| v.text.as_str())
    }
    fn inline(&self) -> Option<&Node> {
        self.child("is")
    }
    fn formula(&self) -> Option<&str> {
        self.child("f").map(|f| f.text.as_str())
    }
    fn f_attr(&self, key: &str) -> Option<&str> {
        self.child("f").and_then(|f| f.attr(key))
    }
}

impl CellSrc for sheetrows::RawCell<'_> {
    fn v(&self) -> Option<&str> {
        self.v.as_deref()
    }
    fn inline(&self) -> Option<&Node> {
        self.is.as_ref()
    }
    fn formula(&self) -> Option<&str> {
        self.f.as_deref()
    }
    fn f_attr(&self, key: &str) -> Option<&str> {
        sheetrows::get(&self.f_attrs, key)
    }
}

impl Attr for sheetrows::RawCell<'_> {
    fn attr(&self, key: &str) -> Option<&str> {
        sheetrows::get(&self.attrs, key)
    }
}

struct Formula<'c, C>(&'c C);

impl<C: CellSrc> Formula<'_, C> {
    fn attr(&self, key: &str) -> Option<&str> {
        self.0.f_attr(key)
    }
}

fn x_cell(
    c: &impl CellSrc,
    row_ix: u32,
    next_col: &mut u32,
    sd: &SheetData,
    cx: &CellCtx<'_>,
) -> Option<XCell> {
    let &CellCtx {
        date1904,
        compat,
        shared,
        dynamic_cm,
        name,
    } = cx;
    let at = match c.attr("r") {
        Some(a) => parse_cell(a),
        None => Some((row_ix - 1, *next_col)),
    };
    let (r, col) = at.filter(|&(r, c)| xlcalc_core::address::in_grid(r, c))?;
    *next_col = col + 1;
    let s = c.attr("s").and_then(|s| s.parse::<u32>().ok()).unwrap_or(0);

    let styled = (s != 0 || sd.line_styled(r, col)).then_some(s);
    let mut extra: Option<Box<XExtra>> = None;
    let ty = c.attr("t").unwrap_or("n");
    let v = c.v();
    let item = (ty == "s")
        .then(|| v.and_then(|v| v.trim().parse::<usize>().ok()))
        .flatten()
        .and_then(|i| shared.get(i));
    let inline = (ty == "inlineStr").then(|| c.inline()).flatten();
    let plain_item = item.is_none_or(|s| s.1.is_plain());
    if inline.is_some() || !plain_item {
        let rich = inline.map_or_else(|| item.map_or_else(Rich::default, |s| s.1.clone()), si_rich);
        if !rich.is_plain() {
            extra.get_or_insert_default().rich = Some(rich);
        }
    }
    let value = match (ty, v) {
        ("s", _) => item.map(|s| Value::from(s.0.as_str())),
        ("inlineStr", _) => c.inline().map(|i| Value::from(si_text(i).as_str())),
        ("str", Some(v)) => Some(Value::from(ftext::unescape_xstring(v).as_str())),
        ("b", Some(v)) => Some(Value::Bool(matches!(v.trim(), "1" | "true"))),
        ("e", Some(v)) => Some(Value::Error(
            XlError::parse(v.trim()).unwrap_or(XlError::VALUE),
        )),
        ("d", Some(v)) => {
            let serial = strict::from_iso(v.trim(), date1904, compat);
            if serial.is_none() {
                extra.get_or_insert_default().warns.push(format!(
                    "{name}: ISO date cell {} unreadable",
                    c.attr("r").unwrap_or("")
                ));
            }
            serial.map(Value::Number)
        }
        (_, Some(v)) => file_number(v),
        _ => None,
    };
    let Some(body) = c.formula() else {
        return Some(XCell {
            r,
            col,
            styled,
            extra,
            kind: XKind::Value(value),
        });
    };
    let body = body.to_string();
    let f = Formula(c);
    if let Some(a) = f.attr("xlcMemErr") {
        extra.get_or_insert_default().mem = Some((r, col, mem_errors(a)));
    }
    let kind = match f.attr("t").unwrap_or("normal") {
        "shared" => XKind::Shared(Box::new((
            f.attr("si").unwrap_or("").to_string(),
            body,
            value,
        ))),
        "array" => {
            let rect = f
                .attr("ref")
                .and_then(parse_rect)
                .unwrap_or(Rect::new(r, col, r, col));
            let cm = c
                .attr("cm")
                .and_then(|s| s.parse::<usize>().ok())
                .is_some_and(|i| dynamic_cm.get(i).copied().unwrap_or(false));
            XKind::Array(Box::new((rect, cm, body, value.is_some())))
        }
        "dataTable" => {
            let rect = f.attr("ref").and_then(parse_rect);
            let input = |r: &str, del: &str| {
                let deleted = matches!(f.attr(del), Some("1" | "true"));
                f.attr(r).and_then(parse_cell).map(|(r, c)| (r, c, deleted))
            };
            let r1 = input("r1", "del1");
            let r2 = input("r2", "del2");
            let two = f.attr("dt2D") == Some("1");
            let row_table = f.attr("dtr") == Some("1");
            match (rect, r1) {
                (Some(rect), Some(a)) => {
                    let (ri, ci) = if two {
                        (Some(a), r2)
                    } else if row_table {
                        (Some(a), None)
                    } else {
                        (None, Some(a))
                    };
                    XKind::DataTable(Some(Box::new((rect, ri, ci))), value)
                }
                _ => {
                    extra.get_or_insert_default().warns.push(format!(
                        "{name}: data table at {} unreadable",
                        c.attr("r").unwrap_or("")
                    ));
                    XKind::DataTable(None, None)
                }
            }
        }
        _ => XKind::Plain(body, value),
    };
    Some(XCell {
        r,
        col,
        styled,
        extra,
        kind,
    })
}

fn put_cell(
    sd: &mut SheetData,
    x: XCell,
    st: &mut SharedState,
    (raw, array_rects): &mut (&mut Vec<(u32, u32, Value)>, &mut Vec<Rect>),
    warnings: &mut Vec<String>,
    name: &str,
) {
    let XCell {
        r,
        col,
        styled,
        extra,
        kind,
    } = x;
    if let Some(s) = styled {
        sd.styles.push((r, col, s));
    }
    if let Some(e) = extra {
        let XExtra { rich, warns, mem } = *e;
        if let Some(rich) = rich {
            sd.rich.push((r, col, rich));
        }
        warnings.extend(warns);
        if let Some(m) = mem {
            sd.mem_errs.push(m);
        }
    }
    match kind {
        XKind::Value(value) => {
            if let Some(v) = value {
                raw.push((r, col, v));
            }
        }
        XKind::Plain(body, value) => sd.forms.push((r, col, Form::Plain(body), value)),
        XKind::Shared(b) => {
            let (si, body, value) = *b;
            let SharedState {
                masters,
                plain_masters,
            } = st;
            if !body.is_empty() {
                masters.insert(si.clone(), (r, col, body.clone()));
                plain_masters.remove(&si);
            } else if let (Some(&k), Some((mr, mc, _))) = (plain_masters.get(&si), masters.get(&si))
            {
                sd.shared[k].has_members = true;
                sd.forms.push((
                    r,
                    col,
                    Form::Member {
                        master: k,
                        dr: i64::from(r) - i64::from(*mr),
                        dc: i64::from(col) - i64::from(*mc),
                    },
                    value,
                ));
                return;
            }
            let text = match masters.get(&si) {
                Some((mr, mc, mt)) => ftext::shift_formula(
                    mt,
                    i64::from(r) - i64::from(*mr),
                    i64::from(col) - i64::from(*mc),
                ),
                None => {
                    warnings.push(format!("{name}: shared formula {si} has no master"));
                    return;
                }
            };
            if !body.is_empty() && shared_plain(&body) {
                plain_masters.insert(si, sd.shared.len());
                sd.shared.push(SharedMaster {
                    raw: body,
                    form: sd.forms.len(),
                    plain: false,
                    has_members: false,
                });
            }
            sd.forms.push((r, col, Form::Plain(text), value));
        }
        XKind::Array(b) => {
            let (rect, cm, body, cached) = *b;
            array_rects.push(rect);
            if !cached {
                sd.uncached_arrays.push((r, col));
            }

            sd.forms.push((
                r,
                col,
                if cm {
                    Form::Dynamic(body)
                } else {
                    Form::Array(rect, body)
                },
                None,
            ));
        }
        XKind::DataTable(def, value) => {
            if let Some(d) = def {
                let d = *d;
                array_rects.push(d.0);
                sd.data_tables.push(d);

                if let Some(v) = value {
                    raw.push((r, col, v));
                }
            }
        }
    }
}

fn keep_constants(sd: &mut SheetData, mut raw: Vec<(u32, u32, Value)>, array_rects: &[Rect]) {
    if array_rects.is_empty() {
        if sd.consts.is_empty() {
            sd.consts = raw;
        } else {
            sd.consts.append(&mut raw);
        }
        return;
    }
    let in_table = RectIndex::new(sd.data_tables.iter().map(|t| t.0));
    let in_array = RectIndex::new(array_rects.iter().copied());
    for (r, c, v) in raw {
        if in_table.contains(r, c) || !in_array.contains(r, c) {
            sd.consts.push((r, c, v));
        }
    }
}

pub(crate) fn eol(s: &str) -> std::borrow::Cow<'_, str> {
    if s.contains('\r') {
        std::borrow::Cow::Owned(s.replace("\r\n", "\n").replace('\r', "\n"))
    } else {
        std::borrow::Cow::Borrowed(s)
    }
}

#[derive(Default)]
struct CellsPart {
    styles: Vec<(u32, u32, u32)>,
    rich: Vec<(u32, u32, Rich)>,
    forms: Vec<(u32, u32, Form, Option<Value>)>,
    mem_errs: Vec<MemErrDef>,
    uncached: Vec<(u32, u32)>,
    data_tables: Vec<DataTableDef>,
    raw: Vec<(u32, u32, Value)>,
    array_rects: Vec<Rect>,
    warnings: Vec<String>,
}

impl CellsPart {
    fn append(&mut self, mut p: CellsPart) {
        fn add<T>(a: &mut Vec<T>, mut b: Vec<T>) {
            if a.is_empty() {
                *a = b;
            } else {
                a.append(&mut b);
            }
        }
        add(&mut self.styles, std::mem::take(&mut p.styles));
        add(&mut self.rich, std::mem::take(&mut p.rich));
        add(&mut self.forms, std::mem::take(&mut p.forms));
        add(&mut self.mem_errs, std::mem::take(&mut p.mem_errs));
        add(&mut self.uncached, std::mem::take(&mut p.uncached));
        add(&mut self.data_tables, std::mem::take(&mut p.data_tables));
        add(&mut self.raw, std::mem::take(&mut p.raw));
        add(&mut self.array_rects, std::mem::take(&mut p.array_rects));
        add(&mut self.warnings, std::mem::take(&mut p.warnings));
    }
}

fn direct_cells(
    sd: &mut SheetData,
    dc: &xlsb::DirectCells,
    cx: &CellCtx<'_>,
    (raw, array_rects): (&mut Vec<(u32, u32, Value)>, &mut Vec<Rect>),
    warnings: &mut Vec<String>,
) {
    let xlsb::DirectCells { rows, cells } = dc;
    let cells: &[(usize, xlsb::Cell)] = if cells.first().is_some_and(|c| c.0 == 0) {
        &[]
    } else {
        cells
    };
    let ordered = rows
        .windows(2)
        .all(|w| w[0].0 < w[1].0 && w[1].0 != u32::MAX)
        && rows.first().is_none_or(|r| r.0 != u32::MAX)
        && cells.iter().all(|(i, c)| rows[i - 1].0 == c.row);
    let mut lines = sd.lines.take();
    let mut row = |sd: &mut SheetData, &(r, hidden, custom, fl, xf): &xlsb::Row| -> bool {
        let Some(row_ix) = r.checked_add(1) else {
            return false;
        };
        if let Some(l) = lines.as_mut() {
            l.push_row(row_ix - 1, u32::from((fl >> 8) & 7));
        }
        if fl & 0x4000 != 0 {
            sd.row_styles.insert(row_ix - 1, xf);
        }
        if hidden {
            sd.hidden_rows.push(row_ix - 1);
        }
        if let Some(h) = custom {
            if (0.0..=409.5).contains(&h) {
                sd.row_heights.push((row_ix - 1, (h * 8.0).round() as u32));
            }
        }
        true
    };
    let mut out = CellsPart::default();
    if ordered && cells.len() >= 4096 && rayon::current_num_threads() > 1 {
        use rayon::prelude::*;
        for r in rows {
            row(sd, r);
        }
        let sd: &SheetData = sd;
        let parts: Vec<CellsPart> = cells
            .par_chunks(4096)
            .map(|run| {
                let mut p = CellsPart::default();
                for (_, c) in run {
                    direct_cell(c, &|r, col| sd.line_styled(r, col), cx, &mut p);
                }
                p
            })
            .collect();
        for p in parts {
            out.append(p);
        }
    } else {
        let mut it = cells.iter().peekable();
        for (i, r) in rows.iter().enumerate() {
            let keep = row(sd, r);
            while let Some((_, c)) = it.next_if(|c| c.0 == i + 1) {
                if keep {
                    direct_cell(c, &|r, col| sd.line_styled(r, col), cx, &mut out);
                }
            }
        }
    }
    sd.lines = lines;
    let CellsPart {
        styles,
        rich,
        forms,
        mem_errs,
        uncached,
        data_tables,
        raw: r,
        array_rects: a,
        warnings: w,
    } = out;
    (sd.styles, sd.rich, sd.forms, sd.mem_errs) = (styles, rich, forms, mem_errs);
    (sd.uncached_arrays, sd.data_tables) = (uncached, data_tables);
    (*raw, *array_rects) = (r, a);
    warnings.extend(w);
}

fn direct_cell(
    c: &xlsb::Cell,
    line_styled: &dyn Fn(u32, u32) -> bool,
    cx: &CellCtx<'_>,
    p: &mut CellsPart,
) {
    let &CellCtx {
        shared,
        dynamic_cm,
        name,
        ..
    } = cx;
    use xlsb::{Form as F, Val};
    if c.col > 16_383 || c.row.checked_add(1).is_none() {
        return;
    }
    let (r, col) = (c.row, c.col);
    let s = c.xf;
    if s != 0 || line_styled(r, col) {
        p.styles.push((r, col, s));
    }
    let value = match &c.val {
        Val::Blank => None,

        Val::Num(x) => Some(number_value(*x)),
        Val::Bool(b) => Some(Value::Bool(*b)),
        Val::Err(e) => Some(Value::Error(
            XlError::parse(e.trim()).unwrap_or(XlError::VALUE),
        )),
        Val::Sst(k) => {
            let item = shared.get(*k as usize);
            if let Some(it) = item {
                if !it.1.is_plain() {
                    p.rich.push((r, col, it.1.clone()));
                }
            }
            item.map(|s| Value::from(s.0.as_str()))
        }
        Val::Text(t) => {
            let x = xlsb::xstr_raw(t);
            let x = eol(&x);
            Some(Value::from(ftext::unescape_xstring(&x).as_str()))
        }
    };
    let mem = c
        .mem
        .strip_prefix(" xlcMemErr=\"")
        .and_then(|m| m.strip_suffix('"'));
    match &c.form {
        F::Text(t) => {
            if let Some(a) = mem {
                p.mem_errs.push((r, col, mem_errors(a)));
            }
            p.forms
                .push((r, col, Form::Plain(eol(t).into_owned()), value));
        }
        F::Array(t, (r0, c0, r1, c1)) => {
            if let Some(a) = mem {
                p.mem_errs.push((r, col, mem_errors(a)));
            }
            let rect = parse_rect(&xlsb::rect_name(*r0, *c0, *r1, *c1))
                .unwrap_or(Rect::new(r, col, r, col));
            let cm = c.cm > 0 && dynamic_cm.get(c.cm as usize).copied().unwrap_or(false);
            p.array_rects.push(rect);
            if value.is_none() {
                p.uncached.push((r, col));
            }
            let body = eol(t).into_owned();
            p.forms.push((
                r,
                col,
                if cm {
                    Form::Dynamic(body)
                } else {
                    Form::Array(rect, body)
                },
                None,
            ));
        }
        F::DataTable(x) => {
            let Ok(f) = xml::parse(x.as_bytes()) else {
                return;
            };
            let rect = f.attr("ref").and_then(parse_rect);
            let input = |rr: &str, del: &str| {
                let deleted = matches!(f.attr(del), Some("1" | "true"));
                f.attr(rr)
                    .and_then(parse_cell)
                    .map(|(r, c)| (r, c, deleted))
            };
            let r1 = input("r1", "del1");
            let r2 = input("r2", "del2");
            let two = f.attr("dt2D") == Some("1");
            let row_table = f.attr("dtr") == Some("1");
            match (rect, r1) {
                (Some(rect), Some(a)) => {
                    p.array_rects.push(rect);
                    let (ri, ci) = if two {
                        (Some(a), r2)
                    } else if row_table {
                        (Some(a), None)
                    } else {
                        (None, Some(a))
                    };
                    p.data_tables.push((rect, ri, ci));
                    if let Some(v) = value {
                        p.raw.push((r, col, v));
                    }
                }
                _ => p.warnings.push(format!(
                    "{name}: data table at {} unreadable",
                    xlsb::cell_name(r, col)
                )),
            }
        }
        F::None | F::Master | F::Pending => {
            if let Some(v) = value {
                p.raw.push((r, col, v));
            }
        }
    }
}

struct RectIndex {
    by_row: HashMap<u32, Vec<(u32, u32)>>,
    all: Vec<Rect>,
}

impl RectIndex {
    const LIMIT: u64 = 4_000_000;

    fn new(rects: impl Iterator<Item = Rect>) -> RectIndex {
        let all: Vec<Rect> = rects.collect();
        let rows: u64 = all
            .iter()
            .map(|r| u64::from(r.r1.saturating_sub(r.r0)) + 1)
            .sum();
        let mut by_row: HashMap<u32, Vec<(u32, u32)>> = HashMap::new();
        if all.len() > 8 && rows <= Self::LIMIT {
            for r in &all {
                for row in r.r0..=r.r1 {
                    by_row.entry(row).or_default().push((r.c0, r.c1));
                }
            }
        }
        let all = if by_row.is_empty() { all } else { Vec::new() };
        RectIndex { by_row, all }
    }

    fn contains(&self, r: u32, c: u32) -> bool {
        if self.by_row.is_empty() {
            return self.all.iter().any(|a| a.contains(r, c));
        }
        self.by_row
            .get(&r)
            .is_some_and(|v| v.iter().any(|&(c0, c1)| c >= c0 && c <= c1))
    }
}

pub fn read(bytes: Vec<u8>, opts: &ReadOptions) -> Result<Loaded, String> {
    let mut warnings: Vec<String> = Vec::new();
    let mut direct: xlsb::Direct = Vec::new();
    let from_xls = xls::is_cfb(&bytes);

    let bytes = if from_xls {
        let (converted, w, d) = xls::to_xlsx(&bytes, !opts.via_xlsx)?;
        warnings = w;
        direct = d;
        converted
    } else {
        bytes
    };
    let mut zip = Zip::new(bytes)?;

    if xlsb::is_xlsb(&mut zip) {
        let (converted, w, d) = xlsb::to_xlsx(&mut zip, !opts.via_xlsx)?;
        direct = d;
        warnings.extend(w);
        zip = Zip::new(converted)?;
    }

    let (package, mut zip) = match Package::read_big(&mut zip.zip, 1 << 20) {
        Some((package, big)) => {
            zip.big = big;
            (package, zip)
        }
        None => {
            let package = Package::read(&zip.bytes.0)?;
            let zip = if package.was_strict() {
                Zip::new(package.to_zip()?)?
            } else {
                zip
            };
            (package, zip)
        }
    };
    let read = read_package(&mut zip, package, warnings, direct, from_xls, opts);

    match read {
        Err(e) if !zip.big.is_empty() => Err(zip.big.first_error(&mut zip.zip).unwrap_or(e)),
        r => r,
    }
}

fn read_package(
    zip: &mut Zip,
    mut package: Package,
    mut warnings: Vec<String>,
    mut direct: xlsb::Direct,
    from_xls: bool,
    opts: &ReadOptions,
) -> Result<Loaded, String> {
    package.from_xls = from_xls;
    let wbx = tree(zip, "xl/workbook.xml")?.ok_or("no xl/workbook.xml")?;
    let wb_rels = rels(zip, "xl/workbook.xml")?;
    let by_id: HashMap<&str, &str> = wb_rels
        .iter()
        .map(|(i, _, t)| (i.as_str(), t.as_str()))
        .collect();

    {
        let mut first: Vec<&str> = Vec::new();
        if let Some(refs) = wbx.child("externalReferences") {
            for er in refs.children("externalReference") {
                first.extend(er.attr("id").and_then(|id| by_id.get(id)));
            }
        }
        for kind in ["/sharedStrings", "/styles", "/theme", "/sheetMetadata"] {
            first.extend(
                wb_rels
                    .iter()
                    .find(|r| r.1.ends_with(kind))
                    .map(|r| r.2.as_str()),
            );
        }
        if let Some(ss) = wbx.child("sheets") {
            for s in ss.children("sheet") {
                first.extend(s.attr("id").and_then(|i| by_id.get(i)));
            }
        }
        zip.big.start(&zip.bytes, &first);
    }
    let mut ext_links: Vec<FileLink> = Vec::new();
    if let Some(refs) = wbx.child("externalReferences") {
        for er in refs.children("externalReference") {
            let Some(part) = er
                .attr("id")
                .and_then(|id| by_id.get(id))
                .map(|p| p.to_string())
            else {
                continue;
            };
            let Some(root) = tree(zip, &part)? else {
                continue;
            };
            let raw: Vec<(String, String, String)> = match tree(zip, &rels_name(&part))? {
                Some(n) => n
                    .children("Relationship")
                    .map(|r| {
                        (
                            r.attr("Id").unwrap_or("").to_string(),
                            r.attr("Type").unwrap_or("").to_string(),
                            r.attr("Target").unwrap_or("").to_string(),
                        )
                    })
                    .collect(),
                None => Vec::new(),
            };
            if let Some(l) = ext_in::read_link(&part, &root, &raw) {
                if let Some(name) = l.refused_name() {
                    return Err(format!("{part}: external name `{name}` is listed twice"));
                }
                ext_links.push(l);
            }
        }
    }
    let ext_keys: Vec<String> = ext_links.iter().map(FileLink::key).collect();

    let shared: Vec<(String, Rich)> = match wb_rels.iter().find(|r| r.1.ends_with("/sharedStrings"))
    {
        Some((_, _, p)) => tree(zip, p)?
            .map(|n| n.children("si").map(|s| (si_text(s), si_rich(s))).collect())
            .unwrap_or_default(),
        None => Vec::new(),
    };
    let mut styles = match wb_rels.iter().find(|r| r.1.ends_with("/styles")) {
        Some((_, _, p)) => tree(zip, p)?
            .map(|n| styles::Styles::read(&n))
            .unwrap_or_default(),
        None => styles::Styles::default(),
    };
    if let Some((_, _, p)) = wb_rels.iter().find(|r| r.1.ends_with("/theme")) {
        if let Some(n) = tree(zip, p)? {
            styles.read_theme(&n);
        }
    }
    warnings.append(&mut styles.warnings);

    let mut dynamic_cm: Vec<bool> = vec![false];
    if let Some((_, _, p)) = wb_rels.iter().find(|r| r.1.ends_with("/sheetMetadata")) {
        if let Some(m) = tree(zip, p)? {
            let types: Vec<bool> = m
                .child("metadataTypes")
                .map(|t| {
                    t.children("metadataType")
                        .map(|x| x.attr("name") == Some("XLDAPR"))
                        .collect()
                })
                .unwrap_or_default();
            if let Some(cm) = m.child("cellMetadata") {
                for bk in cm.children("bk") {
                    let dynamic = bk.child("rc").is_some_and(|rc| {
                        rc.attr("t")
                            .and_then(|t| t.parse::<usize>().ok())
                            .and_then(|t| types.get(t.wrapping_sub(1)))
                            .copied()
                            .unwrap_or(false)
                    });
                    dynamic_cm.push(dynamic);
                }
            }
        }
    }

    let wbpr = wbx.child("workbookPr");
    let date1904 = wbpr.is_some_and(|p| matches!(p.attr("date1904"), Some("1") | Some("true")));
    let calc = wbx.child("calcPr");

    let compat = wbx.attr("conformance") != Some("strict");

    let mut sheet_code_names: Vec<(String, Option<String>)> = Vec::new();
    let mut sheets: Vec<SheetData> = Vec::new();

    let mut sources: Vec<(String, String, u32, Option<String>)> = Vec::new();
    let mut tables: Vec<TableDef> = Vec::new();
    let mut pivot_defs: Vec<pivot::PivotDef> = Vec::new();

    let mut table_ids: Vec<(u32, String)> = Vec::new();
    let mut slicer_parts: Vec<(usize, String)> = Vec::new();
    if let Some(ss) = wbx.child("sheets") {
        for s in ss.children("sheet") {
            let name = s.attr("name").unwrap_or("Sheet").to_string();
            let Some(path) = s.attr("id").and_then(|i| by_id.get(i)) else {
                warnings.push(format!("sheet {name}: no part"));
                continue;
            };

            let dc = || {
                direct
                    .iter()
                    .position(|(p, _)| p == path.trim_start_matches('/'))
            };
            let cx = CellCtx {
                date1904,
                compat,
                shared: &shared,
                dynamic_cm: &dynamic_cm,
                name: &name,
            };

            let (bytes, slot, streamed) =
                match zip.big.take(&mut zip.zip, path.trim_start_matches('/')) {
                    None => match part(zip, path) {
                        Some(b) => (b, None, None),
                        None => {
                            warnings.push(format!("sheet {name}: missing part {path}"));
                            continue;
                        }
                    },
                    Some(Err(e)) => return Err(e),
                    Some(Ok(bigparts::Lent::Bytes(i, b))) => (b, Some(i), None),
                    Some(Ok(bigparts::Lent::Stream(i, st))) => {
                        match stream_sheet(&st, &cx, dc().is_none()) {
                            Ok((b, read)) => (b, Some(i), read),
                            Err(e) => {
                                zip.big.fail(i, e.clone());
                                return Err(e);
                            }
                        }
                    }
                };
            let dc = dc().map(|i| direct.swap_remove(i).1);
            let (sx, mut sd) = match streamed {
                Some((sx, sd, w)) => {
                    warnings.extend(w);
                    (sx, Some(sd))
                }

                None => {
                    let (sx, rows) =
                        xml::parse_sheet(&bytes).map_err(|e| format!("{path}: {e}"))?;
                    let mut sx = sx;
                    let sd = match (&dc, rows.is_empty()) {
                        (Some(_), _) => None,
                        (None, true) => Some(read_sheet(&sx, None, &cx, &mut warnings)),
                        (None, false) => match read_sheet_rows(&sx, &rows, &cx, &mut warnings) {
                            Some(sd) => Some(sd),
                            None => {
                                fill_rows(&mut sx, &rows).map_err(|e| format!("{path}: {e}"))?;
                                Some(read_sheet(&sx, None, &cx, &mut warnings))
                            }
                        },
                    };
                    (sx, sd)
                }
            };
            match slot {
                Some(i) => zip.big.give_back(i, bytes),
                None => rayon::spawn(move || drop(bytes)),
            }
            sheet_code_names.push((
                name.clone(),
                sx.child("sheetPr")
                    .and_then(|p| p.attr("codeName"))
                    .map(str::to_string),
            ));
            let idx = sheets.len();
            sources.push((
                path.to_string(),
                s.attr("id").unwrap_or("").to_string(),
                s.attr("sheetId").and_then(|i| i.parse().ok()).unwrap_or(0),
                s.attr("state")
                    .filter(|st| *st != "visible")
                    .map(str::to_string),
            ));

            let mut sd = match (sd.take(), dc) {
                (Some(sd), _) => sd,
                (None, Some(d)) => {
                    let (source_cells, mut sd) = rayon::join(
                        || std::sync::Arc::new(d.source_cells()),
                        || read_sheet(&sx, Some(&d), &cx, &mut warnings),
                    );
                    sd.source_cells = Some(source_cells);
                    rayon::spawn(move || drop(d));
                    sd
                }
                (None, None) => unreachable!("a sheet read without its direct cells"),
            };
            sd.links = hyperlinks::read(&sx, &external_targets(zip, path));
            sd.merged = merges::read(&sx);
            sd.dvs = dvs::read(&sx);
            sd.cfs = cfs::read(&sx);
            let dxfs: Vec<&str> = styles.table().dxfs.iter().map(|d| &**d).collect();
            sd.auto_filter = afilter::read(&sx, &dxfs);
            sd.filter_mode = sx
                .child("sheetPr")
                .and_then(|p| p.attr("filterMode"))
                .is_some_and(|v| matches!(v, "1" | "true"));
            sd.notes = read_notes(zip, path, &sx);
            sd.chart = sx.name == "chartsheet";
            sd.macro_kind = match sx.name.as_str() {
                "macrosheet" => 1,
                "intlmacrosheet" => 2,
                _ => 0,
            };
            sheets.push(sd);

            rayon::spawn(move || drop(sx));
            for (_, ty, tp) in rels(zip, path)? {
                if ty.ends_with("/slicer") || ty.ends_with("/timeline") {
                    slicer_parts.push((idx, tp));
                }
            }
            for (_, ty, tp) in rels(zip, path)? {
                if !ty.ends_with("/pivotTable") {
                    continue;
                }
                let Some(table) = tree(zip, &tp)? else {
                    continue;
                };
                let cp = rels(zip, &tp)?
                    .into_iter()
                    .find(|r| r.1.ends_with("/pivotCacheDefinition"))
                    .map(|r| r.2);
                let Some(cp) = cp else { continue };
                let Some(cache) = tree(zip, &cp)? else {
                    continue;
                };
                pivot_defs.push(pivot::PivotDef {
                    sheet: idx,
                    table,
                    cache,
                    cache_part: cp,
                });
            }
            for (_, ty, tp) in rels(zip, path)? {
                if !ty.ends_with("/table") {
                    continue;
                }
                let Some(t) = tree(zip, &tp)? else {
                    continue;
                };
                let Some(rect) = t.attr("ref").and_then(parse_rect) else {
                    continue;
                };

                let tname = match (t.attr("displayName"), t.attr("name")) {
                    (Some(d), Some(n)) if d != n && d == write::display_name(n) => n.to_string(),
                    (d, n) => d.or(n).unwrap_or("Table").to_string(),
                };
                let columns: Vec<String> = t
                    .child("tableColumns")
                    .map(|c| {
                        c.children("tableColumn")
                            .map(|x| x.attr("name").unwrap_or("").to_string())
                            .collect()
                    })
                    .unwrap_or_default();
                if let Some(i) = t.attr("id").and_then(|i| i.parse().ok()) {
                    table_ids.push((i, tname.clone()));
                }
                let flag = |si: &Node, k: &str| matches!(si.attr(k), Some("1") | Some("true"));
                let style = t.child("tableStyleInfo").map(|si| {
                    (
                        si.attr("name").map(str::to_string),
                        [
                            flag(si, "showRowStripes"),
                            flag(si, "showColumnStripes"),
                            flag(si, "showFirstColumn"),
                            flag(si, "showLastColumn"),
                        ],
                    )
                });
                let dxfs: Vec<&str> = styles.table().dxfs.iter().map(|d| &**d).collect();
                tables.push(TableDef {
                    filter: afilter::read(&t, &dxfs),
                    style,
                    columns,
                    headers: t.attr("headerRowCount") != Some("0"),
                    name: tname,
                    sheet: idx,
                    rect,
                    totals: t.attr("totalsRowCount").is_some_and(|c| c != "0"),
                });
            }
        }
    }

    let mut cache_defs: Vec<slicers_xml::CacheDef> = Vec::new();
    for sc in slicers_xml::all(&wbx, "slicerCache") {
        let Some(path) = sc.attr("id").and_then(|i| by_id.get(i)) else {
            continue;
        };
        if let Some(d) = tree(zip, path)?.as_ref().and_then(slicers_xml::read_cache) {
            cache_defs.push(d);
        }
    }
    for sc in slicers_xml::all(&wbx, "timelineCacheRef") {
        let Some(path) = sc.attr("id").and_then(|i| by_id.get(i)) else {
            continue;
        };
        if let Some(d) = tree(zip, path)?
            .as_ref()
            .and_then(slicers_xml::read_timeline_cache)
        {
            cache_defs.push(d);
        }
    }
    let mut slicer_trees: Vec<(usize, Node)> = Vec::new();
    for (idx, p) in &slicer_parts {
        if let Some(n) = tree(zip, p)? {
            slicer_trees.push((*idx, n));
        }
    }

    let mut b = ModelBuilder::new();
    for fl in &ext_links {
        b.ext_link(
            &fl.key(),
            fl.absolute.as_deref().unwrap_or(&fl.target),
            fl.sheets.clone(),
            fl.names.clone(),
            fl.table.clone(),
        );
    }
    if date1904 {
        b.set_date_system(DateSystem::D1904);
    }

    if !compat {
        b.set_date_compat(false);
    }

    let mut aliases: std::collections::BTreeSet<String> = std::collections::BTreeSet::new();
    let table_names: Vec<String> = tables.iter().map(|t| t.name.clone()).collect();

    let prepared = |si: usize,
                    row: u32,
                    col: u32,
                    t: &str,
                    aliases: &mut std::collections::BTreeSet<String>| {
        let t = match tables.iter().find(|td| {
            td.sheet == si && write::display_name(&td.name) != td.name && td.rect.contains(row, col)
        }) {
            Some(td) => ftext::unqualify_table(t, &write::display_name(&td.name)),
            None => t.to_string(),
        };
        ftext::file_meaning(
            &ftext::dead_refs(
                &ftext::prepare(&ftext::ext_index(&t, &ext_keys), aliases),
                false,
            ),
            &table_names,
        )
    };
    for (si, sd) in sheets.iter_mut().enumerate() {
        for m in &mut sd.shared {
            m.plain = !opts.no_shared
                && tables.is_empty()
                && prepared(si, 0, 0, &m.raw, &mut aliases) == m.raw;
        }

        use rayon::prelude::*;
        let shared = &sd.shared;
        let prep = |aliases: &mut std::collections::BTreeSet<String>,
                    (row, col, f, _): &mut (u32, u32, Form, Option<Value>)| {
            if let Form::Member { master, dr, dc } = *f {
                if shared[master].plain {
                    return;
                }
                let t = ftext::shift_formula(&shared[master].raw, dr, dc);
                *f = Form::Plain(t);
            }
            match f {
                Form::Plain(t) | Form::Dynamic(t) | Form::Array(_, t) => {
                    *t = prepared(si, *row, *col, t, aliases);
                }
                Form::Member { .. } => {}
            }
        };
        if rayon::current_num_threads() > 1 {
            let named = sd
                .forms
                .par_iter_mut()
                .with_min_len(512)
                .fold(std::collections::BTreeSet::new, |mut a, x| {
                    prep(&mut a, x);
                    a
                })
                .reduce(std::collections::BTreeSet::new, |mut a, mut b| {
                    a.append(&mut b);
                    a
                });
            aliases.extend(named);
        } else {
            for x in &mut sd.forms {
                prep(&mut aliases, x);
            }
        }
    }
    let tab = wbx
        .child("bookViews")
        .and_then(|b| b.child("workbookView"))
        .and_then(|v| v.attr("activeTab"))
        .and_then(|t| t.parse::<usize>().ok())
        .unwrap_or(0);
    let mut ids: Vec<SheetId> = Vec::new();
    for (i, (s, (part, rel_id, sheet_id, state))) in sheets.iter().zip(sources).enumerate() {
        let state = match state.as_deref() {
            _ if i == tab => SheetState::Visible,
            Some("hidden") => SheetState::Hidden,
            Some("veryHidden") => SheetState::VeryHidden,
            _ => SheetState::Visible,
        };
        let kind = if s.chart {
            SheetKind::Chart
        } else {
            match s.macro_kind {
                1 => SheetKind::Macro,
                2 => SheetKind::MacroIntl,
                _ => SheetKind::Worksheet,
            }
        };
        let id = b
            .sheet(&s.name, kind, state)
            .map_err(|e| format!("sheet {}: {e}", s.name))?;
        package.sheets.push(SourceSheet {
            id,
            part,
            rel_id,
            sheet_id,
            cells: s.source_cells.clone(),
        });
        ids.push(id);
    }

    for (sd, &id) in sheets.iter_mut().zip(&ids) {
        let _ = b.constants(id, std::mem::take(&mut sd.consts));
    }
    for t in &tables {
        let spec = TableSpec {
            name: t.name.clone(),
            sheet: ids[t.sheet],
            rect: t.rect,
            headers: t.headers,
            totals: t.totals,
            columns: t.columns.clone(),
            style: t.style.clone(),
            filter: t.filter.clone(),
        };
        if let Err(e) = b.table(spec) {
            warnings.push(format!("table {}: {e}", t.name));
        }
    }
    if let Some(dn) = wbx.child("definedNames") {
        for d in dn.children("definedName") {
            let name = d.attr("name").unwrap_or("");
            let name = match name.strip_prefix("_xlnm.") {
                Some(n @ ("Auto_Open" | "Auto_Close" | "Auto_Activate" | "Auto_Deactivate")) => n,
                Some(n @ ("Print_Area" | "Print_Titles")) => n,
                Some(n @ ("_FilterDatabase" | "Criteria" | "Extract")) => n,
                Some(_) => continue,
                None => name,
            };
            let scope = d
                .attr("localSheetId")
                .and_then(|s| s.parse::<usize>().ok())
                .and_then(|i| ids.get(i).copied());
            let refers = format!(
                "={}",
                ftext::file_meaning(
                    &ftext::dead_refs(
                        &ftext::prepare(&ftext::ext_index(&d.text, &ext_keys), &mut aliases),
                        true
                    ),
                    &table_names,
                )
            );
            let mut spec = NameSpec::new(name, &refers, scope);
            spec.hidden = matches!(d.attr("hidden"), Some("1") | Some("true"));
            if matches!(d.attr("xlm"), Some("1") | Some("true")) {
                let function = matches!(d.attr("function"), Some("1") | Some("true"));
                spec.macro_type = Some(if function { 1 } else { 2 });
            }
            b.name(spec);
        }
    }

    for name in &aliases {
        b.name_alias(&format!("{}{name}", ftext::ALIAS), name);
    }

    b.style_table(styles.table().clone());
    for code in styles.defined_formats() {
        b.register_number_format(code);
    }

    for x in &styles.table().dxfs {
        if let Ok(x) = crate::xml::parse(x.as_bytes()) {
            let d = crate::styles::dxf_read(&x);
            if d.mask.number_format {
                b.register_number_format(&d.style.number_format);
            }
        }
    }
    if let Some(base) = styles.base() {
        b.base_style(base);
    }

    let mut blank: Vec<CellAddr> = Vec::new();
    let mut always: Vec<CellAddr> = Vec::new();
    for (sd, &id) in sheets.iter_mut().zip(&ids) {
        for (r, c, errors) in std::mem::take(&mut sd.mem_errs) {
            b.mem_errors(CellAddr::new(id, r, c), errors);
        }
        let masters: Vec<CellAddr> = sd
            .shared
            .iter()
            .map(|m| CellAddr::new(id, sd.forms[m.form].0, sd.forms[m.form].1))
            .collect();
        let no_result: std::collections::HashSet<(u32, u32)> =
            sd.uncached_arrays.iter().copied().collect();
        for (r, c, f, value) in std::mem::take(&mut sd.forms) {
            let addr = CellAddr::new(id, r, c);
            let res = match f {
                Form::Plain(t) => {
                    if t.contains("]:[") {
                        always.push(addr);
                    }
                    b.formula(addr, &t, FormulaKind::Plain, value)
                }
                Form::Member { master, dr, dc } => {
                    let text = ftext::shift_formula(&sd.shared[master].raw, dr, dc);
                    let kind = FormulaKind::SharedMember {
                        master: masters[master],
                    };
                    b.formula(addr, &text, kind, value)
                }
                Form::Dynamic(t) => {
                    if no_result.contains(&(r, c)) {
                        blank.push(addr);
                    }
                    b.formula(addr, &t, FormulaKind::Dynamic, None)
                }
                Form::Array(rect, t) => {
                    if no_result.contains(&(r, c)) {
                        blank.push(addr);
                    }
                    b.formula(addr, &t, FormulaKind::Array(rect), None)
                }
            };
            if let Err(e) = res {
                warnings.push(format!(
                    "{}!{}{}: formula refused: {e}",
                    sd.name,
                    xlcalc_core::address::col_to_letters(c),
                    r + 1
                ));
            }
        }
    }
    for (sd, &id) in sheets.iter().zip(&ids) {
        for (rect, ri, ci) in &sd.data_tables {
            let whole = Rect::new(
                rect.r0.saturating_sub(1),
                rect.c0.saturating_sub(1),
                rect.r1,
                rect.c1,
            );
            let at = |x: &Option<TableInputDef>| {
                x.map(|(r, c, deleted)| match deleted {
                    true => TableInput::Deleted,
                    false => TableInput::Cell(CellAddr::new(id, r, c)),
                })
            };
            b.data_table(DataTableSpec {
                sheet: id,
                rect: whole,
                row_input: at(ri),
                col_input: at(ci),
            });
        }
        if let Some(sp) = &sd.sparks {
            sparks::read(&mut b, id, sp);
        }
        if let Some(sc) = &sd.scenarios {
            b.scenarios(id, sc.clone());
        }

        for &(c0, c1, s) in &sd.col_styles {
            let rect = Rect::new(0, c0, SHEET_ROWS - 1, c1);
            if let Some(st) = styles.style_of(s) {
                if st.with_number_format("General") != *b.model().base_style() {
                    b.style_with(id, rect, &|x| Style {
                        number_format: x.number_format.clone(),
                        ..st.clone()
                    });
                }
            }
            if let Some(code) = styles.format_of(s) {
                b.number_format_stored(id, rect, &code);
            }
        }

        for (&r, &s) in &sd.row_styles {
            let style = styles
                .style_of(s)
                .map_or_else(|| b.model().base_style().clone(), Clone::clone);
            let code = styles.format_of(s);
            let code = code.as_deref().unwrap_or("General");
            b.row_style(id, r, &style.with_number_format(code));
        }
        merges::apply(&mut b, id, &sd.merged);
        dvs::apply(&mut b, id, &sd.dvs);
        cfs::apply(&mut b, id, &sd.cfs);
        hyperlinks::apply(&mut b, id, &sd.links);
        notesxml::apply(&mut b, id, &sd.notes);
        for (r, c, rich) in &sd.rich {
            let phonetic = rich.phonetic.as_ref().and_then(|p| styles.phonetic(p));
            b.rich_text(CellAddr::new(id, *r, *c), &rich.runs, phonetic);
        }
        for &(r, h8) in &sd.row_heights {
            b.row_height_h8(id, r, h8);
        }
        for &r in &sd.hidden_rows {
            let _ = b.hide_row(id, r);
        }
        if let Some(px) = sd.default_col_px {
            b.standard_col_px(id, px);
        } else if let Some(cch) = sd.base_col_width.filter(|_| !from_xls) {
            b.base_col_width(id, cch);
        }

        let biff = sd.base_col_width.filter(|_| from_xls);
        let std = b.model().sheet_std_px(id);
        let font_px = b.model().standard_px();
        let mut under = false;
        if let Some(cch) = biff {
            let px = match cch {
                8 => font_px,
                cch => b.model().biff_col_width_px(cch as u16),
            };

            let before_end = sd.default_col_px.and_then(|_| {
                let end = sd.cols.iter().rev().find(|c| c.1 == 255)?;
                Some(end.0)
            });
            let cols = if px != font_px { Some(256) } else { before_end };
            if let Some(cols) = cols {
                b.default_columns(id, cols, px, px != std);
                under = true;
            }
        }
        for &(c0, c1, px, user, best, hidden) in &sd.cols {
            let px = px.unwrap_or_else(|| b.model().sheet_std_px(id));

            if c0 == 0 && c1 == 16_383 && px != 0 && !user && !best && !hidden {
                b.standard_col_px(id, px);
                continue;
            }

            if under && px == font_px && !user && !best && !hidden {
                continue;
            }
            let user = user || biff.is_some() && (hidden || px != std);
            let w = xlcalc_model::view::ColWidth { px, user, best };
            b.column_record(id, c0, c1, w, hidden);
        }
        if let Some(l) = &sd.lines {
            l.apply(&mut b, id);
        }
    }
    for (sd, &id) in sheets.iter().zip(&ids) {
        let mut cells = sd.styles.clone();
        cells.sort_unstable();
        let mut i = 0;
        while i < cells.len() {
            let (r, c, s) = cells[i];
            let mut j = i;

            let over = sd.line_styled(r, c);
            while j + 1 < cells.len()
                && cells[j + 1].0 == r
                && cells[j + 1].1 == cells[j].1 + 1
                && cells[j + 1].2 == s
                && sd.line_styled(r, cells[j + 1].1) == over
            {
                j += 1;
            }
            let rect = Rect::new(r, c, r, cells[j].1);

            if let Some(st) = styles.style_of(s) {
                if over || st.with_number_format("General") != *b.model().base_style() {
                    b.style_with(id, rect, &|x| Style {
                        number_format: x.number_format.clone(),
                        ..st.clone()
                    });
                }
            }
            let code = styles.format_of(s);
            if let Some(code) = code.or_else(|| over.then(|| "General".to_string())) {
                b.number_format_stored(id, rect, &code);
            }
            i = j + 1;
        }

        for &(r, c, s) in &sd.styles {
            if styles.quote_prefix(s) {
                b.apostrophe(CellAddr::new(id, r, c));
            }
        }
    }
    {
        let plan = b.plan_mut();
        if let Some(c) = calc {
            if c.attr("iterate") == Some("1") {
                plan.iterate = Some(Iterate {
                    count: c
                        .attr("iterateCount")
                        .and_then(|s| s.parse().ok())
                        .unwrap_or(100),
                    delta: c
                        .attr("iterateDelta")
                        .and_then(|s| s.parse().ok())
                        .unwrap_or(0.001),
                });
            }
            plan.precision_as_displayed = c.attr("fullPrecision") == Some("0");
        }

        plan.manual = calc.is_some_and(|c| c.attr("calcMode") == Some("manual"));
        (plan.kept, plan.calc_id) = calcprops::load_decision(&wbx, from_xls);
        plan.uncached_arrays = blank;
        plan.always_recalc = always;
    }
    b.set_calc_on_save(!calc.is_some_and(|c| matches!(c.attr("calcOnSave"), Some("0" | "false"))));

    let active = ids.get(tab).copied().or_else(|| ids.first().copied());
    if let Some(id) = active {
        if let Err(e) = b.set_active_sheet(id) {
            warnings.push(format!("active sheet: {e}"));
        }
        if ids.get(tab) == Some(&id) {
            package.active = Some((b.model().active_sheet(), id));
        }
    }
    let mut pivot_defs_sheets = Vec::new();
    std::mem::swap(&mut pivot_defs_sheets, &mut pivot_defs);

    for (i, bytes) in zip.big.finish(&mut zip.zip)? {
        package.fill(i, bytes);
    }
    for s in &package.sheets {
        if let Some(d) = drawings::read_sheet_drawing(b.model(), s.id, &package, &s.part) {
            let links: Vec<_> = d
                .shapes
                .iter()
                .filter_map(|sh| Some((sh.id, sh.props.hlink.clone()?)))
                .collect();
            b.drawing(s.id, d);
            for (shape, l) in links {
                b.hyperlink(
                    s.id,
                    xlcalc_model::hyperlink::Hyperlink {
                        id: 0,
                        rect: Rect::cell(0, 0),
                        address: l.address,
                        sub_address: l.sub_address,
                        screen_tip: l.screen_tip,
                        name: None,
                        shape: Some(shape),
                    },
                );
            }
        }
    }

    for (&id, sd) in ids.iter().zip(&sheets) {
        if let Some(f) = &sd.auto_filter {
            b.range_filter(id, f.clone());
        }
        if sd.filter_mode {
            b.filter_mode(id);
        }
    }
    for f in slicers_xml::files(
        &ids,
        &cache_defs,
        &slicer_trees,
        &table_ids,
        &pivot_defs_sheets,
    ) {
        b.slicer_file(f);
    }
    let vba = part(zip, "xl/vbaProject.bin").map(|raw| VbaPart {
        project: xlcalc_vbaproject::VbaProject::parse(raw.clone()),
        raw,
        workbook_code_name: wbpr.and_then(|p| p.attr("codeName")).map(str::to_string),
        sheet_code_names: sheet_code_names.clone(),
    });
    let built = b.finish();
    for (at, e) in &built.refused {
        let name = built.model.sheet(at.sheet).map_or("", |s| s.name.as_str());
        warnings.push(format!(
            "{name}!{}{}: formula refused: {e}",
            xlcalc_core::address::col_to_letters(at.col),
            at.row + 1
        ));
    }
    for (name, e) in &built.refused_names {
        warnings.push(format!("name {name}: {e}"));
    }
    Ok(Loaded {
        built,
        deferred: Deferred {
            ids,
            defs: pivot_defs_sheets,
            styles,
        },
        warnings,
        vba,
        sheet_code_names,
        package,
        ext_links,
    })
}

pub fn display_formula(text: &str, book: &str) -> String {
    text.replace(ftext::ALIAS, &format!("{book}!"))
        .replace(ftext::UDF, "")
        .replace(ftext::BARE_TABLE, "")
}

pub fn read_file(path: &std::path::Path, opts: &ReadOptions) -> Result<Loaded, String> {
    let bytes = std::fs::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
    read(bytes, opts)
}

#[cfg(test)]
mod tests {
    use super::file_number;
    use crate::strict::from_iso;
    use xlcalc_core::{Value, XlError};

    #[test]
    fn sheet_data_read_on_all_cores_matches_file_order() {
        use super::{read_sheet, CellCtx, Form, Rich};
        use std::fmt::Write as _;
        let mut x = String::from(
            "<worksheet><cols><col min=\"3\" max=\"3\" style=\"4\"/></cols><sheetData>",
        );
        for r in 1..=3000u32 {
            let attrs = match r % 7 {
                0 => " customFormat=\"1\" s=\"2\"",
                1 => " hidden=\"1\"",
                2 => " customHeight=\"1\" ht=\"20.5\"",
                _ => "",
            };
            if r % 97 == 0 {
                let _ = write!(x, "<row{attrs}>");
            } else {
                let _ = write!(x, "<row r=\"{r}\"{attrs}>");
            }
            let _ = write!(x, "<c r=\"A{r}\"><v>{r}</v></c>");
            let cell = match r % 11 {
                0 => "<c t=\"s\"><v>1</v></c>".to_string(),
                1 => "<c t=\"inlineStr\"><is><t>in</t></is></c>".to_string(),
                2 => "<c t=\"str\"><f>\"a\"&amp;\"b\"</f><v>ab</v></c>".to_string(),
                3 => "<c t=\"b\" s=\"3\"><v>1</v></c>".to_string(),
                4 => "<c t=\"e\"><v>#N/A</v></c>".to_string(),
                5 => "<c t=\"d\"><v>zz</v></c>".to_string(),
                6 => "<c t=\"d\"><v>2020-01-02</v></c>".to_string(),
                7 => format!("<c r=\"B{r}\"><f t=\"shared\" ref=\"B{r}:B{}\" si=\"{}\">A{r}*2</f><v>1</v></c>", r + 3, r % 4),
                8 | 9 => format!("<c r=\"B{r}\"><f t=\"shared\" si=\"{}\"/><v>2</v></c>", r % 5),
                _ => format!("<c r=\"B{r}\" t=\"s\"><v>0</v></c>"),
            };
            x.push_str(&cell);
            match r % 500 {
                3 => {
                    let _ = write!(
                        x,
                        "<c r=\"D{r}\" cm=\"1\"><f t=\"array\" ref=\"D{r}:D{}\">A{r}:A{}</f></c>",
                        r + 1,
                        r + 1
                    );
                }
                4 => {
                    let _ = write!(
                        x,
                        "<c r=\"D{r}\"><f t=\"array\" ref=\"D{r}\">SUM(A1:A2)</f><v>3</v></c>"
                    );
                }
                5 => {
                    let _ = write!(
                        x,
                        "<c r=\"E{r}\"><f t=\"dataTable\" ref=\"E{r}:E{}\" r1=\"A1\"/><v>1</v></c>",
                        r + 2
                    );
                }
                6 => {
                    let _ = write!(
                        x,
                        "<c r=\"E{r}\"><f t=\"dataTable\" ref=\"E{r}\"/><v>1</v></c>"
                    );
                }
                _ => {}
            }
            x.push_str("<c><v>7</v></c></row>");
        }
        x.push_str("</sheetData></worksheet>");
        let outside = x.replacen("<c r=\"A40\">", "<c r=\"A41\">", 1);
        let shared = vec![
            ("s0".to_string(), Rich::default()),
            ("s1".to_string(), Rich::default()),
        ];
        let dynamic_cm = [false, true];
        let cx = CellCtx {
            date1904: false,
            compat: false,
            shared: &shared,
            dynamic_cm: &dynamic_cm,
            name: "S",
        };
        let print = |xml: &str| {
            let n = crate::xml::parse(xml.as_bytes()).unwrap();
            let mut w = Vec::new();
            let sd = read_sheet(&n, None, &cx, &mut w);
            let mut o = format!(
                "{w:?}
{:?}
{:?}
{:?}
{:?}
",
                sd.styles, sd.row_styles, sd.hidden_rows, sd.row_heights
            );
            let _ = writeln!(
                o,
                "{:?}
{:?}
{:?}
{:?}",
                sd.consts, sd.uncached_arrays, sd.data_tables, sd.mem_errs
            );
            let _ = writeln!(
                o,
                "{:?}",
                sd.rich.iter().map(|r| (r.0, r.1)).collect::<Vec<_>>()
            );
            for (r, c, f, v) in &sd.forms {
                let f = match f {
                    Form::Plain(t) => format!("plain {t}"),
                    Form::Dynamic(t) => format!("dynamic {t}"),
                    Form::Array(a, t) => format!("array {a:?} {t}"),
                    Form::Member { master, dr, dc } => format!("member {master} {dr} {dc}"),
                };
                let _ = writeln!(o, "{r} {c} {f} {v:?}");
            }
            for m in &sd.shared {
                let _ = writeln!(o, "{} {} {} {}", m.raw, m.form, m.plain, m.has_members);
            }
            (o, sd.forms.len(), w.len())
        };
        let pool = |n: usize| {
            rayon::ThreadPoolBuilder::new()
                .num_threads(n)
                .build()
                .unwrap()
        };
        for xml in [&x, &outside] {
            let one = pool(1).install(|| print(xml));
            let four = pool(4).install(|| print(xml));
            assert!(
                one.1 > 900 && one.2 > 100,
                "{} forms, {} warnings",
                one.1,
                one.2
            );
            assert!(one.0 == four.0, "the reads differ");
        }
    }

    fn sheet_dump(sd: &super::SheetData, w: &[String]) -> String {
        use super::Form;
        use std::fmt::Write as _;
        let mut o = format!(
            "{w:?}\n{:?}\n{:?}\n{:?}\n{:?}\n",
            sd.styles, sd.row_styles, sd.hidden_rows, sd.row_heights
        );
        let _ = writeln!(
            o,
            "{:?}\n{:?}\n{:?}\n{:?}",
            sd.consts, sd.uncached_arrays, sd.data_tables, sd.mem_errs
        );
        let _ = writeln!(
            o,
            "{:?}",
            sd.rich
                .iter()
                .map(|r| (r.0, r.1, format!("{:?} {:?}", r.2.runs, r.2.phonetic)))
                .collect::<Vec<_>>()
        );
        if let Some(l) = &sd.lines {
            let _ = writeln!(o, "{:?} {:?}", l.row_tags, l.row_levels);
        }
        for (r, c, f, v) in &sd.forms {
            let f = match f {
                Form::Plain(t) => format!("plain {t}"),
                Form::Dynamic(t) => format!("dynamic {t}"),
                Form::Array(a, t) => format!("array {a:?} {t}"),
                Form::Member { master, dr, dc } => format!("member {master} {dr} {dc}"),
            };
            let _ = writeln!(o, "{r} {c} {f} {v:?}");
        }
        for m in &sd.shared {
            let _ = writeln!(o, "{} {} {} {}", m.raw, m.form, m.plain, m.has_members);
        }
        o
    }

    #[test]
    fn sheet_rows_read_from_text_match_the_tree() {
        use super::{read_sheet, read_sheet_rows, CellCtx, Rich};
        let mut seed = 99u64;
        let mut next = |m: u64| {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 33) % m
        };
        let shared = vec![
            ("s0".to_string(), Rich::default()),
            ("s1".to_string(), Rich::default()),
        ];
        let dynamic_cm = [false, true];
        let cx = CellCtx {
            date1904: false,
            compat: false,
            shared: &shared,
            dynamic_cm: &dynamic_cm,
            name: "S",
        };
        let pool = |n: usize| {
            rayon::ThreadPoolBuilder::new()
                .num_threads(n)
                .build()
                .unwrap()
        };

        let both = |xml: &str| {
            let tree = {
                let n = crate::xml::parse(xml.as_bytes()).unwrap();
                let mut w = Vec::new();
                let sd = read_sheet(&n, None, &cx, &mut w);
                sheet_dump(&sd, &w)
            };
            let a = xml.find("<x:sheetData").unwrap();
            let b = xml.rfind("</x:sheetData>").unwrap() + "</x:sheetData>".len();
            let inner = crate::rawxml::split_ranges(&xml[a..b]).unwrap();
            let rows: Vec<&str> = inner
                .kids
                .iter()
                .filter(|(n, _)| n == "row")
                .map(|(_, r)| &xml[a + r.start..a + r.end])
                .collect();
            let mut n = crate::xml::parse(xml.as_bytes()).unwrap();
            for k in &mut n.kids {
                if k.name == "sheetData" {
                    k.kids.retain(|r| r.name != "row");
                }
            }
            let mut w = Vec::new();
            let text = read_sheet_rows(&n, &rows, &cx, &mut w).map(|sd| sheet_dump(&sd, &w));
            (tree, text)
        };
        let quote = |q: bool, k: &str, v: &str| {
            if q {
                format!(" {k}='{v}'")
            } else {
                format!(" {k}=\"{v}\"")
            }
        };
        for round in 0..40 {
            let mut x = String::from(
                "<x:worksheet xmlns:x=\"urn:x\"><x:cols><x:col min=\"3\" max=\"3\" style=\"4\"/></x:cols><x:sheetData xmlns:y=\"urn:y\">",
            );
            let mut r = 0u32;
            for _ in 0..300 {
                r += 1 + next(3) as u32;

                let place = match next(40) {
                    0 => String::new(),
                    1 => quote(false, "r", "0"),
                    2 => quote(false, "r", &(r / 2).to_string()),
                    _ => quote(next(2) == 0, "r", &r.to_string()),
                };
                let mut attrs = vec![place];
                match next(9) {
                    0 => attrs.push(" customFormat=\"1\" s=\"2\"".into()),
                    1 => attrs.push(" hidden='1'".into()),
                    2 => attrs.push(" customHeight=\"true\" ht=\"20.5\"".into()),
                    3 => attrs.push(format!(" outlineLevel=\"{}\"", next(9))),
                    4 => attrs.push(" y:outlineLevel=\"2\" xmlns:z=\"urn:z\"".into()),
                    _ => {}
                }
                if next(2) == 0 {
                    attrs.reverse();
                }
                let pre = if next(5) == 0 { "x:" } else { "" };
                x.push_str(&format!("<{pre}row{}>", attrs.concat()));
                if next(15) == 0 {
                    x.push_str("<!-- c --><other><c r=\"Z1\"><v>9</v></c></other>\r\n");
                }
                let mut col = 0u32;
                for _ in 0..next(6) {
                    col += 1 + next(2) as u32;
                    let at = match next(12) {
                        0 => String::new(),
                        1 => quote(false, "r", &format!("B{}", r + 1)),
                        _ => quote(
                            next(2) == 0,
                            "r",
                            &format!("{}{r}", (b'A' + col as u8 % 26) as char),
                        ),
                    };
                    let s = match next(4) {
                        0 => quote(false, "s", "3"),
                        1 => quote(true, "s", " 5"),
                        _ => String::new(),
                    };
                    let cp = if next(6) == 0 { "x:" } else { "" };
                    let body: (String, String) = match next(24) {
                        0 => ("".into(), "<v>1&#x32;3</v>".into()),
                        1 => (" t=\"s\"".into(), "<v> 1 </v>".into()),
                        2 => (" t='inlineStr'".into(), "<is><t>i&amp;n</t></is>".into()),
                        3 => (
                            " t=\"inlineStr\"".into(),
                            "<is><r><rPr><b/></rPr><t xml:space=\"preserve\"> a </t></r><r><t>b</t></r></is>".into(),
                        ),
                        4 => (" t=\"inlineStr\"".into(), "<is/>".into()),
                        5 => (
                            " t=\"str\"".into(),
                            "<f>\"a\"&amp;\"b\"&#10;&#13;\r\n</f><v>a\r\nb</v>".into(),
                        ),
                        6 => (" t=\"b\"".into(), "<v><![CDATA[1]]></v>".into()),
                        7 => (" t=\"e\"".into(), "<v>#N/A</v>".into()),
                        8 => (" t=\"d\"".into(), "<v>zz</v>".into()),
                        9 => (" t=\"d\"".into(), "<v>2020-01-02T00:00:00</v>".into()),
                        10 => (
                            "".into(),
                            format!(
                                "<f t=\"shared\" ref=\"B{r}:B{}\" si=\"{}\">A{r}*2</f><v>1</v>",
                                r + 3,
                                next(4)
                            ),
                        ),
                        11 => ("".into(), format!("<f si='{}' t='shared'/><v>2</v>", next(5))),
                        12 => (
                            "".into(),
                            format!("<{cp}f t=\"shared\" si=\"{}\"></{cp}f>", next(5)),
                        ),
                        13 => (
                            " cm=\"1\"".into(),
                            format!("<f t=\"array\" ref=\"Q{r}:Q{}\">A1:A2</f>", r + 1),
                        ),
                        14 => ("".into(), "<f t=\"array\">SUM(A1:A2)</f><v>3</v>".into()),
                        15 => (
                            "".into(),
                            format!("<f t=\"dataTable\" ref=\"E{r}:E{}\" dt2D=\"1\" r1=\"A1\" r2=\"B1\" del2=\"1\"/><v>1</v>", r + 2),
                        ),
                        16 => ("".into(), "<f t=\"dataTable\" ref=\"E1\"/><v>1</v>".into()),
                        17 => ("".into(), "<v>1</v><v>2</v><f>1+1</f><f>2+2</f>".into()),
                        18 => ("".into(), "<v>4<x>5</x>6</v>".into()),
                        19 => ("".into(), "<v/>".into()),
                        20 => ("".into(), "<f/>".into()),
                        21 => ("".into(), "<extLst><v>8</v></extLst><v>7</v>".into()),
                        22 => (
                            "".into(),
                            "<f xlcMemErr=\"0:7\" aca='1'>A1 &lt; 2</f><v>0</v>".into(),
                        ),
                        _ => ("".into(), format!("<{cp}v>{}.5</{cp}v>", next(1000))),
                    };
                    let (t, kids) = body;
                    let tag = format!("<{cp}c{at}{s}{t}");
                    if kids.is_empty() || next(30) == 0 {
                        x.push_str(&format!("{tag}/>"));
                    } else {
                        x.push_str(&format!("{tag}>{kids}</{cp}c>"));
                    }
                    if next(10) == 0 {
                        x.push_str("\r\n  ");
                    }
                }
                x.push_str(&format!("</{pre}row>"));
            }
            x.push_str("<y:extra a=\"1\"/></x:sheetData></x:worksheet>");
            for threads in [1, 4] {
                let (tree, text) = pool(threads).install(|| both(&x));
                assert_eq!(
                    Some(&tree),
                    text.as_ref(),
                    "round {round}, {threads} threads"
                );
            }
        }

        for bad in [
            "<row r=\"1\"><c r=\"A1\"><v>&bad;</v></c></row>",
            "<row r=\"1\"><c r=\"A1\" r=\"B1\"><v>1</v></c></row>",
            "<row r=\"1\"><c r=\"A1\"><v>1</f></c></row>",
            "<row r=\"1\" s=\"1><c/></row>",
        ] {
            assert!(crate::xml::parse(bad.as_bytes()).is_err(), "{bad}");
            let x = format!("<worksheet><sheetData>{bad}</sheetData></worksheet>");
            let n = crate::xml::parse(b"<worksheet><sheetData/></worksheet>").unwrap();
            let a = x.find("<row").unwrap();
            let rows = [&x[a..a + bad.len()]];
            let mut w = Vec::new();
            assert!(
                read_sheet_rows(&n, &rows, &cx, &mut w).is_none(),
                "{bad} read"
            );
        }
    }

    #[test]
    fn sheet_read_while_inflated_matches_the_whole_part() {
        use super::{read_sheet_rows, stream_sheet, CellCtx, Rich};
        use std::fmt::Write as _;
        let mut seed = 7u64;
        let mut next = |m: u64| {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 33) % m
        };
        let shared = vec![
            ("s0".to_string(), Rich::default()),
            ("s1".to_string(), Rich::default()),
        ];
        let dynamic_cm = [false, true];
        let cx = CellCtx {
            date1904: false,
            compat: false,
            shared: &shared,
            dynamic_cm: &dynamic_cm,
            name: "S",
        };
        let mut x = String::from(
            "\u{feff}<?xml version=\"1.0\"?>\r\n<x:worksheet xmlns:x=\"urn:x\"><x:sheetPr codeName=\"S\"/><x:cols><x:col min=\"3\" max=\"3\" style=\"4\"/></x:cols>\r\n<x:sheetData><y:extra a=\"1\"/>",
        );
        for r in 1..=30000u32 {
            let attrs = match r % 7 {
                0 => " customFormat=\"1\" s=\"2\"",
                1 => " hidden=\"1\" outlineLevel=\"2\"",
                2 => " customHeight=\"1\" ht=\"20.5\"",
                _ => "",
            };
            if r % 97 == 0 {
                let _ = write!(x, "<x:row{attrs}>");
            } else {
                let _ = write!(x, "<x:row r=\"{r}\"{attrs}>");
            }
            let _ = write!(x, "<x:c r=\"A{r}\"><x:v>{r}</x:v></x:c>");
            let _ = match r % 9 {
                0 => write!(x, "<c t=\"s\"><v>1</v></c>"),
                1 => write!(x, "<c t=\"inlineStr\"><is><t>é€😀 &amp; &#x1F600;</t></is></c>"),
                2 => write!(x, "<c t=\"str\"><f>\"a\"&amp;\"b\"</f><v>ab</v></c>"),
                3 => write!(x, "<c r=\"B{r}\"><f t=\"shared\" ref=\"B{r}:B{}\" si=\"{}\">A{r}*2</f><v>1</v></c>", r + 3, r % 4),
                4 | 5 => write!(x, "<c r=\"B{r}\"><f t=\"shared\" si=\"{}\"/><v>2</v></c>", r % 5),
                6 => write!(x, "<c t=\"e\" s=\"3\"><v>#N/A</v></c><!-- é --><c><v>8</v></c>"),
                _ => write!(x, "<c r=\"B{r}\" t=\"s\"><v>0</v></c>\r\n"),
            };
            x.push_str("<c><v>7</v></c></x:row>");
        }
        x.push_str("<y:extra b=\"2\"/></x:sheetData><x:mergeCells count=\"1\"><x:mergeCell ref=\"A1:B2\"/></x:mergeCells></x:worksheet>");
        assert!(x.len() > 2 << 20);

        let whole = |x: &str| match crate::xml::parse_sheet(x.as_bytes()) {
            Err(e) => format!("error {e}"),
            Ok((sx, rows)) => {
                let mut w = Vec::new();
                match read_sheet_rows(&sx, &rows, &cx, &mut w) {
                    Some(sd) => format!("{sx:?}\n{}", sheet_dump(&sd, &w)),
                    None => "refused".into(),
                }
            }
        };
        let mut streamed = |x: &str| {
            let b = x.as_bytes();
            let mut pieces = Vec::new();
            let mut at = 0;
            while at < b.len() {
                let n = match next(4) {
                    0 => 1 + next(7) as usize,
                    1 => 1 + next(5000) as usize,
                    _ => 1 + next(400_000) as usize,
                };
                let to = (at + n).min(b.len());
                pieces.push(b[at..to].to_vec());
                at = to;
            }
            let st = crate::bigparts::Stream::of(pieces);
            let (bytes, read) = stream_sheet(&st, &cx, true).unwrap();
            assert!(bytes == b, "the part's bytes");
            read.map(|(sx, sd, w)| format!("{sx:?}\n{}", sheet_dump(&sd, &w)))
        };
        let pool = rayon::ThreadPoolBuilder::new()
            .num_threads(4)
            .build()
            .unwrap();
        pool.install(|| {
            for round in 0..3 {
                let got = streamed(&x);
                assert!(got.is_some(), "round {round}: read while inflated");
                assert!(got.unwrap() == whole(&x), "round {round}: the reads differ");
            }
            let cases = [
                x.replacen("<x:row r=\"40\"", "<x:row r=\"38\"", 1),
                x.replacen("<x:c r=\"A40\">", "<x:c r=\"A41\">", 1),
                x.replacen(
                    "<x:cols><x:col min=\"3\" max=\"3\" style=\"4\"/></x:cols>",
                    "",
                    1,
                )
                .replacen(
                    "<x:mergeCells",
                    "<x:cols><x:col min=\"3\" max=\"3\" style=\"4\"/></x:cols><x:mergeCells",
                    1,
                ),
                x.replacen("<v>#N/A</v>", "<v><![CDATA[</x:sheetData>]]></v>", 1),
                x.replacen("<x:c r=\"A50\"><x:v>50", "<x:c r=\"A50\"><x:v>&bad;50", 1),
            ];
            for (i, c) in cases.iter().enumerate() {
                assert!(streamed(c).is_none(), "case {i}: read while inflated");
            }
        });
    }

    #[test]
    fn rect_index_agrees_with_testing_each_rectangle() {
        use super::RectIndex;
        use xlcalc_core::address::Rect;
        let mut x = 12345u64;
        let mut next = |m: u64| {
            x = x
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            ((x >> 33) % m) as u32
        };
        for count in [0usize, 3, 9, 60] {
            let rects: Vec<Rect> = (0..count)
                .map(|_| {
                    let (r0, c0) = (next(40), next(12));

                    Rect::new(r0, c0, r0 + next(9), c0 + next(5))
                })
                .collect();
            let index = RectIndex::new(rects.iter().copied());
            for r in 0..60 {
                for c in 0..20 {
                    assert_eq!(
                        index.contains(r, c),
                        rects.iter().any(|a| a.contains(r, c)),
                        "{count} rects, ({r}, {c})"
                    );
                }
            }
        }
    }

    #[test]
    fn file_numbers() {
        let n = |t: &str| match file_number(t) {
            Some(Value::Number(x)) => Some(x.to_bits()),
            Some(Value::Error(e)) if e == XlError::NULL => Some(u64::MAX),
            _ => None,
        };
        assert_eq!(n(" 2.5 "), Some(2.5f64.to_bits()));
        assert_eq!(n("1.797693134862316e+308"), Some(u64::MAX));
        assert_eq!(n("2.225073858507201e-308"), Some(0));
        assert_eq!(
            n("2.2250738585072014e-308"),
            Some(f64::MIN_POSITIVE.to_bits())
        );
        assert_eq!(n("x"), None);
    }

    #[test]
    fn iso_dates() {
        assert_eq!(from_iso("2026-10-30", false, true), Some(46_325.0));
        assert_eq!(from_iso("1900-03-01", false, true), Some(61.0));
        assert_eq!(from_iso("1900-02-28", false, true), Some(59.0));
        assert_eq!(from_iso("1900-01-01", false, true), Some(1.0));
        assert_eq!(from_iso("2026-10-30", true, true), Some(46_325.0 - 1462.0));
        assert_eq!(from_iso("2026-10-30T12:00:00", false, true), Some(46_325.5));
        assert_eq!(from_iso("06:00:00", false, true), Some(0.25));
        assert_eq!(from_iso("nonsense", false, true), None);
    }
}
