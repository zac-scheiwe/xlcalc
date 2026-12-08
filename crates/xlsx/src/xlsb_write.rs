use crate::package::{dir_of, resolve, Package};
use crate::xlsb_enc::{self as enc, NameEnt, State, TableEnt};
use crate::xlsb_pivot as pivot;
use crate::xlsb_rec::{Recs, P};
use crate::xml::{self, Node};
use crate::{parse_cell, parse_rect, si_text};
use std::io::Write as _;
use xlcalc_model::token_classes::FormulaContext;

mod ext;

const REL: &str = "http://schemas.openxmlformats.org/officeDocument/2006/relationships";
const PKG_REL: &str = "http://schemas.openxmlformats.org/package/2006/relationships";

struct CacheIn {
    id: u32,
    def: Node,
    records: Option<Node>,
    part: String,
}

struct PivotIn {
    cache: usize,
    node: Node,
}

struct SheetIn {
    name: String,
    sheet_id: u32,
    state: u32,
    node: Node,

    tables: Vec<usize>,

    pivots: Vec<usize>,

    drawing: Option<String>,

    slicers: Vec<Node>,

    slicer_rels: Vec<(String, usize, bool)>,

    timelines: Vec<Vec<u8>>,

    timeline_rels: Vec<(String, usize)>,
    chart: bool,

    macro_kind: u8,

    links: std::collections::HashMap<String, String>,

    notes: Vec<crate::notesxml::NoteDef>,
    vml: Option<Vec<u8>>,

    rows: Option<Vec<RowOut>>,
}

struct TableIn {
    node: Node,
    ent: TableEnt,

    formulas: Vec<ColumnFormulas>,
}

#[derive(Default)]
struct ColumnFormulas {
    calculated: Option<(u8, Vec<u8>)>,
    totals: Option<(u8, Vec<u8>)>,
}

fn table_formulas(
    t: &TableIn,
    ctx: &Ctx<'_>,
    st: &mut State,
    warnings: &mut Vec<String>,
) -> Vec<ColumnFormulas> {
    let n = &t.node;
    let Some(d) = n.attr("ref").and_then(parse_rect) else {
        return Vec::new();
    };
    let headers = num(n, "headerRowCount").unwrap_or(1.0) as u32;
    let columns = n
        .child("tableColumns")
        .map(|c| c.children("tableColumn").collect::<Vec<_>>())
        .unwrap_or_default();
    let mut out = Vec::new();
    for (i, c) in columns.into_iter().enumerate() {
        let col = d.c0 + i as u32;
        let mut one = |key: &str, row: u32| {
            let f = c.child(key)?;
            let (array, context) = if flag(f, "array") {
                (2, FormulaContext::Array)
            } else {
                (0, FormulaContext::Cell)
            };
            (st.row, st.col) = (row, col);
            let sheet = Some(t.ent.sheet);
            match enc::encode(ctx.sheets, ctx.tables, st, sheet, f.text.trim(), context) {
                Ok(x) => Some((array, x.parsed())),
                Err(e) => {
                    warnings.push(format!("table {}: {key} not written: {e}", t.ent.names[0]));
                    None
                }
            }
        };
        out.push(ColumnFormulas {
            calculated: one("calculatedColumnFormula", d.r0 + headers),
            totals: one("totalsRowFormula", d.r1),
        });
    }
    out
}

fn rd_xml(pkg: &Package, name: &str) -> Result<Node, String> {
    let b = pkg
        .part(name)
        .ok_or_else(|| format!("missing part {name}"))?;
    xml::parse_big(b).map_err(|e| format!("{name}: {e}"))
}

fn num(n: &Node, key: &str) -> Option<f64> {
    n.attr(key).and_then(|v| v.parse().ok())
}

fn flag(n: &Node, key: &str) -> bool {
    matches!(n.attr(key), Some("1" | "true"))
}

fn xf_ixfe(c: &Node) -> u32 {
    c.attr("s").and_then(|v| v.parse().ok()).unwrap_or(0)
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) enum V {
    None,
    Num(f64),
    Bool(bool),
    Err(u8),
    Str(String),
    Sst(u32),

    BadErr(String),
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) enum FormOut {
    None,

    Other,

    Normal(String),

    Array(String, Option<crate::Rect>),

    DataTable {
        rect: Option<crate::Rect>,
        r1: Option<(u32, u32)>,
        r2: (u32, u32),
        fl: u8,
    },
}

#[derive(Clone, Debug, PartialEq)]
pub(crate) struct CellOut {
    pub(crate) col: u32,
    pub(crate) xf: u32,
    pub(crate) val: V,
    pub(crate) cm: Option<u32>,
    pub(crate) f: FormOut,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub(crate) struct RowOut {
    pub(crate) r: u32,
    pub(crate) ht: Option<f64>,
    pub(crate) s: Option<f64>,
    pub(crate) custom_format: bool,
    pub(crate) custom_height: bool,
    pub(crate) hidden: bool,
    pub(crate) level: Option<f64>,
    pub(crate) collapsed: bool,
    pub(crate) thick_top: bool,
    pub(crate) thick_bot: bool,

    pub(crate) plain_s: bool,
    pub(crate) cells: Vec<CellOut>,
}

impl RowOut {
    pub(crate) fn from_attrs(r: u32, attrs: &[(String, String)]) -> RowOut {
        let get = |key: &str| {
            attrs
                .iter()
                .find(|(k, _)| {
                    let local = k.rsplit_once(':').map_or(k.as_str(), |x| x.1);
                    local == key && local != "xmlns" && !k.starts_with("xmlns:")
                })
                .map(|(_, v)| v.as_str())
        };
        let num = |key: &str| get(key).and_then(|v| v.parse::<f64>().ok());
        let flag = |key: &str| matches!(get(key), Some("1" | "true"));
        RowOut {
            r,
            ht: num("ht"),
            s: num("s"),
            custom_format: flag("customFormat"),
            custom_height: flag("customHeight"),
            hidden: flag("hidden"),
            level: num("outlineLevel"),
            collapsed: flag("collapsed"),
            thick_top: flag("thickTop"),
            thick_bot: flag("thickBot"),
            plain_s: attrs.iter().any(|(k, _)| k == "s"),
            cells: Vec::new(),
        }
    }
}

fn row_of_node(row: &Node) -> RowOut {
    RowOut {
        r: num(row, "r").map_or(0, |v| v as u32 - 1),
        ht: num(row, "ht"),
        s: num(row, "s"),
        custom_format: flag(row, "customFormat"),
        custom_height: flag(row, "customHeight"),
        hidden: flag(row, "hidden"),
        level: num(row, "outlineLevel"),
        collapsed: flag(row, "collapsed"),
        thick_top: flag(row, "thickTop"),
        thick_bot: flag(row, "thickBot"),
        plain_s: false,
        cells: Vec::new(),
    }
}

fn form_of_node(f: &Node) -> FormOut {
    let text = f.text.trim();
    match f.attr("t").unwrap_or("normal") {
        "array" if !text.is_empty() => {
            FormOut::Array(text.to_string(), f.attr("ref").and_then(parse_rect))
        }
        "dataTable" => {
            let mut fl = 0u8;
            if flag(f, "dtr") {
                fl |= 1;
            }
            if flag(f, "dt2D") {
                fl |= 2;
            }

            if flag(f, "del1") {
                fl |= 4;
            }
            if flag(f, "del2") {
                fl |= 8;
            }
            FormOut::DataTable {
                rect: f.attr("ref").and_then(parse_rect),
                r1: f.attr("r1").and_then(parse_cell),
                r2: f.attr("r2").and_then(parse_cell).unwrap_or((0, 0)),
                fl,
            }
        }
        "normal" if !text.is_empty() => FormOut::Normal(text.to_string()),
        _ => FormOut::Other,
    }
}

fn cell_value(c: &Node, warnings: &mut Vec<String>) -> V {
    let v = c.child("v").map(|v| v.text.as_str());
    match c.attr("t") {
        Some("s") => v
            .and_then(|v| v.trim().parse().ok())
            .map_or(V::None, V::Sst),
        Some("str") => V::Str(crate::ftext::unescape_xstring(v.unwrap_or(""))),
        Some("inlineStr") => V::Str(c.child("is").map(si_text).unwrap_or_default()),
        Some("b") => V::Bool(v.is_some_and(|v| v.trim() == "1")),
        Some("e") => match v.and_then(|v| enc::error_byte(v.trim())) {
            Some(b) => V::Err(b),
            None => {
                warnings.push(format!(
                    "cell {}: error value {:?} not carried",
                    c.attr("r").unwrap_or("?"),
                    v
                ));
                V::None
            }
        },
        _ => v
            .and_then(|v| v.trim().parse::<f64>().ok())
            .map_or(V::None, V::Num),
    }
}

struct Ctx<'a> {
    sheets: &'a [String],
    tables: &'a [TableEnt],
}

fn cell_head(p: &mut P, col: u32, xf: u32) {
    p.u32(col).u32(xf);
}

struct Cx<'a> {
    ctx: &'a Ctx<'a>,
    st: &'a mut State,
    sheet: u32,
    warnings: &'a mut Vec<String>,

    members: std::collections::HashMap<(u32, u32), (u8, u32, u32)>,

    ahead: std::collections::HashMap<usize, Result<enc::Rgce, String>>,
}

impl Cx<'_> {
    fn cover(&mut self, rc: crate::Rect, ptg: u8, row: u32, col: u32) {
        for r in rc.r0..=rc.r1 {
            for c in rc.c0..=rc.c1 {
                if (r, c) != (row, col) {
                    self.members.insert((r, c), (ptg, row, col));
                }
            }
        }
    }
}

fn write_cell(r: &mut Recs, cx: &mut Cx<'_>, c: &Node, row: u32, col: u32) {
    let val = cell_value(c, cx.warnings);
    let cell = CellOut {
        col,
        xf: xf_ixfe(c),
        val,
        cm: c.attr("cm").and_then(|v| v.parse::<u32>().ok()),
        f: c.child("f").map_or(FormOut::None, form_of_node),
    };
    write_cell_out(r, cx, &cell, c as *const Node as usize, row);
}

fn write_cell_out(r: &mut Recs, cx: &mut Cx<'_>, c: &CellOut, key: usize, row: u32) {
    let (ctx, sheet) = (cx.ctx, cx.sheet);
    let (col, xf) = (c.col, c.xf);
    let val = match &c.val {
        V::BadErr(t) => {
            cx.warnings.push(format!(
                "cell {}: error value {:?} not carried",
                crate::xlsb::CellName(row, col),
                Some(t.as_str())
            ));
            &V::None
        }
        v => v,
    };
    if let Some(cm) = c.cm {
        r.with(49, |p| {
            p.u32(cm);
        });
    }
    let mut formula: Option<enc::Rgce> = None;
    let mut after: Option<(u32, Vec<u8>)> = None;
    let here = crate::xlsb::CellName(row, col);
    match &c.f {
        FormOut::Array(text, rect) => {
            match enc::encode(
                ctx.sheets,
                ctx.tables,
                cx.st,
                Some(sheet),
                text,
                FormulaContext::Array,
            ) {
                Ok(body) => {
                    if let Some(rc) = *rect {
                        let mut p = P::default();
                        p.u32(rc.r0).u32(rc.r1).u32(rc.c0).u32(rc.c1).u8(0x08);
                        p.raw(&body.parsed());
                        after = Some((426, p.0));
                        cx.cover(rc, 0x01, row, col);
                        let mut rgce = vec![0x01];
                        rgce.extend(row.to_le_bytes());
                        formula = Some(enc::Rgce {
                            rgce,
                            rgcb: col.to_le_bytes().to_vec(),
                        });
                    }
                }
                Err(e) => cx
                    .warnings
                    .push(format!("{here}: formula not carried: {e}")),
            }
        }
        &FormOut::DataTable { rect, r1, r2, fl } => {
            if let (Some(rc), Some(r1)) = (rect, r1) {
                let mut p = P::default();
                p.u32(rc.r0).u32(rc.r1).u32(rc.c0).u32(rc.c1);
                p.u32(r1.0).u32(r1.1).u32(r2.0).u32(r2.1).u8(fl);

                r.rec(428, &p.0);
            }
        }
        FormOut::Normal(text) => {
            let encoded = match cx.ahead.remove(&key) {
                Some(r) => r,
                None => enc::encode(
                    ctx.sheets,
                    ctx.tables,
                    cx.st,
                    Some(sheet),
                    text,
                    FormulaContext::Cell,
                ),
            };
            match encoded {
                Ok(x) => formula = Some(x),
                Err(e) => cx
                    .warnings
                    .push(format!("{here}: formula not carried: {e}")),
            }
        }
        FormOut::Other => {}
        FormOut::None => {
            if let Some(&(ptg, r0, c0)) = cx.members.get(&(row, col)) {
                let mut rgce = vec![ptg];
                rgce.extend(r0.to_le_bytes());
                formula = Some(enc::Rgce {
                    rgce,
                    rgcb: c0.to_le_bytes().to_vec(),
                });
            }
        }
    }
    match (val, formula) {
        (v, Some(fm)) => {
            let id = match v {
                V::Str(_) => 8,
                V::Bool(_) => 10,
                V::Err(_) => 11,
                _ => 9,
            };
            r.with(id, |p| {
                cell_head(p, col, xf);
                match v {
                    V::Str(s) => {
                        p.wstr(s);
                    }
                    V::Bool(b) => {
                        p.u8(u8::from(*b));
                    }
                    V::Err(e) => {
                        p.u8(*e);
                    }
                    V::Num(n) => {
                        p.f64(*n);
                    }
                    V::Sst(_) | V::None | V::BadErr(_) => {
                        p.f64(0.0);
                    }
                }
                p.u16(0).raw(&fm.parsed());
            });
        }
        (V::None | V::BadErr(_), None) => r.with(1, |p| cell_head(p, col, xf)),
        (V::Num(n), None) => r.with(5, |p| {
            cell_head(p, col, xf);
            p.f64(*n);
        }),
        (V::Bool(b), None) => r.with(4, |p| {
            cell_head(p, col, xf);
            p.u8(u8::from(*b));
        }),
        (V::Err(e), None) => r.with(3, |p| {
            cell_head(p, col, xf);
            p.u8(*e);
        }),
        (V::Str(s), None) => r.with(6, |p| {
            cell_head(p, col, xf);
            p.wstr(s);
        }),
        (V::Sst(i), None) => r.with(7, |p| {
            cell_head(p, col, xf);
            p.u32(*i);
        }),
    }
    if let Some((id, data)) = after {
        r.rec(id, &data);
    }
}

fn row_record(r: &mut Recs, row: &RowOut, def_h: f64, span: Option<(u32, u32)>) {
    let ht = row.ht.unwrap_or(def_h);

    let formatted = row.custom_format;
    let xf = row.s.filter(|_| formatted).unwrap_or(0.0) as u32;
    r.with(0, |p| {
        p.u32(row.r).u32(xf).u16((ht * 20.0).round() as u16);
        let custom = if row.custom_height { 0x2000 } else { 0 };
        let mut rf = custom | if row.hidden { 0x1000 } else { 0 };
        rf |= ((row.level.unwrap_or(0.0) as u16) & 7) << 8;
        if row.collapsed {
            rf |= 0x800;
        }
        rf |= u16::from(row.thick_top) | u16::from(row.thick_bot) << 1;
        rf |= u16::from(formatted) << 14;
        p.u16(rf);
        p.u8(0);
        match span {
            Some((a, b)) => {
                p.u32(1).u32(a).u32(b);
            }
            None => {
                p.u32(0);
            }
        }
    });
}

struct SheetOut {
    bin: Vec<u8>,

    rels: Vec<(String, String, String)>,
}

fn chart_sheet(sh: &SheetIn) -> SheetOut {
    let root = &sh.node;
    let view = root.child("sheetViews").and_then(|v| v.child("sheetView"));
    let mut r = Recs::default();
    r.empty(129);
    r.rec(651, &[1, 0, 0, 0x40, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]);
    r.empty(139);
    r.with(141, |p| {
        let flags: u16 = 2 | u16::from(view.is_some_and(|v| flag(v, "tabSelected")));
        let zoom = view.and_then(|v| num(v, "zoomScale")).unwrap_or(100.0) as u16;
        p.u16(flags).u16(zoom).raw(&[0; 6]);
    });
    r.empty(142);
    r.empty(140);
    r.with(669, |p| {
        p.raw(&[0; 10]);
    });
    r.with(476, |p| {
        let m = root.child("pageMargins");
        for (k, d) in [
            ("left", 0.7),
            ("right", 0.7),
            ("top", 0.75),
            ("bottom", 0.75),
            ("header", 0.3),
            ("footer", 0.3),
        ] {
            p.f64(m.and_then(|m| num(m, k)).unwrap_or(d));
        }
    });
    if sh.drawing.is_some() {
        r.with(550, |p| {
            p.wstr("rId1");
        });
    }
    r.empty(130);
    SheetOut {
        bin: r.bytes,
        rels: Vec::new(),
    }
}

fn write_sheet(cx: &mut Cx<'_>, sh: &SheetIn, table_rids: &[String]) -> SheetOut {
    if sh.chart {
        return chart_sheet(sh);
    }
    let root = &sh.node;
    let mut r = Recs::default();
    let code_name = root
        .child("sheetPr")
        .and_then(|p| p.attr("codeName"))
        .map(str::to_string);
    r.empty(129);
    r.with(147, |p| {
        let pr = root.child("sheetPr");
        let outline = pr.and_then(|x| x.child("outlinePr"));
        let mut f = 0x0409u16;
        if outline.is_none_or(|o| o.attr("summaryBelow") != Some("0")) {
            f |= 0x40;
        }
        if outline.is_none_or(|o| o.attr("summaryRight") != Some("0")) {
            f |= 0x80;
        }
        if pr
            .and_then(|x| x.child("pageSetUpPr"))
            .is_some_and(|x| flag(x, "fitToPage"))
        {
            f |= 0x100;
        }
        let tab = crate::xlsb_styles::color_bytes(
            pr.and_then(|x| x.child("tabColor")),
            [0, 0x40, 0, 0, 0, 0, 0, 0],
        );
        let filter_mode = pr.is_some_and(|x| flag(x, "filterMode"));
        p.u16(f)
            .raw(&[0x02 | u8::from(filter_mode)])
            .raw(&tab)
            .raw(&[0xFF; 8])
            .wstr(code_name.as_deref().unwrap_or(""));
    });
    let dim = root
        .child("dimension")
        .and_then(|d| d.attr("ref"))
        .and_then(parse_rect);
    r.with(148, |p| {
        let (r0, r1, c0, c1) = dim.map_or((0, 0, 0, 0), |d| (d.r0, d.r1, d.c0, d.c1));
        p.u32(r0).u32(r1).u32(c0).u32(c1);
    });
    let view = root.child("sheetViews").and_then(|v| v.child("sheetView"));
    r.empty(133);
    r.with(137, |p| {
        let mut flags: u16 = 0x0390;
        for (k, bit, on) in [
            ("showFormulas", 0x02u16, true),
            ("showGridLines", 0x04, false),
            ("showRowColHeaders", 0x08, false),
            ("showZeros", 0x10, false),
            ("rightToLeft", 0x20, true),
            ("tabSelected", 0x40, true),
        ] {
            match (view.and_then(|v| v.attr(k)), on) {
                (Some("1" | "true"), true) => flags |= bit,
                (Some("0" | "false"), false) => flags &= !bit,
                (None, false) => flags |= bit,
                _ => {}
            }
        }
        let zoom = |k: &str| view.and_then(|v| num(v, k)).map(|z| z as u16);
        let mode = match view.and_then(|v| v.attr("view")) {
            Some("pageBreakPreview") => 1,
            Some("pageLayout") => 2,
            _ => 0,
        };
        let top = view
            .and_then(|v| v.attr("topLeftCell"))
            .and_then(parse_cell)
            .unwrap_or((0, 0));
        p.u16(flags).u32(mode).u32(top.0).u32(top.1);
        p.raw(&[0x40, 0, 0, 0])
            .u16(zoom("zoomScale").unwrap_or(100));
        for k in [
            "zoomScaleNormal",
            "zoomScaleSheetLayoutView",
            "zoomScalePageLayoutView",
        ] {
            p.u16(zoom(k).unwrap_or(0));
        }
        p.raw(&[0; 4]);
    });
    let pane = view.and_then(|v| v.child("pane"));
    if let Some(pn) = pane {
        let top = pn
            .attr("topLeftCell")
            .and_then(parse_cell)
            .unwrap_or((0, 0));
        let act = match pn.attr("activePane") {
            Some("topRight") => 1,
            Some("bottomLeft") => 2,
            Some("topLeft") => 3,
            _ => 0u32,
        };
        let fl = match pn.attr("state") {
            Some("frozen") => 3u8,
            Some("frozenSplit") => 1,
            _ => 0,
        };
        r.with(151, |p| {
            p.f64(num(pn, "xSplit").unwrap_or(0.0))
                .f64(num(pn, "ySplit").unwrap_or(0.0))
                .u32(top.0)
                .u32(top.1)
                .u32(act)
                .u8(fl);
        });
    }
    let sels: Vec<&Node> = view
        .map(|v| v.children("selection").collect())
        .unwrap_or_default();
    if sels.is_empty() {
        r.with(152, |p| {
            p.u32(3).u32(0).u32(0).u32(0).u32(1);
            p.u32(0).u32(0).u32(0).u32(0);
        });
    }
    for sel in sels {
        let pnn = match sel.attr("pane") {
            Some("bottomRight") => 0u32,
            Some("topRight") => 1,
            Some("bottomLeft") => 2,
            _ => 3,
        };
        let act = sel
            .attr("activeCell")
            .and_then(parse_cell)
            .unwrap_or((0, 0));
        let mut areas: Vec<xlcalc_core::address::Rect> = sel
            .attr("sqref")
            .into_iter()
            .flat_map(|q| q.split(' '))
            .filter_map(parse_rect)
            .collect();
        if areas.is_empty() {
            areas.push(xlcalc_core::address::Rect::new(act.0, act.1, act.0, act.1));
        }
        let holder = num(sel, "activeCellId").map_or(0, |i| i as u32);
        r.with(152, |p| {
            p.u32(pnn).u32(act.0).u32(act.1).u32(holder);
            p.u32(areas.len() as u32);
            for a in &areas {
                p.u32(a.r0).u32(a.r1).u32(a.c0).u32(a.c1);
            }
        });
    }
    r.empty(138);
    r.empty(134);
    let def_h = root
        .child("sheetFormatPr")
        .and_then(|f| num(f, "defaultRowHeight"))
        .unwrap_or(15.0);

    let std_width = root
        .child("sheetFormatPr")
        .and_then(|f| num(f, "defaultColWidth"))
        .map_or(0xFFFF_FFFF, |w| {
            xlcalc_model::colwidth::px_to_coldx(xlcalc_model::colwidth::file_width_to_px(w))
        });

    let level = |n: &Node, k: &str| num(n, k).unwrap_or(0.0).clamp(0.0, 7.0) as u8;
    let row_level = match &sh.rows {
        Some(rows) => rows
            .iter()
            .map(|r| r.level.unwrap_or(0.0).clamp(0.0, 7.0) as u8)
            .max()
            .unwrap_or(0),
        None => root.child("sheetData").map_or(0, |d| {
            d.children("row")
                .map(|r| level(r, "outlineLevel"))
                .max()
                .unwrap_or(0)
        }),
    };
    let col_level = root.child("cols").map_or(0, |d| {
        d.children("col")
            .map(|c| level(c, "outlineLevel"))
            .max()
            .unwrap_or(0)
    });
    r.with(485, |p| {
        p.u32(std_width)
            .u16(8)
            .u16((def_h * 20.0).round() as u16)
            .u16(0)
            .u8(row_level)
            .u8(col_level);
    });
    if let Some(cols) = root.child("cols") {
        let list: Vec<&Node> = cols.children("col").collect();
        if !list.is_empty() {
            r.empty(390);
            for c in list {
                let min = num(c, "min").unwrap_or(1.0) as u32 - 1;
                let max = num(c, "max").unwrap_or(1.0) as u32 - 1;
                let width = num(c, "width").unwrap_or(8.43);
                let mut fl = 0u16;
                if flag(c, "hidden") {
                    fl |= 1;
                }
                if flag(c, "customWidth") {
                    fl |= 2;
                }
                if flag(c, "bestFit") {
                    fl |= 4;
                }
                fl |= ((num(c, "outlineLevel").unwrap_or(0.0) as u16) & 7) << 8;
                if flag(c, "collapsed") {
                    fl |= 0x800;
                }
                r.with(60, |p| {
                    p.u32(min)
                        .u32(max)
                        .u32((width * 256.0).round() as u32)
                        .u32(num(c, "style").unwrap_or(0.0) as u32)
                        .u16(fl);
                });
            }
            r.empty(391);
        }
    }
    r.empty(145);
    if let Some(rows) = &sh.rows {
        let mut items: Vec<(usize, u32, u32, &str)> = Vec::new();
        for (k, (row, c)) in rows
            .iter()
            .flat_map(|row| row.cells.iter().map(move |c| (row, c)))
            .enumerate()
        {
            if let FormOut::Normal(text) = &c.f {
                items.push((k, row.r, c.col, text));
            }
        }
        cx.ahead = enc::encode_ahead(cx.ctx.sheets, cx.ctx.tables, cx.st, Some(cx.sheet), &items);
        let mut k = 0usize;
        for row in rows {
            let span = row.cells.first().zip(row.cells.last());
            row_record(&mut r, row, def_h, span.map(|(a, b)| (a.col, b.col)));
            for c in &row.cells {
                write_cell_out(&mut r, cx, c, k, row.r);
                k += 1;
            }
        }
    } else if let Some(data) = root.child("sheetData") {
        let mut items: Vec<(usize, u32, u32, &str)> = Vec::new();
        for row in data.children("row") {
            let rw = num(row, "r").map_or(0, |v| v as u32 - 1);
            for c in row.children("c") {
                let Some(f) = c.child("f") else { continue };
                let text = f.text.trim();
                if f.attr("t").unwrap_or("normal") != "normal" || text.is_empty() {
                    continue;
                }
                if let Some((_, col)) = c.attr("r").and_then(parse_cell) {
                    items.push((c as *const Node as usize, rw, col, text));
                }
            }
        }
        cx.ahead = enc::encode_ahead(cx.ctx.sheets, cx.ctx.tables, cx.st, Some(cx.sheet), &items);
        for row in data.children("row") {
            let head = row_of_node(row);
            let cells: Vec<(u32, &Node)> = row
                .children("c")
                .filter_map(|c| {
                    let (_, col) = parse_cell(c.attr("r")?)?;
                    Some((col, c))
                })
                .collect();
            let span = cells.first().zip(cells.last());
            row_record(&mut r, &head, def_h, span.map(|(a, b)| (a.0, b.0)));
            for (col, c) in cells {
                write_cell(&mut r, cx, c, head.r, col);
            }
        }
    }
    r.empty(146);
    if let Some(pr) = root.child("sheetProtection") {
        let pwd = pr
            .attr("password")
            .and_then(|h| u16::from_str_radix(h, 16).ok())
            .unwrap_or(0);
        r.with(535, |p| {
            p.u16(pwd).u32(u32::from(flag(pr, "sheet")));
            for (k, locked) in crate::xlsb_sheet::PROT {
                let on = pr.attr(k).map_or(locked, |v| matches!(v, "1" | "true"));
                p.u32(u32::from(!on));
            }
        });
    }
    if let Some(af) = root.child("autoFilter") {
        crate::xlsb_filter::write(&mut r, af, &sh.name, cx.warnings);
    }
    if let Some(m) = root.child("mergeCells") {
        let list: Vec<xlcalc_core::address::Rect> = m
            .children("mergeCell")
            .filter_map(|c| c.attr("ref").and_then(parse_rect))
            .collect();
        if !list.is_empty() {
            r.with(177, |p| {
                p.u32(list.len() as u32);
            });
            for rc in &list {
                r.with(176, |p| {
                    p.u32(rc.r0).u32(rc.r1).u32(rc.c0).u32(rc.c1);
                });
            }
            r.empty(178);
        }
    }
    {
        let (ctx, sheet) = (cx.ctx, cx.sheet);
        let st = &mut *cx.st;
        let mut enc = |f: &str, cls| enc::encode(ctx.sheets, ctx.tables, st, Some(sheet), f, cls);
        crate::xlsb_cfdv::write_cf(&mut r, root, &sh.name, &mut enc, cx.warnings);
        crate::xlsb_cfdv::write_dv(&mut r, root, &sh.name, &mut enc, cx.warnings);
    }
    let mut link_rels: Vec<(String, String, String)> = Vec::new();
    for l in root
        .child("hyperlinks")
        .into_iter()
        .flat_map(|h| h.children("hyperlink"))
    {
        let Some(rc) = l.attr("ref").and_then(parse_rect) else {
            continue;
        };
        let target = l.attr("id").and_then(|id| sh.links.get(id));
        let rid = target.map(|t| {
            let id = format!("rIdH{}", link_rels.len() + 1);
            link_rels.push((id.clone(), format!("{REL}/hyperlink"), t.clone()));
            id
        });
        r.with(494, |p| {
            p.u32(rc.r0).u32(rc.r1).u32(rc.c0).u32(rc.c1);
            match &rid {
                Some(id) => p.wstr(id),
                None => p.null_str(),
            };
            p.wstr(l.attr("location").unwrap_or(""))
                .wstr(l.attr("tooltip").unwrap_or(""))
                .wstr(l.attr("display").unwrap_or(""));
        });
    }
    if let Some(po) = root.child("printOptions") {
        let mut f = 0u16;
        for (k, bit) in [
            ("horizontalCentered", 1u16),
            ("verticalCentered", 2),
            ("headings", 4),
            ("gridLines", 8),
        ] {
            if flag(po, k) {
                f |= bit;
            }
        }
        if flag(po, "gridLines") {
            f |= 0x10;
        }
        r.with(477, |p| {
            p.u16(f);
        });
    }
    if let Some(m) = root.child("pageMargins") {
        r.with(476, |p| {
            for k in ["left", "right", "top", "bottom", "header", "footer"] {
                p.f64(num(m, k).unwrap_or(0.7));
            }
        });
    }
    if let Some(ps) = root.child("pageSetup") {
        let g = |k: &str, d: f64| num(ps, k).unwrap_or(d) as u32;
        let mut f = 0u16;
        if ps.attr("pageOrder") == Some("overThenDown") {
            f |= 1;
        }
        if ps.attr("orientation") == Some("landscape") {
            f |= 2;
        }
        if flag(ps, "blackAndWhite") {
            f |= 8;
        }
        if flag(ps, "draft") {
            f |= 0x10;
        }
        if ps.attr("cellComments") == Some("asDisplayed") {
            f |= 0x20;
        }
        if ps.attr("orientation").is_none() {
            f |= 0x40;
        }
        if flag(ps, "useFirstPageNumber") {
            f |= 0x80;
        }
        r.with(478, |p| {
            p.u32(g("paperSize", 1.0))
                .u32(g("scale", 100.0))
                .u32(g("horizontalDpi", 600.0))
                .u32(g("verticalDpi", 600.0))
                .u32(g("copies", 1.0))
                .u32(g("firstPageNumber", 1.0))
                .u32(g("fitToWidth", 1.0))
                .u32(g("fitToHeight", 1.0))
                .u16(f)
                .null_str();
        });
    }
    if let Some(hf) = root.child("headerFooter") {
        let mut f = 0u16;
        if flag(hf, "differentOddEven") {
            f |= 1;
        }
        if flag(hf, "differentFirst") {
            f |= 2;
        }
        if hf.attr("scaleWithDoc") != Some("0") {
            f |= 4;
        }
        if hf.attr("alignWithMargins") != Some("0") {
            f |= 8;
        }
        r.with(479, |p| {
            p.u16(f);
            for k in [
                "oddHeader",
                "oddFooter",
                "evenHeader",
                "evenFooter",
                "firstHeader",
                "firstFooter",
            ] {
                match hf.child(k) {
                    Some(n) if !n.text.is_empty() => p.wstr(&n.text),
                    _ => p.null_str(),
                };
            }
        });
        r.empty(480);
    }
    for (tag, begin, end) in [("rowBreaks", 392u32, 393u32), ("colBreaks", 394, 395)] {
        if let Some(b) = root.child(tag) {
            let list: Vec<&Node> = b.children("brk").collect();
            if list.is_empty() {
                continue;
            }
            r.with(begin, |p| {
                p.u32(list.len() as u32).u32(list.len() as u32);
            });
            for k in list {
                r.with(396, |p| {
                    p.u32(num(k, "id").unwrap_or(0.0) as u32)
                        .u32(num(k, "min").unwrap_or(0.0) as u32)
                        .u32(num(k, "max").unwrap_or(0.0) as u32)
                        .u32(u32::from(flag(k, "man")))
                        .u32(u32::from(flag(k, "pt")));
                });
            }
            r.empty(end);
        }
    }
    if sh.drawing.is_some() {
        r.with(550, |p| {
            p.wstr(&format!("rId{}", table_rids.len() + 1));
        });
    }
    if !sh.notes.is_empty() {
        r.with(551, |p| {
            p.wstr("rIdVml");
        });
    }
    if !table_rids.is_empty() {
        r.with(660, |p| {
            p.u32(table_rids.len() as u32);
        });
        for id in table_rids {
            r.with(661, |p| {
                p.wstr(id);
            });
        }
        r.empty(662);
    }
    for (rid, _, pivot) in &sh.slicer_rels {
        crate::xlsb_slicer::sheet_records(&mut r, rid, *pivot);
    }
    for (rid, _) in &sh.timeline_rels {
        crate::xlsb_slicer::sheet_timeline_records(&mut r, rid);
    }
    if let Some(g) = crate::sparks::find(root) {
        let (ctx, sheet) = (cx.ctx, cx.sheet);
        let st = &mut *cx.st;
        crate::xlsb_spark::write(
            &mut r,
            &g,
            &sh.name,
            &mut |f| {
                enc::encode(
                    ctx.sheets,
                    ctx.tables,
                    st,
                    Some(sheet),
                    f,
                    FormulaContext::Reference,
                )
                .map(|x| x.rgce)
            },
            cx.warnings,
        );
    }
    r.empty(130);
    SheetOut {
        bin: r.bytes,
        rels: link_rels,
    }
}

fn comments_bin(notes: &[crate::notesxml::NoteDef], sheet: u32) -> Vec<u8> {
    let mut authors: Vec<&str> = Vec::new();
    for n in notes {
        if !authors.contains(&n.author.as_str()) {
            authors.push(&n.author);
        }
    }
    let mut r = Recs::default();
    r.empty(628);
    r.empty(630);
    for a in &authors {
        r.with(632, |p| {
            p.wstr(a);
        });
    }
    r.empty(631);
    r.empty(633);
    for n in notes {
        let ai = authors.iter().position(|a| *a == n.author).unwrap_or(0) as u32;

        r.rec(37, &[1, 0, 2, 0x11, 0, 0x80]);
        r.with(3072, |p| {
            let mut g = [0u8; 16];
            g[..4].copy_from_slice(&sheet.to_le_bytes());
            g[4..8].copy_from_slice(&n.row.to_le_bytes());
            g[8..12].copy_from_slice(&n.col.to_le_bytes());
            g[12..].copy_from_slice(b"xlcn");
            p.raw(&g);
        });
        r.empty(38);
        r.with(635, |p| {
            p.u32(ai)
                .u32(n.row)
                .u32(n.row)
                .u32(n.col)
                .u32(n.col)
                .raw(&[0; 16]);
        });
        r.with(637, |p| {
            p.u8(1).wstr(&n.text).u32(1).u16(0).u16(1);
        });
        r.empty(636);
    }
    r.empty(634);
    r.empty(629);
    r.bytes
}

fn table_bin(t: &TableIn, warnings: &mut Vec<String>) -> Vec<u8> {
    let n = &t.node;
    let rc = n.attr("ref").and_then(parse_rect);
    let (r0, r1, c0, c1) = rc.map_or((0, 0, 0, 0), |d| (d.r0, d.r1, d.c0, d.c1));
    let headers = num(n, "headerRowCount").unwrap_or(1.0) as u32;
    let totals = num(n, "totalsRowCount").unwrap_or(0.0) as u32;
    let mut r = Recs::default();
    r.with(343, |p| {
        p.u32(r0).u32(r1).u32(c0).u32(c1);

        p.u32(0)
            .u32(t.ent.id)
            .u32(headers)
            .u32(totals)
            .u32(u32::from(totals > 0));
        for _ in 0..6 {
            p.u32(0xFFFF_FFFF);
        }
        p.u32(0);
        p.wstr(&t.ent.names[0]).wstr(&t.ent.names[1]).wstr("");
        for _ in 0..3 {
            p.null_str();
        }
    });
    if let Some(af) = n.child("autoFilter") {
        crate::xlsb_filter::write(&mut r, af, &t.ent.names[0], warnings);
    }
    r.with(345, |p| {
        p.u32(t.ent.columns.len() as u32);
    });
    let col_nodes: Vec<&Node> = n
        .child("tableColumns")
        .map(|c| c.children("tableColumn").collect())
        .unwrap_or_default();
    for (i, c) in t.ent.columns.iter().enumerate() {
        let cn = col_nodes.get(i);
        let formulas = t.formulas.get(i);
        let calculated = formulas.and_then(|f| f.calculated.as_ref());
        let totals_formula = formulas.and_then(|f| f.totals.as_ref());
        let ilta = match cn.and_then(|x| x.attr("totalsRowFunction")) {
            Some("average") => 1,
            Some("count") => 2,
            Some("countNums") => 3,
            Some("max") => 4,
            Some("min") => 5,
            Some("sum") => 6,
            Some("stdDev") => 7,
            Some("var") => 8,

            Some("custom") if totals_formula.is_some() => 9,
            _ => 0,
        };
        let label = cn.and_then(|x| x.attr("totalsRowLabel"));
        r.with(347, |p| {
            p.u32(i as u32 + 1).u32(ilta);
            p.u32(0xFFFF_FFFF).u32(0xFFFF_FFFF).u32(0xFFFF_FFFF);
            p.u32(0).u32(0xFFFF_FFFF);
            p.wstr(c);
            match label {
                Some(l) => {
                    p.wstr(l);
                }
                None => {
                    p.null_str();
                }
            }
            for _ in 0..3 {
                p.null_str();
            }
        });
        for (record, f) in [(351, calculated), (352, totals_formula)] {
            if let Some((array, parsed)) = f {
                r.with(record, |p| {
                    p.u8(*array).raw(parsed);
                });
            }
        }
        r.empty(348);
    }
    r.empty(346);
    if let Some(si) = n.child("tableStyleInfo") {
        let mut fl = 0u16;
        if flag(si, "showFirstColumn") {
            fl |= 1;
        }
        if flag(si, "showLastColumn") {
            fl |= 2;
        }
        if flag(si, "showRowStripes") {
            fl |= 4;
        }
        if flag(si, "showColumnStripes") {
            fl |= 8;
        }
        r.with(513, |p| {
            p.u16(fl).wstr(si.attr("name").unwrap_or(""));
        });
    }
    r.empty(344);
    r.bytes
}

fn strings_and_styles(pkg: &Package, refs: u32) -> Result<(Vec<u8>, Option<Vec<u8>>), String> {
    let root = pkg
        .part("xl/sharedStrings.xml")
        .map(xml::parse)
        .transpose()?;
    let items: Vec<&Node> = root.iter().flat_map(|r| r.children("si")).collect();
    let runs: Vec<_> = items.iter().map(|si| crate::rst::binary_runs(si)).collect();
    let fonts: Vec<Node> = runs
        .iter()
        .flatten()
        .filter_map(|r| r.1.map(crate::rst::as_font))
        .collect();
    let (styles, ids) = match pkg.part("xl/styles.xml") {
        Some(s) => {
            let (bytes, ids) = crate::xlsb_styles::to_bin_with(s, &fonts)?;
            (Some(bytes), ids)
        }
        None => (None, Vec::new()),
    };
    let mut ids = ids.into_iter();
    let mut r = Recs::default();
    r.with(159, |p| {
        p.u32(refs).u32(items.len() as u32);
    });
    for (si, runs) in items.iter().zip(&runs) {
        let runs: Vec<(u16, u16)> = runs
            .iter()
            .map(|&(at, rpr)| (at, rpr.and_then(|_| ids.next()).unwrap_or(0)))
            .collect();
        let phonetic = crate::rst::phonetic_of(si);
        let text = si_text(si);
        r.with(19, |p| {
            let flags = u8::from(!runs.is_empty()) | u8::from(phonetic.is_some()) << 1;
            p.u8(flags).wstr(&text);
            if !runs.is_empty() {
                p.u32(runs.len() as u32);
                for &(at, font) in &runs {
                    p.u16(at).u16(font);
                }
            }
            if let Some(ph) = &phonetic {
                let (reading, readings, flags) =
                    ph.binary(xlcalc_core::text::wide::units(&text).count());
                p.wstr(&xlcalc_core::text::wide::from_units(&reading));
                p.u32(readings.len() as u32);
                for v in readings.iter().flatten() {
                    p.u16(*v);
                }
                p.u16(ph.font_id as u16).u16(flags);
            }
        });
    }
    r.empty(160);
    Ok((r.bytes, styles))
}

fn metadata_bin() -> Vec<u8> {
    let mut r = Recs::default();
    r.empty(332);
    r.rec(334, &[1, 0, 0, 0]);
    r.with(335, |p| {
        p.raw(&[0xB0, 0xC0, 0x6A, 0xD8, 0xC0, 0xD4, 0x01, 0x00])
            .wstr("XLDAPR");
    });
    r.empty(336);
    r.with(339, |p| {
        p.u32(1).wstr("XLDAPR");
    });
    r.empty(52);
    r.rec(35, &[2, 0, 2, 0]);
    r.empty(4096);
    r.rec(4097, &[1, 0]);
    r.empty(36);
    r.empty(53);
    r.empty(340);
    r.rec(337, &[1, 0, 0, 0, 1, 0, 0, 0]);
    r.rec(51, &[1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 0]);
    r.empty(338);
    r.empty(333);
    r.bytes
}

fn name_record(p: &mut P, n: &NameEnt) {
    p.u32(n.flags).u8(0).u32(n.scope.unwrap_or(0xFFFF_FFFF));
    p.wstr(&n.name);
    p.u32(n.rgce.len() as u32).raw(&n.rgce);
    p.u32(n.rgcb.len() as u32).raw(&n.rgcb);
    p.null_str();

    if n.flags & 0x0A != 0 {
        for _ in 0..4 {
            p.null_str();
        }
    }
}

pub fn xlsx_to_xlsb(bytes: &[u8]) -> Result<(Vec<u8>, Vec<String>), String> {
    package_to_xlsb(&Package::read(bytes)?)
}

pub fn package_to_xlsb(pkg: &Package) -> Result<(Vec<u8>, Vec<String>), String> {
    package_to_xlsb_with(pkg, Vec::new())
}

pub(crate) type CellsOut = Vec<(String, Vec<RowOut>)>;

pub(crate) fn package_to_xlsb_with(
    pkg: &Package,
    mut cells: CellsOut,
) -> Result<(Vec<u8>, Vec<String>), String> {
    let mut warnings = Vec::new();
    let book_part = "xl/workbook.xml";
    let book = rd_xml(pkg, book_part)?;
    let book_rels = pkg.rels(book_part);
    let target_of = |rid: &str| -> Option<String> {
        book_rels
            .iter()
            .find(|r| r.id == rid)
            .map(|r| resolve(dir_of(book_part), &r.target))
    };

    let mut sheets: Vec<SheetIn> = Vec::new();
    let mut tables: Vec<TableIn> = Vec::new();
    let mut sheet_parts: Vec<String> = Vec::new();
    let mut caches: Vec<CacheIn> = Vec::new();
    let mut pivots: Vec<PivotIn> = Vec::new();
    for s in book
        .child("sheets")
        .map(|n| n.children("sheet").collect::<Vec<_>>())
        .unwrap_or_default()
    {
        let rid = s.attr("id").unwrap_or("");
        let part = target_of(rid).ok_or_else(|| format!("sheet {rid}: no part"))?;
        let node = rd_xml(pkg, &part)?;
        let mut mine = Vec::new();
        let mut drawing = None;
        let mut comments_node = None;
        let mut vml = None;
        let mut links = std::collections::HashMap::new();
        let mut mine_pivots = Vec::new();
        let mut slicers = Vec::new();
        let mut timelines = Vec::new();
        for rel in pkg.rels(&part) {
            if rel.kind() == "table" {
                let tp = resolve(dir_of(&part), &rel.target);
                let tn = rd_xml(pkg, &tp)?;
                let columns: Vec<String> = tn
                    .child("tableColumns")
                    .map(|c| {
                        c.children("tableColumn")
                            .map(|x| x.attr("name").unwrap_or("").to_string())
                            .collect()
                    })
                    .unwrap_or_default();
                let name = tn.attr("name").unwrap_or("").to_string();
                let display = tn.attr("displayName").unwrap_or(&name).to_string();
                mine.push(tables.len());
                tables.push(TableIn {
                    ent: TableEnt {
                        id: num(&tn, "id").unwrap_or(1.0) as u32,
                        names: [name, display],
                        columns,
                        sheet: sheets.len() as u32,
                        area: None,
                    },
                    node: tn,
                    formulas: Vec::new(),
                });
            } else if rel.kind() == "pivotTable" {
                let tp = resolve(dir_of(&part), &rel.target);
                let node = rd_xml(pkg, &tp)?;
                let Some(cp) = pkg
                    .rels(&tp)
                    .iter()
                    .find(|r| r.kind() == "pivotCacheDefinition")
                    .map(|r| resolve(dir_of(&tp), &r.target))
                else {
                    warnings.push(format!("pivot table {tp}: no cache"));
                    continue;
                };
                let cache = if let Some(k) = caches.iter().position(|c| c.part == cp) {
                    k
                } else {
                    let def = rd_xml(pkg, &cp)?;
                    let records = pkg
                        .rels(&cp)
                        .iter()
                        .find(|r| r.kind() == "pivotCacheRecords")
                        .and_then(|r| rd_xml(pkg, &resolve(dir_of(&cp), &r.target)).ok());
                    let id = book
                        .child("pivotCaches")
                        .into_iter()
                        .flat_map(|c| c.children("pivotCache"))
                        .find(|c| c.attr("id").and_then(target_of).as_deref() == Some(cp.as_str()))
                        .and_then(|c| num(c, "cacheId"))
                        .unwrap_or(caches.len() as f64 + 1.0) as u32;
                    caches.push(CacheIn {
                        id,
                        def,
                        records,
                        part: cp,
                    });
                    caches.len() - 1
                };
                mine_pivots.push(pivots.len());
                pivots.push(PivotIn { cache, node });
            } else if rel.kind() == "slicer" {
                let node = rd_xml(pkg, &resolve(dir_of(&part), &rel.target))?;
                slicers.extend(node.children("slicer").cloned());
            } else if rel.kind() == "timeline" {
                let tp = resolve(dir_of(&part), &rel.target);
                let xml = pkg.part(&tp).ok_or_else(|| format!("{tp}: no part"))?;
                timelines.push(xml.to_vec());
            } else if rel.kind() == "hyperlink" {
                links.insert(rel.id.clone(), rel.target.clone());
            } else if rel.kind() == "drawing" {
                drawing = Some(resolve(dir_of(&part), &rel.target));
            } else if rel.kind() == "comments" {
                comments_node = rd_xml(pkg, &resolve(dir_of(&part), &rel.target)).ok();
            } else if rel.kind() == "vmlDrawing" {
                vml = pkg
                    .part(&resolve(dir_of(&part), &rel.target))
                    .map(<[u8]>::to_vec);
            } else if !matches!(rel.kind(), "printerSettings") {
                warnings.push(format!(
                    "sheet {}: relationship {} not carried",
                    s.attr("name").unwrap_or(""),
                    rel.kind()
                ));
            }
        }
        sheets.push(SheetIn {
            name: s.attr("name").unwrap_or("").to_string(),
            sheet_id: num(s, "sheetId").unwrap_or(1.0) as u32,
            state: match s.attr("state") {
                Some("hidden") => 1,
                Some("veryHidden") => 2,
                _ => 0,
            },
            chart: node.name == "chartsheet",
            macro_kind: match node.name.as_str() {
                "macrosheet" => 1,
                "intlmacrosheet" => 2,
                _ => 0,
            },
            notes: comments_node
                .map(|c| {
                    crate::notesxml::parse(
                        &c,
                        vml.as_deref()
                            .map(|b| String::from_utf8_lossy(b))
                            .as_deref(),
                    )
                })
                .unwrap_or_default(),
            vml,
            rows: cells
                .iter()
                .position(|(p, _)| *p == part)
                .map(|i| cells.swap_remove(i).1),
            node,
            links,
            tables: mine,
            pivots: mine_pivots,
            drawing,
            slicers,
            slicer_rels: Vec::new(),
            timelines,
            timeline_rels: Vec::new(),
        });
        sheet_parts.push(part);
    }
    let sheet_names: Vec<String> = sheets.iter().map(|s| s.name.clone()).collect();
    let sheets_chart: Vec<bool> = sheets.iter().map(|s| s.chart).collect();
    let sheets_macro: Vec<u8> = sheets.iter().map(|s| s.macro_kind).collect();
    let table_ents: Vec<TableEnt> = tables
        .iter()
        .map(|t| TableEnt {
            id: t.ent.id,
            names: t.ent.names.clone(),
            columns: t.ent.columns.clone(),
            sheet: t.ent.sheet,
            area: None,
        })
        .collect();

    let mut slicer_caches: Vec<(Node, bool)> = Vec::new();
    for c in crate::slicers_xml::all(&book, "slicerCache") {
        let Some(part) = c.attr("id").and_then(target_of) else {
            continue;
        };
        let node = rd_xml(pkg, &part)?;
        let pivot = crate::xlsb_slicer::is_pivot(&node);
        slicer_caches.push((node, pivot));
    }
    let mut timeline_caches: Vec<Vec<u8>> = Vec::new();
    for c in crate::slicers_xml::all(&book, "timelineCacheRef") {
        let Some(part) = c.attr("id").and_then(target_of) else {
            continue;
        };
        let xml = pkg.part(&part).ok_or_else(|| format!("{part}: no part"))?;
        timeline_caches.push(xml.to_vec());
    }
    let mut timeline_parts: Vec<Vec<u8>> = Vec::new();
    for sh in &mut sheets {
        for xml in std::mem::take(&mut sh.timelines) {
            timeline_parts.push(xml);
            let n = timeline_parts.len();
            sh.timeline_rels.push((format!("rIdTl{n}"), n));
        }
    }

    let mut slicer_parts: Vec<Vec<u8>> = Vec::new();
    for sh in &mut sheets {
        for pivot in [false, true] {
            let mine: Vec<&Node> = sh
                .slicers
                .iter()
                .filter(|s| {
                    slicer_caches.iter().any(|(c, p)| {
                        *p == pivot
                            && s.attr("cache").is_some()
                            && c.attr("name") == s.attr("cache")
                    })
                })
                .collect();
            if mine.is_empty() {
                continue;
            }
            slicer_parts.push(crate::xlsb_slicer::slicers_bin(&mine));
            sh.slicer_rels.push((
                format!("rIdSl{}", slicer_parts.len()),
                slicer_parts.len(),
                pivot,
            ));
        }
    }

    let ext_out = ext::read_all(pkg, &book, &target_of)?;

    let mut st = State {
        ext: ext_out.iter().map(|e| e.ent.clone()).collect(),
        ..State::default()
    };
    if !sheets.is_empty() {
        st.xti.push((0, 0, 0));
    }
    let mut name_src: Vec<(usize, String)> = Vec::new();
    if let Some(dn) = book.child("definedNames") {
        for n in dn.children("definedName") {
            let name = n.attr("name").unwrap_or("").to_string();
            let (name, builtin) = match name.strip_prefix("_xlnm.") {
                Some(b) => (b.to_string(), true),
                None => (name, false),
            };
            let mut flags = u32::from(flag(n, "hidden"));
            if builtin {
                flags |= 0x20;
            }
            if flag(n, "xlm") {
                flags |= 8;
                let group: u32 = n
                    .attr("functionGroupId")
                    .and_then(|g| g.parse().ok())
                    .unwrap_or(0);
                flags |= (group & 0x1ff) << 6;
                if flag(n, "function") {
                    flags |= 2;
                }
            }
            name_src.push((st.names.len(), n.text.trim().to_string()));
            st.names.push(NameEnt {
                name,
                scope: n.attr("localSheetId").and_then(|v| v.parse().ok()),
                flags,
                rgce: vec![0x1C, 0x1D],
                rgcb: Vec::new(),
            });
        }
    }
    let ctx = Ctx {
        sheets: &sheet_names,
        tables: &table_ents,
    };
    for (i, text) in name_src {
        let scope = st.names[i].scope;
        match enc::encode(
            ctx.sheets,
            ctx.tables,
            &mut st,
            scope,
            &text,
            FormulaContext::Name,
        ) {
            Ok(f) => {
                st.names[i].rgce = f.rgce;
                st.names[i].rgcb = f.rgcb;
            }
            Err(e) => warnings.push(format!("name {}: {e}", st.names[i].name)),
        }
    }

    for t in &mut tables {
        t.formulas = table_formulas(t, &ctx, &mut st, &mut warnings);
    }

    if let Some((p, _)) = cells.first() {
        return Err(format!("{p}: cells given for a part that is not a sheet"));
    }

    let mut parts: Vec<(String, Vec<u8>)> = Vec::new();
    let mut sheet_rels: Vec<Vec<(String, String, String)>> = Vec::new();
    let mut extra: Vec<(String, Vec<u8>)> = Vec::new();
    let mut extra_ct: Vec<(String, String)> = Vec::new();
    let mut comment_ct: Vec<String> = Vec::new();
    let mut sst_refs = 0u32;
    let mut outs: Vec<SheetOut> = Vec::new();
    for (i, sh) in sheets.iter().enumerate() {
        if let Some(rows) = &sh.rows {
            sst_refs += rows
                .iter()
                .flat_map(|r| &r.cells)
                .filter(|c| matches!(c.val, V::Sst(_)))
                .count() as u32;
        } else if let Some(d) = sh.node.child("sheetData") {
            sst_refs += d
                .children("row")
                .flat_map(|r| r.children("c"))
                .filter(|c| c.attr("t") == Some("s"))
                .count() as u32;
        }
        let rids: Vec<String> = (1..=sh.tables.len()).map(|k| format!("rId{k}")).collect();
        let mut cx = Cx {
            ctx: &ctx,
            st: &mut st,
            sheet: i as u32,
            warnings: &mut warnings,
            members: std::collections::HashMap::new(),
            ahead: std::collections::HashMap::new(),
        };
        let out = write_sheet(&mut cx, sh, &rids);
        let mut rl: Vec<(String, String, String)> = sh
            .tables
            .iter()
            .enumerate()
            .map(|(k, &t)| {
                (
                    format!("rId{}", k + 1),
                    format!("{REL}/table"),
                    format!("../tables/table{}.bin", t + 1),
                )
            })
            .collect();
        for &pi in &sh.pivots {
            rl.push((
                format!("rIdPv{}", pi + 1),
                format!("{REL}/pivotTable"),
                format!("../pivotTables/pivotTable{}.bin", pi + 1),
            ));
        }
        if let Some(d) = &sh.drawing {
            rl.push((
                format!("rId{}", sh.tables.len() + 1),
                format!("{REL}/drawing"),
                format!("../{}", d.strip_prefix("xl/").unwrap_or(d)),
            ));
            copy_reach(pkg, d, &mut extra, &mut extra_ct);
        }
        if !sh.notes.is_empty() {
            let n = i + 1;
            rl.push((
                "rIdCm".to_string(),
                format!("{REL}/comments"),
                format!("../comments{n}.bin"),
            ));
            rl.push((
                "rIdVml".to_string(),
                format!("{REL}/vmlDrawing"),
                format!("../drawings/vmlDrawing{n}.vml"),
            ));
            extra.push((
                format!("xl/comments{n}.bin"),
                comments_bin(&sh.notes, n as u32),
            ));
            comment_ct.push(format!("/xl/comments{n}.bin"));
            let vml = sh
                .vml
                .clone()
                .unwrap_or_else(|| crate::notesxml::vml_xml(&sh.notes, n as u32).into_bytes());
            extra.push((format!("xl/drawings/vmlDrawing{n}.vml"), vml));
            extra_ct.push((
                format!("xl/drawings/vmlDrawing{n}.vml"),
                "application/vnd.openxmlformats-officedocument.vmlDrawing".to_string(),
            ));
        }
        for (rid, n, _) in &sh.slicer_rels {
            rl.push((
                rid.clone(),
                crate::slicers_xml::REL_SLICER.to_string(),
                format!("../slicers/slicer{n}.bin"),
            ));
        }
        for (rid, n) in &sh.timeline_rels {
            rl.push((
                rid.clone(),
                crate::slicers_xml::REL_TL.to_string(),
                format!("../timelines/timeline{n}.xml"),
            ));
        }
        rl.extend(out.rels.iter().cloned());
        sheet_rels.push(rl);
        outs.push(out);
    }

    let mut r = Recs::default();
    r.empty(131);
    r.rec(128, &{
        let mut p = P::default();
        p.raw(&[0; 16]);
        let version = book.child("fileVersion");
        for key in ["appName", "lastEdited", "lowestEdited", "rupBuild"] {
            p.wstr(version.and_then(|v| v.attr(key)).unwrap_or_default());
        }
        p.0
    });
    let wbpr = book.child("workbookPr");
    r.with(153, |p| {
        let mut f: u32 = 0x0001_0020;
        if wbpr.is_some_and(|w| flag(w, "date1904")) {
            f |= 1;
        }
        p.u32(f)
            .u32(0x0003_163C)
            .wstr(wbpr.and_then(|w| w.attr("codeName")).unwrap_or(""));
    });
    if let Some(pr) = book.child("workbookProtection") {
        let pwd = pr
            .attr("workbookPassword")
            .and_then(|h| u16::from_str_radix(h, 16).ok())
            .unwrap_or(0);
        let f = u16::from(flag(pr, "lockStructure"))
            | u16::from(flag(pr, "lockWindows")) << 1
            | u16::from(flag(pr, "lockRevision")) << 2;
        r.with(534, |p| {
            p.u16(pwd).u16(0).u16(f);
        });
    }
    r.empty(135);
    let active = book
        .child("bookViews")
        .and_then(|b| b.child("workbookView"))
        .and_then(|v| num(v, "activeTab"))
        .unwrap_or(0.0) as u32;
    r.with(158, |p| {
        p.u32(1900)
            .u32(1900)
            .u32(0x7080)
            .u32(0x3C0A)
            .u32(600)
            .u32(0)
            .u32(active)
            .u8(0x78);
    });
    r.empty(136);
    r.empty(143);
    for (i, sh) in sheets.iter().enumerate() {
        r.with(156, |p| {
            p.u32(sh.state)
                .u32(sh.sheet_id)
                .wstr(&format!("rId{}", i + 1))
                .wstr(&sh.name);
        });
    }
    r.empty(144);
    let cp = book.child("calcPr");
    r.with(157, |p| {
        let get = |k: &str| cp.and_then(|c| num(c, k));
        let on = |k: &str| cp.is_some_and(|c| flag(c, k));
        let mut flags: u16 = 0x0062;

        if cp.and_then(|c| c.attr("calcCompleted")) == Some("0") {
            flags |= 0x10;
        }
        if cp.and_then(|c| c.attr("calcOnSave")) == Some("0") {
            flags &= !0x20;
        }
        if on("fullCalcOnLoad") {
            flags |= 1;
        }
        if on("iterate") {
            flags |= 4;
        }
        if cp.and_then(|c| c.attr("fullPrecision")) != Some("0") {
            flags |= 8;
        }
        p.u32(get("calcId").unwrap_or(191029.0) as u32)
            .u32(u32::from(
                cp.and_then(|c| c.attr("calcMode")) != Some("manual"),
            ))
            .u32(get("iterateCount").unwrap_or(100.0) as u32)
            .f64(get("iterateDelta").unwrap_or(0.001))
            .u32(1)
            .u16(flags);
    });
    if !caches.is_empty() {
        r.empty(pivot::W_CACHES);
        for (k, c) in caches.iter().enumerate() {
            r.with(pivot::W_CACHE, |p| {
                p.u32(c.id).wstr(&format!("rIdPc{}", k + 1));
            });
            r.empty(pivot::W_CACHE_END);
        }
        r.empty(pivot::W_CACHES_END);
    }
    r.empty(353);
    r.empty(357);
    for i in 0..ext_out.len() {
        r.with(355, |p| {
            p.wstr(&format!("rIdExt{}", i + 1));
        });
    }
    r.with(362, |p| {
        p.u32(st.xti.len() as u32);
        for &(b, a, z) in &st.xti {
            p.u32(b).u32(a as u32).u32(z as u32);
        }
    });
    r.empty(354);
    for n in &st.names {
        r.with(39, |p| name_record(p, n));
    }
    let cache_rids = |pivot: bool| -> Vec<String> {
        slicer_caches
            .iter()
            .enumerate()
            .filter(|(_, c)| c.1 == pivot)
            .map(|(k, _)| format!("rIdSc{}", k + 1))
            .collect()
    };
    crate::xlsb_slicer::book_records(&mut r, &cache_rids(true), &cache_rids(false));
    let timeline_rids: Vec<String> = (1..=timeline_caches.len())
        .map(|n| format!("rIdTc{n}"))
        .collect();
    crate::xlsb_slicer::book_timeline_records(&mut r, &timeline_rids);

    let features: Vec<&str> = crate::calcprops::features(&book).collect();
    if !features.is_empty() {
        r.rec(35, &[0, 0x11, 0, 0]);
        r.empty(5095);
        for f in features {
            r.with(5097, |p| {
                p.u32(0).wstr(f);
            });
        }
        r.empty(5096);
        r.empty(36);
    }
    r.empty(132);
    let workbook_bin = r.bytes;

    let mut rel_items: Vec<(String, String, String)> = Vec::new();
    let mut ct: Vec<(String, &str)> = Vec::new();
    for p in comment_ct {
        ct.push((p, "application/vnd.ms-excel.comments"));
    }
    for (i, o) in outs.into_iter().enumerate() {
        let n = i + 1;
        let (dir, kind, ctype) = if sheets_chart[i] {
            (
                "chartsheets",
                "chartsheet",
                "application/vnd.ms-excel.chartsheet",
            )
        } else if sheets_macro[i] > 0 {
            let intl = sheets_macro[i] == 2;
            (
                "macrosheets",
                if intl {
                    "xlIntlMacrosheet"
                } else {
                    "xlMacrosheet"
                },
                if intl {
                    "application/vnd.ms-excel.intlmacrosheet"
                } else {
                    "application/vnd.ms-excel.macrosheet"
                },
            )
        } else {
            (
                "worksheets",
                "worksheet",
                "application/vnd.ms-excel.worksheet",
            )
        };
        parts.push((format!("xl/{dir}/sheet{n}.bin"), o.bin));
        ct.push((format!("/xl/{dir}/sheet{n}.bin"), ctype));
        rel_items.push((
            format!("rId{n}"),
            if sheets_macro[i] > 0 {
                format!("http://schemas.microsoft.com/office/2006/relationships/{kind}")
            } else {
                format!("{REL}/{kind}")
            },
            format!("{dir}/sheet{n}.bin"),
        ));
        if !sheet_rels[i].is_empty() {
            parts.push((
                format!("xl/{dir}/_rels/sheet{n}.bin.rels"),
                rels_xml(&sheet_rels[i]),
            ));
        }
    }
    for (name, bytes) in extra {
        parts.push((name, bytes));
    }
    for (i, t) in tables.iter().enumerate() {
        parts.push((
            format!("xl/tables/table{}.bin", i + 1),
            table_bin(t, &mut warnings),
        ));
        ct.push((
            format!("/xl/tables/table{}.bin", i + 1),
            "application/vnd.ms-excel.table",
        ));
    }
    for (k, c) in caches.iter().enumerate() {
        let n = k + 1;
        let rid = "rId1";
        parts.push((
            format!("xl/pivotCache/pivotCacheDefinition{n}.bin"),
            pivot::cache_def_bin(&c.def, rid, &mut warnings),
        ));
        ct.push((
            format!("/xl/pivotCache/pivotCacheDefinition{n}.bin"),
            "application/vnd.ms-excel.pivotCacheDefinition",
        ));
        rel_items.push((
            format!("rIdPc{n}"),
            format!("{REL}/pivotCacheDefinition"),
            format!("pivotCache/pivotCacheDefinition{n}.bin"),
        ));
        if let Some(rec) = &c.records {
            parts.push((
                format!("xl/pivotCache/pivotCacheRecords{n}.bin"),
                pivot::cache_records_bin(rec, &c.def),
            ));
            parts.push((
                format!("xl/pivotCache/_rels/pivotCacheDefinition{n}.bin.rels"),
                rels_xml(&[(
                    rid.to_string(),
                    format!("{REL}/pivotCacheRecords"),
                    format!("pivotCacheRecords{n}.bin"),
                )]),
            ));
            ct.push((
                format!("/xl/pivotCache/pivotCacheRecords{n}.bin"),
                "application/vnd.ms-excel.pivotCacheRecords",
            ));
        }
    }
    for (k, pv) in pivots.iter().enumerate() {
        let n = k + 1;
        parts.push((
            format!("xl/pivotTables/pivotTable{n}.bin"),
            pivot::table_bin(&pv.node, caches[pv.cache].id, &mut warnings),
        ));
        parts.push((
            format!("xl/pivotTables/_rels/pivotTable{n}.bin.rels"),
            rels_xml(&[(
                "rId1".to_string(),
                format!("{REL}/pivotCacheDefinition"),
                format!("../pivotCache/pivotCacheDefinition{}.bin", pv.cache + 1),
            )]),
        ));
        ct.push((
            format!("/xl/pivotTables/pivotTable{n}.bin"),
            "application/vnd.ms-excel.pivotTable",
        ));
    }
    for (k, (node, _)) in slicer_caches.iter().enumerate() {
        let n = k + 1;
        parts.push((
            format!("xl/slicerCaches/slicerCache{n}.bin"),
            crate::xlsb_slicer::cache_bin(node),
        ));
        ct.push((
            format!("/xl/slicerCaches/slicerCache{n}.bin"),
            crate::xlsb_slicer::CT_CACHE_BIN,
        ));
        rel_items.push((
            format!("rIdSc{n}"),
            crate::slicers_xml::REL_CACHE.to_string(),
            format!("slicerCaches/slicerCache{n}.bin"),
        ));
    }
    for (k, bin) in slicer_parts.into_iter().enumerate() {
        let n = k + 1;
        parts.push((format!("xl/slicers/slicer{n}.bin"), bin));
        ct.push((
            format!("/xl/slicers/slicer{n}.bin"),
            crate::xlsb_slicer::CT_SLICER_BIN,
        ));
    }
    for (k, xml) in timeline_caches.into_iter().enumerate() {
        let n = k + 1;
        parts.push((format!("xl/timelineCaches/timelineCache{n}.xml"), xml));
        ct.push((
            format!("/xl/timelineCaches/timelineCache{n}.xml"),
            crate::slicers_xml::CT_TL_CACHE,
        ));
        rel_items.push((
            format!("rIdTc{n}"),
            crate::slicers_xml::REL_TL_CACHE.to_string(),
            format!("timelineCaches/timelineCache{n}.xml"),
        ));
    }
    for (k, xml) in timeline_parts.into_iter().enumerate() {
        let n = k + 1;
        parts.push((format!("xl/timelines/timeline{n}.xml"), xml));
        ct.push((
            format!("/xl/timelines/timeline{n}.xml"),
            crate::slicers_xml::CT_TL,
        ));
    }
    for (i, e) in ext_out.into_iter().enumerate() {
        let n = i + 1;
        parts.push((format!("xl/externalLinks/externalLink{n}.bin"), e.bin));
        parts.push((
            format!("xl/externalLinks/_rels/externalLink{n}.bin.rels"),
            e.rels,
        ));
        ct.push((
            format!("/xl/externalLinks/externalLink{n}.bin"),
            "application/vnd.ms-excel.externalLink",
        ));
        rel_items.push((
            format!("rIdExt{n}"),
            format!("{REL}/externalLink"),
            format!("externalLinks/externalLink{n}.bin"),
        ));
    }
    let mut next = sheets.len() + 1;
    let mut add_rel = |ty: &str, target: &str| {
        rel_items.push((format!("rId{next}"), ty.to_string(), target.to_string()));
        next += 1;
    };
    let (strings, styles) = strings_and_styles(pkg, sst_refs)?;
    parts.push(("xl/sharedStrings.bin".into(), strings));
    ct.push((
        "/xl/sharedStrings.bin".into(),
        "application/vnd.ms-excel.sharedStrings",
    ));
    add_rel(&format!("{REL}/sharedStrings"), "sharedStrings.bin");
    if let Some(s) = styles {
        parts.push(("xl/styles.bin".into(), s));
        ct.push(("/xl/styles.bin".into(), "application/vnd.ms-excel.styles"));
        add_rel(&format!("{REL}/styles"), "styles.bin");
    }
    if pkg.part("xl/metadata.xml").is_some() {
        parts.push(("xl/metadata.bin".into(), metadata_bin()));
        ct.push((
            "/xl/metadata.bin".into(),
            "application/vnd.ms-excel.sheetMetadata",
        ));
        add_rel(&format!("{REL}/sheetMetadata"), "metadata.bin");
    }
    if let Some(v) = pkg.part("xl/vbaProject.bin") {
        parts.push(("xl/vbaProject.bin".into(), v.to_vec()));
        ct.push((
            "/xl/vbaProject.bin".into(),
            "application/vnd.ms-office.vbaProject",
        ));
        add_rel(
            "http://schemas.microsoft.com/office/2006/relationships/vbaProject",
            "vbaProject.bin",
        );
    }
    if let Some(r) = book_rels
        .iter()
        .find(|r| r.kind() == "theme" && !r.external)
    {
        let tp = resolve(dir_of(book_part), &r.target);
        if let Some(b) = pkg.part(&tp) {
            parts.push((tp.clone(), b.to_vec()));
            ct.push((
                format!("/{tp}"),
                "application/vnd.openxmlformats-officedocument.theme+xml",
            ));
            let rel_target = tp.strip_prefix("xl/").unwrap_or(&tp).to_string();
            add_rel(&format!("{REL}/theme"), &rel_target);
        }
    }
    parts.push(("xl/workbook.bin".into(), workbook_bin));
    parts.push(("xl/_rels/workbook.bin.rels".into(), rels_xml(&rel_items)));
    let mut root_rels = vec![(
        "rId1".to_string(),
        format!("{REL}/officeDocument"),
        "xl/workbook.bin".to_string(),
    )];
    for (name, ty, ctype) in [
        (
            "docProps/core.xml",
            "http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties",
            "application/vnd.openxmlformats-package.core-properties+xml",
        ),
        (
            "docProps/app.xml",
            "http://schemas.openxmlformats.org/officeDocument/2006/relationships/extended-properties",
            "application/vnd.openxmlformats-officedocument.extended-properties+xml",
        ),
        (
            "docProps/custom.xml",
            "http://schemas.openxmlformats.org/officeDocument/2006/relationships/custom-properties",
            "application/vnd.openxmlformats-officedocument.custom-properties+xml",
        ),
    ] {
        if let Some(b) = pkg.part(name) {
            parts.push((name.to_string(), b.to_vec()));
            ct.push((format!("/{name}"), ctype));
            root_rels.push((format!("rId{}", root_rels.len() + 1), ty.to_string(), name.to_string()));
        }
    }
    parts.push(("_rels/.rels".into(), rels_xml(&root_rels)));
    let mut cts = String::from(
        "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"bin\" ContentType=\"application/vnd.ms-excel.sheet.binary.macroEnabled.main\"/><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/>",
    );
    for (p, t) in &ct {
        cts.push_str(&format!("<Override PartName=\"{p}\" ContentType=\"{t}\"/>"));
    }
    let mut exts: Vec<String> = Vec::new();
    for (p, t) in &extra_ct {
        match p.rsplit_once('.').map(|x| x.1.to_ascii_lowercase()) {
            Some(e) if e == "xml" => {
                cts.push_str(&format!(
                    "<Override PartName=\"/{p}\" ContentType=\"{t}\"/>"
                ));
            }
            Some(e) if e != "rels" && !exts.contains(&e) => {
                cts.push_str(&format!("<Default Extension=\"{e}\" ContentType=\"{t}\"/>"));
                exts.push(e);
            }
            _ => {}
        }
    }
    cts.push_str("</Types>");

    rayon::spawn(move || drop(sheets));

    let listed: Vec<(&str, &[u8])> = std::iter::once(("[Content_Types].xml", cts.as_bytes()))
        .chain(parts.iter().map(|(n, b)| (n.as_str(), b.as_slice())))
        .collect();
    if let Some(bytes) = crate::zipout::write_zip(&listed)? {
        return Ok((bytes, warnings));
    }

    let mut out = std::io::Cursor::new(Vec::new());
    {
        let mut zw = zip::ZipWriter::new(&mut out);
        let opts = zip::write::SimpleFileOptions::default();
        for (name, bytes) in &listed {
            zw.start_file(*name, opts).map_err(|e| e.to_string())?;
            zw.write_all(bytes).map_err(|e| e.to_string())?;
        }
        zw.finish().map_err(|e| e.to_string())?;
    }
    Ok((out.into_inner(), warnings))
}

fn copy_reach(
    pkg: &Package,
    name: &str,
    out: &mut Vec<(String, Vec<u8>)>,
    cts: &mut Vec<(String, String)>,
) {
    if out.iter().any(|(n, _)| n == name) {
        return;
    }
    let Some(b) = pkg.part(name) else { return };
    out.push((name.to_string(), b.to_vec()));
    if let Some(c) = pkg.content_type(name) {
        cts.push((name.to_string(), c.to_string()));
    }
    let rn = crate::package::rels_name(name);
    if let Some(r) = pkg.part(&rn) {
        out.push((rn, r.to_vec()));
    }
    for rel in pkg.rels(name) {
        if !rel.external {
            copy_reach(pkg, &resolve(dir_of(name), &rel.target), out, cts);
        }
    }
}

fn rels_xml(items: &[(String, String, String)]) -> Vec<u8> {
    let mut s = format!(
        "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n<Relationships xmlns=\"{PKG_REL}\">"
    );
    for (id, ty, target) in items {
        s.push_str(&format!(
            "<Relationship Id=\"{id}\" Type=\"{ty}\" Target=\"{}\"{}/>",
            crate::rawxml::escape_attr(target),
            if ty.ends_with("/hyperlink") {
                " TargetMode=\"External\""
            } else {
                ""
            }
        ));
    }
    s.push_str("</Relationships>");
    s.into_bytes()
}
