use super::cur::Cur;
use super::rcf;
use super::rchart;
use super::rcomments;
use super::rdraw;
use super::read::{ref8, Fx};
use super::rextras;
use super::rstyles::Styles;
use super::Rec;
use crate::xlsb::{
    cell_name, error_name, esc, mem_attr, rect_name, rk_value, table_input, write_cell, Cell, Dec,
    DirectCells, Form, Val,
};
use std::collections::BTreeMap;
use std::fmt::Write as _;

pub(super) const MAIN: &str = "http://schemas.openxmlformats.org/spreadsheetml/2006/main";
pub(super) const REL: &str = "http://schemas.openxmlformats.org/officeDocument/2006/relationships";

pub(super) struct SheetOut {
    pub xml: String,

    pub rels: Vec<(String, String, String)>,

    pub parts: Vec<(String, Vec<u8>)>,
    pub code_name: Option<String>,

    pub cells: Option<DirectCells>,
}

struct Pending<'a> {
    row: u32,
    i: usize,
    col: u32,
    slot: usize,
    own: bool,
    src: PendingSrc<'a>,
}

enum PendingSrc<'a> {
    Tokens(Vec<u8>, Vec<u8>),
    Own(&'a [u8], &'a [u8]),
    Member(std::sync::Arc<Shared>),
}

#[derive(Default)]
struct RowInfo {
    height: Option<f64>,

    auto_height: Option<f64>,
    hidden: bool,
    level: u8,
    collapsed: bool,
    xf: Option<u16>,
}

struct Shared {
    rgce: Vec<u8>,
    extra: Vec<u8>,
}

fn decode_pending(
    f: &crate::xlsb::Formulas,
    (idx, cp): (u32, u16),
    pending: &[Pending<'_>],
    cells: &mut BTreeMap<u32, Vec<Cell>>,
    sheet: &str,
    warnings: &mut Vec<String>,
) {
    use rayon::prelude::*;
    let done: Vec<Result<Dec, String>> = pending
        .par_iter()
        .map(|p| {
            let base = (p.row, p.col);

            let transcode =
                |r: &[u8], e: &[u8]| super::ptg::to_biff12(r, e, base, cp, &mut |_, _| None);
            let (a, b) = match &p.src {
                PendingSrc::Tokens(a, b) => return f.decode(a, b, base, Some(idx)),
                PendingSrc::Own(r, e) => transcode(r, e)?,
                PendingSrc::Member(s) => transcode(&s.rgce, &s.extra)?,
            };
            f.decode(&a, &b, base, Some(idx))
        })
        .collect();
    let mut late: Vec<(usize, String)> = Vec::new();
    for (p, r) in pending.iter().zip(done) {
        let Some(c) = cells.get_mut(&p.row).and_then(|l| l.get_mut(p.i)) else {
            continue;
        };
        let open = matches!(c.form, Form::Pending);
        if open {
            c.form = Form::None;
        }
        match r {
            Ok(Dec::Text(t, m)) => {
                c.mem = mem_attr(&m);
                if open {
                    c.form = Form::Text(t);
                }
            }
            Ok(Dec::Exp { .. }) => {}
            Err(e) => {
                let what = if p.own { "formula" } else { "shared formula" };
                late.push((
                    p.slot,
                    format!(
                        "{sheet}!{}: {what} not supported: {e}",
                        cell_name(p.row, p.col)
                    ),
                ));
            }
        }
    }
    crate::xlsb::splice_warnings(warnings, late);
}

fn formula_value(b: &[u8]) -> (Val, bool) {
    if b[6] == 0xFF && b[7] == 0xFF {
        match b[0] {
            0 => (Val::Text(String::new()), true),
            1 => (Val::Bool(b[2] != 0), false),
            2 => match error_name(b[2]) {
                Some(n) => (Val::Err(n), false),
                None => (Val::Blank, false),
            },
            _ => (Val::Text(String::new()), false),
        }
    } else {
        let mut a = [0u8; 8];
        a.copy_from_slice(b);
        (Val::Num(f64::from_le_bytes(a)), false)
    }
}

#[allow(clippy::too_many_arguments)]
pub(super) fn read_sheet<'a>(
    recs: &[Rec<'a>],
    sst: &[String],
    fx: &mut Fx,
    cp: u16,
    idx: u32,
    sheet: &str,
    warnings: &mut Vec<String>,
    styles: &mut Styles,
    blips: &[Option<rdraw::Blip>],
    direct: bool,
) -> Result<SheetOut, String> {
    let mut pending: Vec<Pending<'a>> = Vec::new();
    let fixed = direct && fx.names_fixed();
    let mut rows: BTreeMap<u32, RowInfo> = BTreeMap::new();
    let mut cells: BTreeMap<u32, Vec<Cell>> = BTreeMap::new();
    let mut cols: Vec<(u32, u32, u16, u16, u16)> = Vec::new();
    let mut merges: Vec<(u32, u32, u32, u32)> = Vec::new();
    let mut shared: BTreeMap<(u32, u32), std::sync::Arc<Shared>> = BTreeMap::new();
    let mut array_masters: Vec<(u32, u32)> = Vec::new();
    let mut pending_string: Option<(u32, usize)> = None;
    let mut last_formula: Option<(u32, usize)> = None;
    let mut code_name = None;
    let mut wsbool = 0x04C1u16;
    let (mut def_col_width, mut def_row_h): (Option<u16>, Option<(u16, f64)>) = (None, None);

    let mut std_width: Option<u16> = None;
    let mut win2 = 0x06B6u16;

    let mut top_left = (0u16, 0u16);
    let mut page_layout = false;
    let mut tab_color: Option<String> = None;
    let mut zoom: Option<(u16, u16)> = None;
    let mut pane: Option<(u16, u16, u16, u16)> = None;
    let mut pane_active = 0u8;

    let mut sels: Vec<String> = Vec::new();
    let mut margins = [0.75, 0.75, 1.0, 1.0];
    let mut setup: Option<Vec<u8>> = None;

    let mut print_opts = [false; 4];
    let mut hbreaks: Vec<u16> = Vec::new();
    let mut vbreaks: Vec<u16> = Vec::new();
    let (mut header, mut footer) = (String::new(), String::new());
    let mut links: Vec<rextras::Link> = Vec::new();
    let mut validations: Vec<String> = Vec::new();
    let mut cf_groups: Vec<rcf::Group> = Vec::new();
    let mut cf_exes: Vec<rcf::Ex> = Vec::new();
    let mut cf_no = 0u16;
    let mut note_objs: Vec<rcomments::NoteObj> = Vec::new();
    let mut notes: Vec<rcomments::Note> = Vec::new();
    let mut pend: Vec<rdraw::Pending> = Vec::new();
    let mut escs = rdraw::EscState::default();
    let mut shapes: Vec<rdraw::Shape> = Vec::new();
    let mut want_text = false;
    let mut chart_cur: Option<rchart::ChartRecs> = None;
    let mut in_note = false;
    let mut feats: Vec<super::rtable::Feat> = Vec::new();
    let mut depth = 0i32;
    let mut ctx_row = 0u32;
    let _ = &mut ctx_row;
    for r in recs {
        let mut c = Cur::new(r.d);
        if r.id == 0x809 {
            depth += 1;
            if depth == 2 {
                chart_cur = Some(Vec::new());
            }
            continue;
        }
        if r.id == 0x0A {
            depth -= 1;
            if depth == 1 {
                if let Some(recs) = chart_cur.take() {
                    let what = format!("{sheet}: chart");
                    let xml = rchart::to_xml(&recs, fx, cp, &what, warnings);
                    if let Some(sh) = shapes
                        .iter_mut()
                        .rev()
                        .find(|s| s.ot == 5 && s.chart.is_none())
                    {
                        sh.chart = xml;
                    }
                }
            }
            continue;
        }
        if depth > 1 {
            if let Some(c) = chart_cur.as_mut() {
                let mut d = r.d.to_vec();
                for k in &r.cont {
                    d.extend_from_slice(k);
                }
                c.push((r.id, d));
            }
            continue;
        }
        match r.id {
            0x208 => {
                let row = u32::from(c.u16()?);
                c.take(4)?;
                let ht = c.u16()?;
                c.take(4)?;
                let flags = c.u32()?;
                let info = rows.entry(row).or_default();
                if flags & 0x40 != 0 && ht & 0x8000 == 0 {
                    info.height = Some(f64::from(ht & 0x7FFF) / 20.0);
                } else if flags & 0x40 == 0 && ht & 0x8000 == 0 {
                    info.auto_height = Some(f64::from(ht & 0x7FFF) / 20.0);
                }
                info.hidden = flags & 0x20 != 0;
                info.level = (flags & 7) as u8;
                info.collapsed = flags & 0x10 != 0;
                if flags & 0x80 != 0 {
                    info.xf = Some(((flags >> 16) & 0xFFF) as u16);
                }
            }
            0xFD | 0x203 | 0x27E | 0x201 | 0x205 | 0x204 => {
                let row = u32::from(c.u16()?);
                let col = u32::from(c.u16()?);
                let xf = c.u16()?;
                let val = match r.id {
                    0xFD => Val::Sst(c.u32()?),
                    0x203 => Val::Num(c.f64()?),
                    0x27E => Val::Num(rk_value(c.u32()?)),
                    0x201 => Val::Blank,
                    0x205 => {
                        let v = c.u8()?;
                        if c.u8()? != 0 {
                            error_name(v).map_or(Val::Blank, Val::Err)
                        } else {
                            Val::Bool(v != 0)
                        }
                    }
                    _ => Val::Text(c.long_str(cp)?),
                };
                cells.entry(row).or_default().push(Cell {
                    row,
                    col,
                    xf: u32::from(xf),
                    val,
                    formula: false,
                    form: Form::None,
                    cm: 0,
                    mem: String::new(),
                });
            }
            0xBD => {
                let row = u32::from(c.u16()?);
                let first = u32::from(c.u16()?);
                let n = (r.d.len().saturating_sub(6)) / 6;
                for k in 0..n {
                    let xf = c.u16()?;
                    let rk = c.u32()?;
                    cells.entry(row).or_default().push(Cell {
                        row,
                        col: first + k as u32,
                        xf: u32::from(xf),
                        val: Val::Num(rk_value(rk)),
                        formula: false,
                        form: Form::None,
                        cm: 0,
                        mem: String::new(),
                    });
                }
            }
            0xBE => {
                let row = u32::from(c.u16()?);
                let first = u32::from(c.u16()?);
                let n = (r.d.len().saturating_sub(6)) / 2;
                for k in 0..n {
                    let xf = c.u16()?;
                    cells.entry(row).or_default().push(Cell {
                        row,
                        col: first + k as u32,
                        xf: u32::from(xf),
                        val: Val::Blank,
                        formula: false,
                        form: Form::None,
                        cm: 0,
                        mem: String::new(),
                    });
                }
            }
            0x06 | 0x206 | 0x406 => {
                let row = u32::from(c.u16()?);
                let col = u32::from(c.u16()?);
                let xf = c.u16()?;
                let (val, str_follows) = formula_value(c.take(8)?);
                c.u16()?;
                c.u32()?;
                let cce = usize::from(c.u16()?);
                let rgce = c.take(cce)?;
                let extra = c.rest();
                let base = (row, col);
                let mut form = Form::None;
                let mut mem = String::new();

                let mut later: Option<(bool, PendingSrc<'a>)> = None;
                let exp = matches!(rgce.first(), Some(1 | 2));
                let dec = if fixed && !exp {
                    later = Some((true, PendingSrc::Own(rgce, extra)));
                    None
                } else if direct {
                    match fx.transcode(rgce, extra, base, cp) {
                        Ok((a, b)) if !exp => {
                            later = Some((true, PendingSrc::Tokens(a, b)));
                            None
                        }
                        Ok((a, b)) => Some(fx.f.decode(&a, &b, base, Some(idx))),
                        Err(e) => Some(Err(e)),
                    }
                } else {
                    Some(fx.text(rgce, extra, base, Some(idx), cp))
                };
                match dec {
                    None => {}
                    Some(Ok(Dec::Text(t, m))) => (form, mem) = (Form::Text(t), mem_attr(&m)),
                    Some(Ok(Dec::Exp {
                        row: mr,
                        col: mc,
                        table,
                    })) => {
                        if table || (mr, mc) == (row, col) {
                            form = Form::Master;
                        } else if let Some(s) = shared.get(&(mr, mc)) {
                            let member = if fixed {
                                later = Some((false, PendingSrc::Member(s.clone())));
                                Ok(None)
                            } else if direct {
                                match fx.transcode(&s.rgce, &s.extra, base, cp) {
                                    Ok((a, b)) => {
                                        later = Some((false, PendingSrc::Tokens(a, b)));
                                        Ok(None)
                                    }
                                    Err(e) => Err(e),
                                }
                            } else {
                                fx.text(&s.rgce, &s.extra, base, Some(idx), cp).map(Some)
                            };
                            match member {
                                Ok(None) | Ok(Some(Dec::Exp { .. })) => {}
                                Ok(Some(Dec::Text(t, m))) => {
                                    (form, mem) = (Form::Text(t), mem_attr(&m));
                                }
                                Err(e) => warnings.push(format!(
                                    "{sheet}!{}: shared formula not supported: {e}",
                                    cell_name(row, col)
                                )),
                            }
                        } else if !array_masters.contains(&(mr, mc)) {
                            form = Form::Master;
                        }
                    }
                    Some(Err(e)) => warnings.push(format!(
                        "{sheet}!{}: formula not supported: {e}",
                        cell_name(row, col)
                    )),
                }
                let list = cells.entry(row).or_default();
                if let Some((own, src)) = later {
                    form = Form::Pending;
                    pending.push(Pending {
                        row,
                        i: list.len(),
                        col,
                        slot: warnings.len(),
                        own,
                        src,
                    });
                }
                list.push(Cell {
                    row,
                    col,
                    xf: u32::from(xf),
                    val,
                    formula: true,
                    form,
                    cm: 0,
                    mem,
                });
                last_formula = Some((row, list.len() - 1));
                if str_follows {
                    pending_string = last_formula;
                }
            }
            0x207 => {
                if let Some((row, i)) = pending_string.take() {
                    let n = usize::from(c.u16()?);
                    let s = c.xl_chars(n, cp)?;
                    if let Some(cell) = cells.get_mut(&row).and_then(|l| l.get_mut(i)) {
                        cell.val = Val::Text(s);
                    }
                }
            }
            0x4BC => {
                let (r0, c0, _r1, _c1) = {
                    let (a, b, d, e) = (
                        u32::from(c.u16()?),
                        u32::from(c.u16()?),
                        u32::from(c.u8()?),
                        u32::from(c.u8()?),
                    );
                    (a, d, b, e)
                };
                c.u8()?;
                c.u8()?;
                let cce = usize::from(c.u16()?);
                let rgce = c.take(cce)?.to_vec();
                let extra = c.rest().to_vec();

                if let Some((row, i)) = last_formula {
                    if let Some(cell) = cells.get_mut(&row).and_then(|l| l.get_mut(i)) {
                        if matches!(cell.form, Form::Master) {
                            match fx.text(&rgce, &extra, (row, cell.col), Some(idx), cp) {
                                Ok(Dec::Text(t, m)) => {
                                    (cell.form, cell.mem) = (Form::Text(t), mem_attr(&m));
                                }
                                Ok(Dec::Exp { .. }) => cell.form = Form::None,
                                Err(e) => {
                                    cell.form = Form::None;
                                    warnings.push(format!(
                                        "{sheet}!{}: formula not supported: {e}",
                                        cell_name(row, cell.col)
                                    ));
                                }
                            }
                        }
                    }
                }
                shared.insert((r0, c0), std::sync::Arc::new(Shared { rgce, extra }));
            }
            0x221 => {
                let (r0, c0, r1, c1) = {
                    let (a, b, d, e) = (
                        u32::from(c.u16()?),
                        u32::from(c.u16()?),
                        u32::from(c.u8()?),
                        u32::from(c.u8()?),
                    );
                    (a, d, b, e)
                };
                c.u16()?;
                c.u32()?;
                let cce = usize::from(c.u16()?);
                let rgce = c.take(cce)?.to_vec();
                let extra = c.rest().to_vec();
                if let Some((row, i)) = last_formula {
                    if let Some(cell) = cells.get_mut(&row).and_then(|l| l.get_mut(i)) {
                        if matches!(cell.form, Form::Master) {
                            let at = (row, cell.col);
                            match fx.text(&rgce, &extra, at, Some(idx), cp) {
                                Ok(Dec::Text(t, m)) => {
                                    cell.mem = mem_attr(&m);
                                    array_masters.push(at);
                                    cell.form = Form::Array(t, (r0, c0, r1, c1));
                                }
                                Ok(Dec::Exp { .. }) => cell.form = Form::None,
                                Err(e) => {
                                    cell.form = Form::None;
                                    warnings.push(format!(
                                        "{sheet}!{}: array formula not supported: {e}",
                                        cell_name(row, cell.col)
                                    ));
                                }
                            }
                        }
                    }
                }
            }
            0x236 => {
                let (r0, c0, r1, c1) = {
                    let (a, b, d, e) = (
                        u32::from(c.u16()?),
                        u32::from(c.u16()?),
                        u32::from(c.u8()?),
                        u32::from(c.u8()?),
                    );
                    (a, d, b, e)
                };
                let flags = c.u16()?;
                let (ir1, ic1) = (u32::from(c.u16()?), u32::from(c.u16()?));
                let (ir2, ic2) = (u32::from(c.u16()?), u32::from(c.u16()?));

                let two = flags & 8 != 0;
                let mut f = format!("<f t=\"dataTable\" ref=\"{}\"", rect_name(r0, c0, r1, c1));
                if two {
                    f.push_str(" dt2D=\"1\"");
                } else if flags & 4 != 0 {
                    f.push_str(" dtr=\"1\"");
                }
                table_input(&mut f, 1, (ir1, ic1), flags & 0x10 != 0);
                if two {
                    table_input(&mut f, 2, (ir2, ic2), flags & 0x20 != 0);
                }
                f.push_str("/>");
                if let Some((row, i)) = last_formula {
                    if let Some(cell) = cells.get_mut(&row).and_then(|l| l.get_mut(i)) {
                        if matches!(cell.form, Form::Master) {
                            cell.form = Form::DataTable(f);
                        }
                    }
                }
            }
            0x7D => {
                let a = u32::from(c.u16()?);
                let b = u32::from(c.u16()?);
                let w = c.u16()?;
                let xf = c.u16()?;
                let fl = c.u16()?;
                cols.push((a, b, w, xf, fl));
            }
            0xE5 => {
                let n = usize::from(c.u16()?);
                for _ in 0..n {
                    merges.push(ref8(&mut c)?);
                }
            }

            0x55 if wsbool & 0x10 == 0 => def_col_width = Some(c.u16()?),
            0x99 => std_width = Some(c.u16()?),
            0x225 => {
                let fl = c.u16()?;
                let h = c.u16()?;
                def_row_h = Some((fl, f64::from(h) / 20.0));
            }
            0x81 => wsbool = c.u16()?,
            0x23E => {
                win2 = c.u16()?;
                top_left = (c.u16()?, c.u16()?);
            }
            0x88B => page_layout = r.d.get(14).is_some_and(|f| f & 1 != 0),
            0x862 => tab_color = tab_color_xml(r.d),
            0xA0 => zoom = Some((c.u16()?, c.u16()?)),
            0x41 => {
                pane = Some((c.u16()?, c.u16()?, c.u16()?, c.u16()?));
                pane_active = c.u8().unwrap_or(0);
            }
            0x1D => {
                let pnn = c.take(1)?[0];
                let (r, col) = (c.u16()?, c.u16()?);
                let holder = c.u16()?;
                let n = c.u16()?;

                let mut refs = Vec::new();
                for _ in 0..n {
                    let (r0, r1) = (c.u16()?, c.u16()?);
                    let cc = c.take(2)?;
                    refs.push(super::rextras::ref_str((
                        u32::from(r0),
                        u32::from(cc[0]),
                        u32::from(r1),
                        u32::from(cc[1]),
                    )));
                }
                let rng = if refs.is_empty() {
                    cell_name(u32::from(r), u32::from(col))
                } else {
                    refs.join(" ")
                };
                let pane = match pnn {
                    0 => " pane=\"bottomRight\"",
                    1 => " pane=\"topRight\"",
                    2 => " pane=\"bottomLeft\"",
                    _ => "",
                };
                let id = match holder {
                    0 => String::new(),
                    id => format!(" activeCellId=\"{id}\""),
                };
                sels.push(format!(
                    "<selection{pane} activeCell=\"{}\"{id} sqref=\"{rng}\"/>",
                    cell_name(u32::from(r), u32::from(col))
                ));
            }
            0x26..=0x29 => margins[(r.id - 0x26) as usize] = c.f64()?,
            0xA1 => setup = Some(r.d.to_vec()),
            0x2A => print_opts[0] = c.u16()? != 0,
            0x2B => print_opts[1] = c.u16()? != 0,
            0x83 => print_opts[2] = c.u16()? != 0,
            0x84 => print_opts[3] = c.u16()? != 0,
            0x1B | 0x1A => {
                let n = c.u16()?;
                let list = if r.id == 0x1B {
                    &mut hbreaks
                } else {
                    &mut vbreaks
                };
                for _ in 0..n {
                    list.push(c.u16()?);
                    c.u16()?;
                    c.u16()?;
                }
            }
            0x14 | 0x15 => {
                let s = if r.d.is_empty() {
                    String::new()
                } else {
                    c.long_str(cp)?
                };
                if r.id == 0x14 {
                    header = s;
                } else {
                    footer = s;
                }
            }
            0x1BA => {
                let n = usize::from(c.u16()?);
                let s = c.xl_chars(n, cp)?;
                if !s.is_empty() {
                    code_name = Some(s);
                }
            }
            0x1B8 => match rextras::hlink(r.d) {
                Ok(l) => links.push(l),
                Err(e) => warnings.push(format!("{sheet}: hyperlink not read: {e}")),
            },
            0x800 => {
                if let Ok((rc, text)) = rextras::hlink_tooltip(r.d) {
                    if let Some(l) = links.iter_mut().rev().find(|l| l.rect == rc) {
                        l.tooltip = Some(text);
                    }
                }
            }
            0x1B0 => {
                cf_no += 1;
                match rcf::header(r.d, cf_no) {
                    Ok(g) => cf_groups.push(g),
                    Err(e) => warnings.push(format!("{sheet}: conditional format not read: {e}")),
                }
            }
            0x1B1 => {
                if let Some(g) = cf_groups.last_mut() {
                    g.rules.push(r.d.to_vec());
                }
            }
            0x879 => {
                cf_no += 1;
                match rcf::header(r.d.get(12..).unwrap_or(&[]), cf_no) {
                    Ok(g) => cf_groups.push(g),
                    Err(e) => warnings.push(format!("{sheet}: conditional format not read: {e}")),
                }
            }
            0x87A => {
                if let Some(g) = cf_groups.last_mut() {
                    g.rules12.push(r.d.to_vec());
                }
            }
            0x87B => cf_exes.extend(rcf::ex(r.d)),
            0xEC => {
                let mut full = r.d.to_vec();
                for c in &r.cont {
                    full.extend_from_slice(c);
                }
                rdraw::scan(&full, &mut pend, &mut escs);
            }
            0x5D => {
                in_note = false;
                want_text = false;
                let head = rdraw::obj_head(r.d);
                let p = pend.pop();
                if let Some(id) = rcomments::obj_note_id(r.d) {
                    in_note = true;
                    note_objs.push(rcomments::NoteObj {
                        id,
                        spid: p.as_ref().map_or(0, |p| p.spid),
                        anchor: p.and_then(|p| p.anchor),
                        text: None,
                    });
                } else if let (Some((ot, id)), Some(p)) = (head, p) {
                    shapes.push(rdraw::Shape {
                        p,
                        ot,
                        id,
                        text: String::new(),
                        chart: None,
                    });
                    want_text = true;
                }

                for c in &r.cont {
                    if c.len() >= 8 && (0xF000..0xF200).contains(&u16::from_le_bytes([c[2], c[3]]))
                    {
                        rdraw::scan(c, &mut pend, &mut escs);
                    }
                }
            }
            0x1B6 => {
                if let (true, Some(o)) = (in_note, note_objs.last_mut()) {
                    o.text = Some(rcomments::txo_text(r));
                } else if let (true, Some(sh)) = (want_text, shapes.last_mut()) {
                    sh.text = rcomments::txo_text(r);
                }
                in_note = false;
                want_text = false;
            }
            0x872 | 0x878 => match super::rtable::feature(r, cp) {
                Ok(f) => feats.push(f),
                Err(e) => warnings.push(format!("{sheet}: table not read: {e}")),
            },
            0x877 => {
                if let Err(e) = super::rtable::list12(r, &mut feats, cp) {
                    warnings.push(format!("{sheet}: table style not read: {e}"));
                }
            }
            0x1C => notes.extend(rcomments::note(r.d)),
            0x1BE => match rextras::dv(r.d, cp, fx, idx) {
                Ok(x) => validations.push(x),
                Err(e) => warnings.push(format!("{sheet}: data validation not read: {e}")),
            },
            _ => {}
        }
    }
    if !pending.is_empty() {
        decode_pending(&fx.f, (idx, cp), &pending, &mut cells, sheet, warnings);
    }
    let mut rels: Vec<(String, String, String)> = Vec::new();

    let mut x = String::new();
    let _ = write!(x, "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<worksheet xmlns=\"{MAIN}\" xmlns:r=\"{REL}\">");

    let mut pr = tab_color.unwrap_or_default();
    if wsbool & 0x40 == 0 || wsbool & 0x80 == 0 {
        let _ = write!(
            pr,
            "<outlinePr{}{}/>",
            if wsbool & 0x40 == 0 {
                " summaryBelow=\"0\""
            } else {
                ""
            },
            if wsbool & 0x80 == 0 {
                " summaryRight=\"0\""
            } else {
                ""
            }
        );
    }
    if wsbool & 0x100 != 0 {
        pr.push_str("<pageSetUpPr fitToPage=\"1\"/>");
    }
    if code_name.is_some() || !pr.is_empty() {
        let _ = write!(
            x,
            "<sheetPr{}>{pr}</sheetPr>",
            code_name
                .as_ref()
                .map(|n| format!(" codeName=\"{}\"", esc(n)))
                .unwrap_or_default()
        );
    }

    {
        let mut v = String::from("<sheetView");

        if win2 & 0x01 != 0 {
            v.push_str(" showFormulas=\"1\"");
        }
        if win2 & 0x02 == 0 {
            v.push_str(" showGridLines=\"0\"");
        }
        if win2 & 0x04 == 0 {
            v.push_str(" showRowColHeaders=\"0\"");
        }
        if win2 & 0x10 == 0 {
            v.push_str(" showZeros=\"0\"");
        }
        if win2 & 0x40 != 0 {
            v.push_str(" rightToLeft=\"1\"");
        }
        if win2 & 0x200 != 0 {
            v.push_str(" tabSelected=\"1\"");
        }
        if page_layout {
            v.push_str(" view=\"pageLayout\"");
        } else if win2 & 0x800 != 0 {
            v.push_str(" view=\"pageBreakPreview\"");
        }
        if top_left != (0, 0) {
            let cell = cell_name(u32::from(top_left.0), u32::from(top_left.1));
            let _ = write!(v, " topLeftCell=\"{cell}\"");
        }
        if let Some((n, d)) = zoom {
            if d != 0 {
                let _ = write!(v, " zoomScale=\"{}\"", u32::from(n) * 100 / u32::from(d));
            }
        }
        v.push_str(" workbookViewId=\"0\"");
        match pane {
            Some((px, py, top, left)) if px > 0 || py > 0 => {
                let _ = write!(v, "><pane");
                if px > 0 {
                    let _ = write!(v, " xSplit=\"{px}\"");
                }
                if py > 0 {
                    let _ = write!(v, " ySplit=\"{py}\"");
                }
                let tl = cell_name(u32::from(top), u32::from(left));
                let active = match pane_active {
                    1 => "topRight",
                    2 => "bottomLeft",
                    3 => "topLeft",
                    _ => "bottomRight",
                };

                let state = if win2 & 0x08 != 0 {
                    " state=\"frozen\""
                } else {
                    ""
                };
                let _ = write!(v, " topLeftCell=\"{tl}\" activePane=\"{active}\"{state}/>");
                for s in &sels {
                    v.push_str(s);
                }
                v.push_str("</sheetView>");
            }
            _ => {
                let plain = sels.iter().all(|s| s.contains("sqref=\"A1\""));
                if plain {
                    v.push_str("/>");
                } else {
                    v.push('>');
                    for s in &sels {
                        v.push_str(s);
                    }
                    v.push_str("</sheetView>");
                }
            }
        }
        let _ = write!(x, "<sheetViews>{v}</sheetViews>");
    }

    let d = styles.normal_digit.filter(|d| *d > 0);
    let d = d.unwrap_or_else(|| xlcalc_model::colwidth::digit_px("Arial", 200, false, false));
    let mut default_dx = xlcalc_model::colwidth::standard_px_for(d);
    let mut ignore_std = false;
    let mut to_end = None;
    for col in cols.iter_mut().filter(|col| col.4 & 1 == 0) {
        if col.4 & 6 == 0 && xlcalc_model::colwidth::coldx_to_dx(u32::from(col.2), d) == default_dx
        {
            ignore_std = true;
        } else if col.1 >= 256 && col.4 & 0x700 == 0 {
            col.4 &= !2;
            to_end = Some(col.2);
            default_dx = xlcalc_model::colwidth::coldx_to_dx(u32::from(col.2), d);
            ignore_std = true;
        }
    }
    let global = std_width.filter(|_| !ignore_std);
    if let Some(w) = global {
        for col in cols.iter_mut().filter(|col| col.4 & 2 == 0) {
            col.2 = w;
            col.4 &= !5;
        }
    }

    {
        let mut f = String::from("<sheetFormatPr");

        if global.is_none() {
            let w = def_col_width.unwrap_or(8);
            let _ = write!(f, " baseColWidth=\"{w}\"");
        }
        if let Some(w) = to_end.or(global) {
            let w = xlcalc_model::colwidth::px_to_file_width(xlcalc_model::colwidth::coldx_to_px(
                u32::from(w),
            ));
            let _ = write!(f, " defaultColWidth=\"{w}\"");
        }
        match def_row_h {
            Some((fl, h)) => {
                let _ = write!(f, " defaultRowHeight=\"{h}\"");
                if fl & 1 != 0 {
                    f.push_str(" customHeight=\"1\"");
                }
                if fl & 2 != 0 {
                    f.push_str(" zeroHeight=\"1\"");
                }
            }
            None => f.push_str(" defaultRowHeight=\"12.75\""),
        }
        f.push_str("/>");
        x.push_str(&f);
    }
    if !cols.is_empty() {
        x.push_str("<cols>");
        for (min, max, w, xf, fl) in &cols {
            let _ = write!(
                x,
                "<col min=\"{}\" max=\"{}\" width=\"{}\"{}{}{}{}{}{}>",
                min + 1,
                (*max + 1).min(256),
                f64::from(*w) / 256.0,
                if *xf != 0 {
                    format!(" style=\"{xf}\"")
                } else {
                    String::new()
                },
                if fl & 1 != 0 { " hidden=\"1\"" } else { "" },
                if fl & 2 != 0 {
                    " customWidth=\"1\""
                } else {
                    ""
                },
                if fl & 4 != 0 { " bestFit=\"1\"" } else { "" },
                match (fl >> 8) & 7 {
                    0 => String::new(),
                    l => format!(" outlineLevel=\"{l}\""),
                },
                if fl & 0x1000 != 0 {
                    " collapsed=\"1\"/"
                } else {
                    "/"
                }
            );
        }
        x.push_str("</cols>");
    }
    let mut all_rows: Vec<u32> = rows.keys().chain(cells.keys()).copied().collect();
    all_rows.sort_unstable();
    all_rows.dedup();

    let plain = |r: u32| {
        rows.get(&r).is_none_or(|i| {
            i.height.is_none()
                && i.auto_height
                    .is_none_or(|h| def_row_h.is_some_and(|d| (d.1 - h).abs() < 0.01))
                && !i.hidden
                && i.level == 0
                && !i.collapsed
                && i.xf.is_none()
        })
    };

    let row_tag = |x: &mut String, r: u32| {
        let _ = write!(x, "<row r=\"{}\"", r + 1);
        if let Some(i) = rows.get(&r) {
            if let Some(xf) = i.xf {
                let _ = write!(x, " s=\"{xf}\" customFormat=\"1\"");
            }
            if let Some(h) = i.height {
                let _ = write!(x, " ht=\"{h}\" customHeight=\"1\"");
            } else if let Some(h) = i
                .auto_height
                .filter(|h| def_row_h.is_none_or(|d| (d.1 - h).abs() >= 0.01))
            {
                let _ = write!(x, " ht=\"{h}\"");
            }
            if i.hidden {
                x.push_str(" hidden=\"1\"");
            }
            if i.level > 0 {
                let _ = write!(x, " outlineLevel=\"{}\"", i.level);
            }
            if i.collapsed {
                x.push_str(" collapsed=\"1\"");
            }
        }
    };
    if direct {
        x.push_str("<sheetData/>");
    } else {
        x.push_str("<sheetData>");

        let write_row = |x: &mut String, r: u32| {
            let list = cells.get(&r);
            if list.is_none() && plain(r) {
                return;
            }
            row_tag(x, r);
            x.push('>');
            if let Some(l) = list {
                let mut l: Vec<&Cell> = l.iter().collect();
                l.sort_by_key(|c| c.col);
                for c in l {
                    write_cell(x, c, &[]);
                }
            }
            x.push_str("</row>");
        };
        let chunks: Vec<String> = {
            use rayon::prelude::*;
            all_rows
                .par_chunks(2048)
                .map(|rs| {
                    let mut x = String::new();
                    for &r in rs {
                        write_row(&mut x, r);
                    }
                    x
                })
                .collect()
        };
        x.reserve(chunks.iter().map(String::len).sum::<usize>() + 4096);
        for c in chunks {
            x.push_str(&c);
        }
        x.push_str("</sheetData>");
    }
    if !merges.is_empty() {
        let _ = write!(x, "<mergeCells count=\"{}\">", merges.len());
        for (r0, c0, r1, c1) in &merges {
            let _ = write!(x, "<mergeCell ref=\"{}\"/>", rect_name(*r0, *c0, *r1, *c1));
        }
        x.push_str("</mergeCells>");
    }
    x.push_str(&rcf::groups_xml(
        &cf_groups, &cf_exes, fx, styles, cp, idx, warnings, sheet,
    ));
    if !validations.is_empty() {
        let _ = write!(x, "<dataValidations count=\"{}\">", validations.len());
        for v in &validations {
            x.push_str(v);
        }
        x.push_str("</dataValidations>");
    }
    let cell_text = |r: u32, c: u32| {
        let cell = cells.get(&r)?.iter().find(|x| x.col == c)?;
        match &cell.val {
            Val::Text(t) => Some(t.clone()),

            Val::Sst(i) => sst
                .get(*i as usize)
                .and_then(|si| crate::xml::parse(si.as_bytes()).ok())
                .map(|n| crate::si_text(&n)),
            _ => None,
        }
    };
    x.push_str(&rextras::links_xml(
        &links,
        rels.len() + 1,
        &mut rels,
        &cell_text,
    ));
    if print_opts.iter().any(|b| *b) {
        x.push_str("<printOptions");
        for (on, key) in print_opts.iter().zip([
            "headings",
            "gridLines",
            "horizontalCentered",
            "verticalCentered",
        ]) {
            if *on {
                let _ = write!(x, " {key}=\"1\"");
            }
        }
        x.push_str("/>");
    }

    let (hm, fm) = match &setup {
        Some(d) if d.len() >= 34 => {
            let mut c = Cur::new(&d[16..]);
            (c.f64()?, c.f64()?)
        }
        _ => (0.5, 0.5),
    };
    let _ = write!(
        x,
        "<pageMargins left=\"{}\" right=\"{}\" top=\"{}\" bottom=\"{}\" header=\"{hm}\" footer=\"{fm}\"/>",
        margins[0], margins[1], margins[2], margins[3]
    );
    if let Some(d) = &setup {
        if d.len() >= 34 {
            let mut c = Cur::new(d);
            let paper = c.u16()?;
            let scale = c.u16()?;
            let start = c.u16()?;
            let fw = c.u16()?;
            let fh = c.u16()?;
            let fl = c.u16()?;

            let mut s = String::from("<pageSetup");
            if fl & 0x04 == 0 {
                let _ = write!(s, " paperSize=\"{paper}\" scale=\"{scale}\"");
            }
            let _ = write!(s, " fitToWidth=\"{fw}\" fitToHeight=\"{fh}\"");
            if fl & 0x01 != 0 {
                s.push_str(" pageOrder=\"overThenDown\"");
            }
            if fl & 0x80 != 0 && fl & 0x04 == 0 {
                let _ = write!(s, " firstPageNumber=\"{start}\" useFirstPageNumber=\"1\"");
            }
            if fl & 0x08 != 0 {
                s.push_str(" blackAndWhite=\"1\"");
            }
            if fl & 0x10 != 0 {
                s.push_str(" draft=\"1\"");
            }
            if fl & 0x20 != 0 {
                s.push_str(" cellComments=\"asDisplayed\"");
            }
            if fl & 0x04 == 0 {
                let _ = write!(
                    s,
                    " orientation=\"{}\"",
                    if fl & 2 != 0 { "portrait" } else { "landscape" }
                );
            }
            s.push_str("/>");
            x.push_str(&s);
        }
    }
    if !header.is_empty() || !footer.is_empty() {
        x.push_str("<headerFooter>");
        if !header.is_empty() {
            let _ = write!(x, "<oddHeader>{}</oddHeader>", esc(&header));
        }
        if !footer.is_empty() {
            let _ = write!(x, "<oddFooter>{}</oddFooter>", esc(&footer));
        }
        x.push_str("</headerFooter>");
    }
    for (tag, list, max) in [
        ("rowBreaks", &hbreaks, 16383),
        ("colBreaks", &vbreaks, 1048575),
    ] {
        if !list.is_empty() {
            let _ = write!(
                x,
                "<{tag} count=\"{0}\" manualBreakCount=\"{0}\">",
                list.len()
            );
            for b in list {
                let _ = write!(x, "<brk id=\"{b}\" max=\"{max}\" man=\"1\"/>");
            }
            let _ = write!(x, "</{tag}>");
        }
    }

    let dims = if shapes.is_empty() && notes.is_empty() {
        super::wdraw::Dims::of(&Default::default())
    } else {
        let mut probe = x.clone();
        if direct {
            let mut data = String::from("<sheetData>");
            for &r in &all_rows {
                if cells.contains_key(&r) || !plain(r) {
                    row_tag(&mut data, r);
                    data.push_str("/>");
                }
            }
            data.push_str("</sheetData>");
            probe = probe.replacen("<sheetData/>", &data, 1);
        }
        probe.push_str("</worksheet>");
        crate::xml::parse_big(probe.as_bytes())
            .map(|n| super::wdraw::Dims::of(&n))
            .unwrap_or_else(|_| super::wdraw::Dims::of(&Default::default()))
    };
    let drawing = if shapes.is_empty() {
        None
    } else {
        rdraw::drawing_xml(&shapes, &dims, sheet, blips, warnings, idx as usize + 1)
    };
    if drawing.is_some() {
        let n = idx + 1;
        rels.push((
            format!("rId{}", rels.len() + 1),
            format!("{REL}/drawing"),
            format!("../drawings/drawing{n}.xml"),
        ));
        let _ = write!(x, "<drawing r:id=\"rId{}\"/>", rels.len());
    }
    if !notes.is_empty() {
        let n = idx + 1;
        rels.push((
            format!("rId{}", rels.len() + 1),
            format!("{REL}/comments"),
            format!("../comments{n}.xml"),
        ));
        let vid = format!("rId{}", rels.len() + 1);
        rels.push((
            vid.clone(),
            format!("{REL}/vmlDrawing"),
            format!("../drawings/vmlDrawing{n}.vml"),
        ));
        let _ = write!(x, "<legacyDrawing r:id=\"{vid}\"/>");
    }
    if !feats.is_empty() {
        x.push_str("<tableParts count=\"");
        let _ = write!(x, "{}\">", feats.len());
        for f in &feats {
            rels.push((
                format!("rId{}", rels.len() + 1),
                format!("{REL}/table"),
                format!("../tables/table{}.xml", f.id),
            ));
            let _ = write!(x, "<tablePart r:id=\"rId{}\"/>", rels.len());
        }
        x.push_str("</tableParts>");
    }
    x.push_str("</worksheet>");
    let mut parts = Vec::new();
    for f in &feats {
        let calc = |r: u32, c: u32| match cells.get(&r)?.iter().find(|x| x.col == c)?.form {
            Form::Text(ref t) => Some(t.clone()),
            _ => None,
        };
        let t = super::rtable::to_xml(f, fx, cp, idx, sheet, warnings, &calc);
        parts.push((format!("xl/tables/table{}.xml", f.id), t.into_bytes()));
    }
    if let Some((d, extra)) = drawing {
        parts.push((
            format!("xl/drawings/drawing{}.xml", idx + 1),
            d.into_bytes(),
        ));
        parts.extend(extra);
    }
    if !notes.is_empty() {
        let n = idx + 1;
        let pairs: Vec<(rcomments::Note, rcomments::NoteObj)> = notes
            .into_iter()
            .map(|nt| {
                let o = note_objs
                    .iter()
                    .find(|o| o.id == nt.id)
                    .cloned()
                    .unwrap_or_default();
                (nt, o)
            })
            .collect();
        let (cx, vml) = rcomments::parts(&pairs, n, &dims);
        parts.push((format!("xl/comments{n}.xml"), cx.into_bytes()));
        parts.push((format!("xl/drawings/vmlDrawing{n}.vml"), vml.into_bytes()));
    }

    let direct_cells = direct.then(|| {
        let mut dc = DirectCells {
            rows: Vec::new(),
            cells: Vec::new(),
        };
        for &r in &all_rows {
            let list = cells.remove(&r);
            if list.is_none() && plain(r) {
                continue;
            }
            let info = rows.get(&r);
            let fl = info.map_or(0u16, |i| {
                (u16::from(i.level) << 8)
                    | if i.collapsed { 0x800 } else { 0 }
                    | if i.xf.is_some() { 0x4000 } else { 0 }
            });
            dc.rows.push((
                r,
                info.is_some_and(|i| i.hidden),
                info.and_then(|i| i.height),
                fl,
                info.and_then(|i| i.xf).map_or(0, u32::from),
            ));
            if let Some(mut l) = list {
                l.sort_by_key(|c| c.col);
                let k = dc.rows.len();
                dc.cells.extend(l.into_iter().map(|c| (k, c)));
            }
        }
        dc
    });
    Ok(SheetOut {
        xml: x,
        rels,
        parts,
        code_name,
        cells: direct_cells,
    })
}

fn tab_color_xml(d: &[u8]) -> Option<String> {
    let word = |at: usize| Some(u32::from_le_bytes(d.get(at..at + 4)?.try_into().ok()?));
    let icv = word(16)? & 0x7F;
    if icv == 0x7F {
        return None;
    }
    let (Some(kind), Some(value)) = (word(24), word(28)) else {
        return Some(format!("<tabColor indexed=\"{icv}\"/>"));
    };
    let tint = d
        .get(32..40)
        .and_then(|t| t.try_into().ok())
        .map_or(0.0, f64::from_le_bytes);
    let tint = match tint {
        t if t != 0.0 => format!(" tint=\"{t}\""),
        _ => String::new(),
    };
    Some(match kind {
        2 => {
            let [r, g, b, _] = value.to_le_bytes();
            format!("<tabColor rgb=\"FF{r:02X}{g:02X}{b:02X}\"{tint}/>")
        }
        3 => format!("<tabColor theme=\"{value}\"{tint}/>"),
        _ => format!("<tabColor indexed=\"{icv}\"/>"),
    })
}
