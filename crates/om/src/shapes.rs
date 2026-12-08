use xlcalc::Workbook;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_model::drawing::{pt_to_emu, Chart, Pos, Shape, ShapeKind, ShapeProps, EMU_PT};
use xlcalc_model::objfmla::ObjFmla;
use xlcalc_variant::Variant;

mod clip;
mod groups;
mod textfmt;

pub(crate) use clip::ShapeClip;

use crate::app::{unsupported, Application, BookId, Mode, Object};
use crate::controls::Coll;
use crate::conv::Args;
use crate::error::OmError;
use crate::typelib::{InvokeKind, Member};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum DrawKind {
    Shapes,
    Shape,
    ShapeRange,
    TextFrame,
    TextFrame2,

    TextRange2(u32, u32),

    Paras,
    Font(u32, u32),
    Font2(u32, u32),
    ParaFmt(u32, u32),
    TextFill(u32, u32),
    TextColor(u32, u32),
    Fill,
    LineFmt,
    Chars(u32, u32),
    ChartObjects,
    ChartObject,

    Legacy(&'static str),
    Chart,
    SeriesColl,
    Series(usize),
    Sub(crate::chartparts::Sub),

    Stub(&'static str),

    Multi(usize),

    Mixed(usize),
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct DrawRef {
    pub book: BookId,
    pub sheet: SheetId,
    pub id: u32,
    pub kind: DrawKind,
}

impl DrawKind {
    pub(crate) fn interface_name(self) -> &'static str {
        match self {
            DrawKind::Shapes => "Shapes",
            DrawKind::Shape => "Shape",
            DrawKind::ShapeRange | DrawKind::Multi(_) | DrawKind::Mixed(_) => "ShapeRange",
            DrawKind::TextFrame => "TextFrame",
            DrawKind::TextFrame2 => "TextFrame2",
            DrawKind::TextRange2(..) | DrawKind::Paras => "TextRange2",
            DrawKind::Font(..) => "Font",
            DrawKind::Font2(..) => "Font2",
            DrawKind::ParaFmt(..) => "ParagraphFormat2",
            DrawKind::TextFill(..) => "FillFormat",
            DrawKind::TextColor(..) => "ColorFormat",
            DrawKind::Fill => "FillFormat",
            DrawKind::LineFmt => "LineFormat",
            DrawKind::Chars(..) => "Characters",
            DrawKind::ChartObjects => "ChartObjects",
            DrawKind::ChartObject => "ChartObject",
            DrawKind::Legacy(n) => n,
            DrawKind::Chart => "_Chart",
            DrawKind::SeriesColl => "SeriesCollection",
            DrawKind::Series(_) => "Series",
            DrawKind::Sub(k) => k.interface_name(),
            DrawKind::Stub(n) => n,
        }
    }
}

fn shape_type(k: &ShapeKind) -> i32 {
    match k {
        ShapeKind::Auto(_) => 1,
        ShapeKind::TextBox => 17,
        ShapeKind::Line => 9,
        ShapeKind::Picture => 13,
        ShapeKind::Chart => 3,
        ShapeKind::Slicer => 25,
        ShapeKind::Timeline => -2,
        ShapeKind::Group(_) => 6,
    }
}

fn auto_info(t: i32) -> Option<(i32, &'static str)> {
    crate::shapes_names::AUTO_SHAPES
        .iter()
        .find(|e| e.0 == t)
        .map(|e| (e.1, e.2))
}

pub(crate) fn base_name(k: &ShapeKind) -> &'static str {
    match k {
        ShapeKind::Auto(t) => crate::shapes_names::AUTO_SHAPES
            .iter()
            .find(|e| e.1 == *t)
            .map_or("AutoShape", |e| e.2),
        ShapeKind::TextBox => "TextBox",
        ShapeKind::Line => "Straight Connector",
        ShapeKind::Picture => "Picture",
        ShapeKind::Chart => "Chart",
        ShapeKind::Slicer => "Slicer",
        ShapeKind::Timeline => "Timeline",
        ShapeKind::Group(_) => "Group",
    }
}

pub(crate) const NO_NAME: &str = "The item with the specified name wasn't found.";

pub(crate) fn out_of_bounds() -> OmError {
    OmError::exception(
        0x8007_0057_u32 as i32,
        Some("The index into the specified collection is out of bounds."),
    )
}

fn resize_about_centre(
    (l, t, w0, h0): (i64, i64, i64, i64),
    w: i64,
    h: i64,
    chart_obj: bool,
    rotation: f64,
) -> (i64, i64, i64, i64) {
    if chart_obj {
        return (l, t, w, h);
    }
    if rotation != 0.0 {
        let (sin, cos) = rotation.to_radians().sin_cos();
        let turn = |x: f64, y: f64| (x * cos - y * sin, x * sin + y * cos);
        let (cx, cy) = (l as f64 + w0 as f64 / 2.0, t as f64 + h0 as f64 / 2.0);
        let (dx, dy) = turn(-(w0 as f64) / 2.0, -(h0 as f64) / 2.0);
        let (ex, ey) = turn(w as f64 / 2.0, h as f64 / 2.0);
        let nx = cx + dx + ex - w as f64 / 2.0;
        let ny = cy + dy + ey - h as f64 / 2.0;
        return (nx.round() as i64, ny.round() as i64, w, h);
    }
    let axis = |p: i64, old: i64, new: i64| p + old / 2 + (new - old) / 2 - new / 2;
    (axis(l, w0, w), axis(t, h0, h), w, h)
}

fn clamp_on_sheet(rc: (i64, i64, i64, i64), rotation: f64) -> (i64, i64, i64, i64) {
    let (x, y, w, h) = rc;
    let turned = (45.0..135.0).contains(&(rotation % 180.0));
    let (min_x, min_y) = if turned {
        (((h - w) / 2).max(0), ((w - h) / 2).max(0))
    } else {
        (0, 0)
    };
    (x.max(min_x), y.max(min_y), w, h)
}

fn fit_turned_on_sheet(rc: (i64, i64, i64, i64), rotation: f64) -> (i64, i64, i64, i64) {
    if !(45.0..135.0).contains(&(rotation % 180.0)) {
        return rc;
    }
    let (mut x, mut y, mut w, mut h) = rc;
    let d = w / 2 - (y + h / 2);
    if d > 0 {
        w -= d;
        x += d / 2;
        y += d / 2;
    }
    let d = h / 2 - (x + w / 2);
    if d > 0 {
        h -= d;
        x += d / 2;
        y += d / 2;
    }
    (x, y, w, h)
}

const CONNECTION_SITES: [i32; 183] = [
    4, 6, 4, 4, 4, 8, 6, 6, 8, 6, 4, 6, 5, 6, 8, 4, 8, 8, 8, 3, 2, 7, 4, 4, 3, 4, 4, 4, 3, 3, 3, 3,
    4, 4, 4, 4, 8, 8, 4, 4, 4, 5, 8, 6, 5, 5, 5, 5, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 6,
    4, 4, 4, 4, 4, 4, 4, 4, 8, 4, 4, 4, 8, 8, 3, 4, 4, 4, 4, 4, 4, 5, 5, 4, 4, 4, 4, 5, 8, 16, 4,
    4, 4, 4, 4, 4, 4, 4, 4, 4, 5, 5, 9, 5, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4, 4,
    4, 4, 4, 4, 4, 4, 4, 4, 4, 5, 0, 4, 6, 4, 4, 4, 10, 7, 12, 6, 7, 10, 12, 4, 4, 4, 4, 4, 4, 4,
    4, 4, 8, 3, 4, 4, 4, 4, 4, 6, 6, 12, 16, 12, 6, 9, 0, 2, 4, 6, 4, 4, 0, 0, 0, 2,
];

fn emu_pt(v: i64) -> Variant {
    Variant::R4((v as f64 / EMU_PT) as f32)
}

fn tri(b: bool) -> Variant {
    Variant::I4(if b { -1 } else { 0 })
}

fn put_f64(a: &Args) -> Result<f64, OmError> {
    crate::controls::put_num(a)
}

fn put_i32(a: &Args) -> Result<i32, OmError> {
    Ok(put_f64(a)? as i32)
}

fn extent_error() -> OmError {
    OmError::exception(
        0x800A_03EC_u32 as i32,
        Some("The specified value is out of range."),
    )
}

fn check_extent(sizes: &[f64]) -> Result<(), OmError> {
    if sizes.iter().any(|v| *v > 169_056.0) {
        return Err(extent_error());
    }
    Ok(())
}

fn put_coord(a: &Args, chart_obj: bool) -> Result<f64, OmError> {
    let v = put_f64(a)?;
    if chart_obj {
        return Ok(v);
    }
    check_coord(&[v]).map_err(|_| out_of_range())?;
    Ok(f64::from(v as f32))
}

fn put_extent(a: &Args, chart_obj: bool) -> Result<f64, OmError> {
    let v = put_f64(a)?;
    if chart_obj {
        return Ok(v);
    }
    let f = f64::from(v as f32);
    if f > 169_056.0 {
        return Err(out_of_range());
    }
    Ok(f)
}

fn check_coord(vals: &[f64]) -> Result<(), OmError> {
    if vals.iter().any(|v| {
        let f = f64::from(*v as f32);
        !(-2_147_483_647.0..=2_147_483_647.0).contains(&f)
    }) {
        return Err(extent_error());
    }
    Ok(())
}

fn out_of_range() -> OmError {
    OmError::exception(
        0x8007_0057_u32 as i32,
        Some("The specified value is out of range."),
    )
}

fn invalid_value() -> OmError {
    OmError::exception(
        0x8007_0057_u32 as i32,
        Some("The specified parameter has an invalid value."),
    )
}

fn is_auto_like(k: &ShapeKind) -> bool {
    matches!(k, ShapeKind::Auto(_) | ShapeKind::TextBox)
}

fn num(a: &Args, i: usize) -> Result<f64, OmError> {
    crate::controls::arg_num(a, i)
}

#[derive(Clone, Copy)]
pub(crate) enum Item {
    Control(u32),
    Shape(u32),
    Note(u32),
}

#[derive(Clone, Copy)]
pub(crate) struct RangeItem {
    item: Item,
    legacy: bool,
}

impl RangeItem {
    fn new(item: Item, legacy: bool) -> RangeItem {
        RangeItem { item, legacy }
    }
}

impl Item {
    fn shape_id(&self) -> Option<u32> {
        match self {
            Item::Shape(id) => Some(*id),
            Item::Control(_) | Item::Note(_) => None,
        }
    }
}

impl Application<'_> {
    pub(crate) fn draw_wb(&mut self, b: BookId) -> Result<&mut Workbook, OmError> {
        self.book_mut(b)?.wb.own_mut()
    }

    pub(crate) fn draw_obj(&mut self, b: BookId, s: SheetId, id: u32, kind: DrawKind) -> Variant {
        self.alloc(Object::Draw(DrawRef {
            book: b,
            sheet: s,
            id,
            kind,
        }))
    }

    pub(crate) fn chart_sheet_to_new_book(
        &mut self,
        b: BookId,
        s: SheetId,
    ) -> Result<Variant, OmError> {
        let book = self.book(b)?;
        let src_name = book.name.clone();
        let sheet_name = book
            .wb
            .model()
            .sheet(s)
            .map(|x| x.name.to_string())
            .ok_or_else(OmError::object_required)?;
        let mut drawing = book.wb.doc().drawing(s).cloned().unwrap_or_default();
        let links: Vec<_> = drawing
            .shapes
            .iter_mut()
            .filter_map(|s| s.chart.as_mut())
            .map(|c| crate::chart_copy::take_links(self.grid, book.wb.read(), &src_name, c))
            .collect();
        let name = format!("Book{}", self.next_book_number());
        let mut wb = Workbook::empty();
        let ns = wb
            .add_chart_sheet_before(&sheet_name, None)
            .map_err(|_| OmError::app_defined())?;
        let charts = drawing.shapes.iter_mut().filter_map(|s| s.chart.as_mut());
        for (c, links) in charts.zip(links) {
            crate::chart_copy::put_links(wb.book(), ns, c, links);
        }
        *wb.doc_mut().drawing_mut(ns) = drawing;
        let id = self.open_new(wb, name, String::new());
        self.book_mut(id)?.saved = true;
        Ok(Variant::Bool(true))
    }

    pub(crate) fn chart_sheet_ref(&mut self, b: BookId, s: SheetId) -> Result<DrawRef, OmError> {
        let wb = self.draw_wb(b)?;
        let found = wb
            .doc()
            .drawing(s)
            .and_then(|d| d.shapes.iter().find(|x| x.chart.is_some()).map(|x| x.id));
        let id = match found {
            Some(id) => id,
            None => {
                let id = wb.add_shape(s, ShapeKind::Chart, "Chart", [0.0, 0.0, 480.0, 288.0]);
                if let Some(sh) = wb.doc_mut().drawing_mut(s).get_mut(id) {
                    let mut c = Chart::new();
                    c.plot_by = 1;
                    sh.chart = Some(c);
                }
                id
            }
        };
        Ok(DrawRef {
            book: b,
            sheet: s,
            id,
            kind: DrawKind::Chart,
        })
    }

    pub(crate) fn chart_location(
        &mut self,
        r: &DrawRef,
        place: i32,
        name: Option<String>,
    ) -> Result<Variant, OmError> {
        let b = r.book;
        let on_sheet = self
            .book(b)?
            .wb
            .model()
            .sheet(r.sheet)
            .is_some_and(|x| x.kind == xlcalc_model::workbook::SheetKind::Chart);
        let chart = self
            .shape_clone(r)?
            .chart
            .ok_or_else(OmError::object_required)?;
        match place {
            3 => Ok(self.chart_handle(r, on_sheet)),
            1 => {
                if on_sheet {
                    if let Some(n) = name {
                        self.book_mut(b)?
                            .wb
                            .own_mut()?
                            .rename_sheet(r.sheet, &n)
                            .map_err(|_| OmError::app_defined())?;
                    }
                    return Ok(self.chart_handle(r, true));
                }
                let book = self.book_mut(b)?;
                let name = match name {
                    Some(n) => n,
                    None => loop {
                        let n = format!("Chart{}", book.next_chart);
                        book.next_chart += 1;
                        if book.wb.model().sheet_by_name(&n).is_none() {
                            break n;
                        }
                    },
                };
                let new = book
                    .wb
                    .own_mut()?
                    .add_chart_sheet_before(&name, Some(r.sheet))
                    .map_err(|_| OmError::app_defined())?;
                book.wb
                    .own_mut()?
                    .doc_mut()
                    .drawing_mut(r.sheet)
                    .shapes
                    .retain(|x| x.id != r.id);
                let nr = self.chart_sheet_ref(b, new)?;
                if let Some(sh) = self.draw_wb(b)?.doc_mut().drawing_mut(new).get_mut(nr.id) {
                    sh.chart = Some(chart);
                }
                Ok(self.alloc(Object::Chart(b, new)))
            }
            2 => {
                let name = name.ok_or_else(OmError::app_defined)?;
                let wb = self.draw_wb(b)?;
                let host = wb
                    .model()
                    .sheet_by_name(&name)
                    .map(|x| x.id)
                    .ok_or_else(OmError::app_defined)?;
                let id = wb.add_shape(host, ShapeKind::Chart, "Chart", [0.0, 0.0, 360.0, 216.0]);
                if let Some(sh) = wb.doc_mut().drawing_mut(host).get_mut(id) {
                    sh.chart = Some(chart);
                }
                if on_sheet {
                    wb.delete_sheet(r.sheet)
                        .map_err(|_| OmError::app_defined())?;
                } else {
                    wb.doc_mut()
                        .drawing_mut(r.sheet)
                        .shapes
                        .retain(|x| x.id != r.id);
                }
                Ok(self.draw_obj(b, host, id, DrawKind::Chart))
            }
            _ => Err(OmError::app_defined()),
        }
    }

    fn chart_handle(&mut self, r: &DrawRef, on_sheet: bool) -> Variant {
        if on_sheet {
            self.alloc(Object::Chart(r.book, r.sheet))
        } else {
            self.draw_obj(r.book, r.sheet, r.id, DrawKind::Chart)
        }
    }

    pub(crate) fn shape_clone(&self, r: &DrawRef) -> Result<Shape, OmError> {
        let bk = self.book(r.book)?;
        bk.wb
            .doc()
            .drawing(r.sheet)
            .and_then(|d| d.get(r.id))
            .cloned()
            .ok_or_else(OmError::object_required)
    }

    fn top_level(&self, b: BookId, s: SheetId) -> Result<Vec<Shape>, OmError> {
        let bk = self.book(b)?;
        Ok(bk
            .wb
            .doc()
            .drawing(s)
            .map(|d| {
                d.shapes
                    .iter()
                    .filter(|x| x.parent.is_none())
                    .cloned()
                    .collect()
            })
            .unwrap_or_default())
    }

    pub(crate) fn new_shape_range(&mut self, b: BookId, s: SheetId, ids: Vec<u32>) -> Variant {
        self.shape_ranges.push(ids);
        let i = self.shape_ranges.len() - 1;
        self.draw_obj(b, s, 0, DrawKind::Multi(i))
    }

    fn control_slots(
        &mut self,
        b: BookId,
        s: SheetId,
        top: &[Shape],
    ) -> Result<Vec<(usize, u32, String)>, OmError> {
        let controls = self.collection_items(b, s, Coll::Shapes)?;
        if controls.is_empty() {
            return Ok(Vec::new());
        }
        let bk = self.book(b)?;
        let blocks: Vec<Vec<u32>> = match bk.wb.doc().drawing(s) {
            Some(d) => top.iter().map(|x| d.block(x.id)).collect(),
            None => Vec::new(),
        };
        let list = bk.controls.get(&s).map_or(&[][..], |c| &c.list[..]);
        Ok(controls
            .into_iter()
            .map(|(uid, _, name)| {
                let slot = list.iter().find(|c| c.uid == uid).and_then(|c| {
                    blocks
                        .iter()
                        .rposition(|block| block.iter().any(|id| c.under.contains(id)))
                });
                (slot.map_or(0, |i| i + 1), uid, name)
            })
            .collect())
    }

    pub(crate) fn merged_items(
        &mut self,
        b: BookId,
        s: SheetId,
    ) -> Result<Vec<(Item, String)>, OmError> {
        let top = self.top_level(b, s)?;
        let mut controls = self.control_slots(b, s, &top)?;
        controls.sort_by_key(|c| c.0);
        let mut controls = controls.into_iter().peekable();
        let mut v = Vec::new();
        for (i, sh) in top.into_iter().enumerate() {
            while let Some((_, uid, name)) = controls.next_if(|c| c.0 <= i) {
                v.push((Item::Control(uid), name));
            }
            v.push((Item::Shape(sh.id), sh.name));
        }
        v.extend(controls.map(|(_, uid, name)| (Item::Control(uid), name)));
        Ok(v)
    }

    fn z_position(&mut self, b: BookId, s: SheetId, id: u32) -> Result<i32, OmError> {
        let top = self.top_level(b, s)?;
        let controls = self.control_slots(b, s, &top)?;
        let Some(d) = self.book(b)?.wb.doc().drawing(s) else {
            return Ok(1);
        };
        let pos = d.index_of(id).unwrap_or(0);
        let holder = top.iter().position(|x| d.block(x.id).contains(&id));
        let below = holder.map_or(0, |i| controls.iter().filter(|c| c.0 <= i).count());
        Ok((below + pos + 1) as i32)
    }

    fn z_move(&mut self, b: BookId, s: SheetId, id: u32, cmd: i32) -> Result<(), OmError> {
        let top = self.top_level(b, s)?;
        if !top.iter().any(|x| x.id == id) {
            self.draw_wb(b)?.doc_mut().z_order(s, id, cmd);
            return Ok(());
        }

        let neighbour = if cmd >= 2 {
            let items = self.merged_items(b, s)?;
            let at = items.iter().position(|i| i.0.shape_id() == Some(id));
            let next = at.and_then(|i| {
                if cmd == 2 {
                    Some(i + 1)
                } else {
                    i.checked_sub(1)
                }
            });
            match next.and_then(|i| items.get(i)) {
                Some((Item::Control(uid), _)) => Some(*uid),
                _ => None,
            }
        } else {
            None
        };
        let block = self
            .book(b)?
            .wb
            .doc()
            .drawing(s)
            .map(|d| d.block(id))
            .unwrap_or_default();

        let below = matches!(cmd, 1 | 3);
        if let Some(sc) = self.book_mut(b)?.controls.get_mut(&s) {
            for c in &mut sc.list {
                if cmd < 2 || neighbour == Some(c.uid) {
                    c.under.retain(|x| !block.contains(x));
                    if below {
                        c.under.extend_from_slice(&block);
                    }
                }
            }
        }
        if neighbour.is_none() {
            self.draw_wb(b)?.doc_mut().z_order(s, id, cmd);
        }
        Ok(())
    }

    fn shapes_items(&mut self, b: BookId, s: SheetId) -> Result<Vec<(Item, String)>, OmError> {
        let mut v = self.merged_items(b, s)?;
        let mut notes: Vec<(u32, u32)> = self
            .book(b)?
            .wb
            .doc()
            .notes(s)
            .map(|(_, n)| (n.spid, n.id))
            .collect();
        notes.sort_unstable();
        let wb = &self.book(b)?.wb;
        v.extend(notes.into_iter().map(|(spid, id)| {
            let name = format!("Comment {}", wb.doc().legacy_shape_number(s, spid));
            (Item::Note(id), name)
        }));
        Ok(v)
    }

    pub(crate) fn control_z(&mut self, r: &crate::controls::CtlRef) -> Result<Variant, OmError> {
        let at = self
            .merged_items(r.book, r.sheet)?
            .iter()
            .position(|i| matches!(i.0, Item::Control(uid) if uid == r.uid))
            .ok_or_else(OmError::object_required)?;
        Ok(Variant::I4(at as i32 + 1))
    }

    pub(crate) fn note_z(&mut self, b: BookId, s: SheetId, spid: u32) -> Result<Variant, OmError> {
        let others = self.merged_items(b, s)?.len();
        let bk = self.book(b)?;
        let controls = bk
            .controls
            .get(&s)
            .map_or(0, |c| c.list.iter().filter(|c| c.spid < spid).count());
        let notes = bk.wb.doc().notes(s).filter(|(_, n)| n.spid < spid).count();
        Ok(Variant::I4((others + controls + notes) as i32 + 1))
    }

    fn ensure_current_drawing(
        &mut self,
        b: BookId,
        s: SheetId,
        index: usize,
    ) -> Result<(), OmError> {
        if index <= self.merged_items(b, s)?.len() {
            return Ok(());
        }
        let bk = self.book(b)?;
        let legacy = bk.wb.doc().notes(s).next().is_some()
            || bk
                .controls
                .get(&s)
                .is_some_and(|c| !c.list.is_empty() || c.husks > 0);
        let Some(current) = self.active.filter(|_| legacy) else {
            return Ok(());
        };
        let wb = &mut self.book_mut(current)?.wb;
        let sheet = wb.model().active_sheet();
        wb.own_mut()?.doc_mut().legacy_drawing_ensure(sheet);
        Ok(())
    }

    fn item_handle(
        &mut self,
        b: BookId,
        s: SheetId,
        item: &Item,
        shape_iface: bool,
    ) -> Result<Variant, OmError> {
        match item {
            Item::Note(id) => Ok(self.alloc(Object::CommentShape(b, s, *id))),
            Item::Control(uid) => {
                let kind = self
                    .collection_items(b, s, Coll::Shapes)?
                    .into_iter()
                    .find(|c| c.0 == *uid)
                    .map(|c| c.1)
                    .ok_or_else(out_of_bounds)?;
                Ok(self.alloc(Object::Control(crate::controls::CtlRef {
                    book: b,
                    sheet: s,
                    uid: *uid,
                    kind,
                    shape: true,
                    ranged: false,
                })))
            }
            Item::Shape(id) => {
                let k = if shape_iface {
                    DrawKind::Shape
                } else {
                    DrawKind::ChartObject
                };
                Ok(self.draw_obj(b, s, *id, k))
            }
        }
    }

    pub(crate) fn sheet_draw_member(
        &mut self,
        b: BookId,
        s: SheetId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let shapes = m.name == "Shapes";
        let kind = if shapes {
            DrawKind::Shapes
        } else {
            DrawKind::ChartObjects
        };
        match a.get(0) {
            Some(i) if m.kind == InvokeKind::Func => {
                let c = self.draw_obj(b, s, 0, kind);
                let Variant::Dispatch(Some(id)) = c else {
                    return Err(OmError::app_defined());
                };
                let Some(Object::Draw(r)) = self.arena.get(id).cloned() else {
                    return Err(OmError::app_defined());
                };
                self.collection_item(&r, i, a.lcid)
            }
            _ => Ok(self.draw_obj(b, s, 0, kind)),
        }
    }

    pub(crate) fn drawing_object(
        &mut self,
        b: BookId,
        s: SheetId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let items = self.merged_items(b, s)?;
        let found = match a.get(0) {
            Some(Variant::Bstr(name)) => items.iter().find(|i| i.1.eq_ignore_ascii_case(name)),
            Some(v) => {
                let n = crate::controls::num_arg(v, a.lcid)?.trunc();
                (n >= 1.0).then(|| items.get(n as usize - 1)).flatten()
            }
            None => return Err(unsupported("_Worksheet", m)),
        };
        let missing = || {
            OmError::app_defined_with(
                "Unable to get the DrawingObjects property of the Worksheet class",
            )
        };
        match &found.ok_or_else(missing)?.0 {
            Item::Note(_) => Err(missing()),
            Item::Control(uid) => {
                let kind = self
                    .collection_items(b, s, Coll::Shapes)?
                    .into_iter()
                    .find(|c| c.0 == *uid)
                    .map(|c| c.1)
                    .ok_or_else(missing)?;
                let control = self.ctl_ref(b, s, *uid, kind, false);
                Ok(self.alloc(control))
            }
            Item::Shape(id) => {
                let kind = self
                    .book(b)?
                    .wb
                    .doc()
                    .drawing(s)
                    .and_then(|d| d.get(*id))
                    .and_then(|sh| match sh.kind {
                        ShapeKind::Chart => Some(DrawKind::ChartObject),
                        ShapeKind::Auto(1) => Some(DrawKind::Legacy("Rectangle")),
                        ShapeKind::Auto(9) => Some(DrawKind::Legacy("Oval")),
                        ShapeKind::TextBox => Some(DrawKind::Legacy("TextBox")),
                        ShapeKind::Line => Some(DrawKind::Legacy("Line")),
                        ShapeKind::Picture => Some(DrawKind::Legacy("Picture")),
                        _ => None,
                    })
                    .ok_or_else(|| unsupported("_Worksheet", m))?;
                Ok(self.draw_obj(b, s, *id, kind))
            }
        }
    }

    fn collection_item(
        &mut self,
        r: &DrawRef,
        index: &Variant,
        lcid: u32,
    ) -> Result<Variant, OmError> {
        let shapes = r.kind == DrawKind::Shapes;
        let items: Vec<(Item, String)> = if shapes {
            self.shapes_items(r.book, r.sheet)?
        } else {
            self.top_level(r.book, r.sheet)?
                .into_iter()
                .filter(|x| x.kind == ShapeKind::Chart)
                .map(|x| (Item::Shape(x.id), x.name))
                .collect()
        };
        let found = match index {
            Variant::Bstr(name) => {
                let flat = self.book(r.book)?.wb.doc().drawing(r.sheet).and_then(|d| {
                    d.shapes
                        .iter()
                        .find(|x| {
                            x.name.eq_ignore_ascii_case(name)
                                && !(matches!(x.kind, ShapeKind::Group(_)) && x.parent.is_some())
                        })
                        .map(|x| x.id)
                });
                let hit = match flat {
                    Some(id) if shapes => {
                        return self.item_handle(r.book, r.sheet, &Item::Shape(id), shapes)
                    }
                    _ => items.iter().find(|i| i.1.eq_ignore_ascii_case(name)),
                };
                if hit.is_none() {
                    return match flat {
                        Some(id) => self.item_handle(r.book, r.sheet, &Item::Shape(id), shapes),
                        None => Err(OmError::exception(0x8007_0057_u32 as i32, Some(NO_NAME))),
                    };
                }
                hit
            }
            v => {
                let n = crate::controls::num_arg(v, lcid)?.trunc();
                if n >= 1.0 {
                    if shapes {
                        self.ensure_current_drawing(r.book, r.sheet, n as usize)?;
                    }
                    items.get(n as usize - 1)
                } else {
                    None
                }
            }
        };

        let miss = || {
            if shapes {
                out_of_bounds()
            } else {
                OmError::exception(0x800A_03EC_u32 as i32, None)
            }
        };
        let item = &found.ok_or_else(miss)?.0;
        self.item_handle(r.book, r.sheet, item, shapes)
    }

    pub(crate) fn draw_collection_member(
        &mut self,
        r: &DrawRef,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        let (b, s) = (r.book, r.sheet);
        let shapes = r.kind == DrawKind::Shapes;
        if self.book(b)?.wb.model().sheet(s).is_none() {
            return Err(OmError::object_required());
        }
        match (m.name, m.kind) {
            ("Parent", Get) => Ok(self.alloc(Object::Worksheet(b, s))),
            ("Count", Get) => {
                let n = if shapes {
                    let read = self.merged_items(b, s)?.len();
                    let bk = self.book(b)?;
                    let husks = bk.controls.get(&s).map_or(0, |c| c.husks);
                    read + bk.wb.doc().notes(s).count() + husks
                } else {
                    self.top_level(b, s)?
                        .iter()
                        .filter(|x| x.kind == ShapeKind::Chart)
                        .count()
                };
                Ok(Variant::I4(n as i32))
            }
            ("Item" | "_Default", _) => match a.get(0) {
                Some(i) => self.collection_item(r, i, a.lcid),
                None => Err(OmError::app_defined()),
            },
            ("_NewEnum", _) => {
                let n = if shapes {
                    self.shapes_items(b, s)?.len()
                } else {
                    self.top_level(b, s)?
                        .iter()
                        .filter(|x| x.kind == ShapeKind::Chart)
                        .count()
                };
                let mut handles = Vec::new();
                for i in 1..=n {
                    handles.push(self.collection_item(r, &Variant::I4(i as i32), a.lcid)?);
                }
                Ok(self.alloc_enumerator(handles))
            }
            ("SelectAll", _) if shapes => Ok(Variant::Empty),
            ("Range", _) if shapes => self.shapes_range(r, a),
            ("AddShape", _) if shapes => {
                let t = a.i32_ovf(0)?.ok_or_else(OmError::app_defined)?;

                let numb = |i: usize| match a.get(i) {
                    Some(Variant::Bool(t)) => Ok(if *t { -1.0 } else { 0.0 }),
                    _ => num(a, i),
                };
                let mut rect = [numb(1)?, numb(2)?, numb(3)?, numb(4)?];
                let (actual, name) = auto_info(t).ok_or_else(OmError::app_defined)?;
                if rect[2] < 0.0 || rect[3] < 0.0 {
                    return Err(OmError::app_defined());
                }
                if t == 25 {
                    check_extent(&[rect[2] * 2.0, rect[3]])?;
                    rect[0] = rect[0].max(rect[2]);
                    if pt_to_emu(rect[2]) == 0 {
                        rect[2] = 1.0 / EMU_PT;
                    }
                }
                check_coord(&[rect[0], rect[1]])?;
                check_extent(&[rect[2], rect[3]])?;
                let id = self
                    .draw_wb(b)?
                    .add_shape(s, ShapeKind::Auto(actual), name, rect);
                Ok(self.draw_obj(b, s, id, DrawKind::Shape))
            }
            ("AddChart2" | "AddChart", _) if shapes => {
                let k = usize::from(m.name == "AddChart2");
                let ty = a.i32(k)?.filter(|t| *t != -1).unwrap_or(51);
                let rect = [
                    num(a, k + 1)?,
                    num(a, k + 2)?,
                    num(a, k + 3)?,
                    num(a, k + 4)?,
                ];
                let wb = self.draw_wb(b)?;
                let id = wb.add_shape(s, ShapeKind::Chart, "Chart", rect);
                if let Some(sh) = wb.doc_mut().drawing_mut(s).get_mut(id) {
                    let mut c = Chart::new();
                    c.chart_type = ty;

                    if k == 1 {
                        c.has_title = true;
                        c.title = "Chart Title".into();
                    }
                    sh.chart = Some(c);
                }
                Ok(self.draw_obj(b, s, id, DrawKind::Shape))
            }
            ("AddTextbox", _) if shapes => {
                let numb = |i: usize| match a.get(i) {
                    Some(Variant::Bool(t)) => Ok(if *t { -1.0 } else { 0.0 }),
                    _ => num(a, i),
                };
                let rect = [numb(1)?, numb(2)?, numb(3)?, numb(4)?];

                let o = match a.get(0) {
                    Some(Variant::Null) => 0.0,
                    _ => numb(0)?,
                };
                if !(1..=6).contains(&(o.round_ties_even() as i64))
                    || rect[2] < 0.0
                    || rect[3] < 0.0
                {
                    return Err(extent_error());
                }
                check_extent(&[rect[2], rect[3]])?;
                check_coord(&[rect[0], rect[1]])?;
                let id = self
                    .draw_wb(b)?
                    .add_shape(s, ShapeKind::TextBox, "TextBox", rect);
                Ok(self.draw_obj(b, s, id, DrawKind::Shape))
            }
            ("AddLine", _) if shapes => {
                let (bx, by, ex, ey) = (num(a, 0)?, num(a, 1)?, num(a, 2)?, num(a, 3)?);
                let rect = [bx.min(ex), by.min(ey), (ex - bx).abs(), (ey - by).abs()];
                check_extent(&[rect[2], rect[3]])?;
                let wb = self.draw_wb(b)?;
                let id = wb.add_shape(s, ShapeKind::Line, "Straight Connector", rect);
                if let Some(sh) = wb.doc_mut().drawing_mut(s).get_mut(id) {
                    sh.flip_h = ex < bx;
                    sh.flip_v = ey < by;
                }
                Ok(self.draw_obj(b, s, id, DrawKind::Shape))
            }
            ("AddPicture", _) if shapes => {
                let Some(Variant::Bstr(file)) = a.get(0) else {
                    return Err(OmError::type_mismatch());
                };
                let truthy =
                    |i: usize| !matches!(a.get(i), Some(Variant::I4(0) | Variant::Bool(false)));
                let (link, save) = (truthy(1), truthy(2));
                let bytes = std::fs::read(file).map_err(|_| {
                    OmError::exception(
                        0x800A_03EC_u32 as i32,
                        Some("The specified file wasn't found."),
                    )
                })?;
                if !link && !save {
                    return Err(OmError::exception(
                        0x800A_03EC_u32 as i32,
                        Some("The specified value is out of range."),
                    ));
                }
                let (ext, nw, nh) = crate::picfile::probe(&bytes).ok_or_else(|| {
                    OmError::exception(0x800A_03EC_u32 as i32, Some("Unable to read the picture."))
                })?;
                let size = |i: usize, native: i64| -> Result<i64, OmError> {
                    let v = num(a, i)?;
                    Ok(if v < 0.0 {
                        native
                    } else {
                        pt_to_emu(v).max(1588)
                    })
                };
                let (w, h) = (size(5, nw)?, size(6, nh)?);
                let native = num(a, 5)? < 0.0 && num(a, 6)? < 0.0;
                let (x, y) = (pt_to_emu(num(a, 3)?), pt_to_emu(num(a, 4)?));
                let wb = self.draw_wb(b)?;

                wb.doc_mut().drawing_mut(s).next_id += 1;
                let id = wb.add_shape(s, ShapeKind::Picture, "Picture", [0.0; 4]);
                wb.set_shape_rect(s, id, (x, y, w, h));
                wb.set_shape_placement(s, id, 2);
                if let Some(sh) = wb.doc_mut().drawing_mut(s).get_mut(id) {
                    sh.image = Some(xlcalc_model::drawing::Image {
                        ext: ext.to_string(),
                        bytes,
                        linked: link,
                        source: file.to_string(),
                        embedded: save,
                    });
                    sh.lock_aspect = native;
                }
                Ok(self.draw_obj(b, s, id, DrawKind::Shape))
            }
            ("Add", _) if !shapes => {
                let rect = [num(a, 0)?, num(a, 1)?, num(a, 2)?, num(a, 3)?];
                let wb = self.draw_wb(b)?;
                let id = wb.add_shape(s, ShapeKind::Chart, "Chart", rect);
                if let Some(sh) = wb.doc_mut().drawing_mut(s).get_mut(id) {
                    sh.chart = Some(Chart::new());
                }

                let (row, col) = wb.model().active_cell_of(s);
                let region = wb.book().current_region(s, Rect::cell(row, col));
                let mut seen = Chart::new();
                let (by, series) = xlcalc_model::chart_src::series_from_block(
                    wb.model(),
                    s,
                    region,
                    None,
                    seen.chart_type,
                    &[],
                );
                seen.plot_by = by;
                seen.series = series;
                let dref = DrawRef {
                    book: b,
                    sheet: s,
                    id,
                    kind: DrawKind::ChartObject,
                };
                if region != Rect::cell(row, col) {
                    self.keep_base_unit(&dref, &seen)?;
                }
                Ok(self.draw_obj(b, s, id, DrawKind::ChartObject))
            }
            ("Delete", _) if !shapes => {
                let wb = self.draw_wb(b)?;
                wb.doc_mut()
                    .drawing_mut(s)
                    .shapes
                    .retain(|x| x.kind != ShapeKind::Chart);
                Ok(Variant::Empty)
            }
            _ if shapes => self.controls_member(b, s, Coll::Shapes, m, a),
            _ => Err(unsupported(r.kind.interface_name(), m)),
        }
    }

    fn shape_cell(&mut self, r: &DrawRef, br: bool) -> Result<Variant, OmError> {
        let sh = self.shape_clone(r)?;
        let wb = &self.book(r.book)?.wb;

        let q = sh.rotation.rem_euclid(180.0);
        let pos = if (45.0..135.0).contains(&q) {
            let (x, y, w, h) = wb.model().shape_rect_emu(r.sheet, &sh.pos);
            let (cx, cy) = (x + w / 2, y + h / 2);
            Pos::Abs {
                x: (cx - h / 2).max(0),
                y: (cy - w / 2).max(0),
                w: h,
                h: w,
            }
        } else {
            sh.pos
        };
        let (tl, bright) = wb.read().shape_cells(r.sheet, &pos);
        let (row, col) = if br { bright } else { tl };
        self.new_range(r.book, r.sheet, Rect::cell(row, col), Mode::Cells)
    }

    pub(crate) fn shape_member(
        &mut self,
        r: &DrawRef,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        let (b, s, id) = (r.book, r.sheet, r.id);
        let chart_obj = r.kind == DrawKind::ChartObject;
        let sh = match self.shape_clone(r) {
            Err(_) if r.kind == DrawKind::Shape => {
                return Err(if m.name == "Duplicate" {
                    OmError::app_defined()
                } else {
                    OmError::exception(0x800A_01A8_u32 as i32, None)
                });
            }
            sh => sh?,
        };
        let rect = self.book(b)?.wb.model().shape_rect_emu(s, &sh.pos);
        let put = m.kind == Put || m.kind == PutRef;
        let is_group = matches!(sh.kind, ShapeKind::Group(_));
        let set_rect = |app: &mut Self, rc: (i64, i64, i64, i64)| -> Result<Variant, OmError> {
            let rc = clamp_on_sheet(rc, sh.rotation);
            let wb = app.draw_wb(b)?;
            if is_group {
                wb.set_group_rect(s, id, rc);
            } else {
                wb.set_shape_rect(s, id, rc);
                wb.refresh_groups(s);
            }
            Ok(Variant::Empty)
        };

        let set_pos = |app: &mut Self, rc: (i64, i64, i64, i64)| -> Result<Variant, OmError> {
            let held = clamp_on_sheet(rc, sh.rotation);
            if held.2 == 0 && held.3 == 0 && held.0 == 0 && held.1 == 0 {
                return Ok(Variant::Empty);
            }
            set_rect(app, rc)
        };

        if put
            && matches!(m.name, "Left" | "Top" | "Width" | "Height")
            && self.book(b)?.wb.doc().slicer_position_locked(s, id)
        {
            return Err(OmError::exception(0x8007_0057_u32 as i32, None));
        }
        match (m.name, put) {
            ("Name", false) => Ok(Variant::Bstr(sh.name)),
            ("Name", true) => {
                let name = match a.put.as_ref() {
                    Some(Variant::Bstr(n)) => n.clone(),
                    _ if chart_obj => return Err(OmError::type_mismatch()),

                    Some(Variant::Null) => return Err(out_of_range()),
                    Some(Variant::Bool(v)) => if *v { "True" } else { "False" }.to_string(),
                    _ => crate::controls::put_text(a)?,
                };
                if !chart_obj && !(1..=254).contains(&name.encode_utf16().count()) {
                    return Err(out_of_range());
                }
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    x.name = name;
                }
                Ok(Variant::Empty)
            }

            ("Index", false) if chart_obj => {
                let pos = self
                    .top_level(b, s)?
                    .into_iter()
                    .filter(|x| x.kind == ShapeKind::Chart)
                    .position(|x| x.id == id);
                match pos {
                    Some(i) => Ok(Variant::I4(i as i32 + 1)),
                    None => Err(OmError::app_defined()),
                }
            }
            ("ID" | "Id", false) => Ok(Variant::I4(sh.id as i32)),
            ("Type", false) if !chart_obj => Ok(Variant::I4(match &sh.image {
                Some(i) if i.linked => 11,
                _ => shape_type(&sh.kind),
            })),
            ("Left" | "Top" | "Width" | "Height", false) if chart_obj => {
                let v = match m.name {
                    "Left" => rect.0,
                    "Top" => rect.1,
                    "Width" => rect.2,
                    _ => rect.3,
                };
                Ok(Variant::R8(v as f64 / EMU_PT))
            }
            ("Left", false) => Ok(emu_pt(rect.0)),
            ("Top", false) => Ok(emu_pt(rect.1)),
            ("Width", false) => Ok(emu_pt(rect.2)),
            ("Height", false) => Ok(emu_pt(rect.3)),
            ("Left", true) => {
                let v = put_coord(a, chart_obj)?;
                set_pos(self, (pt_to_emu(v), rect.1, rect.2, rect.3))
            }
            ("IncrementLeft", _) => {
                let to = rect.0 as f64 / EMU_PT + num(a, 0)?;
                set_pos(self, (pt_to_emu(to), rect.1, rect.2, rect.3))
            }
            ("IncrementTop", _) => {
                let to = rect.1 as f64 / EMU_PT + num(a, 0)?;
                set_pos(self, (rect.0, pt_to_emu(to), rect.2, rect.3))
            }
            ("Top", true) => {
                let v = put_coord(a, chart_obj)?;
                set_pos(self, (rect.0, pt_to_emu(v), rect.2, rect.3))
            }
            ("Width", true) => {
                let w = pt_to_emu(put_extent(a, chart_obj)?).max(0);
                let h = if !sh.lock_aspect {
                    rect.3
                } else if rect.2 > 0 {
                    (rect.3 as f64 * w as f64 / rect.2 as f64).round() as i64
                } else if rect.3 == 0 {
                    w
                } else {
                    rect.3
                };
                set_rect(
                    self,
                    resize_about_centre(rect, w, h, chart_obj, sh.rotation),
                )
            }
            ("Height", true) => {
                let h = pt_to_emu(put_extent(a, chart_obj)?).max(0);
                let w = if !sh.lock_aspect {
                    rect.2
                } else if rect.3 > 0 {
                    (rect.2 as f64 * h as f64 / rect.3 as f64).round() as i64
                } else if rect.2 == 0 {
                    h
                } else {
                    rect.2
                };
                set_rect(
                    self,
                    resize_about_centre(rect, w, h, chart_obj, sh.rotation),
                )
            }
            ("LockAspectRatio", false) => Ok(Variant::I4(if sh.lock_aspect { -1 } else { 0 })),
            ("LockAspectRatio", true) => {
                let v = !matches!(a.put.as_ref(), Some(Variant::I4(0) | Variant::Bool(false)));
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    x.lock_aspect = v;
                }
                Ok(Variant::Empty)
            }
            ("Placement", false) => Ok(Variant::I4(sh.pos.placement())),
            ("Placement", true) => {
                let p = put_f64(a)? as i32;
                if !(1..=3).contains(&p) || (chart_obj && matches!(a.put, Some(Variant::Bool(_)))) {
                    if chart_obj {
                        return Err(OmError::exception(0x8000_4005_u32 as i32, None));
                    }
                    return Err(OmError::unable_to_set("Placement", r.kind.interface_name()));
                }
                let wb = self.draw_wb(b)?;
                let block = wb.doc_mut().drawing_mut(s).block(id);
                for i in block {
                    wb.set_shape_placement(s, i, p);
                }
                wb.refresh_groups(s);
                Ok(Variant::Empty)
            }
            ("ZOrderPosition", false) | ("ZOrder", false)
                if chart_obj || m.name == "ZOrderPosition" =>
            {
                Ok(Variant::I4(self.z_position(b, s, id)?))
            }
            ("Visible", false) if chart_obj => Ok(Variant::Bool(sh.visible)),
            ("Visible", false) => Ok(tri(sh.visible)),
            ("Visible", true) => {
                let v = match a.put.as_ref() {
                    Some(Variant::Bool(x)) => *x,
                    Some(v) => crate::controls::num_arg(v, a.lcid)? != 0.0,
                    None => return Err(OmError::type_mismatch()),
                };
                let d = self.draw_wb(b)?.doc_mut().drawing_mut(s);
                for i in d.block(id) {
                    if let Some(x) = d.get_mut(i) {
                        x.visible = v;
                    }
                }
                Ok(Variant::Empty)
            }
            ("TopLeftCell", false) => self.shape_cell(r, false),
            ("BottomRightCell", false) => self.shape_cell(r, true),
            ("AutoShapeType", false) => Ok(Variant::I4(match sh.kind {
                ShapeKind::Auto(t) => t,
                ShapeKind::TextBox => sh.props.text_auto,
                _ => -2,
            })),
            ("AutoShapeType", true) => {
                let v = put_i32(a)?;
                if !(1..=183).contains(&v) || v == 138 || !is_auto_like(&sh.kind) {
                    return Err(out_of_range());
                }
                let old = base_name(&sh.kind);
                let new_kind = ShapeKind::Auto(v);
                let new_base = base_name(&new_kind);
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    if matches!(sh.kind, ShapeKind::TextBox) {
                        x.props.text_auto = v;
                    } else {
                        if let Some(n) = x.name.strip_prefix(old) {
                            if n.starts_with(' ') && n[1..].bytes().all(|c| c.is_ascii_digit()) {
                                x.name = format!("{new_base}{n}");
                            }
                        }
                        x.kind = new_kind;
                    }
                }
                Ok(Variant::Empty)
            }
            ("BlackWhiteMode", false) => Ok(Variant::I4(sh.props.black_white)),
            ("BlackWhiteMode", true) => {
                let v = put_i32(a)?;
                if !(1..=10).contains(&v) {
                    return Err(out_of_range());
                }
                self.set_props(b, s, id, |p| p.black_white = v)
            }
            ("ShapeStyle", false) => {
                Ok(Variant::I4(sh.props.shape_style.unwrap_or(match sh.kind {
                    ShapeKind::Auto(_) => 9,
                    ShapeKind::Line => 10009,
                    _ => 0,
                })))
            }
            ("ShapeStyle", true) => {
                let v = put_i32(a)?;
                if !(1..=77).contains(&v) && !(10001..=10042).contains(&v) {
                    return Err(invalid_value());
                }
                self.set_props(b, s, id, |p| {
                    p.shape_style = Some(v);
                    p.background_style = 0;
                })
            }
            ("BackgroundStyle", false) => Ok(Variant::I4(sh.props.background_style)),
            ("BackgroundStyle", true) => {
                let v = put_i32(a)?;
                if !(1..=12).contains(&v) {
                    return Err(invalid_value());
                }
                if !is_auto_like(&sh.kind) {
                    return Err(out_of_range());
                }

                let styled = sh.props.background_style != 0
                    || sh.props.shape_style.unwrap_or(match sh.kind {
                        ShapeKind::Auto(_) => 9,
                        _ => 0,
                    }) != 0;
                if !styled {
                    return Ok(Variant::Empty);
                }
                self.set_props(b, s, id, |p| {
                    p.background_style = v;
                    p.shape_style = Some(0);
                })
            }
            ("GraphicStyle", false) => Ok(Variant::I4(0)),
            ("GraphicStyle", true) => {
                let v = put_i32(a)?;
                Err(if (1..=28).contains(&v) {
                    out_of_range()
                } else {
                    invalid_value()
                })
            }
            ("Decorative", false) => Ok(Variant::I4(if sh.props.decorative { -1 } else { 0 })),
            ("Decorative", true) => {
                let v = put_i32(a)? != 0;
                if v {
                    if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                        x.alt_text.clear();
                    }
                }
                self.set_props(b, s, id, |p| {
                    p.decorative = v;
                    if v {
                        p.title.clear();
                    }
                })
            }
            ("OnAction", false) => Ok(Variant::Bstr(sh.props.on_action)),
            ("OnAction", true) => {
                let t = match a.put.as_ref() {
                    Some(Variant::Bool(v)) => if *v { "TRUE" } else { "FALSE" }.to_string(),
                    _ => crate::controls::put_text(a)?,
                };
                if t.encode_utf16().count() > 255 || t.starts_with('#') {
                    return Err(OmError::exception(0x800A_03EC_u32 as i32, None));
                }
                self.set_props(b, s, id, |p| p.on_action = t)
            }
            ("Title", false) => Ok(Variant::Bstr(sh.props.title)),
            ("Title", true) => {
                let t = crate::controls::put_text(a)?;
                self.set_props(b, s, id, |p| p.title = t)
            }
            ("Connector", false) => Ok(tri(sh.kind == ShapeKind::Line)),
            ("HorizontalFlip", false) => Ok(tri(sh.flip_h)),
            ("VerticalFlip", false) => Ok(tri(sh.flip_v)),
            ("HasChart", false) => Ok(tri(sh.chart.is_some())),
            ("Chart", false) if sh.chart.is_some() => Ok(self.draw_obj(b, s, id, DrawKind::Chart)),
            ("TextFrame", false) => Ok(self.draw_obj(b, s, id, DrawKind::TextFrame)),
            ("TextFrame2", false) => Ok(self.draw_obj(b, s, id, DrawKind::TextFrame2)),
            ("Fill", false) => Ok(self.draw_obj(b, s, id, DrawKind::Fill)),
            ("Line", false) => Ok(self.draw_obj(b, s, id, DrawKind::LineFmt)),
            ("Parent", false) => Ok(self.alloc(Object::Worksheet(b, s))),
            ("TextEffect", false) if sh.kind == ShapeKind::Line => Err(OmError::exception(
                0x8007_0057_u32 as i32,
                Some("The specified value is out of range."),
            )),
            (
                "PictureFormat" | "Shadow" | "ThreeD" | "SoftEdge" | "Glow" | "Reflection"
                | "Model3D" | "TextEffect" | "Callout" | "ConnectorFormat" | "Nodes"
                | "ControlFormat" | "LinkFormat" | "OLEFormat" | "Adjustments",
                false,
            ) if !chart_obj => {
                let iface = match m.name {
                    "Shadow" => "ShadowFormat",
                    "ThreeD" => "ThreeDFormat",
                    "SoftEdge" => "SoftEdgeFormat",
                    "Glow" => "GlowFormat",
                    "Reflection" => "ReflectionFormat",
                    "Model3D" => "Model3DFormat",
                    "TextEffect" => "TextEffectFormat",
                    "Callout" => "CalloutFormat",
                    "Nodes" => "ShapeNodes",
                    other => other,
                };
                Ok(self.draw_obj(b, s, id, DrawKind::Stub(iface)))
            }
            ("Child" | "HasSmartArt", false) => Ok(tri(false)),

            ("Diagram" | "DiagramNode" | "HasDiagram" | "HasDiagramNode", false) => {
                Err(OmError::exception(0x8000_4001_u32 as i32, None))
            }
            ("CanvasItems", false) => Err(OmError::exception(0x800A_03EC_u32 as i32, None)),
            ("Script", false) => Ok(Variant::Dispatch(None)),
            ("DrawingObject", false) if !chart_obj => {
                let iface = match sh.kind {
                    ShapeKind::TextBox => "TextBox",
                    ShapeKind::Line => "Line",
                    _ => "Rectangle",
                };
                Ok(self.draw_obj(b, s, id, DrawKind::Stub(iface)))
            }
            ("SmartArt", false) => Err(OmError::exception(
                0x8007_0057_u32 as i32,
                Some("The shape is not a SmartArt object."),
            )),
            ("Hyperlink" | "FormControlType", false) => {
                Err(OmError::exception(0x800A_03EC_u32 as i32, None))
            }
            ("Vertices", false) => match sh.kind {
                ShapeKind::Line => Err(OmError::exception(0x8000_4005_u32 as i32, None)),
                _ => Ok(Variant::Empty),
            },
            ("ConnectionSiteCount", false) => Ok(Variant::I4(match sh.kind {
                ShapeKind::Auto(t) => CONNECTION_SITES.get(t as usize - 1).map_or(4, |n| *n),
                ShapeKind::Line => 2,
                ShapeKind::TextBox => 4,
                _ => 0,
            })),
            ("Chart", false) => Err(OmError::exception(
                0x8007_0057_u32 as i32,
                Some("This member can only be accessed for a Chart object."),
            )),
            ("Delete", _) => {
                self.draw_wb(b)?.delete_shape(s, id);
                Ok(Variant::Empty)
            }
            ("Flip", _) => {
                let cmd = match a.get(0) {
                    Some(Variant::Null) | None => return Err(invalid_value()),
                    Some(_) => num(a, 0)?.round_ties_even(),
                };
                if cmd != 0.0 && cmd != 1.0 {
                    return Err(invalid_value());
                }
                if sh.kind == ShapeKind::Chart {
                    return Err(OmError::exception(
                        0x8007_0057_u32 as i32,
                        Some("The shape is locked and cannot be rotated."),
                    ));
                }
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    if cmd == 0.0 {
                        x.flip_h = !x.flip_h;
                    } else {
                        x.flip_v = !x.flip_v;
                    }
                    x.rotation = (360.0 - x.rotation).rem_euclid(360.0);
                }
                Ok(Variant::Empty)
            }
            ("IncrementRotation", _) => {
                let d = match a.get(0) {
                    Some(Variant::Null) => 0.0,
                    _ => num(a, 0)?,
                };
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    x.rotation = (x.rotation + d).rem_euclid(360.0);
                }
                Ok(Variant::Empty)
            }
            ("ScaleHeight" | "ScaleWidth", _) => {
                let int = |v: Option<&Variant>| -> Result<i64, OmError> {
                    match v {
                        None | Some(Variant::Null) => Ok(0),
                        Some(Variant::Bool(_)) => Err(out_of_range()),
                        Some(Variant::Bstr(t)) => t
                            .trim()
                            .parse::<f64>()
                            .map(|f| f.round_ties_even() as i64)
                            .map_err(|_| out_of_range()),
                        Some(v) => {
                            Ok(crate::controls::num_arg(v, a.lcid)?.round_ties_even() as i64)
                        }
                    }
                };
                let anchor = int(a.get(2))?;
                if !(0..=2).contains(&anchor) {
                    return Err(out_of_range());
                }
                let relative = match a.get(1) {
                    Some(Variant::Bool(t)) => *t,
                    v => int(v).map_err(|_| OmError::type_mismatch())? != 0,
                };
                let native = match &sh.image {
                    Some(i) if relative => crate::picfile::probe(&i.bytes).map(|(_, w, h)| (w, h)),
                    _ => None,
                };
                if relative && native.is_none() {
                    return Err(OmError::exception(
                        0x8007_0057_u32 as i32,
                        Some(
                            "The RelativeToOriginalSize argument applies only to a picture or an OLE object.",
                        ),
                    ));
                }
                let f = num(a, 0)?.max(0.0);
                let (bw, bh) = native.unwrap_or((rect.2, rect.3));
                let scale = |v: i64| (v as f64 * f).round() as i64;
                let (w, h) = if sh.lock_aspect {
                    (scale(bw), scale(bh))
                } else if m.name == "ScaleHeight" {
                    (rect.2, scale(bh))
                } else {
                    (scale(bw), rect.3)
                };
                let rc = {
                    let q = f64::from(anchor as i32 - 1) / 2.0;
                    let (sin, cos) = sh.rotation.to_radians().sin_cos();
                    let turn = |x: f64, y: f64| (x * cos - y * sin, x * sin + y * cos);
                    let (cx, cy) = (
                        rect.0 as f64 + rect.2 as f64 / 2.0,
                        rect.1 as f64 + rect.3 as f64 / 2.0,
                    );
                    let (ox, oy) = turn(q * rect.2 as f64, q * rect.3 as f64);
                    let (nx, ny) = turn(q * w as f64, q * h as f64);
                    (
                        (cx + ox - nx - w as f64 / 2.0).round() as i64,
                        (cy + oy - ny - h as f64 / 2.0).round() as i64,
                        w,
                        h,
                    )
                };
                set_rect(self, rc)
            }
            ("Rotation", false) => Ok(Variant::R4(sh.rotation as f32)),
            ("Rotation", true) => {
                let v = put_f64(a)?;

                let units = (v * 60000.0).round().clamp(-2147483648.0, 2147483647.0);
                let rot = (units / 60000.0).rem_euclid(360.0);
                let wb = self.draw_wb(b)?;
                if let Some(x) = wb.doc_mut().drawing_mut(s).get_mut(id) {
                    x.rotation = rot;
                    if !chart_obj && !is_group {
                        let rc = fit_turned_on_sheet(rect, rot);
                        if rc != rect {
                            wb.set_shape_rect(s, id, rc);
                            wb.refresh_groups(s);
                        }
                    }
                }
                Ok(Variant::Empty)
            }
            ("Locked", false) => Ok(Variant::Bool(sh.locked)),
            ("Locked", true) => {
                let v = matches!(a.put.as_ref(), Some(Variant::Bool(true)));
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    x.locked = v;
                }
                Ok(Variant::Empty)
            }
            ("AlternativeText", false) => Ok(Variant::Bstr(sh.alt_text)),
            ("AlternativeText", true) => {
                let t = match a.put.as_ref() {
                    Some(Variant::Bool(v)) => if *v { "True" } else { "False" }.to_string(),
                    Some(Variant::Null) => String::new(),
                    _ => crate::controls::put_text(a)?,
                };
                if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
                    x.alt_text = t;
                }
                Ok(Variant::Empty)
            }
            ("Copy" | "Cut", _) => {
                self.shape_to_clipboard(r, sh, (rect.2, rect.3), m.name == "Cut", m)
            }
            ("Duplicate", _) => {
                let wb = self.draw_wb(b)?;
                let nid = if is_group {
                    wb.duplicate_group(s, id, base_name)
                } else {
                    wb.duplicate_shape(s, id, base_name(&sh.kind))
                }
                .ok_or_else(OmError::object_required)?;

                let kind = if chart_obj { DrawKind::Shape } else { r.kind };
                Ok(self.draw_obj(b, s, nid, kind))
            }
            ("ZOrder", _) => {
                let cmd = a.i32_ovf(0)?.ok_or_else(OmError::app_defined)?;

                if !(0..=5).contains(&cmd) {
                    return Err(OmError::exception(
                        0x8007_0057_u32 as i32,
                        Some("The specified value is out of range."),
                    ));
                }
                if cmd <= 3 {
                    self.z_move(b, s, id, cmd)?;
                }
                Ok(Variant::Empty)
            }
            ("GroupItems", false) => {
                if !is_group {
                    return Err(OmError::exception(
                        0x800A_03EC_u32 as i32,
                        Some("This member can only be accessed for a group."),
                    ));
                }
                let wb = &mut self.book_mut(b)?.wb;
                wb.own_mut()?.doc_mut().drawing_mut(s).list_group(id);
                let leaves = wb
                    .doc()
                    .drawing(s)
                    .map(|d| d.listed_leaves(id))
                    .unwrap_or_default();
                let got = self.new_shape_range(b, s, leaves);
                if let Variant::Dispatch(Some(rid)) = &got {
                    self.pins.insert(*rid, (b, s, id));
                    self.group_ranges.insert(self.shape_ranges.len() - 1, id);
                }
                Ok(got)
            }
            ("ParentGroup", false) => {
                let top = self
                    .book(b)?
                    .wb
                    .doc()
                    .drawing(s)
                    .and_then(|d| d.top_group(id));
                match top {
                    Some(g) => Ok(self.draw_obj(b, s, g, DrawKind::Shape)),
                    None => Err(OmError::exception(
                        0x800A_03EC_u32 as i32,
                        Some("The specified value is out of range."),
                    )),
                }
            }
            ("Ungroup", _) => {
                if !is_group {
                    return Err(OmError::exception(
                        0x8007_0005_u32 as i32,
                        Some("This member can only be accessed for a group."),
                    ));
                }
                if sh.parent.is_some() {
                    return Err(OmError::exception(
                        0x8007_0005_u32 as i32,
                        Some("This member cannot be accessed on an object in a group."),
                    ));
                }
                let kids = self
                    .draw_wb(b)?
                    .doc_mut()
                    .ungroup_shape(s, id)
                    .ok_or_else(OmError::object_required)?;
                Ok(self.new_shape_range(b, s, kids))
            }
            ("Select", _) => Ok(Variant::Empty),
            ("Activate", _) => Ok(Variant::Bool(true)),
            _ => {
                let key = if chart_obj { "ChartObject" } else { "Shape" };
                match self.bag_member(crate::bag::Store::Shape(r), key, key, m, a) {
                    Some(res) => {
                        if chart_obj && m.name == "PrintObject" && a.put.is_some() && res.is_ok() {
                            self.mark_print_early(r)?;
                        }
                        res
                    }
                    None => Err(unsupported(r.kind.interface_name(), m)),
                }
            }
        }
    }

    fn set_props(
        &mut self,
        b: BookId,
        s: SheetId,
        id: u32,
        f: impl FnOnce(&mut ShapeProps),
    ) -> Result<Variant, OmError> {
        if let Some(x) = self.draw_wb(b)?.doc_mut().drawing_mut(s).get_mut(id) {
            f(&mut x.props);
        }
        Ok(Variant::Empty)
    }

    fn drawing_formula(
        &mut self,
        r: &DrawRef,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let (b, s, id) = (r.book, r.sheet, r.id);
        self.shape_clone(r)?;
        if m.kind == InvokeKind::Get {
            let text = self
                .book(b)?
                .wb
                .read()
                .object_formula((s, id), ObjFmla::Drawing)
                .unwrap_or_default();

            let text = if text.is_empty() {
                text
            } else {
                format!("{text} ")
            };
            return Ok(Variant::Bstr(text));
        }
        let text = crate::controls::put_text(a)?;
        if !self
            .book_mut(b)?
            .wb
            .own_mut()?
            .drawing_formula_put((s, id), &text)
        {
            return Err(OmError::unable_to_set(m.name, r.kind.interface_name()));
        }
        Ok(Variant::Empty)
    }

    pub(crate) fn draw_member(
        &mut self,
        r: &DrawRef,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        match r.kind {
            DrawKind::Shapes | DrawKind::ChartObjects => self.draw_collection_member(r, m, a),
            DrawKind::Shape | DrawKind::ChartObject | DrawKind::ShapeRange => {
                if r.kind == DrawKind::ChartObject && m.name == "ShapeRange" {
                    return Ok(self.draw_obj(r.book, r.sheet, r.id, DrawKind::ShapeRange));
                }
                self.shape_member(r, m, a)
            }
            DrawKind::Legacy(iface) => match (m.name, m.kind) {
                ("Formula", _) => self.drawing_formula(r, m, a),
                ("Name" | "Left" | "Top" | "Width" | "Height", InvokeKind::Get) => {
                    let shape = DrawRef {
                        kind: DrawKind::Shape,
                        ..*r
                    };
                    self.shape_member(&shape, m, a)
                }
                _ => Err(unsupported(iface, m)),
            },
            DrawKind::Mixed(i) => self.mixed_range_member(r, i, m, a),
            DrawKind::Multi(i) => {
                let got = self.shape_range_member(r, i, m, a)?;
                if let (Some(g), Variant::Dispatch(Some(id))) = (self.group_ranges.get(&i), &got) {
                    self.pins.insert(*id, (r.book, r.sheet, *g));
                }
                Ok(got)
            }
            DrawKind::TextFrame
            | DrawKind::Chars(..)
            | DrawKind::TextFrame2
            | DrawKind::TextRange2(..)
            | DrawKind::Paras
            | DrawKind::Font(..)
            | DrawKind::Font2(..)
            | DrawKind::ParaFmt(..)
            | DrawKind::TextFill(..)
            | DrawKind::TextColor(..)
            | DrawKind::Fill
            | DrawKind::LineFmt => self.text_member(r, m, a),
            DrawKind::Sub(k) => self.chart_undo_wrap(r, m, |s| s.sub_member(r, k, m, a)),
            DrawKind::Stub(_) if m.name == "Formula" => self.drawing_formula(r, m, a),
            DrawKind::Stub(name) => {
                match self.bag_member(crate::bag::Store::Shape(r), name, name, m, a) {
                    Some(res) => res,
                    None => Err(unsupported(r.kind.interface_name(), m)),
                }
            }
            DrawKind::Chart | DrawKind::SeriesColl | DrawKind::Series(_) => {
                self.chart_draw_member(r, m, a)
            }
        }
    }
}
