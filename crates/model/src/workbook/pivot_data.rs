use crate::colwidth::PivotFit;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;

pub const NO_ITEM: u32 = 0x10_0100;

pub const DATA: u16 = 0;
pub const AUTO_SUB: u16 = 1;
pub const GRAND: u16 = 0x10;

pub const NON_VALUE: u16 = 0x11;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Func {
    Sum,
    Count,
    Average,
    Max,
    Min,
    Product,
    CountNums,
    StdDev,
    StdDevP,
    Var,
    VarP,
}
impl Func {
    pub fn code(self) -> i32 {
        match self {
            Func::Sum => -4157,
            Func::Count => -4112,
            Func::Average => -4106,
            Func::Max => -4136,
            Func::Min => -4139,
            Func::Product => -4149,
            Func::CountNums => 11,
            Func::StdDev => -4155,
            Func::StdDevP => -4156,
            Func::Var => -4164,
            Func::VarP => -4165,
        }
    }

    pub fn from_code(c: i32) -> Option<Func> {
        Some(match c {
            -4157 => Func::Sum,
            -4112 => Func::Count,
            -4106 => Func::Average,
            -4136 => Func::Max,
            -4139 => Func::Min,
            -4149 => Func::Product,
            -4113 | 11 => Func::CountNums,
            -4155 => Func::StdDev,
            -4156 => Func::StdDevP,
            -4164 => Func::Var,
            -4165 => Func::VarP,
            _ => return None,
        })
    }

    pub fn word(self) -> &'static str {
        match self {
            Func::Sum => "Sum",
            Func::Count | Func::CountNums => "Count",
            Func::Average => "Average",
            Func::Max => "Max",
            Func::Min => "Min",
            Func::Product => "Product",
            Func::StdDev => "StdDev",
            Func::StdDevP => "StdDevp",
            Func::Var => "Var",
            Func::VarP => "Varp",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Orient {
    Hidden,
    Row,
    Column,
    Page,
    Data,
}
impl Orient {
    pub fn code(self) -> i32 {
        match self {
            Orient::Hidden => 0,
            Orient::Row => 1,
            Orient::Column => 2,
            Orient::Page => 3,
            Orient::Data => 4,
        }
    }

    pub fn from_code(c: i32) -> Option<Orient> {
        Some(match c {
            0 => Orient::Hidden,
            1 => Orient::Row,
            2 => Orient::Column,
            3 => Orient::Page,
            4 => Orient::Data,
            _ => return None,
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Form {
    Compact,
    Tabular,
    Outline,
}
impl Form {
    pub fn code(self) -> i32 {
        match self {
            Form::Compact => 0,
            Form::Tabular => 1,
            Form::Outline => 2,
        }
    }

    pub fn from_code(c: i32) -> Option<Form> {
        Some(match c {
            0 => Form::Compact,
            1 => Form::Tabular,
            2 => Form::Outline,
            _ => return None,
        })
    }
}

#[derive(Clone, Debug)]
pub struct Item {
    pub value: Value,

    pub label: String,

    pub date: bool,
}

#[derive(Clone, Debug)]
pub struct CacheField {
    pub name: String,

    pub items: Vec<Item>,

    pub formula: Option<String>,

    pub format: Option<String>,
}

#[derive(Clone, Debug)]
pub struct PivotCache {
    pub source: String,
    pub sheet: SheetId,
    pub rect: Rect,
    pub fields: Vec<CacheField>,

    pub records: Vec<Vec<Value>>,

    pub idx: Vec<Vec<u32>>,

    pub orphaned: bool,

    pub missing_limit: i32,

    pub refresh_open: bool,
}

impl PivotCache {
    pub fn without_records(&self) -> PivotCache {
        PivotCache {
            source: self.source.clone(),
            sheet: self.sheet,
            rect: self.rect,
            fields: self.fields.clone(),
            records: Vec::new(),
            idx: Vec::new(),
            orphaned: self.orphaned,
            missing_limit: self.missing_limit,
            refresh_open: self.refresh_open,
        }
    }
}

#[derive(Clone, Debug)]
pub struct DataField {
    pub src: usize,
    pub caption: String,
    pub func: Func,
    pub numfmt: Option<String>,

    pub show: ShowAs,
}

pub const BASE_PREVIOUS: u32 = u32::MAX - 3;
pub const BASE_NEXT: u32 = u32::MAX - 4;

#[derive(Clone, Debug, PartialEq)]
pub struct ShowAs {
    pub kind: i32,
    pub base_field: Option<usize>,
    pub base_item: Option<u32>,
}
impl Default for ShowAs {
    fn default() -> Self {
        ShowAs {
            kind: -4143,
            base_field: None,
            base_item: None,
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Sort {
    #[default]
    Manual,

    Name(bool),

    Data(bool, usize),
}

#[derive(Clone, Debug)]
pub struct PtField {
    pub orient: Orient,

    pub subtotals: bool,

    pub custom: Vec<u8>,

    pub hidden: Vec<usize>,
    pub sort: Sort,

    pub repeat: bool,

    pub blank_line: bool,

    pub form: Option<Form>,

    pub sub_top: Option<bool>,

    pub filter: Option<Filter>,

    pub page_item: Option<u32>,

    pub multi_page: bool,

    pub drag: u8,

    pub include_new: bool,

    pub page_break: bool,

    pub subtotal_name: String,

    pub calc_items: Vec<CalcItem>,

    pub group: Option<Group>,

    pub manual: Option<Vec<u32>>,

    pub caption: Option<String>,

    pub item_caps: Vec<(u32, String)>,

    pub group_order: Vec<String>,

    pub collapsed: Vec<u32>,

    pub show_all: bool,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Group {
    Num {
        start: Option<f64>,
        end: Option<f64>,
        by: f64,
    },

    Derived {
        src: usize,
        start: Option<f64>,
        end: Option<f64>,
        unit: DateUnit,
    },

    Manual {
        src: usize,
        groups: Vec<(String, Vec<String>)>,
    },
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub enum DateUnit {
    Hour,
    Minute,
    Second,
    Days(u32),
    Month,
    Quarter,
    Year,
}

#[derive(Clone, Debug)]
pub struct CalcItem {
    pub name: String,

    pub formula: String,

    pub seq: u64,
}
impl Default for PtField {
    fn default() -> Self {
        PtField {
            orient: Orient::Hidden,
            subtotals: true,
            custom: Vec::new(),
            hidden: Vec::new(),
            sort: Sort::Manual,
            repeat: false,
            blank_line: false,
            form: None,
            sub_top: None,
            filter: None,
            page_item: None,
            multi_page: false,
            drag: 0x1f,
            include_new: false,
            page_break: false,
            subtotal_name: String::new(),
            calc_items: Vec::new(),
            group: None,
            manual: None,
            caption: None,
            item_caps: Vec::new(),
            group_order: Vec::new(),
            collapsed: Vec::new(),
            show_all: false,
        }
    }
}
impl PivotTable {
    pub fn push_calc_item(&mut self, f: usize, name: String, formula: String) {
        let seq = self
            .fields
            .iter()
            .flat_map(|pf| pf.calc_items.iter().map(|c| c.seq + 1))
            .max()
            .unwrap_or(0);
        self.fields[f]
            .calc_items
            .push(CalcItem { name, formula, seq });
    }

    pub fn field_name<'a>(&'a self, c: &'a PivotCache, f: usize) -> &'a str {
        self.fields[f]
            .caption
            .as_deref()
            .unwrap_or(&c.fields[f].name)
    }

    pub fn add_field_slot(&mut self) {
        self.fields.push(PtField::default());
    }

    pub fn group_field_name(&self, c: &PivotCache, f: usize) -> String {
        match &self.fields[f].group {
            Some(Group::Derived { src, unit, .. }) => {
                let p = match unit {
                    DateUnit::Hour => "Hours",
                    DateUnit::Minute => "Minutes",
                    DateUnit::Second => "Seconds",
                    DateUnit::Days(_) => "Days",
                    DateUnit::Month => "Months",
                    DateUnit::Quarter => "Quarters",
                    DateUnit::Year => "Years",
                };
                format!("{p} ({})", c.fields[*src].name)
            }
            Some(Group::Manual { src, .. }) => {
                let base = c.fields[*src].name.clone();
                let mut n = 2;
                while c
                    .fields
                    .iter()
                    .any(|x| same_text(&x.name, &format!("{base}{n}")))
                {
                    n += 1;
                }
                format!("{base}{n}")
            }
            _ => c.fields[f].name.clone(),
        }
    }

    pub fn add_date_levels(
        &mut self,
        src: usize,
        units: &[DateUnit],
        start: Option<f64>,
        end: Option<f64>,
    ) {
        let first = self.fields.len();
        let on_cols = !self.rows.contains(&Ax::Field(src)) && self.cols.contains(&Ax::Field(src));
        let on_axis = self.rows.contains(&Ax::Field(src)) || on_cols;
        for unit in units {
            self.fields.push(PtField {
                group: Some(Group::Derived {
                    src,
                    start,
                    end,
                    unit: *unit,
                }),
                orient: if on_cols { Orient::Column } else { Orient::Row },
                ..PtField::default()
            });
        }
        let axis = if on_cols {
            &mut self.cols
        } else {
            &mut self.rows
        };
        let at = axis
            .iter()
            .position(|a| *a == Ax::Field(src))
            .unwrap_or(axis.len());
        if on_axis {
            axis.remove(at);
            self.fields[src].orient = Orient::Hidden;
        }
        for k in 0..units.len() {
            axis.insert(at + k, Ax::Field(first + units.len() - 1 - k));
        }
    }

    pub fn add_manual_group(&mut self, src: usize, name: &str, members: Vec<String>) {
        let n = self.fields.len();
        self.fields.push(PtField {
            group: Some(Group::Manual {
                src,
                groups: vec![(name.to_string(), members)],
            }),
            orient: self.fields[src].orient,
            ..PtField::default()
        });
        for axis in [&mut self.rows, &mut self.cols] {
            if let Some(p) = axis.iter().position(|a| *a == Ax::Field(src)) {
                axis.insert(p, Ax::Field(n));
            }
        }
    }

    pub fn remove_group(&mut self, f: usize) {
        match self.fields[f].group.clone() {
            Some(Group::Derived { src, .. }) => {
                let mine: Vec<usize> = (0..self.fields.len())
                    .filter(|&i| {
                        matches!(&self.fields[i].group,
                            Some(Group::Derived { src: s, .. }) if *s == src)
                    })
                    .collect();
                let on_cols = mine.iter().any(|&i| self.cols.contains(&Ax::Field(i)));
                let axis = if on_cols { &self.cols } else { &self.rows };
                let at = axis
                    .iter()
                    .position(|a| matches!(a, Ax::Field(i) if mine.contains(i)))
                    .unwrap_or(0);
                for &i in mine.iter().rev() {
                    self.remove_field(i);
                }
                let axis = if on_cols {
                    &mut self.cols
                } else {
                    &mut self.rows
                };
                axis.insert(at.min(axis.len()), Ax::Field(src));
                self.fields[src].orient = if on_cols { Orient::Column } else { Orient::Row };
            }
            Some(Group::Manual { src, .. }) => {
                for d in &mut self.data {
                    if d.show.base_field.is_some_and(|b| b == src || b == f) {
                        d.show = ShowAs::default();
                    }
                }
                self.remove_field(f)
            }
            _ => self.fields[f].group = None,
        }
    }

    pub fn remove_field(&mut self, f: usize) {
        let gone: Vec<usize> = (0..self.data.len())
            .filter(|&d| self.data[d].src == f)
            .collect();
        for &d in gone.iter().rev() {
            self.data.remove(d);
        }
        let fix = |x: usize| if x > f { x - 1 } else { x };
        self.fields.remove(f);
        self.rows.retain(|a| *a != Ax::Field(f));
        self.cols.retain(|a| *a != Ax::Field(f));
        self.pages.retain(|p| *p != f);
        for a in self.rows.iter_mut().chain(self.cols.iter_mut()) {
            if let Ax::Field(x) = a {
                *x = fix(*x);
            }
        }
        for p in &mut self.pages {
            *p = fix(*p);
        }
        for d in &mut self.data {
            d.src = fix(d.src);
            d.show.base_field = d.show.base_field.map(fix);
        }
        for pf in &mut self.fields {
            let shift = |d: usize| {
                let removed = gone.iter().filter(|&&g| g < d).count();
                d - removed
            };
            match pf.sort {
                Sort::Data(desc, d) if gone.contains(&d) => {
                    let _ = desc;
                    pf.sort = Sort::Manual;
                }
                Sort::Data(desc, d) => pf.sort = Sort::Data(desc, shift(d)),
                _ => {}
            }
            if let Some(fl) = &mut pf.filter {
                if let Some(d) = fl.data {
                    fl.data = (!gone.contains(&d)).then(|| shift(d));
                }
            }
        }
        self.fields_dirty_check();
    }

    pub fn fields_dirty_check(&mut self) {
        self.filter_cleanup();
    }

    pub fn filter_cleanup(&mut self) {
        for pf in &mut self.fields {
            if pf
                .filter
                .as_ref()
                .is_some_and(|f| (1..=14).contains(&f.kind) && f.data.is_none())
            {
                pf.filter = None;
            }
        }
    }
}

#[derive(Clone, Debug)]
pub struct Filter {
    pub kind: i32,

    pub data: Option<usize>,
    pub v1: Value,
    pub v2: Value,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Ax {
    Field(usize),
    Values,
}

#[derive(Clone, Debug)]
pub struct PivotTable {
    pub name: String,
    pub cache: usize,
    pub fields: Vec<PtField>,
    pub rows: Vec<Ax>,
    pub cols: Vec<Ax>,
    pub pages: Vec<usize>,

    pub page_over: bool,

    pub page_wrap: u32,
    pub data: Vec<DataField>,
    pub form: Form,
    pub row_grand: bool,
    pub col_grand: bool,

    pub repeat_all: bool,

    pub item_selection: bool,

    pub style: String,
    pub style_flags: [bool; 5],

    pub row_caption: Option<String>,
    pub col_caption: Option<String>,

    pub ranges: Ranges,

    pub opts: Opts,
}

pub const OPT_BOOLS: [(&str, bool); 18] = [
    ("MergeLabels", false),
    ("HasAutoFormat", true),
    ("ShowDrillIndicators", true),
    ("PreserveFormatting", true),
    ("EnableDrilldown", true),
    ("SaveData", true),
    ("InGridDropZones", false),
    ("DisplayContextTooltips", true),
    ("PrintTitles", false),
    ("RepeatItemsOnEachPrintedPage", true),
    ("AllowMultipleFilters", false),
    ("EnableDataValueEditing", false),
    ("ShowValuesRow", false),
    ("ShowPageMultipleItemLabel", true),
    ("DisplayFieldCaptions", true),
    ("DisplayImmediateItems", true),
    ("VisualTotals", true),
    ("TotalsAnnotation", false),
];

#[derive(Clone, Debug)]
pub struct Opts {
    pub display_error: bool,
    pub error_string: String,
    pub display_null: bool,
    pub null_string: String,
    pub bools: [bool; 18],
    pub tag: String,
    pub alt_text: Option<String>,
    pub summary: Option<String>,
    pub compact_indent: i32,
}
impl Default for Opts {
    fn default() -> Opts {
        Opts {
            display_error: false,
            error_string: String::new(),
            display_null: true,
            null_string: String::new(),
            bools: OPT_BOOLS.map(|(_, d)| d),
            tag: String::new(),
            alt_text: None,
            summary: None,
            compact_indent: 1,
        }
    }
}

pub fn option_string_value(s: &str) -> Value {
    if s.is_empty() {
        return Value::Blank;
    }
    let t = s.trim();
    if t.is_empty() || t == "-" {
        return Value::Number(0.0);
    }
    let digits = t.strip_prefix('-').unwrap_or(t);
    if !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()) {
        if let Ok(n) = t.parse::<f64>() {
            return Value::Number(n);
        }
    }
    Value::text(s)
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Ranges {
    pub table1: Option<Rect>,
    pub table2: Option<Rect>,
    pub row: Option<Rect>,
    pub column: Option<Rect>,
    pub data_body: Option<Rect>,
    pub data_label: Option<Rect>,
    pub page: Option<Rect>,
}

#[derive(Clone, Debug, Default)]
pub struct Pivots {
    pub caches: Vec<PivotCache>,
    pub tables: Vec<PivotTable>,
}

#[derive(Clone, Debug)]
pub struct PivotLayout {
    pub sheet: SheetId,

    pub row0: u32,
    pub col0: u32,

    pub written: Option<Rect>,

    pub layout: Option<Rendered>,
}
impl PivotLayout {
    pub fn at(sheet: SheetId, row0: u32, col0: u32) -> PivotLayout {
        PivotLayout {
            sheet,
            row0,
            col0,
            written: None,
            layout: None,
        }
    }

    pub fn follow(&mut self, f: impl Fn(&Rect) -> Option<Rect>) -> Option<(i64, i64)> {
        let w = self.written?;
        let n = f(&w)?;
        let (dr, dc) = (
            i64::from(n.r0) - i64::from(w.r0),
            i64::from(n.c0) - i64::from(w.c0),
        );
        self.row0 = (i64::from(self.row0) + dr) as u32;
        self.col0 = (i64::from(self.col0) + dc) as u32;
        self.written = Some(n);
        Some((dr, dc))
    }
}

#[derive(Clone, Debug)]
pub struct PivotQuery {
    pub table: PivotTable,

    pub cache: PivotCache,
}
impl PivotTable {
    pub fn shift_ranges(&mut self, dr: i64, dc: i64) {
        let mv = |r: &Rect| {
            Rect::new(
                (i64::from(r.r0) + dr) as u32,
                (i64::from(r.c0) + dc) as u32,
                (i64::from(r.r1) + dr) as u32,
                (i64::from(r.c1) + dc) as u32,
            )
        };
        let g = &mut self.ranges;
        for r in [
            &mut g.table1,
            &mut g.table2,
            &mut g.row,
            &mut g.column,
            &mut g.data_body,
            &mut g.data_label,
            &mut g.page,
        ] {
            *r = r.as_ref().map(mv);
        }
    }
}
impl crate::workbook::Model {
    pub fn pivots_shift(&mut self, s: &xlcalc_formula::edit_geom::Shift) {
        let tables = self.doc.pivots.tables.iter_mut();
        for (l, t) in self.pivot_layouts.iter_mut().zip(tables) {
            if l.sheet != s.sheet {
                continue;
            }
            if let Some((dr, dc)) = l.follow(|r| s.adjust_rect(r)) {
                t.shift_ranges(dr, dc);
            }
        }
        self.doc.pivots_shift_sources(s);
    }

    pub fn pivots_move(&mut self, mv: &xlcalc_formula::edit_geom::Move) {
        use xlcalc_formula::edit_geom::Adj;
        let tables = self.doc.pivots.tables.iter_mut();
        for (l, t) in self.pivot_layouts.iter_mut().zip(tables) {
            let sheet = l.sheet;
            let moved = l.follow(|r| match mv.adjust(sheet, r) {
                Adj::To(n) | Adj::Moved(n) => Some(n),
                _ => None,
            });
            if let Some((dr, dc)) = moved {
                t.shift_ranges(dr, dc);
            }
        }
    }
}
impl crate::doc::DocData {
    pub fn pivots_shift_sources(&mut self, s: &xlcalc_formula::edit_geom::Shift) {
        for c in self.pivots.caches.iter_mut().filter(|c| c.sheet == s.sheet) {
            let Some(n) = s.adjust_rect(&c.rect) else {
                continue;
            };
            if n == c.rect {
                continue;
            }
            if let Some((sheet, tail)) = c.source.rsplit_once('!') {
                let plain = tail.strip_prefix('R').is_some_and(|x| {
                    x.chars()
                        .all(|ch| ch.is_ascii_digit() || matches!(ch, 'C' | ':' | 'R'))
                });
                if plain {
                    c.source = format!(
                        "{sheet}!R{}C{}:R{}C{}",
                        n.r0 + 1,
                        n.c0 + 1,
                        n.r1 + 1,
                        n.c1 + 1
                    );
                }
            }
            c.rect = n;
        }
    }
}
impl crate::doc::DocData {
    pub fn pivots_grow(&mut self, sheet: SheetId, old: Rect, grow: u32) {
        for c in self.pivots.caches.iter_mut().filter(|c| c.sheet == sheet) {
            let r = c.rect;
            if r.r1 != old.r1 || r.r0 < old.r0 || r.c0 < old.c0 || r.c1 > old.c1 {
                continue;
            }
            let Some((book, tail)) = c.source.rsplit_once('!') else {
                continue;
            };
            let plain = tail.strip_prefix('R').is_some_and(|x| {
                x.chars()
                    .all(|ch| ch.is_ascii_digit() || matches!(ch, 'C' | ':' | 'R'))
            });
            if !plain {
                continue;
            }
            c.source = format!(
                "{book}!R{}C{}:R{}C{}",
                r.r0 + 1,
                r.c0 + 1,
                r.r1 + grow + 1,
                r.c1 + 1
            );
            c.rect.r1 += grow;
        }
    }
}
impl PivotTable {
    pub fn eff_form(&self, f: usize) -> Form {
        self.fields[f].form.unwrap_or(self.form)
    }

    pub fn sub_at_top(&self, f: usize) -> bool {
        self.fields[f]
            .sub_top
            .unwrap_or(self.eff_form(f) != Form::Tabular)
    }

    pub fn values_axis_rows(&self) -> bool {
        self.rows.contains(&Ax::Values)
    }

    pub fn axes(&self) -> (Vec<Ax>, Vec<Ax>) {
        let mut rows = self.rows.clone();
        let mut cols = self.cols.clone();
        if self.data.len() > 1 && !self.values_axis_rows() && !cols.contains(&Ax::Values) {
            cols.push(Ax::Values);
        }
        if self.data.len() <= 1 {
            rows.retain(|a| *a != Ax::Values);
            cols.retain(|a| *a != Ax::Values);
        }
        (rows, cols)
    }
}
impl crate::workbook::Model {
    pub fn pivot_field_is_date(&self, ci: usize, f: usize) -> bool {
        let Some(c) = self.doc.pivots.caches.get(ci) else {
            return false;
        };
        let items = &c.fields[f].items;

        if !items.iter().any(|i| matches!(i.value, Value::Number(_)))
            || !items
                .iter()
                .all(|i| matches!(i.value, Value::Number(_) | Value::Blank))
        {
            return false;
        }
        let at = CellAddr::new(c.sheet, c.rect.r0 + 1, c.rect.c0 + f as u32);
        self.cellfmt
            .parse_stored(self.number_format(at))
            .is_ok_and(|n| n.is_date())
    }

    pub fn pivot_meeting(&self, sheet: SheetId, rect: &Rect) -> Option<usize> {
        self.pivot_layouts
            .iter()
            .position(|t| t.sheet == sheet && t.written.is_some_and(|w| w.intersects(rect)))
    }
}
pub fn same_text(a: &str, b: &str) -> bool {
    a.to_lowercase() == b.to_lowercase()
}

#[derive(Clone, Debug)]
pub struct RCell {
    pub row: u32,
    pub col: u32,
    pub value: Value,
}

#[derive(Clone, Debug, Default)]
pub struct Rendered {
    pub query: Option<std::sync::Arc<PivotQuery>>,
    pub cells: Vec<RCell>,
    pub rows: u32,
    pub cols: u32,
    pub table1: Option<Rect>,
    pub row: Option<Rect>,
    pub column: Option<Rect>,
    pub data_body: Option<Rect>,
    pub data_label: Option<Rect>,
    pub page: Option<Rect>,

    pub top: u32,

    pub indents: Vec<(u32, u8)>,

    pub row_items: Vec<AxItem>,
    pub col_items: Vec<AxItem>,

    pub hdr_rows: u32,
    pub left_cols: u32,
    pub real_cols: bool,

    pub value_keys: Vec<ValueKey>,

    pub label_cells: Vec<(u32, u32, usize, Option<u32>)>,

    pub hdr_cells: Vec<(u32, u32, u8)>,

    pub fit: Vec<PivotFit>,

    pub col_levels: Vec<u8>,

    pub compact: bool,

    pub sel_rows: Vec<SelLine>,
    pub sel_cols: Vec<SelLine>,
}

#[derive(Clone, Debug, Default)]
pub struct SelLine {
    pub at: u32,

    pub items: Vec<u32>,

    pub level: usize,

    pub same: usize,

    pub kind: u16,

    pub data: Option<usize>,
}

#[derive(Clone, Debug)]
pub struct ValueKey {
    pub row: u32,
    pub col: u32,
    pub keys: Vec<(usize, u32)>,
    pub data: usize,
}

#[derive(Clone, Debug, Default)]
pub struct AxItem {
    pub kind: u8,

    pub r: u32,

    pub xs: Vec<u32>,

    pub i: Option<u32>,
}

pub fn sub_func(ix: u8) -> (Func, &'static str) {
    match ix {
        2 => (Func::Sum, "Sum"),
        3 => (Func::Count, "Count"),
        4 => (Func::Average, "Average"),
        5 => (Func::Max, "Max"),
        6 => (Func::Min, "Min"),
        7 => (Func::Product, "Product"),
        8 => (Func::CountNums, "Count"),
        9 => (Func::StdDev, "StdDev"),
        10 => (Func::StdDevP, "StdDevp"),
        11 => (Func::Var, "Var"),
        _ => (Func::VarP, "Varp"),
    }
}
