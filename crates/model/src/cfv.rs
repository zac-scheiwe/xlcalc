use crate::cfblock::{CfBlock, Placed};
use crate::cfv_edit::bbox_tl;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::dfrtree::DfRtree;
use xlcalc_core::style::Style;
use xlcalc_core::Value;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct DxfMask {
    pub number_format: bool,
    pub bold: bool,
    pub italic: bool,
    pub underline: bool,
    pub strike: bool,
    pub font_color: bool,
    pub pattern: bool,

    pub pattern_read: bool,
    pub fill_color: bool,
    pub pattern_color: bool,

    pub theme_font: bool,

    pub fill_none: bool,

    pub pattern_color_none: bool,
    pub left: bool,
    pub right: bool,
    pub top: bool,
    pub bottom: bool,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct DxfMade {
    pub stamp: u64,

    pub slot: Option<usize>,

    pub source: Option<usize>,
}
impl PartialEq for DxfMade {
    fn eq(&self, _: &DxfMade) -> bool {
        true
    }
}
impl Eq for DxfMade {}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Dxf {
    pub style: Style,
    pub mask: DxfMask,
    pub made: DxfMade,
}
impl Dxf {
    pub fn apply_over(&self, base: &mut Style, taken: &mut DxfMask) {
        let (m, s) = (&self.mask, &self.style);
        if m.number_format && !taken.number_format {
            base.number_format = s.number_format.clone();
            taken.number_format = true;
        }
        if m.bold && !taken.bold {
            base.font.bold = s.font.bold;
            taken.bold = true;
        }
        if m.italic && !taken.italic {
            base.font.italic = s.font.italic;
            taken.italic = true;
        }
        if m.underline && !taken.underline {
            base.font.underline = s.font.underline;
            taken.underline = true;
        }
        if m.strike && !taken.strike {
            base.font.strikethrough = s.font.strikethrough;
            taken.strike = true;
        }
        if m.font_color && !taken.font_color {
            base.font.color = s.font.color;
            taken.font_color = true;
        }
        if m.pattern && !taken.pattern {
            base.fill.pattern = s.fill.pattern;
            base.fill.cleared = false;
            taken.pattern = true;
        }
        if m.fill_color && !taken.fill_color {
            base.fill.color = s.fill.color;
            taken.fill_color = true;
        }
        if m.pattern_color && !taken.pattern_color {
            base.fill.pattern_color = s.fill.pattern_color;
            taken.pattern_color = true;
        }
        if m.left && !taken.left {
            base.borders.left = s.borders.left;
            taken.left = true;
        }
        if m.right && !taken.right {
            base.borders.right = s.borders.right;
            taken.right = true;
        }
        if m.top && !taken.top {
            base.borders.top = s.borders.top;
            taken.top = true;
        }
        if m.bottom && !taken.bottom {
            base.borders.bottom = s.borders.bottom;
            taken.bottom = true;
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct ScaleCrit {
    pub ty: i32,
    pub value: f64,

    pub formula: Option<String>,

    pub color: u32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct CondValue {
    pub ty: i32,
    pub value: f64,
    pub formula: Option<String>,
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct BarColor {
    pub rgb: u32,
    pub tint: f64,
}
impl BarColor {
    pub const fn new(rgb: u32) -> BarColor {
        BarColor { rgb, tint: 0.0 }
    }

    pub fn shown(&self) -> u32 {
        xlcalc_core::style::apply_tint_cv(self.rgb, self.tint)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct DataBarSpec {
    pub min: CondValue,
    pub max: CondValue,
    pub show_value: bool,

    pub fill_type: i32,

    pub direction: i32,

    pub axis_position: i32,
    pub bar: BarColor,
    pub axis: BarColor,

    pub border_type: i32,
    pub border: BarColor,

    pub neg_color_type: i32,
    pub neg: BarColor,
    pub neg_border_type: i32,
    pub neg_border: BarColor,

    pub percent_min: i32,
    pub percent_max: i32,
}
impl Default for DataBarSpec {
    fn default() -> Self {
        DataBarSpec {
            min: CondValue {
                ty: 1,
                value: 0.0,
                formula: None,
            },
            max: CondValue {
                ty: 2,
                value: 0.0,
                formula: None,
            },
            show_value: true,
            fill_type: 1,
            direction: -5002,
            axis_position: 2,
            bar: BarColor::new(0x638EC6),
            axis: BarColor::new(0),
            border_type: 0,
            border: BarColor::new(0),
            neg_color_type: 1,
            neg: BarColor::new(0x638EC6),
            neg_border_type: 1,
            neg_border: BarColor::new(0),
            percent_min: 0,
            percent_max: 100,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct IconCrit {
    pub ty: i32,
    pub value: f64,

    pub op: i32,

    pub icon: i32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct IconSetSpec {
    pub id: i32,
    pub reverse: bool,
    pub icon_only: bool,
    pub percentile: bool,

    pub custom: bool,
    pub crits: Vec<IconCrit>,

    pub formulas: Vec<Option<String>>,
}

pub const SET_ICONS: [&[i32]; 20] = [
    &[3, 2, 1],
    &[6, 5, 4],
    &[9, 8, 7],
    &[12, 11, 10],
    &[16, 15, 14],
    &[18, 17, 10],
    &[21, 20, 19],
    &[24, 23, 22],
    &[3, 26, 25, 1],
    &[6, 28, 27, 4],
    &[32, 31, 30, 29],
    &[38, 39, 40, 41],
    &[13, 12, 11, 10],
    &[3, 26, 2, 25, 1],
    &[6, 28, 5, 27, 4],
    &[37, 38, 39, 40, 41],
    &[36, 35, 34, 33, 32],
    &[44, 43, 42],
    &[47, 46, 45],
    &[52, 51, 50, 49, 48],
];
impl IconSetSpec {
    pub fn new(id: i32, reverse: bool) -> Option<IconSetSpec> {
        let icons = usize::try_from(id - 1)
            .ok()
            .and_then(|i| SET_ICONS.get(i))?;
        let n = icons.len();
        let crits = (0..n)
            .map(|k| IconCrit {
                ty: 3,
                value: Self::default_value(n, k),
                op: 7,
                icon: if reverse { icons[n - 1 - k] } else { icons[k] },
            })
            .collect();
        Some(IconSetSpec {
            id,
            reverse,
            icon_only: false,
            percentile: false,
            custom: false,
            crits,
            formulas: vec![None; n],
        })
    }

    pub fn default_value(n: usize, k: usize) -> f64 {
        if n == 3 {
            [0.0, 33.0, 67.0][k.min(2)]
        } else {
            (100.0 / n as f64 * k as f64).round()
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum CfKind {
    CellValue(i32),

    Expression,

    Top10 {
        bottom: bool,
        percent: bool,
        rank: u32,
    },

    Unique {
        duplicate: bool,
    },

    Text {
        op: i32,
        text: String,
    },
    Blanks,
    NoBlanks,
    Errors,
    NoErrors,

    DataBar(Box<DataBarSpec>),

    IconSet(IconSetSpec),

    TimePeriod(i32),

    ColorScale(Vec<ScaleCrit>),
    AboveAverage {
        below: bool,
        equal: bool,

        std: bool,
        num_std: u32,
    },
}
impl CfKind {
    pub fn type_code(&self) -> i32 {
        match self {
            CfKind::CellValue(_) => 1,
            CfKind::Expression => 2,
            CfKind::ColorScale(_) => 3,
            CfKind::DataBar(_) => 4,
            CfKind::IconSet(_) => 6,
            CfKind::Top10 { .. } => 5,
            CfKind::Unique { .. } => 8,
            CfKind::Text { .. } => 9,
            CfKind::Blanks => 10,
            CfKind::TimePeriod(_) => 11,
            CfKind::AboveAverage { .. } => 12,
            CfKind::NoBlanks => 13,
            CfKind::Errors => 16,
            CfKind::NoErrors => 17,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct CfRule {
    pub id: u32,
    pub kind: CfKind,
    pub stop: bool,

    pub prio: i32,

    pub f1: Option<String>,
    pub f2: Option<String>,
    pub dxf: Dxf,
}

pub fn load_order(rules: &mut [Placed]) {
    for i in (0..rules.len()).rev() {
        if !optimizable(&rules[i].rule.kind) {
            continue;
        }
        let mut rest = join_areas(rules[i].areas.clone());
        rest.sort_by_key(|r| (r.r0, r.r1, r.c0, r.c1));
        let mut out = Vec::with_capacity(rest.len());
        for j in (0..i).rev() {
            if !load_conflict(&rules[i].rule, &rules[j].rule) {
                continue;
            }
            let g = &rules[j].areas;
            let (hit, keep): (Vec<Rect>, Vec<Rect>) = rest
                .into_iter()
                .partition(|r| g.iter().any(|x| x.intersects(r)));
            out.extend(hit);
            rest = keep;
        }
        out.extend(rest);
        rules[i].areas = out;
    }
}

pub fn optimizable(k: &CfKind) -> bool {
    matches!(
        k,
        CfKind::CellValue(_)
            | CfKind::Expression
            | CfKind::Text { .. }
            | CfKind::Blanks
            | CfKind::NoBlanks
            | CfKind::Errors
            | CfKind::NoErrors
            | CfKind::TimePeriod(_)
    )
}

pub fn load_conflict(f: &CfRule, g: &CfRule) -> bool {
    if f.kind == g.kind && f.f1 == g.f1 && f.f2 == g.f2 && f.stop == g.stop && f.dxf == g.dxf {
        return false;
    }
    if f.stop || g.stop {
        return true;
    }
    let formats = match (&f.kind, &g.kind) {
        (CfKind::CellValue(a), CfKind::CellValue(b)) => values_meet(
            *a,
            f.f1.as_deref(),
            f.f2.as_deref(),
            *b,
            g.f1.as_deref(),
            g.f2.as_deref(),
        ),
        _ => true,
    };
    if formats && masks_meet(&f.dxf.mask, &g.dxf.mask) && f.dxf != g.dxf {
        return true;
    }
    let m = &f.dxf.mask;
    matches!(g.kind, CfKind::ColorScale(_)) && (m.fill_color || m.pattern || m.pattern_color)
}
pub fn masks_meet(a: &DxfMask, b: &DxfMask) -> bool {
    (a.number_format && b.number_format)
        || (a.bold && b.bold)
        || (a.italic && b.italic)
        || (a.underline && b.underline)
        || (a.strike && b.strike)
        || (a.font_color && b.font_color)
        || (a.pattern && b.pattern)
        || (a.fill_color && b.fill_color)
        || (a.pattern_color && b.pattern_color)
        || (a.left && b.left)
        || (a.right && b.right)
        || (a.top && b.top)
        || (a.bottom && b.bottom)
}

pub fn values_meet(
    a: i32,
    a1: Option<&str>,
    a2: Option<&str>,
    b: i32,
    b1: Option<&str>,
    b2: Option<&str>,
) -> bool {
    let (Some(x), Some(y)) = (value_set(a, a1, a2), value_set(b, b1, b2)) else {
        return true;
    };
    x.iter().any(|p| y.iter().any(|q| p.meets(q)))
}

#[derive(Clone, Copy)]
pub struct Run {
    pub lo: f64,
    pub lo_in: bool,
    pub hi: f64,
    pub hi_in: bool,
}
impl Run {
    pub fn meets(&self, o: &Run) -> bool {
        let (lo, lo_in) = if self.lo > o.lo || (self.lo == o.lo && !self.lo_in) {
            (self.lo, self.lo_in)
        } else {
            (o.lo, o.lo_in)
        };
        let (hi, hi_in) = if self.hi < o.hi || (self.hi == o.hi && !self.hi_in) {
            (self.hi, self.hi_in)
        } else {
            (o.hi, o.hi_in)
        };
        lo < hi || (lo == hi && lo_in && hi_in)
    }
}
pub fn value_set(op: i32, f1: Option<&str>, f2: Option<&str>) -> Option<Vec<Run>> {
    let num = |f: Option<&str>| f?.trim_start_matches('=').trim().parse::<f64>().ok();
    let a = num(f1)?;
    let inf = f64::INFINITY;
    let run = |lo, lo_in, hi, hi_in| Run {
        lo,
        lo_in,
        hi,
        hi_in,
    };
    Some(match op {
        1 | 2 => {
            let b = num(f2)?;
            let (lo, hi) = (a.min(b), a.max(b));
            if op == 1 {
                vec![run(lo, true, hi, true)]
            } else {
                vec![run(-inf, false, lo, false), run(hi, false, inf, false)]
            }
        }
        3 => vec![run(a, true, a, true)],
        4 => vec![run(-inf, false, a, false), run(a, false, inf, false)],
        5 => vec![run(a, false, inf, false)],
        6 => vec![run(-inf, false, a, false)],
        7 => vec![run(a, true, inf, false)],
        8 => vec![run(-inf, false, a, true)],
        _ => return None,
    })
}

pub fn join_areas(mut v: Vec<Rect>) -> Vec<Rect> {
    loop {
        let mut joined = false;
        for vertical in [true, false] {
            'pass: loop {
                for i in 0..v.len() {
                    for j in 0..v.len() {
                        let (a, b) = (v[i], v[j]);
                        let ok = i != j
                            && if vertical {
                                a.c0 == b.c0 && a.c1 == b.c1 && b.r0 <= a.r1 + 1 && a.r0 <= b.r0
                            } else {
                                a.r0 == b.r0 && a.r1 == b.r1 && b.c0 <= a.c1 + 1 && a.c0 <= b.c0
                            };
                        if ok {
                            v[i] = Rect {
                                r0: a.r0,
                                c0: a.c0,
                                r1: a.r1.max(b.r1),
                                c1: a.c1.max(b.c1),
                            };
                            v.remove(j);
                            joined = true;
                            continue 'pass;
                        }
                    }
                }
                break;
            }
        }
        if !joined {
            return v;
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Dv {
    pub applies: Vec<Rect>,

    pub kind: i32,
    pub alert: i32,
    pub op: i32,

    pub f1: Option<String>,
    pub f2: Option<String>,
    pub ignore_blank: bool,
    pub dropdown: bool,
    pub show_input: bool,
    pub show_error: bool,
    pub input_title: String,
    pub input_message: String,
    pub error_title: String,
    pub error_message: String,
}
impl Dv {
    pub fn anchor(&self) -> (u32, u32) {
        crate::cfv_edit::bbox_tl(&self.applies)
    }
}

#[derive(Clone, Debug, Default)]
pub struct SheetCfv {
    pub next_id: u32,
    pub rules: Vec<CfRule>,
    pub blocks: Vec<CfBlock>,

    pub tree: DfRtree<u32>,
    pub next_uid: u32,
    pub dvs: Vec<Dv>,

    pub retired: Vec<CfRule>,

    pub loaded: Option<Vec<Placed>>,
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct CfOutcome {
    pub style: Option<Style>,
}
pub fn a1_union(applies: &[Rect]) -> String {
    let parts: Vec<String> = applies
        .iter()
        .map(|r| {
            format!(
                "${}${}:${}${}",
                xlcalc_core::address::col_to_letters(r.c0),
                r.r0 + 1,
                xlcalc_core::address::col_to_letters(r.c1),
                r.r1 + 1
            )
        })
        .collect();
    if parts.len() == 1 {
        parts[0].clone()
    } else {
        format!("({})", parts.join(","))
    }
}
pub fn quote(s: &str) -> String {
    format!("\"{}\"", s.replace('"', "\"\""))
}
impl crate::doc::DocData {
    pub fn cfv_sheet(&self, sheet: SheetId) -> Option<&SheetCfv> {
        self.cfv.get(&sheet)
    }

    pub fn cfv_sheet_mut(&mut self, sheet: SheetId) -> &mut SheetCfv {
        self.cfv.entry(sheet).or_default()
    }
}
impl crate::workbook::Model {
    pub fn cfv_to_relative(
        &self,
        text: &str,
        anchor: CellAddr,
        env: crate::workbook::CompileEnv<'_>,
        hd: Option<&xlcalc_formula::formula_print::HostDisplay>,
    ) -> Result<String, String> {
        let (f, norm) = self
            .compile_normalized(text.trim_start_matches('='), anchor, env)
            .map_err(|e| e.to_string())?;
        Ok(format!("={}", norm.into_string(self, hd, &f.root, anchor)))
    }

    pub fn cfv_from_relative(&self, text: &str, _anchor: CellAddr) -> Option<String> {
        Some(text.to_string())
    }
}
impl crate::workbook::Model {
    pub fn cf_condition_text(&self, sheet: SheetId, rule: &CfRule) -> String {
        let areas = self
            .doc
            .cfv
            .get(&sheet)
            .map_or(&[][..], |s| s.areas(rule.id));
        self.cf_condition(sheet, rule, areas)
    }
}
impl crate::workbook::Model {
    pub fn cf_condition(&self, sheet: SheetId, rule: &CfRule, areas: &[Rect]) -> String {
        let (r0, c0) = bbox_tl(areas);
        let cell = CellAddr::new(sheet, r0, c0).a1();
        self.cf_condition_raw(rule, areas).replace("@@", &cell)
    }

    pub fn cf_condition_raw(&self, rule: &CfRule, areas: &[Rect]) -> String {
        let rng = a1_union(areas);
        let f1 = rule.f1.clone().unwrap_or_default();
        let f2 = rule.f2.clone().unwrap_or_default();
        let strip = |s: &str| s.trim_start_matches('=').to_string();
        match &rule.kind {
            CfKind::CellValue(op) => {
                let a = strip(&f1);
                let b = strip(&f2);
                match op {
                    1 => format!("=AND(@@>=({a}),@@<=({b}))"),
                    2 => format!("=NOT(AND(@@>=({a}),@@<=({b})))"),
                    3 => format!("=@@=({a})"),
                    4 => format!("=@@<>({a})"),
                    5 => format!("=@@>({a})"),
                    6 => format!("=@@<({a})"),
                    7 => format!("=@@>=({a})"),
                    _ => format!("=@@<=({a})"),
                }
            }
            CfKind::Expression => f1,
            CfKind::ColorScale(_) => "=FALSE".into(),
            CfKind::Top10 {
                bottom,
                percent,
                rank,
            } => {
                let n = if *percent {
                    format!("MAX(1,INT(COUNT({rng})*{rank}/100))")
                } else {
                    format!("MIN({rank},COUNT({rng}))")
                };
                let (f, c) = if *bottom { (15, "<=") } else { (14, ">=") };

                format!("=AND(ISNUMBER(@@),@@{c}AGGREGATE({f},6,{rng},{n}))")
            }
            CfKind::Unique { duplicate } => {
                let count = areas
                    .iter()
                    .map(|r| format!("COUNTIF({},@@)", a1_union(std::slice::from_ref(r))))
                    .collect::<Vec<_>>()
                    .join("+");
                let op = if *duplicate { ">1" } else { "=1" };
                format!("=AND(NOT(ISBLANK(@@)),({count}){op})")
            }

            CfKind::Text { text, .. } if text.is_empty() => "=FALSE".into(),
            CfKind::Text { op, text } => {
                let t = quote(text);
                match op {
                    0 => format!("=NOT(ISERROR(SEARCH({t},@@)))"),
                    1 => format!("=ISERROR(SEARCH({t},@@))"),
                    2 => format!("=LEFT(@@,LEN({t}))={t}"),
                    _ => format!("=RIGHT(@@,LEN({t}))={t}"),
                }
            }
            CfKind::DataBar(_) | CfKind::IconSet(_) => "=FALSE".into(),
            CfKind::Blanks => "=LEN(TRIM(@@))=0".into(),
            CfKind::NoBlanks => "=LEN(TRIM(@@))>0".into(),
            CfKind::Errors => "=ISERROR(@@)".into(),
            CfKind::NoErrors => "=NOT(ISERROR(@@))".into(),
            CfKind::TimePeriod(p) => {
                let d = "INT(@@)";
                let wk = |shift: i32| {
                    format!(
                        "AND(ISNUMBER(@@),{d}-TODAY()+WEEKDAY(TODAY())-({shift})>=1,{d}-TODAY()+WEEKDAY(TODAY())-({shift})<=7)"
                    )
                };
                let mo = |m: i32| {
                    format!(
                        "AND(ISNUMBER(@@),YEAR({d})*12+MONTH({d})=YEAR(TODAY())*12+MONTH(TODAY())+({m}))"
                    )
                };
                match p {
                    0 => "=FLOOR(@@,1)=TODAY()".to_string(),
                    1 => format!("=AND(ISNUMBER(@@),{d}=TODAY()-1)"),
                    2 => format!("=AND(ISNUMBER(@@),{d}<=TODAY(),{d}>TODAY()-7)"),
                    3 => format!("={}", wk(0)),
                    4 => format!("={}", wk(-7)),
                    5 => format!("={}", mo(-1)),
                    6 => format!("=AND(ISNUMBER(@@),{d}=TODAY()+1)"),
                    7 => format!("={}", wk(7)),
                    8 => format!("={}", mo(1)),
                    _ => format!("={}", mo(0)),
                }
            }
            CfKind::AboveAverage {
                below,
                equal,
                std,
                num_std,
            } => {
                let c = match (below, equal) {
                    (false, false) => ">",
                    (false, true) => ">=",
                    (true, false) => "<",
                    (true, true) => "<=",
                };
                let sign = if *below { "-" } else { "+" };
                let sd = if *std {
                    format!("{sign}{num_std}*STDEV({rng})")
                } else {
                    String::new()
                };
                format!("=AND(ISNUMBER(@@),@@{c}AGGREGATE(1,6,{rng}){sd})")
            }
        }
    }
}
impl crate::workbook::Model {
    pub fn dv_at(&self, addr: CellAddr) -> Option<&Dv> {
        self.doc
            .cfv
            .get(&addr.sheet)?
            .dvs
            .iter()
            .find(|d| d.applies.iter().any(|r| r.contains(addr.row, addr.col)))
    }
}
impl crate::workbook::Model {
    pub fn display_text_of(&self, v: &Value) -> String {
        match v {
            Value::Number(n) => xlcalc_core::number::format_general(*n),
            Value::Bool(b) => if *b { "TRUE" } else { "FALSE" }.into(),
            Value::Text(t) => t.to_string(),
            _ => String::new(),
        }
    }
}
impl SheetCfv {
    pub fn set_priority(&mut self, pos: usize, p: i32) {
        for (i, r) in self.rules.iter_mut().enumerate() {
            if i != pos && r.prio >= p {
                r.prio += 1;
            }
        }
        self.rules[pos].prio = p;
        self.rules.sort_by_key(|r| r.prio);
    }

    pub fn index_of(&self, id: u32) -> Option<usize> {
        self.rules.iter().position(|r| r.id == id)
    }

    pub fn add_rule(&mut self, rule: CfRule, areas: Vec<Rect>) -> u32 {
        self.add_rule_skipping(rule, 1, areas)
    }

    pub fn add_rule_skipping(&mut self, rule: CfRule, step: i32, areas: Vec<Rect>) -> u32 {
        let prio = self.rules.iter().map(|r| r.prio).max().unwrap_or(0) + step;
        self.add_rule_at(rule, prio, areas)
    }
}
pub fn dv_anchor(dv: &Dv, at: CellAddr) -> CellAddr {
    let (r, c) = dv.anchor();
    CellAddr::new(at.sheet, r, c)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rule(kind: CfKind, prio: i32, areas: &[(u32, u32, u32, u32)], stop: bool) -> Placed {
        Placed {
            block: 0,
            rule: CfRule {
                id: 0,
                kind,
                stop,
                prio,
                f1: Some(format!("={prio}")),
                f2: None,
                dxf: Dxf::default(),
            },
            areas: areas
                .iter()
                .map(|&(a, b, c, d)| Rect::new(a, b, c, d))
                .collect(),
            seq: 0,
        }
    }

    fn areas(v: &[Rect]) -> Vec<(u32, u32, u32, u32)> {
        v.iter().map(|r| (r.r0, r.c0, r.r1, r.c1)).collect()
    }

    #[test]
    fn load_order_moves_areas_under_a_conflicting_rule_first() {
        let top = CfKind::Top10 {
            bottom: false,
            percent: false,
            rank: 10,
        };
        let mut v = vec![
            rule(top, 1, &[(6, 0, 7, 0), (6, 3, 9, 3)], false),
            rule(CfKind::NoBlanks, 2, &[(0, 0, 1, 1), (6, 3, 9, 4)], true),
            rule(CfKind::Blanks, 4, &[(6, 0, 7, 0), (6, 3, 9, 3)], true),
            rule(
                CfKind::CellValue(7),
                5,
                &[(6, 0, 11, 0), (7, 3, 9, 3)],
                true,
            ),
        ];
        load_order(&mut v);
        assert_eq!(areas(&v[0].areas), [(6, 0, 7, 0), (6, 3, 9, 3)]);
        assert_eq!(areas(&v[1].areas), [(6, 3, 9, 4), (0, 0, 1, 1)]);
        assert_eq!(areas(&v[2].areas), [(6, 3, 9, 3), (6, 0, 7, 0)]);
        assert_eq!(areas(&v[3].areas), [(6, 0, 11, 0), (7, 3, 9, 3)]);
    }

    #[test]
    fn load_order_joins_and_sorts_formula_rules_only() {
        let mut v = vec![
            rule(
                CfKind::Expression,
                1,
                &[(0, 1, 0, 1), (0, 0, 0, 0), (1, 0, 1, 0)],
                false,
            ),
            rule(
                CfKind::Top10 {
                    bottom: false,
                    percent: false,
                    rank: 10,
                },
                2,
                &[(0, 2, 0, 2), (0, 0, 0, 0)],
                false,
            ),
        ];
        load_order(&mut v);
        assert_eq!(areas(&v[0].areas), [(0, 1, 0, 1), (0, 0, 1, 0)]);
        assert_eq!(areas(&v[1].areas), [(0, 2, 0, 2), (0, 0, 0, 0)]);
    }

    #[test]
    fn constant_cell_value_conditions_that_cannot_meet_do_not_conflict() {
        assert!(!values_meet(3, Some("=1"), None, 3, Some("=2"), None));
        assert!(values_meet(3, Some("=1"), None, 3, Some("=1"), None));
        assert!(values_meet(5, Some("=3"), None, 1, Some("=1"), Some("=5")));
        assert!(!values_meet(6, Some("=1"), None, 5, Some("=5"), None));
        assert!(values_meet(3, Some("=R1C1"), None, 3, Some("=2"), None));
    }
}
