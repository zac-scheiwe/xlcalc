use crate::fillbase::{dim, powi87, round15, FillType};
use xlcalc_core::datetime::{serial_from_ymd, weekday_from_serial, ymd_from_serial, DateSystem};
use xlcalc_core::x87;
use xlcalc_core::Value;
use xlcalc_numfmt::fillfmt::{join, Fm};

pub const HALF_SEC: f64 = 0.5 / 86400.0;

pub const MAX_TEXT: usize = 0x7fff;

pub const DAYS_SHORT: [&str; 7] = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"];
pub const DAYS_LONG: [&str; 7] = [
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "Sunday",
];
pub const MONTHS_LONG: [&str; 12] = [
    "January",
    "February",
    "March",
    "April",
    "May",
    "June",
    "July",
    "August",
    "September",
    "October",
    "November",
    "December",
];
pub const MONTHS_SHORT_NZ: [&str; 12] = [
    "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sept", "Oct", "Nov", "Dec",
];
pub const MONTHS_SHORT_EN: [&str; 12] = [
    "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec",
];

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Class {
    Days,
    Months,
}

pub static LISTS: [(Class, &[&str]); 5] = [
    (Class::Days, &DAYS_SHORT),
    (Class::Days, &DAYS_LONG),
    (Class::Months, &MONTHS_LONG),
    (Class::Months, &MONTHS_SHORT_NZ),
    (Class::Months, &MONTHS_SHORT_EN),
];

pub const QUARTER_WORDS: [&str; 3] = ["Q", "Qtr", "Quarter"];

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Case {
    Stored,
    Lower,
    Upper,
    Proper,
}

impl Case {
    pub fn of(word: &str) -> Case {
        let mut chars = word.chars().skip_while(|c| !c.is_alphabetic());
        let Some(first) = chars.next() else {
            return Case::Stored;
        };
        if !first.is_uppercase() {
            Case::Lower
        } else if chars.next().is_some_and(char::is_lowercase) {
            Case::Proper
        } else {
            Case::Upper
        }
    }

    pub fn apply(self, name: &str) -> String {
        match self {
            Case::Stored => name.to_string(),
            Case::Lower => name.to_lowercase(),
            Case::Upper => name.to_uppercase(),
            Case::Proper => {
                let mut chars = name.chars();
                chars.next().map_or(String::new(), |c| {
                    c.to_uppercase().collect::<String>() + &chars.as_str().to_lowercase()
                })
            }
        }
    }
}

#[derive(Clone, Debug)]
pub struct ListItem {
    pub cands: Vec<(usize, usize)>,

    pub at: usize,
    pub lead: usize,
    pub case: Case,
}

#[derive(Clone, Debug)]
pub struct TextItem {
    pub num: u32,

    pub ordinal: Option<u8>,

    pub text: String,

    pub lead: usize,

    pub width: usize,

    pub quarter: u8,
}

#[derive(Clone, Debug)]
pub struct DateItem {
    pub day: i32,
    pub month: i32,
    pub year: i32,

    pub time: Option<i32>,

    pub month_year: bool,
    pub fm: Fm,
}

#[derive(Clone, Debug)]
pub enum Item {
    Text(TextItem),
    List(ListItem),
    Date(DateItem),

    Time(f64, Fm),

    Num(f64, Fm),
}

#[derive(Clone, Debug)]
pub enum Cell {
    Blank,

    Stop,
    Item(Item),
}

pub fn parse_number(v: f64, fm: Fm, month_year: bool, sys: DateSystem) -> Item {
    if fm.has_date {
        if v >= 0.0 && v < sys.max_serial() + 1.0 {
            let (y, m, d) = ymd_from_serial(sys, v.trunc() as i64);
            let time = fm
                .has_time
                .then(|| ((v - v.trunc()).abs() / HALF_SEC * 100.0) as i32);
            return Item::Date(DateItem {
                day: d as i32,
                month: m as i32,
                year: y as i32,
                time,
                month_year,
                fm,
            });
        }
    } else if fm.has_time && v >= 0.0 {
        return Item::Time(v, fm);
    }
    Item::Num(v, fm)
}

pub fn strip_stuff(s: &str) -> &str {
    let t = s.trim_end_matches(' ');
    t.strip_suffix(['-', '.'])
        .unwrap_or(t)
        .trim_start_matches(' ')
}

pub fn same_text(a: &str, b: &str) -> bool {
    a.to_lowercase() == b.to_lowercase()
}

pub fn is_quarter_word(s: &str) -> bool {
    let s = strip_stuff(s);
    QUARTER_WORDS.iter().any(|w| same_text(s, w))
}

pub fn ordinal_suffix(n: u32) -> &'static str {
    match (n % 100, n % 10) {
        (11..=13, _) => "th",
        (_, 1) => "st",
        (_, 2) => "nd",
        (_, 3) => "rd",
        _ => "th",
    }
}

pub fn match_list(word: &str) -> Vec<(usize, usize)> {
    let word = word.strip_suffix('.').unwrap_or(word);
    LISTS
        .iter()
        .enumerate()
        .filter_map(|(li, (_, names))| {
            let pos = names.iter().position(|n| n.eq_ignore_ascii_case(word))?;
            Some((li, pos))
        })
        .collect()
}

pub fn parse_text(raw: &str) -> Cell {
    let trimmed = raw.trim_end_matches(' ');
    let core = trimmed.trim_start_matches(' ');
    let lead = trimmed.len() - core.len();
    if core.is_empty() {
        return Cell::Blank;
    }
    let cands = match_list(core);
    if let Some(&(li, pos)) = cands.first() {
        let case = if LISTS[li].1[pos] == core {
            Case::Stored
        } else {
            Case::of(core)
        };
        return Cell::Item(Item::List(ListItem {
            cands,
            at: 0,
            lead,
            case,
        }));
    }
    let bytes = core.as_bytes();
    let len = bytes.len();

    let mut leading: Option<TextItem> = None;

    let mut quarter_digit: Option<u32> = None;
    let limit = len.min(6);
    let run = bytes[..limit]
        .iter()
        .take_while(|b| b.is_ascii_digit())
        .count();
    if run > 0 && run < limit {
        if let Ok(n) = core[..run].parse::<u16>() {
            let n = u32::from(n);
            if run == 1 && (1..=4).contains(&n) {
                quarter_digit = Some(n);
            }
            let end = core[run..].find(' ').map_or(len, |p| run + p);
            let word = &core[run..end];

            let mask = u8::from(word.eq_ignore_ascii_case(ordinal_suffix(n)));
            if mask != 0 || word.is_empty() {
                let item = TextItem {
                    num: n,
                    ordinal: Some(mask),
                    text: format!("{}{}", &core[end..], &raw[trimmed.len()..]),
                    lead,
                    width: 0,
                    quarter: 0,
                };
                if !(1..=4).contains(&n) {
                    return Cell::Item(Item::Text(item));
                }
                leading = Some(item);
            }
        }
    }

    let cnt = bytes
        .iter()
        .rev()
        .take(16)
        .take_while(|b| b.is_ascii_digit())
        .count();
    let trailing = (cnt > 0 && cnt < 16)
        .then(|| core[len - cnt..].parse::<u32>().ok())
        .flatten();
    let year_like = |n: u32| cnt == 2 || (cnt == 4 && (1900..2100).contains(&n));

    if let Some(item) = leading {
        let candidate = match trailing {
            _ if cnt == 0 => Some(TextItem {
                quarter: 1,
                ..item.clone()
            }),
            Some(year) if year_like(year) && item.text.len() >= cnt => item
                .text
                .get(..item.text.len() - cnt)
                .map(|middle| TextItem {
                    num: year.wrapping_mul(4).wrapping_add(item.num - 1) & 0xffff,
                    text: middle.to_string(),
                    width: cnt,
                    quarter: 4,
                    ..item.clone()
                }),
            _ => None,
        };
        let item = candidate
            .filter(|c| is_quarter_word(&c.text))
            .unwrap_or(item);
        return Cell::Item(Item::Text(item));
    }

    let Some(num) = trailing else {
        return Cell::Stop;
    };
    let digits = &core[len - cnt..];
    let first = u32::from(digits.as_bytes()[0] - b'0');
    let plain = TextItem {
        num,
        ordinal: None,
        text: trimmed[..trimmed.len() - cnt].to_string(),
        lead: 0,
        width: if first == 0 { cnt } else { 0 },
        quarter: 0,
    };
    let candidate = match quarter_digit {
        Some(q) if year_like(num) => plain.text.get(lead + 1..).map(|middle| TextItem {
            num: num.wrapping_mul(4).wrapping_add(q - 1),
            text: middle.to_string(),
            width: cnt,
            quarter: 2,
            ..plain.clone()
        }),

        None if cnt == 1 && (1..=4).contains(&first) => Some(TextItem {
            quarter: 1,
            ..plain.clone()
        }),

        None if cnt == 3 && (1..=4).contains(&first) => Some(TextItem {
            num: (num % 100) * 4 + (first - 1),
            width: 2,
            quarter: 3,
            ..plain.clone()
        }),
        _ => None,
    };
    let item = candidate
        .filter(|c| is_quarter_word(&c.text))
        .unwrap_or(plain);
    Cell::Item(Item::Text(item))
}

pub fn make_day(sys: DateSystem, year: i32, month: i32, day: i32) -> Option<i64> {
    let months = i64::from(year) * 12 + i64::from(month) - 1;
    let (y, m) = (months.div_euclid(12), months.rem_euclid(12) + 1);
    if sys == DateSystem::D1900Gregorian {
        if !(-9999..10_000).contains(&y) || day == 0 || (y == 1900 && m == 2 && day == 29) {
            return None;
        }
    } else if !(1900..10_000).contains(&y) {
        return None;
    }
    let s = serial_from_ymd(sys, y, m, 1) + i64::from(day) - 1;
    (s >= 0 && s as f64 <= sys.max_serial()).then_some(s)
}

pub fn last_day_of_month(sys: DateSystem, day: i32, month: i32, year: i32) -> bool {
    (28..=31).contains(&day)
        && (1..=12).contains(&month)
        && day == dim(sys, i64::from(year), month as u32) as i32
}

pub fn dates_to_delta(sys: DateSystem, from: (i32, i32, i32), to: (i32, i32, i32)) -> Option<i16> {
    let a = make_day(sys, from.0, from.1, from.2)?;
    let b = make_day(sys, to.0, to.1, to.2)?;
    Some((b - a) as i16)
}

impl DateItem {
    pub fn ymd(&self) -> (i32, i32, i32) {
        (self.year, self.month, self.day)
    }

    pub fn months_as_days(&self, sys: DateSystem, months: i16) -> Option<i16> {
        let to = (self.year, self.month + i32::from(months), self.day);
        dates_to_delta(sys, self.ymd(), to)
    }
}

pub fn delta_weekday(wd: i32, n: i32, forward: bool) -> i32 {
    let wd = wd % 7;
    let r = n % 5 + wd;
    let (m, adjust) = if forward {
        if wd > 1 {
            (n, if r > 6 { 2 } else { 0 })
        } else {
            (if n == 0 { 0 } else { n - 1 }, 2 - wd)
        }
    } else if wd > 1 {
        (n, if r < 2 { -2 } else { 0 })
    } else {
        (if n == 0 { 0 } else { n + 1 }, -wd - 1)
    };
    (m / 5) * 7 + m % 5 + adjust
}

pub fn time_of_day(units: i32) -> f64 {
    x87::div(x87::mul(f64::from(units), HALF_SEC), 100.0)
}

#[derive(Clone, Copy, Debug)]
pub struct DateDelta {
    pub n: i16,

    pub flags: u8,

    pub time: Option<i32>,
}

#[derive(Clone, Copy, Debug)]
pub enum Delta {
    Step(i32),
    Date(DateDelta),
    Num(f64),
}

#[derive(Clone, Debug)]
pub struct Series {
    pub start: i64,

    pub count: i64,
    pub spacing: i64,
    pub delta: Delta,
    pub broken: bool,
}

#[derive(Clone, Debug)]
pub struct Record {
    pub item: Item,

    pub cell: usize,
    pub series: Option<Series>,
}

pub fn fraction(x: f64) -> f64 {
    x - x.trunc()
}

pub fn join_item(first: &mut Item, new: &Item, sys: DateSystem) -> Option<Delta> {
    match (first, new) {
        (Item::List(a), Item::List(b)) => {
            let (at, pos) = (a.at..a.cands.len()).find_map(|at| {
                let list = a.cands[at].0;
                b.cands.iter().find(|c| c.0 == list).map(|c| (at, c.1))
            })?;
            a.at = at;
            let (list, from) = a.cands[at];
            let len = LISTS[list].1.len() as i32;
            Some(Delta::Step((pos as i32 - from as i32).rem_euclid(len)))
        }
        (Item::Text(a), Item::Text(b)) if a.ordinal.is_some() == b.ordinal.is_some() => {
            if let (Some(x), Some(y)) = (a.ordinal, b.ordinal) {
                if x != y && x & y == 0 {
                    return None;
                }
                a.ordinal = Some(x & y);
            }
            if !same_text(strip_stuff(&a.text), strip_stuff(&b.text)) {
                return None;
            }
            if a.quarter != b.quarter {
                if a.quarter > 1 || b.quarter > 1 {
                    return None;
                }
                a.quarter = 0;
            }
            a.width = a.width.max(b.width);
            Some(Delta::Step(if a.ordinal.is_some() {
                i32::from((b.num as u16 as i16).wrapping_sub(a.num as u16 as i16))
            } else {
                b.num.wrapping_sub(a.num) as i32
            }))
        }
        (Item::Date(a), Item::Date(b)) => {
            if !join(&mut a.fm, &b.fm) {
                return None;
            }
            let mut flags = 0;
            if (a.month, a.year) != (b.month, b.year) {
                flags = u8::from(a.day == b.day);
                if last_day_of_month(sys, a.day, a.month, a.year)
                    && last_day_of_month(sys, b.day, b.month, b.year)
                {
                    flags |= 2;
                }
            }
            let n = if flags == 0 {
                dates_to_delta(sys, a.ymd(), b.ymd())?
            } else {
                ((b.year - a.year) * 12 - a.month + b.month) as i16
            };
            let time = match (a.time, b.time) {
                (Some(x), Some(y)) => Some(y - x),
                (None, y) => {
                    a.time = y;
                    None
                }
                (Some(_), None) => None,
            };
            Some(Delta::Date(DateDelta { n, flags, time }))
        }
        (Item::Time(a, fa), Item::Time(b, fb)) => {
            join(fa, fb).then(|| Delta::Num(fraction(x87::sub(*b, *a))))
        }
        (Item::Num(a, fa), Item::Num(b, fb)) => join(fa, fb).then(|| Delta::Num(x87::sub(*b, *a))),
        _ => None,
    }
}

pub fn fold_number(t: &TextItem, n: i32, step_negative: bool) -> i32 {
    let started_negative = if t.ordinal.is_some() {
        (t.num as u16 as i16) < 0
    } else {
        (t.num as i32) < 0
    };
    if t.quarter == 1 {
        n.wrapping_sub(1).rem_euclid(4) + 1
    } else if t.quarter == 0 || t.width != 2 {
        if n < 0 && step_negative && !started_negative {
            n.wrapping_neg()
        } else {
            n
        }
    } else if n as u16 > 399 {
        let r = n % 400;
        if r < 0 {
            r + 400
        } else {
            r
        }
    } else {
        n
    }
}

pub fn predicts(
    first: &Item,
    series: &mut Series,
    old_count: i64,
    new: &Item,
    step: Delta,
    sys: DateSystem,
) -> bool {
    let k = series.count - 1;
    match (first, new, &mut series.delta, step) {
        (Item::Text(a), Item::Text(b), Delta::Step(d), _) => {
            let d = *d;
            if a.ordinal.is_some() {
                let off = i32::from((k as i16).wrapping_mul(d as i16));
                let n = i32::from(a.num as u16 as i16) + off;
                fold_number(a, n, d < 0) as i16 == b.num as u16 as i16
            } else {
                let n = (a.num as i32).wrapping_add((k as i32).wrapping_mul(d));
                fold_number(a, n, d < 0) == b.num as i32
            }
        }
        (Item::List(a), _, Delta::Step(d), Delta::Step(got)) => {
            let len = LISTS[a.cands[a.at].0].1.len() as i32;
            i32::from((k as i16).wrapping_mul(*d as i16)).rem_euclid(len) == got
        }
        (Item::Date(a), _, Delta::Date(have), Delta::Date(mut got)) => {
            let mut ok = true;
            if got.flags != have.flags {
                if got.flags != 0 && have.flags != 0 {
                    let common = got.flags & have.flags;
                    if common == 0 {
                        return false;
                    }
                    let f = if common & 2 != 0 { 2 } else { 1 };
                    got.flags = f;
                    have.flags = f;
                } else if got.flags != 0 {
                    match a.months_as_days(sys, got.n) {
                        Some(days) => got = DateDelta { n: days, ..got },
                        None => ok = false,
                    }
                    got.flags = 0;
                } else {
                    if old_count >= 3 {
                        return false;
                    }
                    match a.months_as_days(sys, have.n) {
                        Some(days) => {
                            have.n = days;
                            have.flags = 0;
                        }
                        None => ok = false,
                    }
                }
            }
            let want = (k as i16).wrapping_mul(have.n);
            if let Some(series_time) = have.time {
                match got.time {
                    Some(t) if have.flags == 0 => {
                        let total = x87::mul(time_of_day(series_time), k as f64);
                        let off = x87::sub(time_of_day(t), fraction(total)).abs();
                        if off <= HALF_SEC {
                            got.n = got.n.wrapping_add(total.trunc() as i16);
                        } else {
                            have.time = None;
                        }
                    }
                    _ => have.time = None,
                }
            }
            ok && got.n == want
        }
        (Item::Num(..), _, Delta::Num(d), Delta::Num(got)) => {
            x87::sub(x87::mul(k as f64, *d), got).abs() < HALF_SEC
        }
        (Item::Time(..), _, Delta::Num(d), Delta::Num(got)) => {
            x87::sub(fraction(x87::mul(k as f64, *d)), got).abs() < HALF_SEC
        }
        _ => false,
    }
}

pub fn respace(series: &mut Series, spacing: i64) -> bool {
    let (to, q) = if series.spacing % spacing == 0 {
        (spacing, series.spacing / spacing)
    } else {
        (1, series.spacing)
    };
    match &mut series.delta {
        Delta::Step(d) => {
            if i64::from(*d) % q != 0 {
                return false;
            }
            *d = (i64::from(*d) / q) as i32;
        }
        Delta::Date(d) => {
            if i64::from(d.n) % q != 0 {
                return false;
            }
            d.n = (i64::from(d.n) / q) as i16;
        }
        Delta::Num(d) => *d = x87::div(*d, q as f64),
    }
    series.spacing = to;
    series.count = (series.count - 1) * q + 1;
    true
}

#[derive(Debug)]
pub struct Lines {
    pub cells: Vec<Slot>,
    pub records: Vec<Record>,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Slot {
    Blank,
    Stop,
    Record(usize),
}

#[derive(Debug)]
pub struct Prescan {
    pub rows: usize,
    pub cols: usize,

    pub dirs: [Lines; 2],
    pub ty: FillType,
    pub sys: DateSystem,
}

pub fn scan_directions(ty: FillType, vertical: bool) -> [bool; 2] {
    if matches!(ty, FillType::Default | FillType::Values) {
        [true, true]
    } else {
        [vertical, !vertical]
    }
}

impl Prescan {
    pub fn new(
        cells: &[Cell],
        cols: usize,
        scan: [bool; 2],
        ty: FillType,
        sys: DateSystem,
    ) -> Prescan {
        let rows = cells.len() / cols;
        let lines = || Lines {
            cells: vec![Slot::Stop; cells.len()],
            records: Vec::new(),
        };
        let mut scanned = Prescan {
            rows,
            cols,
            dirs: [lines(), lines()],
            ty,
            sys,
        };
        for (i, cell) in cells.iter().enumerate() {
            for (dir, &on) in scan.iter().enumerate() {
                let slot = match cell {
                    Cell::Blank => Slot::Blank,
                    Cell::Stop => Slot::Stop,
                    Cell::Item(item) => {
                        let joined = if on { scanned.join(dir, i, item) } else { None };
                        Slot::Record(joined.unwrap_or_else(|| {
                            let records = &mut scanned.dirs[dir].records;
                            records.push(Record {
                                item: item.clone(),
                                cell: i,
                                series: None,
                            });
                            records.len() - 1
                        }))
                    }
                };
                scanned.dirs[dir].cells[i] = slot;
            }
        }
        scanned.trends(cells);
        scanned
    }

    pub fn along(&self, dir: usize, i: usize) -> (usize, usize) {
        if dir == 0 {
            (i / self.cols, self.cols)
        } else {
            (i % self.cols, 1)
        }
    }

    pub fn join(&mut self, dir: usize, i: usize, item: &Item) -> Option<usize> {
        let (pos, step) = self.along(dir, i);
        let lines = &self.dirs[dir];
        let mut back = 0;
        let r = loop {
            back += 1;
            if back > pos {
                return None;
            }
            match lines.cells[i - back * step] {
                Slot::Blank => {}
                Slot::Stop => return None,
                Slot::Record(r) => break r,
            }
        };
        let sys = self.sys;
        let start = self.along(dir, self.dirs[dir].records[r].cell).0 as i64;
        let record = &mut self.dirs[dir].records[r];
        let delta = join_item(&mut record.item, item, sys)?;
        let spacing = back as i64;
        let Some(series) = record.series.as_mut() else {
            record.series = Some(Series {
                start,
                count: 2,
                spacing,
                delta,
                broken: false,
            });
            return Some(r);
        };
        let old_count = series.count;
        let (mut new_count, mut new_spacing) = (2, spacing);
        let mut ok = true;
        while new_spacing != series.spacing {
            if new_spacing > series.spacing {
                if new_spacing % series.spacing == 0 {
                    new_count = (new_count - 1) * (new_spacing / series.spacing) + 1;
                    new_spacing = series.spacing;
                } else {
                    new_count = (new_count - 1) * new_spacing + 1;
                    new_spacing = 1;
                }
            } else if !respace(series, new_spacing) {
                ok = false;
                break;
            }
        }
        series.count += new_count - 1;
        if ok && !series.broken {
            ok = predicts(&record.item, series, old_count, item, delta, sys);
        } else {
            ok = false;
        }
        series.broken |= !ok;
        Some(r)
    }

    pub fn trends(&mut self, cells: &[Cell]) {
        let trend = matches!(self.ty, FillType::Linear | FillType::Growth);
        if !trend
            && !matches!(
                self.ty,
                FillType::Default | FillType::Series | FillType::Values
            )
        {
            return;
        }
        let mut todo: Vec<(usize, usize, usize)> = Vec::new();
        for (dir, lines) in self.dirs.iter().enumerate() {
            for (r, record) in lines.records.iter().enumerate() {
                if matches!(record.item, Item::Num(..))
                    && record.series.as_ref().is_some_and(|s| s.broken || trend)
                {
                    todo.push((record.cell, dir, r));
                }
            }
        }
        todo.sort_unstable();
        for (cell, dir, r) in todo {
            self.fill_in_forecast(cells, cell, dir, r, trend);
        }
    }

    pub fn fill_in_forecast(
        &mut self,
        cells: &[Cell],
        cell: usize,
        dir: usize,
        r: usize,
        trend: bool,
    ) {
        let (pos, step) = self.along(dir, cell);
        let origin = cell - pos * step;
        let len = if dir == 0 { self.rows } else { self.cols };
        let Some(series) = &self.dirs[dir].records[r].series else {
            return;
        };
        let blank = |p: &Prescan, at: usize| p.dirs.iter().all(|l| l.cells[at] == Slot::Blank);
        let mut from = pos;
        let mut to = pos + ((series.count - 1) * series.spacing) as usize + 1;
        if trend {
            to = len;
            while from > 0 && blank(self, origin + (from - 1) * step) {
                from -= 1;
            }
        }
        let mut end = from;
        while end < to.min(len) {
            let at = origin + end * step;
            if self.dirs[dir].cells[at] != Slot::Record(r) {
                if blank(self, at) {
                    self.dirs[dir].cells[at] = Slot::Record(r);
                } else if trend {
                    break;
                }
            }
            end += 1;
        }
        let (mut xs, mut ys) = (Vec::new(), Vec::new());
        for p in from..end {
            if let Cell::Item(Item::Num(v, _)) = &cells[origin + p * step] {
                xs.push((p - from + 1) as f64);
                ys.push(*v);
            }
        }
        let growth = self.ty == FillType::Growth;
        let offset = (pos - from + 1) as f64;
        let (m, b) = match (xs.len(), growth) {
            (0, _) => (0.0, 0.0),
            (1, false) => (1.0, ys[0] - xs[0]),
            (1, true) => (1.0, ys[0]),
            _ => match xlcalc_fnlib::statdist::regress::fit_line(&xs, &ys, growth) {
                Some((m, b)) if growth => (x87::exp(m), x87::exp(b)),
                Some(fit) => fit,
                None => (0.0, 0.0),
            },
        };
        let base = if growth {
            x87::mul(powi87(m, offset), b)
        } else {
            x87::add(x87::mul(offset, m), b)
        };
        let record = &mut self.dirs[dir].records[r];
        if let Item::Num(v, _) = &mut record.item {
            *v = base;
        }
        if let Some(series) = &mut record.series {
            series.delta = Delta::Num(m);
            series.broken = false;
            series.spacing = 1;
            series.count = (end - from) as i64;
        }
    }

    pub fn value(&self, row: usize, col: usize, p: i64, vertical: bool) -> Option<Value> {
        let i = row * self.cols + col;
        let (dir, other) = if vertical { (0, 1) } else { (1, 0) };
        let in_series = |d: usize| match self.dirs[d].cells[i] {
            Slot::Record(r) => self.dirs[d].records[r].series.as_ref(),
            _ => None,
        };
        let series = in_series(dir);

        if series.map_or(in_series(other).is_some(), |s| s.broken) {
            return None;
        }
        let Slot::Record(r) = self.dirs[dir].cells[i] else {
            return None;
        };
        let item = &self.dirs[dir].records[r].item;
        let ty = self.ty;
        let single = self.rows == 1 && self.cols == 1;
        if single && matches!(ty, FillType::Default | FillType::Values) {
            if let Item::Num(..) = item {
                return None;
            }
        }
        let at = if vertical { row } else { col } as i64;
        make(item, series, at, p, ty, self.sys)
    }
}

pub fn make(
    item: &Item,
    series: Option<&Series>,
    at: i64,
    p: i64,
    ty: FillType,
    sys: DateSystem,
) -> Option<Value> {
    let within = series.map_or(0, |s| (at - s.start) / s.spacing);
    let index = series.map_or(0, |s| within + p * s.count);

    let step = |lone: i64| match series.map(|s| s.delta) {
        Some(Delta::Step(d)) => i64::from(d) * index,
        _ => lone,
    };
    let plain = matches!(ty, FillType::Default | FillType::Series | FillType::Values);
    match item {
        Item::Text(t) => {
            if !plain {
                return None;
            }
            let off = step(p);
            let n = if t.ordinal.is_some() {
                let short = match series.map(|s| s.delta) {
                    Some(Delta::Step(d)) => (d as i16 as i64 * index) as i16,
                    _ => p as i16,
                };
                let n = i32::from(short) + i32::from(t.num as u16 as i16);
                fold_number(t, n, short < 0)
            } else {
                let n = (t.num as i32).wrapping_add(off as i32);
                fold_number(t, n, (off as i32) < 0)
            };
            Some(render(t, n))
        }
        Item::List(l) => {
            let (list, pos) = l.cands[l.at];
            let (class, names) = LISTS[list];
            let mut off = match series.map(|s| s.delta) {
                Some(Delta::Step(d)) => i64::from(d as i16) * index,
                _ => p,
            };
            match ty {
                FillType::Default | FillType::Series | FillType::Values => {}
                FillType::Days if class == Class::Days => {}
                FillType::Weekdays if class == Class::Days => {
                    let wd = (pos as i32 + 1) % 7 + 1;
                    off = i64::from(delta_weekday(wd, off as i32, off >= 0));
                }
                FillType::Months if class == Class::Months => {}
                _ => return None,
            }
            let name = names[(pos as i64 + off).rem_euclid(names.len() as i64) as usize];
            Some(Value::text(format!(
                "{}{}",
                " ".repeat(l.lead),
                l.case.apply(name)
            )))
        }
        Item::Date(d) => make_date(d, series, within, p, ty, sys),
        Item::Time(base, _) => {
            if !plain {
                return None;
            }
            let off = match series.map(|s| s.delta) {
                Some(Delta::Num(d)) => round15(x87::mul(index as f64, d)),
                _ => x87::div(p as f64, 24.0),
            };
            let mut v = x87::add(off, *base);

            if v < 0.0 {
                v = fraction(v);
                if v < 0.0 {
                    v += 1.0;
                }
            }
            Some(Value::Number(round15(v)))
        }
        Item::Num(base, _) => {
            if !plain && !matches!(ty, FillType::Linear | FillType::Growth) {
                return None;
            }
            let growth = ty == FillType::Growth;
            let off = match series.map(|s| s.delta) {
                Some(Delta::Num(d)) if growth => {
                    let q = powi87(d, index.unsigned_abs() as f64);
                    round15(if index < 0 { x87::div(1.0, q) } else { q })
                }
                Some(Delta::Num(d)) => round15(x87::mul(index as f64, d)),
                _ if growth => 1.0,
                _ => p as f64,
            };
            let v = if growth {
                x87::mul(off, *base)
            } else {
                x87::add(off, *base)
            };
            Some(Value::Number(round15(v)))
        }
    }
}

pub fn render(t: &TextItem, n: i32) -> Value {
    let split = t.quarter > 1;
    let quarter = (n & 3) + 1;
    let year = (n as u32 & 0xffff) >> 2;
    let width = t.width;
    let mut s = String::new();
    if let Some(mask) = t.ordinal {
        let shown = if split {
            quarter as u32
        } else {
            n as u32 & 0xffff
        };
        s.push_str(&" ".repeat(t.lead));
        s.push_str(&shown.to_string());
        if mask != 0 {
            s.push_str(ordinal_suffix(shown));
        }
        s.push_str(&t.text);
        if t.quarter == 4 {
            s.push_str(&format!("{year:0width$}"));
        }
    } else {
        let shown = if split { year } else { n as u32 };
        if t.quarter == 2 {
            s.push_str(&quarter.to_string());
        }
        s.push_str(&t.text);
        if t.quarter == 3 {
            s.push_str(&quarter.to_string());
        }
        s.push_str(&format!("{shown:0width$}"));
    }
    if s.len() > MAX_TEXT {
        s = s.chars().take(MAX_TEXT).collect();
    }
    Value::text(s)
}

pub fn make_date(
    first: &DateItem,
    series: Option<&Series>,
    within: i64,
    p: i64,
    ty: FillType,
    sys: DateSystem,
) -> Option<Value> {
    let with_time = matches!(ty, FillType::Default | FillType::Series | FillType::Values);
    let mut delta = match series.map(|s| s.delta) {
        Some(Delta::Date(d)) => Some(d),
        _ => None,
    };

    if let (FillType::Days, Some(d), Some(s)) = (ty, &mut delta, series) {
        if d.flags != 0 && s.count < 3 {
            let end = d.flags & 2 != 0;
            let to = (
                first.year,
                first.month + i32::from(d.n) + i32::from(end),
                if end { 0 } else { first.day },
            );
            if let Some(days) = dates_to_delta(sys, first.ymd(), to) {
                d.n = days;
            }
            d.flags = 0;
        }
    }
    let size = delta.map_or(1, |d| i32::from(d.n).abs());
    let flags = delta.map_or(0, |d| d.flags);

    let in_step = match ty {
        FillType::Weekdays => flags != 0 || size <= 1,
        FillType::Months => delta.is_none() || flags != 0,
        FillType::Years => delta.is_none() || (flags != 0 && size % 12 == 0),
        _ => true,
    };
    let index = series.map_or(0, |s| within + if in_step { p * s.count } else { 0 });

    let off = delta.map_or(p, |d| i64::from(d.n) * index) as i32;
    let off16 = off as i16;
    let mut months = flags != 0;
    let mut month_end = flags & 2 != 0;

    let ty = if series.is_none() && first.month_year && with_time {
        FillType::Months
    } else {
        ty
    };
    let (mut day, mut month, mut year) = (first.day, i32::from(first.month as i16), first.year);
    let p16 = p as i16;

    let (mut weekdays, mut forward) = (0, false);
    match ty {
        FillType::Default | FillType::Series | FillType::Values | FillType::Days => {
            if months {
                month += i32::from(off16);
            } else {
                day += off;
            }
        }
        FillType::Weekdays => {
            if months {
                month += i32::from(off16);
            } else if in_step {
                weekdays = off;
                forward = off >= 0;
            } else {
                day += off;
                if size < 8 {
                    day += p as i32 * 7;
                } else {
                    month_end |= last_day_of_month(sys, day, month, year);
                    months = true;
                    month += i32::from(p16);
                }
            }
        }
        FillType::Months => {
            if !in_step {
                day += off;
            }
            if !months {
                month_end |= last_day_of_month(sys, day, month, year);
            }
            month += i32::from(if in_step { off16 } else { p16 });
            months = true;
        }
        FillType::Years => {
            if delta.is_none() {
                year += i32::from(off16);
            } else {
                if months {
                    month += i32::from(off16);
                } else {
                    day += off;
                }
                if !in_step {
                    year += i32::from(p16);
                }
            }
            months = true;
        }
        _ => return None,
    }
    let time = first.time.map(|units| {
        let t = time_of_day(units);
        match delta.and_then(|d| d.time) {
            Some(step) => x87::add(x87::mul(time_of_day(step), index as f64), t),
            None => t,
        }
    });

    let february = matches!((month - 1) % 12, 1 | -11);
    if month_end || (months && matches!(day, 29 | 30) && february) {
        month += 1;
        day = 0;
    }
    if ty == FillType::Weekdays {
        let serial = make_day(sys, year, month, day)?;
        let wd = weekday_from_serial(sys, serial) as i32 + 1;
        day += delta_weekday(wd, weekdays, forward);
    }
    let mut v = make_day(sys, year, month, day)? as f64;
    if with_time {
        v = x87::add(v, time.unwrap_or(0.0));
    }
    Some(Value::Number(v))
}

pub fn smart_fill_next(prev: &str) -> Option<String> {
    let Cell::Item(item) = parse_text(prev) else {
        return None;
    };
    match make(&item, None, 0, 1, FillType::Default, DateSystem::D1900)? {
        Value::Text(t) => Some(t.to_string()),
        _ => None,
    }
}

#[cfg(test)]
mod tests;
