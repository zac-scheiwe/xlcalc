use xlcalc::edit::autofill::{add_weekdays_fast, date_in_month};
use xlcalc::Workbook;
use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::workbook::Op;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::datetime::ymd_from_serial;
use xlcalc_core::x87;
use xlcalc_core::Value;
use xlcalc_fnlib::statdist::regress::fit_line;
use xlcalc_model::fillbase::{round15, FillType};
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError, Entry};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum SeriesType {
    Linear,
    Growth,
    Date,
    AutoFill,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum DateUnit {
    Day,
    Weekday,
    Month,
    Year,
}

impl SeriesType {
    pub fn parse(s: &str) -> Option<SeriesType> {
        Some(match s.to_ascii_lowercase().as_str() {
            "linear" => SeriesType::Linear,
            "growth" => SeriesType::Growth,
            "date" => SeriesType::Date,
            "autofill" => SeriesType::AutoFill,
            _ => return None,
        })
    }
}

impl DateUnit {
    pub fn parse(s: &str) -> Option<DateUnit> {
        Some(match s.to_ascii_lowercase().as_str() {
            "day" => DateUnit::Day,
            "weekday" => DateUnit::Weekday,
            "month" => DateUnit::Month,
            "year" => DateUnit::Year,
            _ => return None,
        })
    }
}

enum GrowthCount {
    Run,
    Skip,
    LogError,
}

#[derive(Clone, Copy, Debug, Default)]
pub struct SeriesSpec {
    pub rows: Option<bool>,
    pub ty: Option<SeriesType>,
    pub unit: Option<DateUnit>,
    pub step: Option<f64>,
    pub stop: Option<f64>,
    pub trend: bool,
}

fn series_seed(wb: &Workbook, addr: CellAddr) -> Option<f64> {
    let sh = wb.model().sheet(addr.sheet)?;
    match sh.cells.get(addr.row, addr.col) {
        Some(Entry::Const(Value::Number(n))) => Some(*n),
        Some(Entry::Const(_)) => None,

        _ => match wb.book().value(addr) {
            Value::Number(n) => Some(n),
            _ => None,
        },
    }
}

fn series_is_blank(model: &xlcalc_model::workbook::Model, addr: CellAddr) -> bool {
    model
        .sheet(addr.sheet)
        .and_then(|s| s.cells.get(addr.row, addr.col))
        .is_none_or(|e| matches!(e, Entry::Const(Value::Blank)))
}

pub fn data_series(
    wb: &mut Workbook,
    sheet: SheetId,
    range: Rect,
    spec: &SeriesSpec,
) -> Result<RecalcReport, EditError> {
    wb.command(Command::DataSeries, |wb| {
        data_series_run(wb, sheet, range, spec)
    })
}

fn data_series_run(
    wb: &mut Workbook,
    sheet: SheetId,
    range: Rect,
    spec: &SeriesSpec,
) -> Result<RecalcReport, EditError> {
    let r = data_series_body(wb, sheet, range, spec);
    if r.is_ok() {
        wb.doc_mut().view_touch_row(sheet, range.r1);
    }
    r
}

fn data_series_body(
    wb: &mut Workbook,
    sheet: SheetId,
    range: Rect,
    spec: &SeriesSpec,
) -> Result<RecalcReport, EditError> {
    wb.model().sheet(sheet).ok_or(EditError::NoSuchSheet)?;

    if wb.model().filter_mode(sheet) {
        return Err(EditError::Compile(
            "DataSeries method of Range class failed".into(),
        ));
    }
    let rows = spec.rows.unwrap_or(range.cols() >= range.rows());
    let ty = spec.ty.unwrap_or(SeriesType::Linear);
    let nlines = if rows { range.rows() } else { range.cols() };
    let len = if rows { range.cols() } else { range.rows() };
    if nlines as u64 * len as u64 > xlcalc::edit::structure::MAX_PASTE_CELLS {
        return Err(EditError::Compile("The series range is too large.".into()));
    }
    let at = |l: u32, k: u32| -> CellAddr {
        if rows {
            CellAddr::new(sheet, range.r0 + l, range.c0 + k)
        } else {
            CellAddr::new(sheet, range.r0 + k, range.c0 + l)
        }
    };

    let unused = spec.trend || ty == SeriesType::AutoFill;
    let spec = &SeriesSpec {
        step: spec.step.filter(|_| !unused),
        stop: spec.stop.filter(|_| !unused).map(round15),
        ..*spec
    };
    let step_given = spec.step;
    let step = step_given.unwrap_or(1.0);

    let no_fill = spec.stop.is_some() && ty == SeriesType::Growth && step == 1.0;

    if spec.stop.is_some() && step == 0.0 && matches!(ty, SeriesType::Linear) {
        return Err(EditError::Compile("cannot fill that range".into()));
    }

    if spec.stop.is_some() && step == 0.0 && ty == SeriesType::Growth && !spec.trend {
        return Err(EditError::Compile(
            "Unable to get the DataSeries property of the Range class".into(),
        ));
    }

    if ty != SeriesType::AutoFill
        && len > 1
        && (0..nlines).any(|l| series_seed(wb, at(l, 0)).is_some())
    {
        let band = |m: &Rect| {
            if rows {
                m.c0 == range.c0 && m.c1 == range.c1 && m.r0 >= range.r0 && m.r1 <= range.r1
            } else {
                m.r0 == range.r0 && m.r1 == range.r1 && m.c0 >= range.c0 && m.c1 <= range.c1
            }
        };
        let hit: Vec<Rect> = wb
            .model()
            .merges(sheet)
            .into_iter()
            .filter(|m| m.intersects(&range))
            .collect();
        let first = at(0, 0);
        if let Some(m0) = hit
            .iter()
            .find(|m| (m.r0, m.c0) == (first.row, first.col))
            .copied()
        {
            if band(&m0)
                && hit
                    .iter()
                    .all(|m| m.rows() == m0.rows() && m.cols() == m0.cols())
            {
                let last_active = (0..nlines)
                    .rev()
                    .find(|&l| series_seed(wb, at(l, 0)).is_some())
                    .unwrap_or(0);
                let mode = wb.model().settings.mode;
                let mut report = wb.with_calc_mode(CalcMode::Manual, |wb| {
                    let mut report = RecalcReport::default();
                    for l in 0..=last_active {
                        for k in 1..len {
                            report.changed.extend(wb.clear(at(l, k)).changed);
                        }
                    }
                    report
                });
                if mode == CalcMode::Automatic {
                    let r = wb.recalc_applied();
                    report.evaluations = r.evaluations;
                    report.circular = r.circular;
                    report.changed.extend(r.changed);
                }
                return Ok(calc::finish_report(report));
            }
        }
    }

    if ty != SeriesType::AutoFill
        && len > 1
        && (0..nlines).any(|l| series_seed(wb, at(l, 0)).is_some())
    {
        let seeds = if rows {
            Rect::new(range.r0, range.c0, range.r1, range.c0)
        } else {
            Rect::new(range.r0, range.c0, range.r0, range.c1)
        };
        wb.model().guard_merges_touch(sheet, seeds)?;

        let crossing = wb.model().merges(sheet).into_iter().any(|m| {
            m.intersects(&range)
                && if rows {
                    m.r0 < range.r0
                } else {
                    m.c0 < range.c0
                }
        });
        if crossing {
            return Err(EditError::Compile(
                "To do this, all the merged cells need to be the same size.".into(),
            ));
        }
    }
    let last_active = (0..nlines)
        .rev()
        .find(|&l| series_seed(wb, at(l, 0)).is_some())
        .unwrap_or(0);
    let mut blocks: Vec<Rect> = Vec::new();
    let mut grows: Vec<Rect> = Vec::new();
    for l in 0..nlines {
        let from = if ty == SeriesType::AutoFill {
            match (0..len)
                .rev()
                .find(|&k| !series_is_blank(wb.model(), at(l, k)))
            {
                Some(last) if last + 1 < len => last + 1,
                _ => continue,
            }
        } else if series_seed(wb, at(l, 0)).is_some() && len > 1 {
            1
        } else {
            if ty != SeriesType::AutoFill && len > 1 && l < last_active {
                let (a, z) = (at(l, 1), at(l, len - 1));
                wb.model()
                    .guard_merges_touch(sheet, Rect::new(a.row, a.col, z.row, z.col))?;
            }
            continue;
        };
        let (a, z) = (at(l, from), at(l, len - 1));
        let written = Rect::new(a.row, a.col, z.row, z.col);

        if !no_fill {
            wb.model().guard_merges_touch(sheet, written)?;
        }
        wb.model().guard_arrays_rect(sheet, written)?;
        wb.data_tables_overwritten(sheet, written)?;
        if ty != SeriesType::AutoFill {
            grows.push(written);
        }
        blocks.extend(
            wb.model()
                .array_blocks(sheet)
                .into_iter()
                .map(|(_, b)| b)
                .filter(|b| b.intersects(&written)),
        );
    }
    for b in blocks {
        wb.clear_range(sheet, b)?;
    }

    if !rows {
        wb.fill_grow_tables(sheet, range.r0, range, &grows);
    }
    let mode = wb.model().settings.mode;
    let (mut report, failed) = wb.with_calc_mode(CalcMode::Manual, |wb| {
        let mut report = RecalcReport::default();
        let mut failed = None;

        if ty != SeriesType::AutoFill
            && len > 1
            && (0..nlines).any(|l| series_seed(wb, at(l, 0)).is_some())
        {
            let last_active = (0..nlines)
                .rev()
                .find(|&l| series_seed(wb, at(l, 0)).is_some())
                .unwrap_or(0);
            for l in 0..last_active {
                if series_seed(wb, at(l, 0)).is_none() {
                    let (a, z) = (at(l, 1), at(l, len - 1));
                    if let Ok(r) = wb.clear_range(sheet, Rect::new(a.row, a.col, z.row, z.col)) {
                        report.add_sheets(&r);
                        report.changed.extend(r.changed);
                    }
                }
            }
        }
        let mut written: Vec<CellAddr> = Vec::new();
        for l in 0..nlines {
            let first = at(l, 0);
            let cells: Vec<(CellAddr, Value)> = match ty {
                SeriesType::AutoFill => {
                    if l > 0 {
                        continue;
                    }
                    let last = (0..len)
                        .rev()
                        .find(|&k| (0..nlines).any(|m| !series_is_blank(wb.model(), at(m, k))));
                    match last {
                        Some(last) if last + 1 < len => {
                            let (a, b) = (at(0, 0), at(nlines - 1, last));
                            let (z, _) = (at(nlines - 1, len - 1), 0);
                            let src = Rect::new(a.row, a.col, b.row, b.col);
                            let dst = Rect::new(a.row, a.col, z.row, z.col);
                            let r = wb.with_op(Op::SeriesAutofill, true, |this| {
                                this.autofill(sheet, src, dst, FillType::Default)
                            });
                            match r {
                                Ok(r) => {
                                    report.add_sheets(&r);
                                    report.changed.extend(r.changed)
                                }
                                Err(e) => failed = Some(e),
                            }
                        }
                        _ => {}
                    }
                    if failed.is_some() {
                        break;
                    }
                    continue;
                }
                _ if no_fill => Vec::new(),
                SeriesType::Growth if spec.stop.is_some() && !spec.trend => {
                    match growth_stop_count(wb, first, spec.stop.unwrap_or(0.0), step) {
                        GrowthCount::Skip => Vec::new(),
                        GrowthCount::LogError => {
                            wb.note_mp_error();
                            Vec::new()
                        }
                        GrowthCount::Run => series_line(wb, &at, l, len, ty, spec, step),
                    }
                }
                _ => series_line(wb, &at, l, len, ty, spec, step),
            };
            let fmt = wb.model().number_format(first).to_string();
            written.extend(cells.iter().map(|(a, _)| *a));
            for (addr, v) in cells {
                let v = if wb.take_mp_error() {
                    Value::Error(xlcalc_core::XlError::NUM)
                } else {
                    v
                };

                let r = wb.with_op(Op::NoAutoExpand, true, |this| this.set_value_exact(addr, v));
                report.add_sheets(&r);
                report.changed.extend(r.changed);

                if wb.model().number_format(addr) != fmt {
                    wb.set_number_format_unrounded(sheet, Rect::cell(addr.row, addr.col), &fmt);
                }
            }
        }

        if !written.is_empty() {
            written.push(at(0, 1));
            written.push(at(nlines - 1, 1));
            if let Some(dest) = written
                .into_iter()
                .map(|a| Rect::new(a.row, a.col, a.row, a.col))
                .reduce(|acc, r| acc.union_bounds(&r))
            {
                wb.note_changed(sheet, &[dest]);
            }
        }
        (report, failed)
    });
    if mode == CalcMode::Automatic {
        let r = wb.recalc_applied();
        report.evaluations = r.evaluations;
        report.circular = r.circular;
        report.add_sheets(&r);
        report.changed.extend(r.changed);
    }
    match failed {
        Some(e) => Err(e),
        None => Ok(calc::finish_report(report)),
    }
}

fn growth_stop_count(wb: &Workbook, first: CellAddr, stop: f64, step: f64) -> GrowthCount {
    let Some(seed) = series_seed(wb, first) else {
        return GrowthCount::Run;
    };
    let is_small_zero = |x: f64| x.to_bits() & 0xFFFF_0000_0000_0000 == 0;
    if is_small_zero(seed) {
        return GrowthCount::Skip;
    }
    let ratio = stop / seed;
    if !is_small_zero(ratio) && ratio < 0.0 {
        return GrowthCount::Skip;
    }
    if step < 0.0 {
        return GrowthCount::LogError;
    }
    GrowthCount::Run
}

fn series_line(
    wb: &Workbook,
    at: &dyn Fn(u32, u32) -> CellAddr,
    l: u32,
    len: u32,
    ty: SeriesType,
    spec: &SeriesSpec,
    step: f64,
) -> Vec<(CellAddr, Value)> {
    let mut out = Vec::new();
    let growth = ty == SeriesType::Growth;

    let unit = spec.unit.unwrap_or(DateUnit::Day);
    if spec.trend
        && (ty == SeriesType::Date || matches!(ty, SeriesType::Linear | SeriesType::Growth))
    {
        let mut xs = Vec::new();
        let mut ys = Vec::new();
        for k in 0..len {
            let a = at(l, k);
            if series_is_blank(wb.model(), a) {
                continue;
            }
            match series_seed(wb, a) {
                Some(n) => {
                    xs.push((k + 1) as f64);
                    ys.push(n);
                }
                None => break,
            }
        }
        if xs.len() >= 2 {
            if let Some((m, b)) = fit_line(&xs, &ys, growth) {
                let (c, r) = (x87::exp(b), x87::exp(m));
                for k in 0..len {
                    let x = (k + 1) as f64;
                    let v = if growth {
                        Some(x87::mul(c, xlcalc_model::fillbase::powi87(r, x)))
                    } else if ty == SeriesType::Date && unit != DateUnit::Day {
                        date_unit_add(wb.model().settings.date_system, b, unit, x87::mul(m, x))
                    } else {
                        Some(x87::add(x87::mul(m, x), b))
                    };
                    out.push((
                        at(l, k),
                        v.map_or(Value::Error(xlcalc_core::XlError::NUM), Value::num),
                    ));
                }
            }
            return out;
        }
    }
    let Some(seed) = series_seed(wb, at(l, 0)) else {
        return out;
    };
    let sys = wb.model().settings.date_system;
    let stop = spec.stop;

    let up = match ty {
        SeriesType::Growth => step.abs() > 1.0,
        _ => step >= 0.0,
    };
    let past = |v: f64| -> bool {
        match stop {
            None => false,
            Some(s) => {
                let v = round15(v);
                if up {
                    v > s
                } else {
                    v < s
                }
            }
        }
    };

    if ty == SeriesType::Date && unit != DateUnit::Day && seed < 0.0 {
        if stop.is_none() {
            for k in 1..len {
                out.push((at(l, k), Value::Error(xlcalc_core::XlError::NUM)));
            }
        }
        return out;
    }
    for k in 1..len {
        let kf = k as f64;
        let v = match ty {
            SeriesType::Linear => Some(seed + kf * step),

            SeriesType::Growth => Some(x87::mul(seed, xlcalc_model::fillbase::powi87(step, kf))),
            _ => date_unit_add(sys, seed, unit, kf * step),
        };

        let Some(v) = v else {
            out.push((at(l, k), Value::Error(xlcalc_core::XlError::NUM)));
            continue;
        };
        if past(v) {
            break;
        }
        out.push((at(l, k), Value::num(v)));
    }
    out
}

fn date_unit_add(
    sys: xlcalc_core::datetime::DateSystem,
    seed: f64,
    unit: DateUnit,
    nf: f64,
) -> Option<f64> {
    let base = seed.floor() as i64;
    let frac = seed - seed.floor();
    match unit {
        DateUnit::Day => Some(seed + nf),
        DateUnit::Weekday => {
            let n = nf.trunc() as i64;
            if n == 0 {
                let wd = xlcalc_core::datetime::weekday_from_serial(sys, base);
                Some(
                    (base
                        + match wd {
                            6 => 2,
                            0 => 1,
                            _ => 0,
                        }) as f64
                        + frac,
                )
            } else {
                Some(add_weekdays_fast(sys, base, n) as f64 + frac)
            }
        }
        DateUnit::Month | DateUnit::Year => {
            let (y0, m0, d0) = if base == 0 && sys == xlcalc_core::datetime::DateSystem::D1900 {
                (1899, 12, 0)
            } else {
                ymd_from_serial(sys, base)
            };
            let mi0 = y0 * 12 + m0 as i64 - 1;
            let n = nf.trunc() as i64;
            let n = if unit == DateUnit::Year { n * 12 } else { n };
            let t = mi0 + n;
            if sys == xlcalc_core::datetime::DateSystem::D1900Gregorian
                && d0
                    > xlcalc_model::fillbase::dim(
                        sys,
                        t.div_euclid(12),
                        t.rem_euclid(12) as u32 + 1,
                    )
            {
                return None;
            }
            let d = date_in_month(sys, t, d0, false);
            (d >= 0).then_some(d as f64 + frac)
        }
    }
}
