use crate::op::notice;
use crate::workbook::Workbook;
use xlcalc_calc::calc_notes::Command;
use xlcalc_calc::workbook::Op;
use xlcalc_model::autofill_smart as smart;
use xlcalc_model::fillbase::{dim, FillType};
use xlcalc_model::workbook::{CalcMode, EditError, Entry};

use xlcalc_calc::calc;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::datetime::{serial_from_ymd, weekday_from_serial};
use xlcalc_core::Value;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_numfmt::fillfmt::Fm;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Dir {
    Down,
    Up,
    Right,
    Left,
}

impl Dir {
    fn vertical(self) -> bool {
        matches!(self, Dir::Down | Dir::Up)
    }
}

fn add_weekdays(sys: xlcalc_core::datetime::DateSystem, d: i64, n: i64) -> i64 {
    let wd = |x: i64| weekday_from_serial(sys, x);
    let mut cur = d;
    if n >= 0 {
        let mut left = n;
        while left > 0 {
            cur += 1;
            while matches!(wd(cur), 0 | 6) {
                cur += 1;
            }
            left -= 1;
        }
    } else {
        let mut left = -n;
        while left > 0 {
            cur -= 1;
            while matches!(wd(cur), 0 | 6) {
                cur -= 1;
            }
            left -= 1;
        }
    }
    cur
}

pub fn add_weekdays_fast(sys: xlcalc_core::datetime::DateSystem, d: i64, n: i64) -> i64 {
    let base = if n >= 0 {
        roll_back_weekend(sys, d)
    } else {
        match weekday_from_serial(sys, d) {
            6 => d + 2,
            0 => d + 1,
            _ => d,
        }
    };
    let weeks = n / 5;
    add_weekdays(sys, base + weeks * 7, n - weeks * 5)
}

fn roll_back_weekend(sys: xlcalc_core::datetime::DateSystem, d: i64) -> i64 {
    match weekday_from_serial(sys, d) {
        6 => d - 1,
        0 => d - 2,
        _ => d,
    }
}

pub fn date_in_month(sys: xlcalc_core::datetime::DateSystem, mi: i64, dom: u32, eom: bool) -> i64 {
    let y = mi.div_euclid(12);
    let m = mi.rem_euclid(12) as u32 + 1;
    let dim = dim(sys, y, m);
    let d = if eom { dim } else { dom.min(dim) };
    if sys == xlcalc_core::datetime::DateSystem::D1900
        && y == 1900
        && ((m == 2 && d == 29) || (m == 3 && d == 0))
    {
        return 60;
    }
    serial_from_ymd(sys, y, m as i64, d as i64)
}

#[derive(Clone, Debug)]
enum Act {
    Copy,

    Set(Value),

    FormatOnly,
}

struct Job {
    act: Act,
    from: CellAddr,
    to: CellAddr,
}

fn fill_act(
    prescan: Option<&smart::Prescan>,
    ty: FillType,
    at: (u32, u32),
    period: i64,
    vertical: bool,
) -> Act {
    if ty == FillType::Formats {
        return Act::FormatOnly;
    }
    prescan
        .and_then(|s| s.value(at.0 as usize, at.1 as usize, period, vertical))
        .map_or(Act::Copy, Act::Set)
}

impl Workbook {
    fn fill_cell(&self, addr: CellAddr) -> smart::Cell {
        let Some(sh) = self.model.sheet(addr.sheet) else {
            return smart::Cell::Blank;
        };
        match sh.cells.get(addr.row, addr.col) {
            None => smart::Cell::Blank,
            Some(Entry::Formula(_)) => smart::Cell::Stop,
            Some(Entry::Const(v)) => match v {
                Value::Blank => smart::Cell::Blank,
                Value::Number(n) => {
                    let fmt = self.model.number_format(addr);
                    let fm = Fm::of(fmt, !self.book().is_builtin_format(fmt));
                    let month_year = xlcalc_model::ifmt_slots::is_month_year_format(
                        &self.model.cellfmt.slots,
                        self.book().input_env().locale,
                        fmt,
                    );
                    let sys = self.model.settings.date_system;
                    smart::Cell::Item(smart::parse_number(*n, fm, month_year, sys))
                }
                Value::Text(t) => smart::parse_text(t),
                _ => smart::Cell::Stop,
            },
        }
    }

    fn fill_prescan(
        &self,
        sheet: SheetId,
        src: Rect,
        ty: FillType,
        scan: [bool; 2],
    ) -> Option<smart::Prescan> {
        if matches!(ty, FillType::Copy | FillType::Formats) {
            return None;
        }
        let cells: Vec<smart::Cell> = (src.r0..=src.r1)
            .flat_map(|r| (src.c0..=src.c1).map(move |c| CellAddr::new(sheet, r, c)))
            .map(|a| self.fill_cell(a))
            .collect();
        let sys = self.model.settings.date_system;
        Some(smart::Prescan::new(
            &cells,
            src.cols() as usize,
            scan,
            ty,
            sys,
        ))
    }

    pub fn autofill(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
        ty: FillType,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Fill, |wb| {
            wb.note_changed(sheet, &notice::fill_rest(src, dst));

            wb.creating_formulas(|wb| wb.autofill_run(sheet, src, dst, ty))
        })
    }

    fn autofill_run(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
        ty: FillType,
    ) -> Result<RecalcReport, EditError> {
        let r = self.autofill_body(sheet, src, dst, ty);
        if r.is_ok() {
            self.model.doc_mut().view_touch_row(sheet, dst.r1);
        }
        r
    }

    fn autofill_body(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
        ty: FillType,
    ) -> Result<RecalcReport, EditError> {
        let r = self.autofill_inner(sheet, src, dst, ty);

        let both_ways = xlcalc_model::cse_model::inside(&src, &dst)
            && ((dst.c0 == src.c0 && dst.c1 == src.c1 && dst.r0 < src.r0 && dst.r1 > src.r1)
                || (dst.r0 == src.r0 && dst.r1 == src.r1 && dst.c0 < src.c0 && dst.c1 > src.c1));
        if both_ways && ty == FillType::Formats && r.is_err() {
            return Ok(self.recalc_point());
        }

        let unrelated =
            (dst.c0 != src.c0 || dst.c1 != src.c1) && (dst.r0 != src.r0 || dst.r1 != src.r1);
        if r.is_err() && !unrelated && self.model.sheet(sheet).is_some() {
            self.recalc_point();
        }
        r
    }

    fn autofill_arrays(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dest_part: Rect,
        dir: Dir,
        count: u32,
    ) -> Result<RecalcReport, EditError> {
        let len = if dir.vertical() {
            src.rows()
        } else {
            src.cols()
        };
        let (full, rem) = (count / len, count % len);
        let mut jobs: Vec<(Rect, CellAddr)> = Vec::new();
        for k in 0..full {
            let (r, c) = match dir {
                Dir::Down => (src.r0 + len * (k + 1), src.c0),
                Dir::Up => (src.r0 - len * (k + 1), src.c0),
                Dir::Right => (src.r0, src.c0 + len * (k + 1)),
                Dir::Left => (src.r0, src.c0 - len * (k + 1)),
            };
            jobs.push((src, CellAddr::new(sheet, r, c)));
        }
        if rem > 0 {
            let (part, r, c) = match dir {
                Dir::Down => (
                    Rect::new(src.r0, src.c0, src.r0 + rem - 1, src.c1),
                    src.r0 + len * (full + 1),
                    src.c0,
                ),
                Dir::Up => (
                    Rect::new(src.r1 - rem + 1, src.c0, src.r1, src.c1),
                    src.r0 - len * full - rem,
                    src.c0,
                ),
                Dir::Right => (
                    Rect::new(src.r0, src.c0, src.r1, src.c0 + rem - 1),
                    src.r0,
                    src.c0 + len * (full + 1),
                ),
                Dir::Left => (
                    Rect::new(src.r0, src.c1 - rem + 1, src.r1, src.c1),
                    src.r0,
                    src.c0 - len * full - rem,
                ),
            };
            jobs.push((part, CellAddr::new(sheet, r, c)));
        }
        self.remove_arrays_in(sheet, dest_part);
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;
        let mut report = RecalcReport::default();
        let mut failed = None;
        let pairs: Vec<(CellAddr, CellAddr)> = jobs
            .iter()
            .flat_map(|&(from, to)| self.model.share_pairs(sheet, from, &[to]))
            .collect();
        self.with_shares(&pairs, false, |wb| {
            wb.with_op(Op::NoAutoExpand, true, |this| {
                for (from, to) in jobs {
                    match this.copy_range(sheet, from, to) {
                        Ok(r) => {
                            report.add_sheets(&r);
                            report.changed.extend(r.changed)
                        }
                        Err(e) => {
                            failed = Some(e);
                            break;
                        }
                    }
                }
            })
        });
        self.model.settings.mode = mode;
        if mode == CalcMode::Automatic {
            let r = self.recalc_applied();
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

    fn autofill_diag(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
        ty: FillType,
    ) -> Result<RecalcReport, EditError> {
        let bad = || EditError::Compile("cannot fill that range".into());
        let (up, down) = (src.r0 - dst.r0, dst.r1 - src.r1);
        let (left, right) = (src.c0 - dst.c0, dst.c1 - src.c1);
        if (up > 0) == (down > 0) || (left > 0) == (right > 0) {
            return Err(bad());
        }
        crate::edit::structure::range_too_large(&dst)?;
        let corner = Rect::new(
            if down > 0 { src.r1 + 1 } else { dst.r0 },
            if right > 0 { src.c1 + 1 } else { dst.c0 },
            if down > 0 { dst.r1 } else { src.r0 - 1 },
            if right > 0 { dst.c1 } else { src.c0 - 1 },
        );
        let merge_err = || {
            EditError::Compile("To do this, all the merged cells need to be the same size.".into())
        };
        if self.model.merge_intersects(sheet, &corner) {
            return Err(merge_err());
        }

        let src_merges: Vec<Rect> = self
            .model
            .merges(sheet)
            .into_iter()
            .filter(|m| m.intersects(&src))
            .collect();
        if let Some(first) = src_merges.first() {
            let area: u64 = src_merges
                .iter()
                .map(|m| m.rows() as u64 * m.cols() as u64)
                .sum();
            if src_merges
                .iter()
                .any(|m| m.rows() != first.rows() || m.cols() != first.cols())
                || area != src.rows() as u64 * src.cols() as u64
                || !corner.rows().is_multiple_of(src.rows())
            {
                return Err(merge_err());
            }
        }

        if self.model.array_blocks(sheet).iter().any(|(_, b)| {
            !b.is_cell() && b.intersects(&corner) && !xlcalc_model::cse_model::inside(b, &corner)
        }) {
            return Err(EditError::Compile(
                "You can't change part of an array.".into(),
            ));
        }
        self.model.data_tables_overwritten(sheet, corner)?;
        if matches!(ty, FillType::Default | FillType::Copy | FillType::Series)
            && self
                .model
                .array_blocks(sheet)
                .iter()
                .any(|(_, b)| !b.is_cell() && b.intersects(&src))
            && self
                .model
                .array_blocks(sheet)
                .iter()
                .all(|(_, b)| !b.intersects(&src) || xlcalc_model::cse_model::inside(b, &src))
        {
            return self.autofill_diag_arrays(sheet, src, corner);
        }
        self.remove_arrays_in(sheet, corner);
        let (h, w) = (src.rows(), src.cols());

        let scan = smart::scan_directions(ty, false);
        let prescan = self.fill_prescan(sheet, src, ty, scan);
        let mut jobs: Vec<Job> = Vec::new();
        for i in 0..corner.rows() {
            for j in 0..corner.cols() {
                let (s, l) = (i % h, j % w);
                let period = i64::from(i / h + j / w);
                jobs.push(Job {
                    act: fill_act(prescan.as_ref(), ty, (s, l), period, true),
                    from: CellAddr::new(sheet, src.r0 + s, src.c0 + l),
                    to: CellAddr::new(sheet, corner.r0 + i, corner.c0 + j),
                });
            }
        }
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;
        let mut report = RecalcReport::default();
        let mut failed = None;
        self.fill_write(sheet, ty, &jobs, &mut report, &mut failed);
        if failed.is_none() && ty != FillType::Values {
            for m in &src_merges {
                for Job { from, to, .. } in &jobs {
                    if (from.row, from.col) == (m.r0, m.c0) {
                        let (r, c) = (to.row, to.col);
                        self.put_merge(sheet, Rect::new(r, c, r + m.rows() - 1, c + m.cols() - 1));
                    }
                }
            }
        }
        self.model.settings.mode = mode;
        if mode == CalcMode::Automatic {
            let r = self.recalc_applied();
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

    fn autofill_diag_arrays(
        &mut self,
        sheet: SheetId,
        src: Rect,
        corner: Rect,
    ) -> Result<RecalcReport, EditError> {
        self.remove_arrays_in(sheet, corner);
        let (h, w) = (src.rows(), src.cols());
        let mut jobs: Vec<(Rect, CellAddr)> = Vec::new();
        for ti in 0..corner.rows().div_ceil(h) {
            for tj in 0..corner.cols().div_ceil(w) {
                let (rh, cw) = (h.min(corner.rows() - ti * h), w.min(corner.cols() - tj * w));
                jobs.push((
                    Rect::new(src.r0, src.c0, src.r0 + rh - 1, src.c0 + cw - 1),
                    CellAddr::new(sheet, corner.r0 + ti * h, corner.c0 + tj * w),
                ));
            }
        }
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;
        let mut report = RecalcReport::default();
        let mut failed = None;
        let pairs: Vec<(CellAddr, CellAddr)> = jobs
            .iter()
            .flat_map(|&(from, to)| self.model.share_pairs(sheet, from, &[to]))
            .collect();
        self.with_shares(&pairs, false, |wb| {
            wb.with_op(Op::NoAutoExpand, true, |this| {
                for (from, to) in jobs {
                    match this.copy_range(sheet, from, to) {
                        Ok(r) => {
                            report.add_sheets(&r);
                            report.changed.extend(r.changed)
                        }
                        Err(e) => {
                            failed = Some(e);
                            break;
                        }
                    }
                }
            })
        });
        self.model.settings.mode = mode;
        if mode == CalcMode::Automatic {
            let r = self.recalc_applied();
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

    fn fill_write(
        &mut self,
        sheet: SheetId,
        ty: FillType,
        jobs: &[Job],
        report: &mut RecalcReport,
        failed: &mut Option<EditError>,
    ) {
        let pairs: Vec<(CellAddr, CellAddr)> = jobs
            .iter()
            .filter(|j| !matches!(j.act, Act::FormatOnly))
            .map(|j| (j.from, j.to))
            .collect();

        let copies = pairs
            .iter()
            .filter(|(f, _)| self.model.formula_at(*f).is_some())
            .count();
        self.model.formulas.reserve(copies);
        self.model.hot.reserve(copies);
        self.with_shares(&pairs, true, |wb| {
            wb.with_op(Op::NoAutoExpand, true, |this| {
                for &Job { ref act, from, to } in jobs {
                    let from = Rect::cell(from.row, from.col);
                    if matches!(act, Act::FormatOnly) {
                        this.model.fmt_copy_block(sheet, from, to);
                        continue;
                    }

                    let old_fmt = (ty == FillType::Values).then(|| {
                        (
                            this.model.number_format(to).to_string(),
                            this.model.cell_style(to).clone(),
                        )
                    });
                    match this.copy_range_with(sheet, from, to, true) {
                        Ok(r) => {
                            report.add_sheets(&r);
                            report.changed.extend(r.changed)
                        }
                        Err(e) => {
                            *failed = Some(e);
                            break;
                        }
                    }
                    if let Act::Set(v) = act {
                        this.set_value_exact(to, v.clone());
                    }
                    if let Some((f, style)) = old_fmt {
                        this.model.store_style(to, style);
                        this.set_number_format_copy(sheet, Rect::cell(to.row, to.col), &f);
                    }
                }
            })
        });
    }

    fn autofill_inner(
        &mut self,
        sheet: SheetId,
        src: Rect,
        dst: Rect,
        ty: FillType,
    ) -> Result<RecalcReport, EditError> {
        self.model.sheet(sheet).ok_or(EditError::NoSuchSheet)?;
        let bad = || EditError::Compile("cannot fill that range".into());

        let both_ways = |wb: &mut Self| {
            if xlcalc_model::cse_model::inside(&src, &dst)
                && !matches!(ty, FillType::Values | FillType::Formats)
            {
                let next = if dst.c0 == src.c0 && dst.c1 == src.c1 {
                    Rect::new(src.r1 + 1, src.c0, src.r1 + 1, src.c1)
                } else {
                    Rect::new(src.r0, src.c1 + 1, src.r1, src.c1 + 1)
                };
                let out: Vec<Rect> = wb
                    .model
                    .merges(sheet)
                    .into_iter()
                    .filter(|m| m.intersects(&next))
                    .collect();
                let mode = std::mem::replace(&mut wb.model.settings.mode, CalcMode::Manual);
                for m in out {
                    wb.unmerge_cells(sheet, m);
                }
                wb.model.settings.mode = mode;
            }
            bad()
        };
        let dir = if dst.c0 == src.c0 && dst.c1 == src.c1 {
            if dst.r0 == src.r0 && dst.r1 > src.r1 {
                Dir::Down
            } else if dst.r1 == src.r1 && dst.r0 < src.r0 {
                Dir::Up
            } else {
                return Err(both_ways(self));
            }
        } else if dst.r0 == src.r0 && dst.r1 == src.r1 {
            if dst.c0 == src.c0 && dst.c1 > src.c1 {
                Dir::Right
            } else if dst.c1 == src.c1 && dst.c0 < src.c0 {
                Dir::Left
            } else {
                return Err(both_ways(self));
            }
        } else if xlcalc_model::cse_model::inside(&src, &dst) {
            return self.autofill_diag(sheet, src, dst, ty);
        } else {
            return Err(bad());
        };
        crate::edit::structure::range_too_large(&dst)?;
        let (len, count, nlines) = if dir.vertical() {
            (src.rows(), dst.rows() - src.rows(), src.cols())
        } else {
            (src.cols(), dst.cols() - src.cols(), src.rows())
        };
        let dest_part = match dir {
            Dir::Down => Rect::new(src.r1 + 1, dst.c0, dst.r1, dst.c1),
            Dir::Up => Rect::new(dst.r0, dst.c0, src.r0 - 1, dst.c1),
            Dir::Right => Rect::new(dst.r0, src.c1 + 1, dst.r1, dst.c1),
            Dir::Left => Rect::new(dst.r0, dst.c0, dst.r1, src.c0 - 1),
        };

        if self.model.merge_intersects(sheet, &dest_part) {
            return Err(EditError::Compile(
                "To do this, all the merged cells need to be the same size.".into(),
            ));
        }
        let sideways = self
            .model
            .merges(sheet)
            .iter()
            .any(|m| m.intersects(&src) && !xlcalc_model::cse_model::inside(m, &src));
        let sideways = sideways || self.op_on(Op::SeriesAutofill);
        if sideways && count % len != 0 && !self.op_on(Op::SeriesAutofill) {
            return Err(EditError::Compile(
                "To do this, all the merged cells need to be the same size.".into(),
            ));
        }
        if !sideways {
            self.model.guard_merges_rect(sheet, dst)?;
        }

        let src_merges: Vec<Rect> = if sideways {
            Vec::new()
        } else {
            let ms: Vec<Rect> = self
                .model
                .merges(sheet)
                .into_iter()
                .filter(|m| m.intersects(&src))
                .collect();
            if let Some(first) = ms.first() {
                let (h, w) = (first.rows(), first.cols());
                let area: u64 = ms.iter().map(|m| m.rows() as u64 * m.cols() as u64).sum();
                if ms.iter().any(|m| m.rows() != h || m.cols() != w)
                    || area != src.rows() as u64 * src.cols() as u64
                {
                    return Err(EditError::Compile(
                        "To do this, all the merged cells need to be the same size.".into(),
                    ));
                }
            }
            ms
        };

        if !src_merges.is_empty() && count % len != 0 {
            return Err(EditError::Compile(
                "To do this, all the merged cells need to be the same size.".into(),
            ));
        }
        self.model.guard_arrays_rect(sheet, dest_part)?;
        self.model.data_tables_overwritten(sheet, dest_part)?;
        if matches!(ty, FillType::Default | FillType::Copy | FillType::Series)
            && self
                .model
                .array_blocks(sheet)
                .iter()
                .any(|(_, b)| !b.is_cell() && b.intersects(&src))
            && self
                .model
                .array_blocks(sheet)
                .iter()
                .all(|(_, b)| !b.intersects(&src) || xlcalc_model::cse_model::inside(b, &src))
        {
            return self.autofill_arrays(sheet, src, dest_part, dir, count);
        }
        let vertical = dir.vertical();
        let scan = smart::scan_directions(ty, vertical);
        let prescan = self.fill_prescan(sheet, src, ty, scan);

        let job = |l: u32, k: u32| -> Job {
            let (round, period) = (k % len, i64::from(k / len) + 1);
            let (slot, period) = match dir {
                Dir::Down | Dir::Right => (round, period),
                Dir::Up | Dir::Left => (len - 1 - round, -period),
            };
            let (r, c) = match dir {
                Dir::Down => (src.r1 + 1 + k, src.c0 + l),
                Dir::Up => (src.r0 - 1 - k, src.c0 + l),
                Dir::Right => (src.r0 + l, src.c1 + 1 + k),
                Dir::Left => (src.r0 + l, src.c0 - 1 - k),
            };
            let at = if vertical { (slot, l) } else { (l, slot) };
            Job {
                act: fill_act(prescan.as_ref(), ty, at, period, vertical),
                from: CellAddr::new(sheet, src.r0 + at.0, src.c0 + at.1),
                to: CellAddr::new(sheet, r, c),
            }
        };

        let mut jobs: Vec<Job> = (0..nlines)
            .flat_map(|l| (0..count).map(move |k| (l, k)))
            .map(|(l, k)| job(l, k))
            .collect();
        jobs.sort_unstable_by_key(|j| (j.to.row, j.to.col));

        if dir == Dir::Down && ty != FillType::Formats {
            self.fill_grow_tables(sheet, dst.r0, dest_part, &[dest_part]);
        }
        let mode = self.model.settings.mode;
        self.model.settings.mode = CalcMode::Manual;
        let mut report = RecalcReport::default();
        let mut failed = None;
        self.fill_write(sheet, ty, &jobs, &mut report, &mut failed);

        if failed.is_none() && ty != FillType::Values {
            for k in 1..=count / len {
                let d = k * len;
                for m in &src_merges {
                    let t = match dir {
                        Dir::Down => Rect::new(m.r0 + d, m.c0, m.r1 + d, m.c1),
                        Dir::Up => Rect::new(m.r0 - d, m.c0, m.r1 - d, m.c1),
                        Dir::Right => Rect::new(m.r0, m.c0 + d, m.r1, m.c1 + d),
                        Dir::Left => Rect::new(m.r0, m.c0 - d, m.r1, m.c1 - d),
                    };
                    self.put_merge(sheet, t);
                }
            }
        }
        self.model.settings.mode = mode;
        if mode == CalcMode::Automatic {
            let r = self.recalc_applied();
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
}
