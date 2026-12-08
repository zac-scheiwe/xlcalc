use crate::workbook::Workbook;

use xlcalc_calc::calc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::datetime::DateSystem;
use xlcalc_core::locale::Locale;
use xlcalc_model::workbook::precs::Prec;
use xlcalc_model::workbook::CalcMode;
use xlcalc_model::workbook::FormulaId;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::Settings;

impl Workbook {
    pub fn recalc_applied(&mut self) -> RecalcReport {
        let report = calc::recalc(&mut self.book_mut());
        self.xlm_apply_pending();
        report
    }

    fn recalc_tables_applied(&mut self) -> RecalcReport {
        self.recalc_with_applied(true)
    }

    pub fn recalc_with_applied(&mut self, tables: bool) -> RecalcReport {
        let report = calc::recalc_with(&mut self.book_mut(), tables);
        self.xlm_apply_pending();
        report
    }

    pub fn set_mode(&mut self, mode: CalcMode) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_mode_run(mode))
    }

    fn set_mode_run(&mut self, mode: CalcMode) -> RecalcReport {
        self.model.settings.mode = mode;
        self.model.settings.except_tables = false;
        if mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.recalc_applied()
        } else {
            xlcalc_model::workbook::RecalcReport::default()
        }
    }

    pub fn set_load_pending(&mut self, calc_id: u32) {
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        for fid in ids {
            calc::mark_dirty(&mut self.book_mut(), fid);
        }
        self.calc.state.load_pending = Some(calc_id);
    }

    pub fn restore_settings(&mut self, settings: Settings) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.restore_settings_run(settings))
    }

    fn restore_settings_run(&mut self, settings: Settings) -> RecalcReport {
        self.model.settings = settings;
        self.full_recalc()
    }

    pub fn set_date_system(&mut self, ds: DateSystem) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_date_system_run(ds))
    }

    fn set_date_system_run(&mut self, ds: DateSystem) -> RecalcReport {
        self.model.settings.date_system = match ds {
            DateSystem::D1900 | DateSystem::D1900Gregorian => {
                if self.model.settings.date_compat {
                    DateSystem::D1900
                } else {
                    DateSystem::D1900Gregorian
                }
            }
            other => other,
        };
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.full_recalc()
        } else {
            xlcalc_model::workbook::RecalcReport::default()
        }
    }

    pub fn set_date_compat(&mut self, on: bool) -> RecalcReport {
        self.command(Command::Setting, |wb| {
            wb.model.settings.date_compat = on;
            let ds = wb.model.settings.date_system;
            wb.set_date_system_run(ds)
        })
    }

    pub fn set_locale(&mut self, locale: Locale) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_locale_run(locale))
    }

    fn set_locale_run(&mut self, locale: Locale) -> RecalcReport {
        self.model.locale = locale;
        self.model.templates.drop_shapes();
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.full_recalc()
        } else {
            xlcalc_model::workbook::RecalcReport::default()
        }
    }

    pub fn circular_ref(&self) -> Option<CellAddr> {
        if self.calc.state.circ_iterating {
            None
        } else {
            self.calc.state.circular_ref.first().copied()
        }
    }

    pub fn set_iteration(
        &mut self,
        enabled: bool,
        max_iter: Option<u32>,
        max_change: Option<f64>,
    ) -> RecalcReport {
        self.command(Command::Setting, |wb| {
            wb.set_iteration_run(enabled, max_iter, max_change)
        })
    }

    fn set_iteration_run(
        &mut self,
        enabled: bool,
        max_iter: Option<u32>,
        max_change: Option<f64>,
    ) -> RecalcReport {
        let mut report = self.set_iteration_enabled(enabled);
        if let Some(n) = max_iter {
            let r = self.set_max_iterations(n);
            report.evaluations += r.evaluations;
            report.add_sheets(&r);
            report.changed.extend(r.changed);
            report.circular = r.circular;
        }
        if let Some(x) = max_change {
            let r = self.set_max_change(x);
            report.evaluations += r.evaluations;
            report.add_sheets(&r);
            report.changed.extend(r.changed);
            report.circular = r.circular;
        }
        report
    }

    fn iteration_step(&mut self) -> RecalcReport {
        if self.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
            return xlcalc_model::workbook::RecalcReport::default();
        }

        let had_cycles = !self.calc.state.circular.is_empty();
        let report = self.recalc_applied();
        if self
            .model
            .after_skipped(had_cycles || !self.calc.state.circular.is_empty())
        {
            self.calc.notes.no_after = true;
        }
        report
    }

    pub fn set_iteration_enabled(&mut self, enabled: bool) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_iteration_enabled_run(enabled))
    }

    fn set_iteration_enabled_run(&mut self, enabled: bool) -> RecalcReport {
        self.model.settings.iteration = enabled;

        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.calc.state.circ_iterating = enabled;
        }
        self.iteration_step()
    }

    pub fn set_max_iterations(&mut self, n: u32) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_max_iterations_run(n))
    }

    fn set_max_iterations_run(&mut self, n: u32) -> RecalcReport {
        self.model.settings.max_iterations = n.min(32_767);
        self.iteration_step()
    }

    pub fn set_max_change(&mut self, x: f64) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_max_change_run(x))
    }

    fn set_max_change_run(&mut self, x: f64) -> RecalcReport {
        if x.is_nan() {
            return xlcalc_model::workbook::RecalcReport::default();
        }
        self.model.settings.max_change = x;
        self.iteration_step()
    }

    pub fn calculate(&mut self) -> RecalcReport {
        self.command(Command::Calculate, Workbook::recalc_applied)
    }

    pub fn recalc(&mut self) -> RecalcReport {
        self.command(Command::Calculate, |wb| wb.recalc_run())
    }

    pub fn recalc_before_save(&mut self) -> RecalcReport {
        self.calc.state.no_empty_call = true;
        let r = self.recalc();
        self.calc.state.no_empty_call = false;
        r
    }

    pub(crate) fn recalc_run(&mut self) -> RecalcReport {
        self.manual_walk(Workbook::recalc_tables_applied)
    }

    fn manual_walk(&mut self, f: impl FnOnce(&mut Workbook) -> RecalcReport) -> RecalcReport {
        let was = std::mem::replace(
            &mut self.calc.state.manual_walk,
            self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual
                && self.calc.state.cmd_manual,
        );
        let r = f(self);
        self.calc.state.manual_walk = was;
        r
    }

    pub fn calculate_sheet(&mut self, sheet: SheetId) -> RecalcReport {
        self.command(Command::CalculateSheet, |wb| {
            let ids: Vec<FormulaId> = wb
                .model
                .formula_ids()
                .filter(|&f| wb.model.formula(f).addr.sheet == sheet)
                .collect();
            let mut cells = Vec::new();

            let stale = |wb: &Workbook, fid: FormulaId| {
                let f = wb.model.formula(fid);
                !wb.model.settings.iteration
                    && wb.calc.state.circular.contains(&fid)
                    && !f.precedents.iter().any(|p| {
                        let (s, r, c) = match p {
                            Prec::Cell(s, r, c) => (*s, *r, *c),
                            _ => return false,
                        };
                        s != f.addr.sheet
                            && wb
                                .model
                                .formula_at(CellAddr::new(s, r, c))
                                .is_some_and(|g| wb.calc.state.circular.contains(&g))
                    })
            };
            let mut left_alone = false;
            for fid in ids {
                left_alone |= stale(wb, fid);
                if !stale(wb, fid)
                    && (wb.calc.state.volatile.contains(&fid)
                        || wb.calc.state.host_volatile.contains(&fid)
                        || wb.model.hot(fid).dirty
                        || wb.calc.state.circular.contains(&fid))
                {
                    calc::mark_dirty(&mut wb.book_mut(), fid);
                    cells.push(wb.model.formula(fid).addr);
                }
            }
            let mut report = calc::recalc_sheet_bounded(&mut wb.book_mut(), sheet, &cells);

            let done: Vec<FormulaId> = wb
                .calc
                .state
                .entered
                .iter()
                .copied()
                .filter(|&g| {
                    wb.model
                        .formulas
                        .get(g as usize)
                        .and_then(|f| f.as_ref())
                        .is_some_and(|f| f.addr.sheet == sheet)
                })
                .collect();
            wb.calc.state.settled.extend(done);

            if left_alone && !report.sheets.contains(&sheet) {
                report.sheets.push(sheet);
                if wb.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
                    wb.calc.notes.calculated(&[sheet]);
                }
            }
            if wb.model.settings.mode != xlcalc_model::workbook::CalcMode::Automatic {
                wb.calc.notes.calculated(&report.sheets);
            }
            let outside = wb
                .calc
                .state
                .volatile
                .iter()
                .chain(wb.calc.state.host_volatile.iter())
                .any(|&f| wb.model.formula(f).addr.sheet != sheet);
            wb.calc.state.sheet_calc_pending = outside;
            wb.calc.state.load_pending = None;
            report
        })
    }

    pub fn calculate_range(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            return self.command(Command::Calculate, Workbook::recalc_applied);
        }
        self.command(Command::CalculateRange, |wb| {
            let cells: Vec<CellAddr> = wb
                .model
                .formula_ids()
                .filter(|&f| {
                    let a = wb.model.formula(f).addr;
                    a.sheet == sheet
                        && rect.contains(a.row, a.col)
                        && !wb.calc.state.circular.contains(&f)
                })
                .map(|f| wb.model.formula(f).addr)
                .collect();
            for &a in &cells {
                if let Some(f) = wb.model.formula_at(a) {
                    calc::mark_dirty(&mut wb.book_mut(), f);
                }
            }

            let mut readers = Vec::new();
            wb.calc.graph.dependents_of_rect(sheet, &rect, &mut readers);
            for fid in readers {
                calc::mark_dirty(&mut wb.book_mut(), fid);
            }
            wb.silently(|wb| calc::recalc_only(&mut wb.book_mut(), &cells))
        })
    }

    pub fn dirty_range(&mut self, sheet: SheetId, rect: Rect) -> RecalcReport {
        let auto = self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic;
        self.command(Command::Calculate, |wb| {
            let ids: Vec<FormulaId> = wb
                .model
                .formula_ids()
                .filter(|&f| {
                    let a = wb.model.formula(f).addr;
                    a.sheet == sheet && rect.contains(a.row, a.col)
                })
                .collect();
            for fid in ids {
                calc::mark_dirty(&mut wb.book_mut(), fid);
            }

            let mut readers = Vec::new();
            wb.calc.graph.dependents_of_rect(sheet, &rect, &mut readers);
            for fid in readers {
                calc::mark_dirty(&mut wb.book_mut(), fid);
            }
            if auto {
                wb.recalc_run()
            } else {
                xlcalc_model::workbook::RecalcReport::default()
            }
        })
    }

    pub fn full_recalc(&mut self) -> RecalcReport {
        self.command(Command::Calculate, |wb| wb.full_recalc_run())
    }

    fn full_recalc_run(&mut self) -> RecalcReport {
        if !calc::mark_all_dirty(&mut self.book_mut()) {
            let ids: Vec<FormulaId> = self.model.formula_ids().collect();
            for fid in ids {
                calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
        let r = self.manual_walk(Workbook::recalc_tables_applied);
        self.calc.state.stuck_pending = calc::stuck_active(self.book());
        r
    }

    pub fn calc_pending(&self) -> bool {
        self.calc.state.stuck_pending || self.entered_pending()
    }

    fn entered_pending(&self) -> bool {
        self.model.settings.mode == xlcalc_model::workbook::CalcMode::Manual
            && self.calc.state.entered.iter().any(|g| {
                self.model
                    .formulas
                    .get(*g as usize)
                    .is_some_and(|f| f.is_some())
                    && !self.calc.state.settled.contains(g)
            })
    }

    pub fn rebuild(&mut self) -> RecalcReport {
        self.command(Command::Calculate, |wb| wb.rebuild_run())
    }

    fn rebuild_run(&mut self) -> RecalcReport {
        self.calc.graph = self.calc.graph.fresh();
        self.calc.state.volatile.clear();
        self.model.clear_volatile();
        let ids: Vec<FormulaId> = self.model.formula_ids().collect();
        for &fid in &ids {
            self.model.formula_mut(fid).precedents.clear();
            self.link_formula(fid);
        }
        self.full_recalc()
    }
}
impl Workbook {
    pub fn set_semiautomatic(&mut self) -> RecalcReport {
        self.command(Command::Setting, |wb| wb.set_semiautomatic_run())
    }

    fn set_semiautomatic_run(&mut self) -> RecalcReport {
        self.model.settings.mode = xlcalc_model::workbook::CalcMode::Automatic;
        self.model.settings.except_tables = true;
        self.recalc_applied()
    }
}
