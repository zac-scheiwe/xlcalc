use crate::workbook::Workbook;
use xlcalc_calc::calc;
use xlcalc_core::address::{CellAddr, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::{CalcMode, EditError, FormulaId};
use xlcalc_model::{Built, FirstCalc};

pub struct Loaded {
    pub workbook: Workbook,

    pub refused: Vec<(CellAddr, EditError)>,

    pub refused_names: Vec<(String, EditError)>,

    pub refused_data_tables: Vec<(SheetId, EditError)>,

    pub unfiltered: Vec<SheetId>,

    pub opened_uncalculated: bool,

    pub slicer_files: Vec<xlcalc_model::workbook::slicer_data::SlicerFile>,
}

impl Loaded {
    pub fn adopt_pivots(&mut self, adopt: impl FnOnce(&mut xlcalc_model::workbook::Model)) {
        adopt(&mut self.workbook.model);
        self.workbook.place_pivot_layouts();
    }
}

impl Workbook {
    fn place_pivot_layouts(&mut self) {
        for ti in 0..self.model.pivot_layouts.len() {
            if self.model.pivot_layouts[ti].layout.is_none() {
                xlcalc_pivot::pivot::pivot_place(&mut self.model, ti);
            }
        }
    }

    pub fn from_model(built: Built) -> Loaded {
        let Built {
            model,
            plan,
            next_born,
            range_filters,
            filter_modes,
            data_tables,
            uncached,
            refused,
            refused_names,
            slicer_files,
        } = built;
        let mut wb = Workbook::with_model(model);

        wb.model.file_load = true;
        let book_mode = wb.model.settings.mode;
        wb.model.settings.mode = CalcMode::Manual;
        wb.calc.state.next_born = next_born;
        wb.link_loaded();
        let mut refused_data_tables = Vec::new();
        for t in data_tables {
            let int =
                xlcalc_core::address::Rect::new(t.rect.r0 + 1, t.rect.c0 + 1, t.rect.r1, t.rect.c1);
            let stored: Vec<(CellAddr, Value)> = wb
                .model
                .sheet(t.sheet)
                .map(|sh| {
                    sh.cells
                        .iter_rect(int)
                        .filter_map(|(r, c, e)| match e {
                            xlcalc_model::workbook::Entry::Const(v) => {
                                Some((CellAddr::new(t.sheet, r, c), v.clone()))
                            }
                            _ => None,
                        })
                        .collect()
                })
                .unwrap_or_default();
            match wb.load_data_table(t.sheet, t.rect, t.row_input, t.col_input) {
                Err(e) => refused_data_tables.push((t.sheet, e)),
                Ok(_) => {
                    for (addr, v) in stored {
                        if let Some(fid) = wb.model.formula_at(addr) {
                            wb.model.formula_mut(fid).value = v;
                        }
                    }
                }
            }
        }
        let saved = wb.saved_results(&uncached);
        let macro_saved: Vec<(FormulaId, Value)> = saved
            .iter()
            .filter(|(f, _)| {
                let a = wb.model.formula(*f).addr;
                wb.model.sheet(a.sheet).is_some_and(|s| s.kind.is_macro())
            })
            .cloned()
            .collect();
        wb.full_recalc();
        let mut opened_uncalculated = false;
        match plan.first_calc() {
            FirstCalc::KeepStale { pending } => {
                wb.restore_saved_results(saved);
                if let Some(calc_id) = pending {
                    wb.set_load_pending(calc_id);
                }
            }
            FirstCalc::OpenLikeExcel => {
                wb.set_mode(book_mode);
                opened_uncalculated = true;
                wb.open_like_excel_run(&saved, &plan.uncached_arrays, &plan.always_recalc);
            }
            FirstCalc::Full => {
                wb.set_mode(book_mode);
            }
        }

        if wb.model.sheets().any(|s| s.kind.is_macro()) {
            for (fid, v) in &macro_saved {
                let addr = wb.model.formula(*fid).addr;
                wb.model.xlm_store(addr, v.clone());
            }
        }

        let mut unfiltered = Vec::new();
        for (sheet, file) in &range_filters {
            if !wb.load_range_filter(*sheet, file) {
                unfiltered.push(*sheet);
            }
        }
        for sheet in filter_modes {
            wb.load_filter_mode(sheet);
        }
        wb.model.file_load = false;
        wb.place_pivot_layouts();
        Loaded {
            workbook: wb,
            refused,
            refused_names,
            refused_data_tables,
            unfiltered,
            opened_uncalculated,
            slicer_files,
        }
    }

    fn link_loaded(&mut self) {
        let roots: Vec<_> = self
            .model
            .names
            .iter()
            .map(|d| d.formula.root.clone())
            .collect();
        for root in &roots {
            self.note_hidden_in(root, None);
        }
        let mut ids: Vec<FormulaId> = self.model.formula_ids().collect();
        if !ids
            .windows(2)
            .all(|w| self.model.cold(w[0]).born < self.model.cold(w[1]).born)
        {
            ids.sort_by_key(|&f| self.model.cold(f).born);
        }
        self.calc.state.topo += ids.len() as u64;
        for &fid in &ids {
            let seq = self.chain_top();
            self.model.note_formula_value(fid);
            self.model.hot_mut(fid).seq = seq;
            self.chain_insert(fid);
            self.note_hidden_names(fid);
        }

        self.book_mut().link_formulas(&ids);
    }

    fn saved_results(&self, uncached: &[CellAddr]) -> Vec<(FormulaId, Value)> {
        let skip: rustc_hash::FxHashSet<CellAddr> = uncached.iter().copied().collect();
        self.model
            .formula_ids()
            .filter(|&f| skip.is_empty() || !skip.contains(&self.model.formula(f).addr))
            .map(|f| (f, self.model.formula(f).value.clone()))
            .collect()
    }
}

impl Workbook {
    pub(crate) fn restore_saved_results(&mut self, saved: Vec<(FormulaId, Value)>) -> usize {
        let mut n = 0;
        for (fid, v) in saved {
            if !matches!(self.model.formulas.get(fid as usize), Some(Some(_))) {
                continue;
            }
            let mut f = self.model.formula_mut_quiet(fid);
            if !f.value.is_array() && !v.is_array() {
                f.value = v;
                n += 1;
            }
        }
        n
    }

    pub(crate) fn open_like_excel_run(
        &mut self,
        saved: &[(FormulaId, Value)],
        blank: &[CellAddr],
        recalc: &[CellAddr],
    ) {
        use xlcalc_calc::calc_notes::Command;
        self.command(Command::Calculate, |wb| {
            let volatile: Vec<FormulaId> = wb
                .calc
                .state
                .volatile
                .iter()
                .chain(&wb.calc.state.host_volatile)
                .copied()
                .collect();
            for fid in volatile {
                calc::mark_dirty(&mut wb.book_mut(), fid);
            }
            for &addr in recalc {
                if let Some(fid) = wb.model.formula_at(addr) {
                    calc::mark_dirty(&mut wb.book_mut(), fid);
                }
            }
            let names: Vec<String> = wb
                .model
                .names
                .iter()
                .filter(|d| d.formula.volatile)
                .map(|d| xlcalc_core::text::name_key(&d.name))
                .collect();
            let mut users = Vec::new();
            for key in names {
                users.clear();
                wb.calc.graph.dependents_of_name(&key, &mut users);
                for fid in users.clone() {
                    calc::mark_dirty(&mut wb.book_mut(), fid);
                }
            }
            let calculated: rustc_hash::FxHashSet<FormulaId> = wb
                .model
                .formula_ids()
                .filter(|&f| wb.model.hot(f).dirty)
                .collect();
            let blank = blank
                .iter()
                .filter_map(|a| Some((wb.model.formula_at(*a)?, Value::from(""))))
                .collect::<Vec<_>>();
            for (fid, v) in saved.iter().cloned().chain(blank) {
                if !calculated.contains(&fid) {
                    let mut f = wb.model.formula_mut(fid);
                    if !f.value.is_array() && !v.is_array() {
                        f.value = v;
                    }
                }
            }
            wb.recalc_with_applied(true)
        });
    }
}
