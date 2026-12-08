use crate::Workbook;
use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;

impl Workbook {
    pub fn seed_value(&mut self, addr: CellAddr, v: Value) -> bool {
        match self.model.formula_at(addr) {
            Some(fid) => {
                self.model.formula_mut(fid).value = v;
                true
            }
            None => false,
        }
    }

    pub fn restore_saved_value(&mut self, addr: CellAddr, v: Value) -> bool {
        match self.model.formula_at(addr) {
            Some(fid) => self.restore_saved_results(vec![(fid, v)]) == 1,
            None => false,
        }
    }

    pub fn open_like_excel(
        &mut self,
        saved: &[(CellAddr, Value)],
        blank: &[CellAddr],
        recalc: &[CellAddr],
    ) {
        let saved: Vec<_> = saved
            .iter()
            .filter_map(|(a, v)| Some((self.model.formula_at(*a)?, v.clone())))
            .collect();
        self.open_like_excel_run(&saved, blank, recalc);
    }

    pub fn host_volatile_cells(&self) -> Vec<CellAddr> {
        let mut cells: Vec<CellAddr> = self
            .calc
            .state
            .host_volatile
            .iter()
            .map(|&f| self.model.formula(f).addr)
            .collect();
        cells.sort_unstable();
        cells
    }

    pub fn is_idle(&self) -> bool {
        self.ops_idle() && self.calc.notes.idle()
    }

    pub fn set_fixed_now(&mut self, now: Option<f64>) {
        self.calc.state.fixed_now = now;
    }

    pub fn is_formula_entry(&self, text: &str) -> bool {
        matches!(
            xlcalc_fnlib::input::interpret(text, &self.book().input_env()),
            xlcalc_fnlib::input::Entered::Formula(_)
        )
    }
}
