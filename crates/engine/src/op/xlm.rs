use xlcalc_core::address::CellAddr;

use xlcalc_calc::xlm::XlmInfoAsk;

use crate::workbook::Workbook;
use xlcalc_core::Value;
impl Workbook {
    pub fn xlm_info_take(&mut self) -> Vec<XlmInfoAsk> {
        self.calc
            .xlm_info
            .get_mut()
            .map(|st| std::mem::take(&mut st.asked))
            .unwrap_or_default()
    }

    pub fn xlm_info_answer(&mut self, answers: Vec<(XlmInfoAsk, Value)>) {
        let mut hosts = Vec::new();
        if let Ok(st) = self.calc.xlm_info.get_mut() {
            for (a, v) in answers {
                if !hosts.contains(&a.host) {
                    hosts.push(a.host);
                }
                st.answers.insert(a.key, v);
            }
        }
        for &h in &hosts {
            if let Some(fid) = self.model.formula_at(h) {
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
        if self.model.settings.mode == xlcalc_model::workbook::CalcMode::Automatic {
            self.recalc_applied();
        } else {
            xlcalc_calc::calc::recalc_only(&mut self.book_mut(), &hosts);
        }
    }

    pub fn xlm_info_forget(&mut self) {
        if let Ok(st) = self.calc.xlm_info.get_mut() {
            st.answers.clear();
            st.asked.clear();
        }
    }
}

impl Workbook {
    pub fn xlm_write_value(&mut self, addr: CellAddr, v: Value) -> bool {
        let block = self.model.array_at(addr).map(|b| b.0);
        let Some(fid) = block.or_else(|| self.model.formula_at(addr)) else {
            self.set_value(addr, v);
            return true;
        };
        let v = if v.is_blank() {
            Value::Error(xlcalc_core::XlError::NA)
        } else {
            v
        };
        let mut f = self.model.formula_mut(fid);
        match (f.spill, &mut f.value) {
            (Some(rect), Value::Array(a)) if rect.contains(addr.row, addr.col) => {
                let i = (addr.row - rect.r0) * a.cols + (addr.col - rect.c0);
                std::sync::Arc::make_mut(a).data[i as usize] = v;
            }
            _ => f.value = v,
        }
        false
    }

    pub(crate) fn xlm_apply_pending(&mut self) {
        let writes = self
            .calc
            .xlm_pending
            .get_mut()
            .map(|p| p.take_writes())
            .unwrap_or_default();
        for (a, v) in writes {
            if format!("{:?}", self.book().value(a)) != format!("{:?}", v) {
                self.xlm_write_value(a, v);
            }
        }
        let names = self
            .calc
            .xlm_pending
            .get_mut()
            .map(|p| p.take_names())
            .unwrap_or_default();
        for (sheet, name, text) in names {
            let _ = self.define_name(&name, &text, Some(sheet));
        }
    }
}
