use xlcalc_calc::host::{FunctionHost, RtdSource};

use crate::workbook::Workbook;
use xlcalc_core::Value;
impl Workbook {
    pub fn function_host(&self) -> Option<&std::sync::Arc<dyn FunctionHost>> {
        self.calc.function_host.as_ref()
    }

    pub fn set_rtd_source(&mut self, source: Option<std::sync::Arc<dyn RtdSource>>) {
        self.calc.rtd_source = source;
    }

    pub fn renew_function_host(&mut self, host: std::sync::Arc<dyn FunctionHost>) {
        self.calc.function_host = Some(host);
        self.calc.host_epoch = self.calc.host_epoch.wrapping_add(1);
    }

    pub fn set_function_host(&mut self, host: Option<std::sync::Arc<dyn FunctionHost>>) {
        let old = std::mem::replace(&mut self.calc.function_host, host);
        self.calc.host_epoch = self.calc.host_epoch.wrapping_add(1);
        let has = |h: &Option<std::sync::Arc<dyn FunctionHost>>, k: &str| {
            h.as_ref().is_some_and(|h| h.signature(k).is_some())
        };
        let keys: Vec<xlcalc_core::Text> = self
            .calc
            .graph
            .name_keys()
            .filter(|k| has(&old, k) || has(&self.calc.function_host, k))
            .cloned()
            .collect();
        let mut deps = Vec::new();
        for k in keys {
            self.calc.graph.dependents_of_name(&k, &mut deps);
        }
        deps.sort_unstable();
        deps.dedup();
        for fid in deps {
            if self.model.hot(fid).dirty {
                self.calc.state.dirty_list.push(fid);
            } else {
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }

    pub fn dirty_name_errors(&mut self) {
        let keys: Vec<xlcalc_core::Text> = self.calc.graph.name_keys().cloned().collect();
        let mut deps = Vec::new();
        for k in keys {
            self.calc.graph.dependents_of_name(&k, &mut deps);
        }
        deps.sort_unstable();
        deps.dedup();
        for fid in deps {
            let f = self.model.formula(fid);
            let fh = self.model.hot(fid);
            if !matches!(f.value, Value::Error(e) if e == xlcalc_core::XlError::NAME) {
                continue;
            }
            if fh.dirty {
                self.calc.state.dirty_list.push(fid);
            } else {
                xlcalc_calc::calc::mark_dirty(&mut self.book_mut(), fid);
            }
        }
    }
}
