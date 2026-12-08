use xlcalc_core::address::CellAddr;
use xlcalc_core::Value;
impl crate::host::BookRef<'_> {
    pub fn scenario_text(&self, addr: CellAddr) -> String {
        match self.value(addr) {
            Value::Number(n) => xlcalc_core::number::format_general(n),
            Value::Text(t) => t.to_string(),
            Value::Bool(true) => "TRUE".into(),
            Value::Bool(false) => "FALSE".into(),
            _ => String::new(),
        }
    }
}
