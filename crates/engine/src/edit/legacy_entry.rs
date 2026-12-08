use crate::op::notice;
use crate::workbook::Workbook;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::CellAddr;
use xlcalc_fnlib::input;
use xlcalc_fnlib::input::Entered;
use xlcalc_model::legacy::{legacy_to_dynamic_in, LegacyEnv};
use xlcalc_model::workbook::EditError;
use xlcalc_model::workbook::RecalcReport;

impl Workbook {
    pub fn set_legacy_input(
        &mut self,
        addr: CellAddr,
        input: &str,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::Entry, |wb| {
            wb.note_changed(addr.sheet, &[notice::cell(addr)]);
            wb.set_legacy_input_run(addr, input)
        })
    }

    fn set_legacy_input_run(
        &mut self,
        addr: CellAddr,
        input: &str,
    ) -> Result<RecalcReport, EditError> {
        match input::interpret(input, &self.book().input_env()) {
            Entered::Formula(text)
                if text.starts_with('=') || text.trim_matches(' ').is_empty() =>
            {
                Err(EditError::Parse(xlcalc_parser::ParseError {
                    pos: 0,
                    message: "empty or doubled equals sign".into(),
                }))
            }
            Entered::Formula(text) => {
                let text = xlcalc_parser::r1c1::rewrite(&text, addr.row, addr.col).unwrap_or(text);
                let da = legacy_to_dynamic_in(&self.model, LegacyEnv::at(&self.model, addr), &text);
                self.cmd.legacy_entry = true;
                let r = self.set_input(addr, &da);
                self.cmd.legacy_entry = false;
                r
            }
            _ => self.set_input(addr, input),
        }
    }
}
