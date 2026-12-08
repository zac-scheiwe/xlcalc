use crate::host::BookMut;
use xlcalc_core::address::SheetId;

#[derive(Default)]
pub struct Passes {
    pub notifying: bool,

    pub silent: u32,

    pub internal: u32,

    pub merge: u32,
    pub merged: bool,
}
impl BookMut<'_> {
    pub fn note_pass(&mut self, sheets: &[SheetId]) {
        if self.calc.passes.internal > 0 {
            return;
        }
        if self.calc.passes.merge > 0 && self.calc.passes.merged {
            self.calc.notes.calculated(sheets);
            return;
        }
        self.calc.passes.merged = self.calc.passes.merge > 0;
        let silent = self.calc.passes.silent > 0;
        if self
            .model
            .after_skipped(!self.calc.state.circular.is_empty())
        {
            self.calc.notes.no_after = true;
        }
        self.calc.notes.pass(sheets, silent);
    }

    pub fn one_pass<R>(&mut self, f: impl FnOnce(&mut BookMut<'_>) -> R) -> R {
        if self.calc.passes.merge == 0 {
            self.calc.passes.merged = false;
        }
        self.calc.passes.merge += 1;
        let r = f(self);
        self.calc.passes.merge -= 1;
        r
    }

    pub fn bookkeeping(&self) -> bool {
        self.book().bookkeeping()
    }
}
impl crate::host::BookRef<'_> {
    pub fn bookkeeping(&self) -> bool {
        self.calc.passes.internal > 0
    }
}
