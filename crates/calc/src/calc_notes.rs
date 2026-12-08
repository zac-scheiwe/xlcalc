use xlcalc_core::address::{Rect, SheetId};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Notice {
    Changed { sheet: SheetId, areas: Vec<Rect> },

    ChangedAsOne { sheet: SheetId, areas: Vec<Rect> },

    Calculated { sheets: Vec<SheetId> },

    AfterCalculate,

    SheetAdded(SheetId),

    SheetActivated { sheet: SheetId, previous: SheetId },

    SheetDeleting(SheetId),

    SheetMoved(SheetId),

    SelectionChanged { sheet: SheetId, areas: Vec<Rect> },
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Command {
    Entry,

    ArrayEntry,

    ClearContents,

    Clear,

    ClearFormats,

    Format,

    Insert,

    Delete,

    Copy,

    Cut,

    PasteSpecial,

    Fill,

    DataSeries,

    Sort,

    Atp,

    Pivot,

    Scenario,

    Replace,

    RemoveDuplicates,

    TextToColumns,

    Subtotal,

    Merge,

    TableAdd,

    Table,

    TableResize,

    DataTable,

    GoalSeek,

    View,

    Name,

    Control,

    Calculate,

    CalculateSheet,

    CalculateRange,

    Setting,

    AddSheet,

    CopySheet,

    RenameSheet,

    MoveSheet,

    DeleteSheet,

    ActivateSheet,
}

#[derive(Default)]
pub struct Notes {
    pub log: Vec<Notice>,

    pub depth: u32,

    pub slot: Vec<Notice>,

    pub early: Vec<(usize, Notice)>,

    pub passes: Vec<Pass>,

    pub partial: Vec<SheetId>,

    pub pending: Vec<SheetId>,

    pub active: Option<SheetId>,

    pub no_after: bool,

    pub change_late: bool,
}

#[derive(Clone, Debug, Default)]
pub struct Pass {
    pub sheets: Vec<SheetId>,
    pub silent: bool,

    pub after: bool,
}

impl Notes {
    pub fn idle(&self) -> bool {
        self.depth == 0 && self.slot.is_empty() && self.passes.is_empty() && self.partial.is_empty()
    }

    pub fn forget_calculated(&mut self, sheet: SheetId) {
        for p in &mut self.passes {
            p.sheets.retain(|&s| s != sheet);
        }
    }

    pub fn pass(&mut self, sheets: &[SheetId], silent: bool) {
        if self.depth == 0 {
            return;
        }
        let mut all = std::mem::take(&mut self.partial);
        add_new(&mut all, sheets);
        self.passes.push(Pass {
            sheets: all,
            silent,
            after: false,
        });
    }

    pub fn queue_after(&mut self) {
        if let Some(p) = self.passes.last_mut() {
            p.after = true;
        }
    }

    pub fn calculated(&mut self, sheets: &[SheetId]) {
        if self.depth == 0 {
            return;
        }
        match self.passes.last_mut() {
            Some(p) => add_new(&mut p.sheets, sheets),
            None => add_new(&mut self.partial, sheets),
        }
    }

    pub fn close_partial(&mut self) {
        if !self.partial.is_empty() && self.passes.is_empty() {
            let sheets = std::mem::take(&mut self.partial);
            self.passes.push(Pass {
                sheets,
                silent: false,
                after: false,
            });
        }
        self.partial.clear();
    }

    pub fn clear(&mut self) {
        self.slot.clear();
        self.early.clear();
        self.passes.clear();
        self.partial.clear();
        self.active = None;
        self.no_after = false;
        self.change_late = false;
    }
}

pub fn add_new(to: &mut Vec<SheetId>, more: &[SheetId]) {
    for &s in more {
        if !to.contains(&s) {
            to.push(s);
        }
    }
}
