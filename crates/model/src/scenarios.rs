use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::Value;

pub const MAX_CHANGING_CELLS: usize = 32;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ScenarioCell {
    pub row: u32,

    pub col: u32,

    pub value: String,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Scenario {
    pub name: String,

    pub locked: bool,

    pub hidden: bool,

    pub user: String,

    pub comment: String,

    pub cells: Vec<ScenarioCell>,

    pub areas: Vec<Rect>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SheetScenarios {
    pub list: Vec<Scenario>,

    pub current: Option<u32>,

    pub show: Option<u32>,

    pub sqref: Option<String>,
}
impl SheetScenarios {
    pub fn position(&self, name: &str) -> Option<usize> {
        self.list
            .iter()
            .position(|s| xlcalc_core::text::eq_ordinal_ci(&s.name, name))
    }
}
impl crate::doc::DocData {
    pub fn scenarios(&self, sheet: SheetId) -> Option<&SheetScenarios> {
        self.scenarios.get(&sheet)
    }

    pub fn scenarios_mut(&mut self, sheet: SheetId) -> &mut SheetScenarios {
        self.scenarios.entry(sheet).or_default()
    }

    pub fn set_scenarios(&mut self, sheet: SheetId, s: SheetScenarios) {
        if s.list.is_empty() {
            self.scenarios.remove(&sheet);
        } else {
            self.scenarios.insert(sheet, s);
        }
    }
}
impl crate::doc::DocData {
    pub fn drop_sheet_scenarios(&mut self, sheet: SheetId) {
        self.scenarios.remove(&sheet);
    }

    pub fn copy_sheet_scenarios(&mut self, src: SheetId, new: SheetId) {
        if let Some(s) = self.scenarios.get(&src).cloned() {
            self.scenarios.insert(new, s);
        }
    }
}

#[derive(Clone, Debug)]
pub struct ScenarioSummary {
    pub cells: Vec<(u32, u32)>,

    pub current: Vec<Value>,

    pub values: Vec<Vec<Value>>,

    pub current_results: Vec<Value>,

    pub results: Vec<Vec<Value>>,
}

#[derive(Clone, Debug)]
pub struct ScenarioPivot {
    pub fields: Vec<String>,

    pub names: Vec<String>,

    pub records: Vec<(Vec<usize>, Vec<Value>)>,
}

pub fn scenario_field_name(sc: &Scenario) -> String {
    let cell = |r: u32, c: u32| format!("${}${}", xlcalc_core::address::col_to_letters(c), r + 1);
    let areas: Vec<Rect> = if sc.areas.is_empty() {
        let rows = sc.cells.iter().map(|c| c.row);
        let cols = sc.cells.iter().map(|c| c.col);
        match (
            rows.clone().min(),
            rows.max(),
            cols.clone().min(),
            cols.max(),
        ) {
            (Some(r0), Some(r1), Some(c0), Some(c1)) => vec![Rect::new(r0, c0, r1, c1)],
            _ => Vec::new(),
        }
    } else {
        sc.areas.clone()
    };
    let addr: Vec<String> = areas
        .iter()
        .map(|r| {
            if r.r0 == r.r1 && r.c0 == r.c1 {
                cell(r.r0, r.c0)
            } else {
                format!("{}:{}", cell(r.r0, r.c0), cell(r.r1, r.c1))
            }
        })
        .collect();
    let mut name = format!("{} by", addr.join(","));
    if !sc.user.is_empty() {
        name.push(' ');
        name.push_str(&sc.user);
    }
    name
}

pub fn cells_of(r: Rect) -> impl Iterator<Item = (u32, u32)> {
    (r.r0..=r.r1).flat_map(move |row| (r.c0..=r.c1).map(move |col| (row, col)))
}
