use crate::workbook::Workbook;
use std::sync::Arc;
use xlcalc_calc::calc_notes::Command;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_formula::formula::{Formula, Node, SheetRef};
use xlcalc_model::datatable::*;
use xlcalc_model::workbook::RecalcReport;
use xlcalc_model::workbook::{CalcMode, EditError};

impl Workbook {
    pub fn add_data_table(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        row_input: Option<CellAddr>,
        col_input: Option<CellAddr>,
    ) -> Result<RecalcReport, EditError> {
        let cell = |a: Option<CellAddr>| a.map(TableInput::Cell);
        self.load_data_table(sheet, rect, cell(row_input), cell(col_input))
    }

    pub fn load_data_table(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        row_input: Option<TableInput>,
        col_input: Option<TableInput>,
    ) -> Result<RecalcReport, EditError> {
        self.command(Command::DataTable, |wb| {
            wb.note_changed(sheet, &[rect]);
            wb.add_data_table_run(sheet, rect, row_input, col_input)
        })
    }

    fn add_data_table_run(
        &mut self,
        sheet: SheetId,
        rect: Rect,
        row_input: Option<TableInput>,
        col_input: Option<TableInput>,
    ) -> Result<RecalcReport, EditError> {
        if self.model.sheet(sheet).is_none() {
            return Err(EditError::NoSuchSheet);
        }
        if rect.rows() < 2 || rect.cols() < 2 {
            return Err(EditError::Compile("This selection isn't valid.".into()));
        }

        if rect.cell_count() > 1 << 20 {
            return Err(EditError::Compile("This selection isn't valid.".into()));
        }
        let both = row_input.is_some() && col_input.is_some();
        if row_input.is_none() && col_input.is_none() {
            return Err(EditError::Compile(INPUT_ERROR.into()));
        }
        for input in [row_input, col_input].into_iter().flatten() {
            let TableInput::Cell(a) = input else {
                continue;
            };
            let corner = a.row == rect.r0 && a.col == rect.c0;
            if a.sheet != sheet || (rect.contains(a.row, a.col) && (both || !corner)) {
                return Err(EditError::Compile(INPUT_ERROR.into()));
            }
        }

        let int = Rect::new(rect.r0 + 1, rect.c0 + 1, rect.r1, rect.c1);
        let inner: Vec<Rect> = self
            .model
            .array_blocks(sheet)
            .into_iter()
            .map(|(_, b)| b)
            .filter(|b| b.intersects(&int))
            .collect();
        if inner.iter().any(|b| b.intersection(&int) != Some(*b)) {
            return Err(xlcalc_model::cse_model::part_of_array());
        }
        if self.model.merge_intersects(sheet, &int) {
            return Err(EditError::Compile(
                "This selection isn't valid. Make sure the copy and paste areas don't overlap                  unless they are the same size and shape."
                    .into(),
            ));
        }

        let mut doomed = Vec::new();
        for (i, t) in self.model.data_tables.iter().enumerate() {
            let old = t.interior();
            if t.sheet != sheet || !old.intersects(&int) {
                continue;
            }
            if int.intersection(&old) == Some(old) {
                doomed.push(i);
            } else {
                return Err(EditError::Compile(PART_ERROR.into()));
            }
        }
        for i in doomed.into_iter().rev() {
            self.model.data_tables.remove(i);
        }
        for b in inner {
            self.clear_range(sheet, b)?;
        }
        self.model.data_tables.push(DataTable {
            sheet,
            rect,
            dirty: true,
        });
        for r in int.r0..=int.r1 {
            for c in int.c0..=int.c1 {
                let host = CellAddr::new(sheet, r, c);
                let at = |r, c| CellAddr::new(sheet, r, c);
                let input = |a: Option<TableInput>| match a {
                    Some(TableInput::Cell(a)) => rel(a, host),
                    Some(TableInput::Deleted) => Node::DeadRef(SheetRef::Current),
                    None => Node::Missing,
                };
                let (model, h1, h2) = if both {
                    (at(rect.r0, rect.c0), at(rect.r0, c), Some(at(r, rect.c0)))
                } else if col_input.is_some() {
                    (at(rect.r0, c), at(r, rect.c0), None)
                } else {
                    (at(r, rect.c0), at(rect.r0, c), None)
                };
                let root = Node::Func {
                    id: table_id(),
                    args: vec![
                        input(row_input),
                        input(col_input),
                        rel(model, host),
                        rel(h1, host),
                        h2.map_or(Node::Missing, |h| rel(h, host)),
                    ],
                };
                let text = self.book().print_node(&root, host);
                self.set_compiled_formula(
                    host,
                    Arc::new(Formula {
                        root,
                        volatile: false,
                        dynamic: Default::default(),
                        summary: Default::default(),
                    }),
                    text,
                );
                self.model.data_tables.last_mut().unwrap().dirty = true;
            }
        }
        if self.model.settings.mode == CalcMode::Automatic {
            Ok(self.recalc_applied())
        } else {
            Ok(RecalcReport::default())
        }
    }
}
