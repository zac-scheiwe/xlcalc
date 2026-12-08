use xlcalc::Workbook;
use xlcalc_calc::calc_notes::Notice;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_core::datetime::DateSystem;
use xlcalc_model::workbook::{CalcMode, EditError, SheetKind, SheetState};
use xlcalc_variant::{HResult, ObjectId, SafeArray, VarType, Variant};

use crate::addr::{parse_areas_text, parse_range_text};
use crate::app::{unsupported, Application, BookId, Mode, Object, SheetsKind, SortOwner};
use crate::conv::{command_number, is_missing, sfix, Args};
use crate::error::OmError;
use crate::panes::Lines;
use crate::typelib::{InvokeKind, Member};
use xlcalc_pivot::slicer::BUILTIN_LISTS;

#[derive(Clone)]
struct NameEntry {
    shown: String,
    bare: String,
    scope: Option<SheetId>,
}

const BAD_NAME: &str = "The syntax of this name isn't correct.\n\nVerify that the name:\n\t-Starts with a letter or underscore (_)\n\t-Doesn't include a space or character that isn't allowed\n\t-Doesn't conflict with an existing name in the workbook.";

pub(crate) fn formula_refusal(text: &str) -> OmError {
    let t = text.trim_end();
    let msg = if t.ends_with(['+', '-', '*', '/', '^', '&', '=', '<', '>']) {
        "This is an incomplete formula. It has an operator, like + or -, not followed by an operand. Try one of the following:\n\n\u{2022} Add the missing operand to the formula, or delete the extra operator.\n\u{2022} If this isn't a formula, don't use an equal sign (\"=\") or a minus sign (\"-\") at the start of the text, or precede it with a single quote (')."
    } else {
        "There's a problem with this formula.\n\nNot trying to type a formula?\nWhen the first character is an equal (\"=\") or minus (\"-\") sign, Excel thinks it's a formula:\n\n\u{2022} you type:   =1+1, cell shows:   2\n\nTo get around this, type an apostrophe ( ' ) first:\n\n\u{2022} you type:   '=1+1, cell shows:   =1+1"
    };
    let mut e = OmError::app_defined_with(msg);
    e.error_info = true;
    e
}

pub(crate) fn edit_error(e: EditError) -> OmError {
    let detail = e.to_string();
    match e {
        EditError::BadName(_) => OmError::app_defined_with(BAD_NAME),
        EditError::OutOfScope(what) => OmError::app_defined_with(&format!("out of scope: {what}")),
        _ => OmError::app_defined(),
    }
    .with_detail(detail)
}

pub(crate) fn whole_sheet(grid: crate::addr::Grid) -> Rect {
    Rect::new(0, 0, grid.rows() - 1, grid.cols() - 1)
}

impl Application<'_> {
    pub(crate) fn alloc_enumerator(&mut self, items: Vec<Variant>) -> Variant {
        match self.alloc(Object::Enumerator(items, 0)) {
            Variant::Dispatch(id) => Variant::Unknown(id),
            other => other,
        }
    }

    fn range_target(
        &self,
        book: BookId,
        sheet: SheetId,
        v: &Variant,
    ) -> Result<(SheetId, Rect), OmError> {
        match v {
            Variant::Bstr(t) => parse_range_text(self.book(book)?.wb.read(), sheet, t)
                .ok_or_else(OmError::app_defined),
            Variant::Dispatch(Some(id)) => match self.arena.get(*id) {
                Some(Object::Range(r)) => self.resolve(r),
                _ => Err(OmError::app_defined()),
            },
            _ => Err(OmError::app_defined()),
        }
    }

    fn range_of_args(
        &mut self,
        book: BookId,
        sheet: SheetId,
        a: &Args,
        own_sheet: bool,
    ) -> Result<Variant, OmError> {
        let first = a.get(0).ok_or_else(OmError::app_defined)?;

        if let (Variant::Bstr(t), None) = (first, a.get(1)) {
            if t.contains([',', ' ', '(']) {
                let (s, rects) = parse_areas_text(self.book(book)?.wb.read(), sheet, t)
                    .ok_or_else(OmError::app_defined)?;
                return self.new_multi(book, s, &rects, Mode::Cells);
            }
        }
        let (s, mut rect) = self.range_target(book, sheet, first)?;

        if own_sheet && s != sheet {
            return Err(OmError::app_defined());
        }
        if let Some(second) = a.get(1) {
            let (s2, r2) = self.range_target(book, sheet, second)?;
            if s2 != s {
                return Err(OmError::app_defined());
            }
            rect = rect.union_bounds(&r2);
        }

        if matches!(first, Variant::Bstr(_)) {
            if let Ok(b) = self.book_mut(book) {
                b.wb.own_mut()?
                    .note_cell_format(xlcalc_core::address::CellAddr::new(s, rect.r0, rect.c0));
            }
        }
        self.new_range(book, s, rect, Mode::Cells)
    }

    fn sheet_range(
        &mut self,
        book: BookId,
        sheet: SheetId,
        mode: Mode,
    ) -> Result<Variant, OmError> {
        self.new_range(book, sheet, whole_sheet(self.grid), mode)
    }

    pub(crate) fn application_member(
        &mut self,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        let put = m.kind == Put;
        let flag = |this: &mut Application, which: &str| -> Result<Variant, OmError> {
            let slot = match which {
                "DisplayAlerts" => &mut this.display_alerts,
                "Visible" => &mut this.visible,
                "EnableEvents" => &mut this.enable_events,
                "AskToUpdateLinks" => &mut this.ask_to_update_links,
                _ => &mut this.screen_updating,
            };
            if put {
                *slot = match &a.put {
                    Some(v) => crate::conv::Args {
                        values: vec![Some(v.clone())],
                        put: None,
                        lcid: a.lcid,
                    }
                    .bool(0)?
                    .unwrap_or(false),
                    None => false,
                };
                if which == "EnableEvents" && *slot {
                    this.release_deferred_changes();
                }
                Ok(Variant::Empty)
            } else {
                Ok(Variant::Bool(*slot))
            }
        };
        match (m.name, m.kind) {
            ("ActiveDialog", Get) => Ok(Variant::Dispatch(None)),
            ("AnswerWizard" | "Dummy101", Get) => Err(OmError::app_defined()),
            ("Dummy22" | "Dummy23" | "FileFind" | "FileSearch", Get) => {
                Err(OmError::exception(0x8000_4001_u32 as i32, None))
            }
            ("Workbooks", Get) => Ok(self.alloc(Object::Workbooks)),
            ("AddIns", Get) => Ok(self.alloc(Object::AddIns)),
            ("AddIns2", Get) => Ok(self.alloc(Object::AddIns2)),
            ("COMAddIns", Get) => Ok(self.alloc(Object::ComAddIns)),
            ("StartupPath", Get) => Ok(Variant::Bstr(
                r"C:\Users\zac\AppData\Roaming\Microsoft\Excel\XLSTART".into(),
            )),
            ("StatusBar", Get) => Ok(match &self.status_bar {
                Some(t) => Variant::Bstr(t.clone()),
                None => Variant::Bool(false),
            }),
            ("StatusBar", Put) => {
                let v = match a.put.as_ref() {
                    Some(Variant::Bool(b)) => if *b { "TRUE" } else { "FALSE" }.to_string(),
                    _ => Application::put_value(a).string(0)?.unwrap_or_default(),
                };
                self.status_bar = Some(v);
                Ok(Variant::Empty)
            }
            ("AltStartupPath", Get) => Ok(Variant::Bstr(String::new())),
            ("LibraryPath", Get) => Ok(Variant::Bstr(crate::addins::LIBRARY.into())),
            ("UserLibraryPath", Get) => Ok(Variant::Bstr(
                r"C:\Users\zac\AppData\Roaming\Microsoft\AddIns\".into(),
            )),
            ("Windows", Get) => Ok(self.alloc(Object::Windows)),
            ("ActiveWindow", Get) => match self.current_window() {
                Some((b, n)) => Ok(self.alloc(Object::Window(b, n))),
                None => Ok(Variant::Dispatch(None)),
            },
            ("DefaultFilePath", Get) => Ok(Variant::Bstr(self.default_file_path.clone())),
            ("DefaultFilePath", Put) => {
                self.default_file_path = Application::put_value(a).string(0)?.unwrap_or_default();
                Ok(Variant::Empty)
            }
            ("CalculateBeforeSave", Get) => Ok(Variant::Bool(self.calculate_before_save)),
            ("CalculateBeforeSave", Put) => {
                self.calculate_before_save = self.put_bool(a)?;
                Ok(Variant::Empty)
            }

            ("CalculationVersion", Get) => Ok(Variant::I4(191_029)),

            ("ActiveWorkbook", Get) => match self.active {
                Some(id) => Ok(self.alloc(Object::Workbook(id))),
                None => Ok(Variant::Dispatch(None)),
            },
            ("ActiveSheet", Get) if self.active.is_none() => Ok(Variant::Dispatch(None)),
            ("ActiveSheet", Get) => {
                let b = self.active_book()?;
                let (id, sheet) = (b.id, b.wb.model().active_sheet());
                Ok(self.sheet_object(id, sheet))
            }
            ("ActiveChart", Get) => {
                let b = self.active_book()?;
                let (id, sheet) = (b.id, b.wb.model().active_sheet());
                Ok(self.active_chart(id, sheet))
            }
            ("Selection", Get) => self.app_selection(),
            ("Goto", Func) => self.app_goto(a),
            ("ActiveCell", Get) => {
                let b = self.active_book()?;
                let (id, sheet) = (b.id, b.wb.model().active_sheet());
                let (r, c) = b.wb.model().active_cell();
                self.new_range(id, sheet, Rect::cell(r, c), Mode::Cells)
            }
            ("Calculate", Func) => {
                self.calculate_linked(false)?;
                Ok(Variant::Bool(true))
            }
            ("CalculateFull", Func) => {
                self.calculate_linked(true)?;
                Ok(Variant::Empty)
            }
            ("CalculateFullRebuild", Func) => {
                self.with_active(|wb| {
                    wb.rebuild();
                })?;
                Ok(Variant::Empty)
            }
            ("Calculation", Get) => {
                let wb = &self.active_book()?.wb;

                Ok(
                    match (wb.model().settings().mode, wb.model().is_semiautomatic()) {
                        (CalcMode::Manual, _) => Variant::I4(-4135),
                        (CalcMode::Automatic, true) => Variant::R8(2.0),
                        (CalcMode::Automatic, false) => Variant::I4(-4105),
                    },
                )
            }

            ("Calculation", Put) if matches!(a.put, Some(Variant::Bstr(_))) => {
                match self.put_f64(a) {
                    Ok(_) => Ok(Variant::Empty),
                    Err(_) => Err(OmError::unable_to_set("Calculation", "Application")),
                }
            }
            ("Calculation", Put) => {
                let mode = self
                    .put_i32(a)
                    .map_err(|_| OmError::unable_to_set("Calculation", "Application"))?;
                self.with_active(|wb| {
                    match mode {
                        -4105 => wb.set_mode(CalcMode::Automatic),
                        2 => wb.set_semiautomatic(),
                        _ => wb.set_mode(CalcMode::Manual),
                    };
                })?;
                Ok(Variant::Empty)
            }
            ("Iteration", Get) => Ok(Variant::Bool(
                self.active_book()?.wb.model().settings().iteration,
            )),
            ("Iteration", Put) => {
                let on = self.put_bool(a)?;
                self.with_active(|wb| {
                    wb.set_iteration_enabled(on);
                })?;
                Ok(Variant::Empty)
            }
            ("MaxIterations", Get) => Ok(Variant::R8(
                self.active_book()?.wb.model().settings().max_iterations as f64,
            )),
            ("MaxIterations", Put) => {
                let x = self
                    .put_f64(a)
                    .map_err(|_| OmError::unable_to_set("MaxIterations", "Application"))?
                    .trunc();
                if !(1.0..=32767.0).contains(&x) {
                    return Err(OmError::unable_to_set("MaxIterations", "Application"));
                }
                self.with_active(|wb| {
                    wb.set_max_iterations(x as u32);
                })?;
                Ok(Variant::Empty)
            }
            ("MaxChange", Get) => Ok(Variant::R8(
                self.active_book()?.wb.model().settings().max_change,
            )),
            ("MaxChange", Put) => {
                let x = self
                    .put_f64(a)
                    .map_err(|_| OmError::unable_to_set("MaxChange", "Application"))?;
                self.with_active(|wb| {
                    wb.set_max_change(x);
                })?;
                Ok(Variant::Empty)
            }
            ("DisplayAlerts", _) => flag(self, "DisplayAlerts"),
            ("AskToUpdateLinks", _) => flag(self, "AskToUpdateLinks"),
            ("ScreenUpdating", _) => flag(self, "ScreenUpdating"),

            ("Visible", _) => flag(self, "Visible"),
            ("EnableEvents", _) => flag(self, "EnableEvents"),

            ("Version", Get) => Ok(Variant::Bstr("16.0".into())),
            ("Build", Get) => Ok(Variant::R8(20527.0)),
            ("OperatingSystem", Get) => Ok(Variant::Bstr("Windows (64-bit) NT 10.00".into())),
            ("Quit", Func) => {
                self.com_shutdown();
                self.quit = true;
                Ok(Variant::Empty)
            }
            ("Range", Get) => {
                let (b, s) = self.active_sheet_ids()?;
                self.range_of_args(b, s, a, false).map_err(|e| {
                    if e.number == 1004 && e.description.is_none() {
                        OmError::app_defined_with("Method 'Range' of object '_Application' failed")
                    } else {
                        e
                    }
                })
            }
            ("Union" | "Intersect", Func | Get) => self.union_intersect(m, a),
            ("CentimetersToPoints" | "InchesToPoints", Func | Get) => {
                let failed = || {
                    OmError::app_defined_with(&format!(
                        "{} method of Application class failed",
                        m.name
                    ))
                };
                let x = match a.get(0) {
                    None => return Ok(Variant::Empty),
                    Some(Variant::Null | Variant::Empty | Variant::Bool(false)) => 0.0,
                    Some(Variant::Bool(true)) => 1.0,
                    Some(Variant::Dispatch(_) | Variant::Array(_) | Variant::Error(_)) => {
                        return Err(failed())
                    }
                    Some(_) => a.f64(0).map_err(|_| failed())?.unwrap_or(0.0),
                };
                Ok(Variant::R8(if m.name == "InchesToPoints" {
                    x * 72.0
                } else {
                    x * 72.0 / 2.54
                }))
            }
            ("GetCustomListNum", Func | Get) => match a.get(0) {
                Some(Variant::Array(_)) => Ok(Variant::Bool(false)),
                _ => Err(OmError::app_defined_with(
                    "GetCustomListNum method of Application class failed",
                )),
            },
            ("ConvertFormula", Func | Get) => self.convert_formula(a),
            (
                "AutoCorrect"
                | "AutoRecover"
                | "ProtectedViewWindows"
                | "Dialogs"
                | "ErrorCheckingOptions",
                Get,
            ) => Ok(self.alloc(Object::Stub(m.name))),
            ("CalculateUntilAsyncQueriesDone", Func) => Ok(Variant::Empty),
            ("Undo", Func) => Err(OmError::app_defined_with(
                "Undo method of Application class failed",
            )),
            ("Cells", Get) => {
                let (b, s) = self.active_sheet_ids()?;
                self.sheet_range(b, s, Mode::Cells)
            }
            ("Rows", Get) => {
                let (b, s) = self.active_sheet_ids()?;
                self.sheet_range(b, s, Mode::Rows)
            }
            ("Columns", Get) => {
                let (b, s) = self.active_sheet_ids()?;
                self.sheet_range(b, s, Mode::Columns)
            }
            ("CustomListCount", Get) => Ok(Variant::R8(
                (BUILTIN_LISTS.len() + self.user_lists.len()) as f64,
            )),
            ("GetCustomListContents", Func) => {
                let n = a.i32(0)?.unwrap_or(0);
                let Some(list) = self.custom_list(n) else {
                    return Ok(Variant::Bool(false));
                };
                Ok(Variant::Array(Box::new(SafeArray {
                    elem: VarType::Variant,
                    bounds: vec![(1, list.len() as u32)],
                    data: list.into_iter().map(Variant::Bstr).collect(),
                })))
            }
            ("AddCustomList", Func) => {
                let Some((_, _, cells)) = a.get(0).and_then(crate::conv::array_cells) else {
                    return Err(unsupported(
                        "AddCustomList with a ListArray that is not an array",
                        m,
                    ));
                };
                let list: Vec<String> = cells
                    .iter()
                    .map(|v| match v {
                        Variant::Bstr(s) => s.clone(),
                        other => Args {
                            values: vec![Some(other.clone())],
                            put: None,
                            lcid: a.lcid,
                        }
                        .string(0)
                        .ok()
                        .flatten()
                        .unwrap_or_default(),
                    })
                    .collect();

                if !self.user_lists.contains(&list)
                    && !BUILTIN_LISTS
                        .iter()
                        .any(|b| b.split(',').eq(list.iter().map(String::as_str)))
                {
                    self.user_lists.push(list);
                    self.share_custom_lists();
                }
                Ok(Variant::Bool(true))
            }
            ("DeleteCustomList", Func) => {
                let n = a.i32(0)?.unwrap_or(0) as usize;

                if n <= BUILTIN_LISTS.len() || n > BUILTIN_LISTS.len() + self.user_lists.len() {
                    return Err(OmError::app_defined());
                }
                self.user_lists.remove(n - BUILTIN_LISTS.len() - 1);
                self.share_custom_lists();
                Ok(Variant::Bool(true))
            }
            ("CutCopyMode", Get) => Ok(match self.clip {
                Some(_) if self.clip_cut => Variant::I4(2),
                Some(_) => Variant::I4(1),
                None => Variant::I4(0),
            }),
            ("CutCopyMode", Put) => {
                self.clip = None;
                self.clip_more.0.clear();
                Ok(Variant::Empty)
            }
            ("Names", Get) => {
                let id = self.active_book()?.id;
                Ok(self.alloc(Object::Names(id, None)))
            }
            (
                "Worksheets"
                | "Sheets"
                | "Charts"
                | "Excel4MacroSheets"
                | "Excel4IntlMacroSheets"
                | "Modules"
                | "DialogSheets",
                Get,
            ) => {
                let id = self.active_book()?.id;
                Ok(self.alloc(Object::Sheets(id, sheets_kind(m.name))))
            }

            ("ThisWorkbook", Get) => {
                let id = self.running.ok_or_else(OmError::app_defined)?;
                Ok(self.alloc(Object::Workbook(id)))
            }

            ("Application" | "Parent", Get) => Ok(Variant::Dispatch(Some(self.handle()))),
            ("Caller", Get) => self.app_caller(),
            ("Volatile", Func) => {
                let on = a.bool(0)?.unwrap_or(true);
                self.app_volatile(on);
                Ok(Variant::Null)
            }
            ("Run", Func) => self.app_run(a),
            ("Evaluate" | "_Evaluate", Func) => self.evaluate_member(None, None, a),
            ("ExecuteExcel4Macro", Func) => self.execute_excel4_macro(a),
            #[cfg(windows)]
            ("RegisterXLL", Func) => self.register_xll(a),
            ("WorksheetFunction", Get) => Ok(self.alloc(Object::WorksheetFunction)),
            ("MultiThreadedCalculation", Get) => Ok(self.alloc(Object::MultiThreadedCalculation)),
            _ => {
                if let Some(r) = self.stored_option(None, m, a) {
                    return r;
                }
                match self.host_member(m, a) {
                    Some(r) => r,
                    None => Err(unsupported("_Application", m)),
                }
            }
        }
    }

    fn active_sheet_ids(&self) -> Result<(BookId, SheetId), OmError> {
        let b = self.active_book()?;
        Ok((b.id, b.wb.model().active_sheet()))
    }

    fn calculate_linked(&mut self, full: bool) -> Result<(), OmError> {
        let id = self.active_book()?.id;
        self.book_mut(id)?;
        let mut changed = false;

        let mut order: Vec<usize> = Vec::new();
        let mut rest: Vec<usize> = (0..self.books.len()).collect();
        while !rest.is_empty() {
            let pos = rest
                .iter()
                .position(|&i| {
                    let Some(links) = self.book_links(i) else {
                        return true;
                    };
                    links
                        .iter()
                        .all(|&s| s == i || order.contains(&s) || !rest.contains(&s))
                })
                .unwrap_or(0);
            order.push(rest.remove(pos));
        }
        for i in order {
            if let crate::app::BookWb::Own(wb) = &mut self.books[i].wb {
                if full {
                    wb.full_recalc();
                } else {
                    wb.recalc();
                }
            }
            changed |= self.sync_links();
        }

        for b in self.books.iter_mut().filter(|_| changed) {
            if let crate::app::BookWb::Own(wb) = &mut b.wb {
                if !wb.model().has_ext_links() {
                    continue;
                }
                let mark = wb.notices().len();
                wb.recalc();
                wb.notices_mut().truncate(mark);
            }
        }
        Ok(())
    }

    fn with_active(&mut self, mut f: impl FnMut(&mut Workbook)) -> Result<(), OmError> {
        let id = self.active_book()?.id;
        self.book_mut(id)?;
        for b in &mut self.books {
            if let crate::app::BookWb::Own(wb) = &mut b.wb {
                f(wb);
            }
        }
        Ok(())
    }

    pub(crate) fn put_value(a: &Args) -> Args {
        Args {
            values: vec![a.put.clone()],
            put: None,
            lcid: a.lcid,
        }
    }

    pub(crate) fn coerce_wb_put(&self, m: &Member, a: &Args) -> Result<(), OmError> {
        match a.put.clone() {
            Some(v) => crate::app::coerce_put(m, v, a.lcid).map(drop),
            None => Ok(()),
        }
    }

    pub(crate) fn put_i32(&self, a: &Args) -> Result<i32, OmError> {
        Ok(Application::put_value(a).i32(0)?.unwrap_or(0))
    }

    pub(crate) fn multi_threaded_member(
        &mut self,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        match (m.name, m.kind) {
            ("Enabled", InvokeKind::Get) => Ok(Variant::Bool(self.multi_threaded)),
            ("Enabled", InvokeKind::Put) => {
                let on = self.put_bool(a)?;
                self.set_multi_threaded(on)?;
                Ok(Variant::Empty)
            }
            ("ThreadMode", InvokeKind::Get) => Ok(Variant::I4(i32::from(self.thread_manual))),
            ("ThreadMode", InvokeKind::Put) => {
                let manual = match self.put_i32(a)? {
                    0 => false,
                    1 => true,
                    _ => return Err(OmError::exception(HResult::E_INVALIDARG.0, None)),
                };
                self.thread_manual = manual;
                self.set_multi_threaded(true)?;
                Ok(Variant::Empty)
            }
            ("ThreadCount", InvokeKind::Get) => Ok(Variant::I4(match () {
                () if !self.multi_threaded => 1,
                () if self.thread_manual => self.thread_count,
                () => processor_count(),
            })),
            ("ThreadCount", InvokeKind::Put) => {
                let n = self.put_i32(a)?;
                if !(1..=1024).contains(&n) {
                    return Err(OmError::exception(HResult::E_INVALIDARG.0, None));
                }
                self.thread_count = n;
                self.thread_manual = true;
                self.set_multi_threaded(true)?;
                Ok(Variant::Empty)
            }
            _ => Err(unsupported("MultiThreadedCalculation", m)),
        }
    }

    fn set_multi_threaded(&mut self, on: bool) -> Result<(), OmError> {
        self.multi_threaded = on;
        self.with_active(|wb| wb.settings_edit(|e| e.set_multi_threaded(on)))?;
        Ok(())
    }

    pub(crate) fn put_bool(&self, a: &Args) -> Result<bool, OmError> {
        Ok(Application::put_value(a).bool(0)?.unwrap_or(false))
    }

    pub(crate) fn put_f64(&self, a: &Args) -> Result<f64, OmError> {
        use xlcalc_variant::{change_type, VarType};
        let v = a.put.clone().unwrap_or(Variant::Empty);
        match change_type(&v, VarType::R8, crate::conv::variant_locale(a.lcid), 0) {
            Ok(Variant::R8(x)) => Ok(x),
            _ => Err(OmError::type_mismatch()),
        }
    }

    pub(crate) fn put_string(&self, a: &Args) -> Result<String, OmError> {
        Ok(Application::put_value(a).string(0)?.unwrap_or_default())
    }

    pub(crate) fn put_string_alpha(&self, a: &Args) -> Result<String, OmError> {
        match &a.put {
            Some(Variant::Bool(b)) => Ok(if *b { "True" } else { "False" }.to_string()),
            _ => self.put_string(a),
        }
    }

    fn book_by_index(&self, v: &Variant, lcid: u32) -> Result<BookId, OmError> {
        if let Variant::Bstr(name) = v {
            return self
                .books
                .iter()
                .find(|b| b.name.eq_ignore_ascii_case(name))
                .map(|b| b.id)
                .ok_or_else(OmError::bad_index);
        }
        let n = Args {
            values: vec![Some(v.clone())],
            put: None,
            lcid,
        }
        .i32(0)?
        .unwrap_or(0);
        usize::try_from(n - 1)
            .ok()
            .and_then(|i| self.books.iter().filter(|b| !b.is_addin).nth(i))
            .map(|b| b.id)
            .ok_or_else(OmError::bad_index)
    }

    fn after_failed_chart_add(
        &mut self,
        r: Result<Variant, OmError>,
        what: &str,
    ) -> Result<Variant, OmError> {
        if std::mem::take(&mut self.chart_add_failed) && r.is_ok() {
            return Err(OmError::app_defined_with(what));
        }
        r
    }
    pub(crate) fn workbooks_member(
        &mut self,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        match m.name {
            "Count" => Ok(Variant::I4(
                self.books.iter().filter(|b| !b.is_addin).count() as i32,
            )),
            "Item" | "_Default" => {
                let v = a.get(0).ok_or_else(OmError::bad_index)?;
                let id = self.book_by_index(v, a.lcid)?;
                Ok(self.alloc(Object::Workbook(id)))
            }
            "_NewEnum" => {
                let ids: Vec<BookId> = self
                    .books
                    .iter()
                    .filter(|b| !b.is_addin)
                    .map(|b| b.id)
                    .collect();
                let items = ids
                    .into_iter()
                    .map(|b| self.alloc(Object::Workbook(b)))
                    .collect();
                Ok(self.alloc_enumerator(items))
            }
            "Creator" => Ok(Variant::I4(0x5843_454C)),
            "Add" => {
                let r = self.add_with_events(a);
                self.after_failed_chart_add(r, "Add method of Workbooks class failed")
            }
            "Open" | "_Open" => self.open_with_events(a),

            "OpenText"
                if !matches!(a.get(0), Some(Variant::Empty))
                    && !matches!(a.get(0), Some(Variant::Bstr(s)) if s.is_empty()) =>
            {
                self.workbooks_open_text(a)
            }

            "OpenXML" | "OpenText" | "OpenDatabase" | "CanCheckOut" | "CheckOut" => {
                let checkout = matches!(m.name, "CanCheckOut" | "CheckOut");
                let empty = match a.get(0) {
                    None | Some(Variant::Empty | Variant::Null) => true,
                    Some(v) if crate::conv::is_missing(v) => true,
                    Some(Variant::Bstr(s)) => s.is_empty(),
                    _ => false,
                };
                let second = a
                    .get(1)
                    .is_some_and(|v| !crate::conv::is_missing(v) && *v != Variant::Empty);
                if empty && !checkout && m.name != "OpenDatabase" {
                    let mut e = OmError::app_defined_with(
                        "Sorry, we couldn't find . Is it possible it was moved, renamed or deleted?",
                    );
                    e.error_info = true;
                    Err(e)
                } else if (empty && checkout) || (second && m.name == "OpenXML") {
                    Err(OmError::exception(0x8007_0057_u32 as i32, None))
                } else {
                    Err(OmError::app_defined())
                }
            }
            "Close" => {
                self.books.clear();
                self.active = None;
                Ok(Variant::Bool(true))
            }
            _ => Err(unsupported("Workbooks", m)),
        }
    }

    pub(crate) fn window_list(&self) -> Vec<(BookId, u32)> {
        let mut l: Vec<(BookId, u32)> = self
            .wins
            .iter()
            .copied()
            .filter(|(b, _)| self.book(*b).is_ok_and(|bk| !bk.is_addin))
            .collect();
        for bk in self.books.iter().filter(|b| !b.is_addin) {
            if !l.iter().any(|(b, _)| *b == bk.id) {
                l.insert(0, (bk.id, 1));
            }
        }
        l
    }

    pub(crate) fn window_order(&self) -> Vec<BookId> {
        let mut out: Vec<BookId> = Vec::new();
        for (b, _) in self.window_list() {
            if !out.contains(&b) {
                out.push(b);
            }
        }
        out
    }

    pub(crate) fn current_window(&self) -> Option<(BookId, u32)> {
        let b = self.active?;
        let list = self.window_list();
        let n = self
            .cur_win
            .iter()
            .find(|(x, _)| *x == b)
            .map(|(_, n)| *n)
            .filter(|n| list.contains(&(b, *n)));
        n.or_else(|| list.iter().find(|(x, _)| *x == b).map(|(_, n)| *n))
            .map(|n| (b, n))
    }

    pub(crate) fn set_current_window(&mut self, w: (BookId, u32)) {
        self.cur_win.retain(|(x, _)| *x != w.0);
        self.cur_win.push(w);
        self.no_top_window = None;
        self.focus_window(w);
    }

    pub(crate) fn focus_window(&mut self, w: (BookId, u32)) {
        if let Ok(bk) = self.book_mut(w.0) {
            bk.window.focus(w.1);
        }
    }

    pub(crate) fn window_caption(&self, w: (BookId, u32)) -> Result<String, OmError> {
        let name = self.book(w.0)?.name.clone();
        let several = self.window_list().iter().filter(|(b, _)| *b == w.0).count() > 1;
        Ok(if several {
            format!("{name}  -  {}", w.1)
        } else {
            name
        })
    }

    fn window_by_item(
        &self,
        list: &[(BookId, u32)],
        v: Option<&Variant>,
        a: &Args,
    ) -> Result<(BookId, u32), OmError> {
        if let Some(Variant::Bstr(name)) = v {
            let hit = list
                .iter()
                .copied()
                .find(|w| {
                    self.window_caption(*w)
                        .is_ok_and(|c| c.eq_ignore_ascii_case(name))
                })
                .or_else(|| {
                    list.iter().copied().find(|(b, _)| {
                        self.book(*b)
                            .is_ok_and(|bk| bk.name.eq_ignore_ascii_case(name))
                    })
                });
            return hit.ok_or_else(OmError::bad_index);
        }
        let n = a.i32(0)?.ok_or_else(OmError::bad_index)?;
        usize::try_from(n - 1)
            .ok()
            .and_then(|i| list.get(i).copied())
            .ok_or_else(OmError::bad_index)
    }

    pub(crate) fn after_call(&mut self) {
        self.sync_links();
    }

    pub(crate) fn windows_member(
        &mut self,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let list = self.window_list();
        match m.name {
            "Count" => Ok(Variant::I4(
                if self.no_top_window.is_some() && self.no_top_window == self.active {
                    0
                } else {
                    list.len() as i32
                },
            )),
            "Item" | "_Default" => {
                let w = self.window_by_item(&list, a.get(0), a)?;
                Ok(self.alloc(Object::Window(w.0, w.1)))
            }

            "Arrange" => {
                let ok = match a.get(0) {
                    None | Some(Variant::Null | Variant::Bool(_)) => true,
                    Some(v) if crate::conv::is_missing(v) => true,
                    Some(v) => match crate::controls::num_arg(v, a.lcid) {
                        Ok(n) => {
                            matches!(n, 1.0..=4.0 | 7.0 | -4166.0 | -4128.0) && n.fract() == 0.0
                        }
                        Err(_) => false,
                    },
                };
                if ok {
                    Ok(Variant::Bool(true))
                } else {
                    Err(OmError::app_defined())
                }
            }
            _ => Err(unsupported("Windows", m)),
        }
    }

    pub(crate) fn book_windows_member(
        &mut self,
        b: BookId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        self.book(b)?;
        let list: Vec<(BookId, u32)> = self
            .window_list()
            .into_iter()
            .filter(|(x, _)| *x == b)
            .collect();
        match m.name {
            "Count" => Ok(Variant::I4(
                if self.no_top_window.is_some() && self.no_top_window == self.active {
                    0
                } else {
                    list.len() as i32
                },
            )),
            "Item" | "_Default" => {
                let w = self.window_by_item(&list, a.get(0), a)?;
                Ok(self.alloc(Object::Window(w.0, w.1)))
            }
            _ => Err(unsupported("Windows", m)),
        }
    }

    pub(crate) fn new_window(&mut self, b: BookId) -> Result<Variant, OmError> {
        if self.book(b)?.is_addin {
            return Err(OmError::app_defined());
        }
        let list = self.window_list();
        let mine = list.iter().filter(|(x, _)| *x == b).map(|(_, n)| *n);
        let n = mine.clone().max().unwrap_or(0) + 1;
        let first = mine.clone().min().map(|n| (b, n));

        let from = self
            .current_window()
            .filter(|(x, _)| *x == b)
            .map(|(_, n)| n)
            .or_else(|| mine.min())
            .unwrap_or(1);
        self.book_mut(b)?.window.copy_window(from, n);
        self.wins = list;
        self.wins.insert(0, (b, n));
        self.active = Some(b);
        self.set_current_window((b, n));
        self.window_swap_events(first, (b, n));
        Ok(self.alloc(Object::Window(b, n)))
    }

    pub(crate) fn rotate_window(&mut self, next: bool) {
        let Some(cur) = self.current_window() else {
            return;
        };
        let list = self.window_list();
        if list.len() < 2 {
            return;
        }
        let at = list.iter().position(|w| *w == cur);
        let target = if next && at == Some(0) {
            self.wins = list[1..].to_vec();
            self.wins.push(list[0]);
            list[1]
        } else if !next && at == Some(0) {
            self.wins = list.clone();
            list[list.len() - 1]
        } else {
            return;
        };
        self.active = Some(target.0);
        self.set_current_window(target);
        self.window_swap_events(Some(cur), target);
    }

    pub(crate) fn window_member(
        &mut self,
        b: BookId,
        n: u32,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        match (m.name, m.kind) {
            ("Parent", InvokeKind::Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Workbook(b)))
            }
            ("Activate", _) => {
                self.book(b)?;
                if !self.window_list().contains(&(b, n)) {
                    return Err(OmError::bad_index());
                }
                let was = self.active == Some(b) && self.current_window() == Some((b, n));
                self.active = Some(b);
                self.set_current_window((b, n));
                Ok(if was {
                    Variant::Null
                } else {
                    Variant::Bool(true)
                })
            }

            ("Close", InvokeKind::Func) => {
                self.book(b)?;
                let list = self.window_list();
                if !list.contains(&(b, n)) {
                    return Err(OmError::bad_index());
                }
                if list.iter().filter(|(x, _)| *x == b).count() < 2 {
                    return self.close_book(b, a);
                }

                let was_active = self.current_window() == Some((b, n));
                self.wins = list.into_iter().filter(|w| *w != (b, n)).collect();
                self.cur_win.retain(|w| *w != (b, n));
                if was_active {
                    self.no_top_window = Some(b);
                }
                self.book_mut(b)?.window.captions.remove(&n);
                if let Some(cur) = self.current_window().filter(|(x, _)| *x == b) {
                    self.focus_window(cur);
                } else if let Some(&(_, first)) = self.wins.iter().find(|(x, _)| *x == b) {
                    self.focus_window((b, first));
                }
                self.book_mut(b)?.window.drop_window(n);
                Ok(Variant::Bool(true))
            }
            ("Caption", InvokeKind::Put) => {
                let c = self.put_string(a)?;
                self.book_mut(b)?.window.captions.insert(n, c);
                Ok(Variant::Empty)
            }
            ("Caption", InvokeKind::Get) => match self.book(b)?.window.captions.get(&n).cloned() {
                Some(c) => Ok(Variant::Bstr(c)),
                None => Ok(Variant::Bstr(self.window_caption((b, n))?)),
            },
            ("NewWindow", InvokeKind::Func) => self.new_window(b),
            ("Panes", InvokeKind::Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Panes(b, n)))
            }
            ("Index", InvokeKind::Get) => {
                let at = self.window_list().iter().position(|&w| w == (b, n));
                Ok(Variant::I4(at.map_or(1, |p| p as i32 + 1)))
            }

            ("WindowNumber", InvokeKind::Get) => Ok(Variant::R8(f64::from(n))),
            ("ActiveChart", InvokeKind::Get) => {
                let sheet = self.book(b)?.wb.model().active_sheet();
                Ok(self.active_chart(b, sheet))
            }
            ("OnWindow", InvokeKind::Get) => Err(OmError::app_defined_with(
                "Unable to get the OnWindow property of the Window class",
            )),
            ("DisplayDataTypeIcons", InvokeKind::Put) => {
                if matches!(a.put, Some(Variant::Bstr(_))) {
                    return Err(OmError::arg(crate::error::DISP_E_TYPEMISMATCH, 0));
                }
                Err(OmError::exception(0x8000_4001_u32 as i32, None))
            }
            ("DisplayDataTypeIcons", InvokeKind::Get) => {
                Err(OmError::exception(0x8000_4001_u32 as i32, None))
            }
            ("ActiveSheetView", InvokeKind::Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Stub("WorksheetView")))
            }
            ("Selection" | "VisibleRange", InvokeKind::Get) => {
                let book = self.book(b)?;
                let sheet = book.wb.model().active_sheet();
                let rect = if m.name == "Selection" {
                    book.wb
                        .model()
                        .selection_of(sheet)
                        .areas
                        .first()
                        .copied()
                        .unwrap_or(Rect::cell(0, 0))
                } else {
                    let v = book.window.views.get(&sheet).cloned().unwrap_or_default();
                    v.visible_rect(
                        &Lines::rows(book.wb.read(), sheet),
                        &Lines::cols(book.wb.read(), sheet),
                    )
                };
                self.new_range(b, sheet, rect, Mode::Cells)
            }
            _ => self.window_view_member(b, m, a),
        }
    }

    pub(crate) fn workbook_member(
        &mut self,
        b: BookId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        match (m.name, m.kind) {
            ("Colors", Put) => {
                let i = a.i32(0)?.ok_or_else(OmError::app_defined)?;
                let i = usize::try_from(i - 1)
                    .ok()
                    .filter(|&i| i < 56)
                    .ok_or_else(OmError::app_defined)?;
                let bgr = self.put_f64(a)? as u32 & 0xFF_FFFF;
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .doc_mut()
                    .style_table_mut()
                    .theme
                    .palette[i] = crate::window::bgr_of(bgr);
                return Ok(Variant::Empty);
            }
            ("ResetColors", Func) => {
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .doc_mut()
                    .style_table_mut()
                    .theme
                    .palette = xlcalc_core::style::PALETTE;
                return Ok(Variant::Empty);
            }
            ("DeleteNumberFormat", Func) => {
                let code = a.string(0)?.unwrap_or_default();
                return if self.book_mut(b)?.wb.own_mut()?.delete_number_format(&code) {
                    Ok(Variant::Bool(true))
                } else {
                    Err(OmError::app_defined())
                };
            }
            _ => {}
        }
        if let Some(r) = self.stored_option(Some(b), m, a) {
            self.book(b)?;
            return r;
        }
        match (m.name, m.kind) {
            ("Application" | "Parent", Get) => {
                self.book(b)?;
                Ok(Variant::Dispatch(Some(self.handle())))
            }

            ("FollowHyperlink", Func) => {
                let address = a.string(0)?.unwrap_or_default();
                if address.is_empty() {
                    return Err(OmError::exception(0x8007_0057_u32 as i32, None));
                }
                let sub = a.string(1)?.unwrap_or_default();
                let sheet = self.book(b)?.wb.model().active_sheet();
                self.follow_target(b, sheet, &address, &sub)?;
                Ok(Variant::Empty)
            }
            (
                "Worksheets"
                | "Sheets"
                | "Charts"
                | "Excel4MacroSheets"
                | "Excel4IntlMacroSheets"
                | "Modules"
                | "DialogSheets",
                Get,
            ) => {
                self.book(b)?;
                Ok(self.alloc(Object::Sheets(b, sheets_kind(m.name))))
            }
            ("Names", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Names(b, None)))
            }
            ("TableStyles", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Stub("TableStyles")))
            }
            ("Theme", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Stub("OfficeTheme")))
            }
            ("CustomDocumentProperties", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::DocProps(b, true)))
            }
            ("SlicerCaches", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Slicer(b, crate::slicers::SlicerPart::Caches)))
            }
            ("IconSets", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::IconSets(b)))
            }
            ("Styles", Get) => {
                self.book(b)?;
                Ok(self.alloc(Object::Styles(b)))
            }
            ("ActiveSheet", Get) => {
                let sheet = self.book(b)?.wb.model().active_sheet();
                Ok(self.sheet_object(b, sheet))
            }
            ("ActiveChart", Get) => {
                let sheet = self.book(b)?.wb.model().active_sheet();
                Ok(self.active_chart(b, sheet))
            }
            ("Name", Get) => Ok(Variant::Bstr(self.book(b)?.name.clone())),
            ("FullName", Get) => {
                let bk = self.book(b)?;
                Ok(Variant::Bstr(if bk.path.is_empty() {
                    bk.name.clone()
                } else {
                    bk.path.clone()
                }))
            }
            ("Path", Get) => Ok(Variant::Bstr(crate::files::folder(&self.book(b)?.path))),

            ("FileFormat", Get) => Ok(match self.book(b)?.file_format {
                n if n < 0 => Variant::I4(n),
                n => Variant::R8(f64::from(n)),
            }),
            ("ReadOnly", Get) => Ok(Variant::Bool(self.book(b)?.read_only)),
            ("HasVBProject", Get) => Ok(Variant::Bool(self.has_vb_project(b)?)),
            ("VBProject", Get) => self.vbproject_handle(b),
            ("CodeName", Get) if !self.has_vba_content(b)? => Ok(Variant::Bstr(String::new())),
            ("CodeName", Get) => Ok(Variant::Bstr(self.code_name(b, None)?)),
            ("Save", Func) => self.save_with_events(b, |app| app.save_book(b)),
            ("SaveAs" | "_SaveAs", Func) => {
                self.save_with_events(b, |app| app.save_as_member(b, a).map(drop))
            }
            ("SaveCopyAs", Func) => {
                let file = a.string(0)?.unwrap_or_default();
                let format = self.book(b)?.file_format;
                self.save_book_as(b, &file, Some(format), true)?;
                Ok(Variant::Bool(true))
            }
            ("PrecisionAsDisplayed", Get) => Ok(Variant::Bool(
                self.book(b)?.wb.model().precision_as_displayed(),
            )),
            ("PrecisionAsDisplayed", Put) => {
                if matches!(a.put, Some(Variant::Bstr(_))) {
                    return Err(OmError::unable_to_set("PrecisionAsDisplayed", "Workbook"));
                }
                let on = self.put_bool(a)?;
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .set_precision_as_displayed(on);
                Ok(Variant::Empty)
            }
            ("ForceFullCalculation", Get) => Ok(Variant::Bool(
                self.book(b)?.wb.model().settings().force_full,
            )),
            ("ForceFullCalculation", Put) => {
                let on = self.put_bool(a)?;
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .settings_edit(|e| e.set_force_full(on));
                Ok(Variant::Empty)
            }
            ("UpdateRemoteReferences", Get) => Ok(Variant::Bool(!self.book(b)?.no_remote_refs)),
            ("UpdateRemoteReferences", Put) => {
                let on = self.put_bool(a).map_err(|_| OmError::app_defined())?;
                self.book_mut(b)?.no_remote_refs = !on;
                Ok(Variant::Empty)
            }
            ("DisplayDrawingObjects", Get) => Ok(Variant::I4(self.book(b)?.draw_objects)),
            ("DisplayDrawingObjects", Put) => {
                let v = if matches!(a.put, Some(Variant::Bool(true))) {
                    -4104
                } else {
                    self.put_f64(a)? as i32
                };
                if ![-4104, 2, 3].contains(&v) {
                    return Err(OmError::unable_to_set("DisplayDrawingObjects", "Workbook"));
                }
                self.book_mut(b)?.draw_objects = v;
                Ok(Variant::Empty)
            }
            ("WriteReserved", Get) => Ok(Variant::Bool(self.book(b)?.write_reserved)),
            ("ReadOnlyRecommended", Get) => Ok(Variant::Bool(self.book(b)?.ro_recommended)),
            ("ReadOnlyRecommended", Put) => {
                let on = self.put_bool(a)?;
                self.book_mut(b)?.ro_recommended = on;
                Ok(Variant::Empty)
            }
            ("SaveLinkValues", Get) => Ok(Variant::Bool(!self.book(b)?.no_link_values)),
            ("SaveLinkValues", Put) => {
                let on = self.put_bool(a)?;
                self.book_mut(b)?.no_link_values = !on;
                Ok(Variant::Empty)
            }
            ("Date1904", Get) => Ok(Variant::Bool(
                self.book(b)?.wb.model().settings().date_system == DateSystem::D1904,
            )),
            ("Date1904", Put) => {
                if matches!(a.put, Some(Variant::Bstr(_))) {
                    return Err(OmError::unable_to_set("Date1904", "Workbook"));
                }
                let on = self.put_bool(a)?;
                let ds = if on {
                    DateSystem::D1904
                } else {
                    DateSystem::D1900
                };
                self.book_mut(b)?.wb.own_mut()?.set_date_system(ds);
                Ok(Variant::Empty)
            }

            (
                "AutoUpdateSaveChanges"
                | "ExternalCodeServiceTimeout"
                | "CompatibilityVersion"
                | "PythonRuntime",
                Get | Put,
            ) => {
                if m.kind == Put {
                    self.coerce_wb_put(m, a)?;
                }

                if m.name == "AutoUpdateSaveChanges" {
                    Err(OmError::app_defined())
                } else {
                    Err(OmError::exception(0x8000_4001_u32 as i32, None))
                }
            }
            ("WorkIdentity" | "_CodeName", Put) => {
                self.coerce_wb_put(m, a)?;
                Err(OmError::app_defined())
            }
            ("HTMLProject", Get) => Err(OmError::app_defined_with(
                "This method or property is no longer supported in this version of Excel.",
            )),
            ("WorkIdentity", Get) => Ok(Variant::Bstr(String::new())),
            ("SmartTagOptions", Get) => Ok(Variant::Dispatch(None)),
            ("OnSave" | "OnSheetActivate" | "OnSheetDeactivate", Get) => Ok(Variant::Empty),
            ("_CodeName", Get) if !self.has_vba_content(b)? => Ok(Variant::Bstr(String::new())),
            ("_CodeName", Get) => Ok(Variant::Bstr(self.code_name(b, None)?)),
            ("DefaultSlicerStyle" | "DefaultTimelineStyle", Get) => {
                let n = if m.name == "DefaultSlicerStyle" {
                    "SlicerStyleLight1"
                } else {
                    "TimeSlicerStyleLight1"
                };
                Ok(self.alloc(Object::TableStyle(n.into())))
            }
            ("DefaultTableStyle" | "DefaultPivotTableStyle", Put) => {
                if matches!(
                    a.put,
                    Some(
                        Variant::Bool(_)
                            | Variant::I4(_)
                            | Variant::I2(_)
                            | Variant::R8(_)
                            | Variant::R4(_)
                    )
                ) {
                    self.opts.insert(
                        format!("{}:{}", b.0 + 1, m.name),
                        Variant::Bstr("None".into()),
                    );
                }
                Ok(Variant::Empty)
            }
            ("DefaultTableStyle" | "DefaultPivotTableStyle", Get)
                if self.opts.contains_key(&format!("{}:{}", b.0 + 1, m.name)) =>
            {
                Ok(Variant::Bstr("None".into()))
            }
            ("DefaultTableStyle" | "DefaultPivotTableStyle", Get) => {
                let n = if m.name == "DefaultTableStyle" {
                    "TableStyleMedium2"
                } else {
                    "PivotStyleLight16"
                };
                Ok(self.alloc(Object::TableStyle(n.into())))
            }
            ("DefaultSlicerStyle" | "DefaultTimelineStyle", Put) => {
                Err(OmError::hresult(crate::error::DISP_E_BADPARAMCOUNT))
            }
            ("EncryptionProvider", Get) => Ok(Variant::Bstr(String::new())),
            ("EncryptionProvider", Put) => {
                self.coerce_wb_put(m, a)?;
                if self.put_string(a)?.is_empty() {
                    Ok(Variant::Empty)
                } else {
                    Err(OmError::exception(0x8007_0057_u32 as i32, None))
                }
            }
            ("AccuracyVersion", Get) => {
                let key = format!("{}:AccuracyVersion", b.0 + 1);
                Ok(self.opts.get(&key).cloned().unwrap_or(Variant::I4(0)))
            }
            ("AccuracyVersion", Put) => {
                self.coerce_wb_put(m, a)?;
                let n = self.put_i32(a)?;
                if n < 0 {
                    return Err(OmError::exception(0x8007_0057_u32 as i32, None));
                }

                let key = format!("{}:AccuracyVersion", b.0 + 1);
                self.opts.insert(key, Variant::I4(n & 3));
                Ok(Variant::Empty)
            }
            ("ProtectStructure", Get) => Ok(Variant::Bool(self.book(b)?.protect.is_some())),
            ("ProtectWindows", Get) => Ok(Variant::Bool(false)),
            ("Protect", Func) => {
                self.protect_workbook(b, a)?;
                Ok(Variant::Empty)
            }
            ("Unprotect", Func) => {
                self.unprotect_workbook(b, a)?;
                Ok(Variant::Bool(true))
            }
            ("Saved", Get) => Ok(Variant::Bool(self.book(b)?.saved)),
            ("Saved", Put) => {
                let v = match a.put {
                    Some(Variant::R8(x)) => x.round_ties_even() != 0.0,
                    _ => self.put_bool(a)?,
                };
                self.book_mut(b)?.saved = v;
                Ok(Variant::Empty)
            }
            ("Activate", Func) => {
                if !self.book(b)?.is_addin {
                    if self.active != Some(b) {
                        let first = self
                            .window_list()
                            .into_iter()
                            .filter(|(x, _)| *x == b)
                            .map(|(_, n)| n)
                            .min();
                        if let Some(n) = first {
                            self.set_current_window((b, n));
                        }
                    }
                    self.active = Some(b);
                }
                Ok(Variant::Bool(true))
            }
            ("Close", Func) => {
                let r = self.close_with_events(b, a);
                self.after_failed_chart_add(r, "Close method of Workbook class failed")
            }
            ("Windows", Get) => Ok(self.alloc(Object::BookWindows(b))),
            ("NewWindow", Func) => self.new_window(b),
            (
                "LinkSources" | "UpdateLink" | "ChangeLink" | "BreakLink" | "OpenLinks"
                | "LinkInfo",
                Func,
            ) => {
                self.book(b)?;
                self.link_member(b, m.name, a)
            }
            _ => match self.workbook_addin_member(b, m, a) {
                Some(r) => r,
                None => Err(unsupported("_Workbook", m)),
            },
        }
    }

    fn kind_sheets(&self, b: BookId, kind: SheetsKind) -> Result<Vec<SheetId>, OmError> {
        let selected = if kind == SheetsKind::Selected {
            self.selected_sheets(b)?
        } else {
            Vec::new()
        };
        Ok(self
            .book(b)?
            .wb
            .model()
            .sheets()
            .filter(|s| match kind {
                SheetsKind::All => true,
                SheetsKind::Worksheets => s.kind == SheetKind::Worksheet,
                SheetsKind::Charts => s.kind == SheetKind::Chart,
                SheetsKind::Macro => s.kind == SheetKind::Macro,
                SheetsKind::MacroIntl => s.kind == SheetKind::MacroIntl,
                SheetsKind::Modules => s.kind == SheetKind::Module,
                SheetsKind::Dialogs => s.kind == SheetKind::Dialog,
                SheetsKind::Selected => selected.contains(&s.id),
                SheetsKind::Subset(mask) => s.id.0 < 128 && mask >> s.id.0 & 1 == 1,
            })
            .map(|s| s.id)
            .collect())
    }

    pub(crate) fn sheet_object(&mut self, b: BookId, s: SheetId) -> Variant {
        let kind = self
            .book(b)
            .ok()
            .and_then(|bk| bk.wb.model().sheet(s))
            .map(|x| x.kind);
        self.alloc(match kind {
            Some(SheetKind::Chart) => Object::Chart(b, s),
            Some(SheetKind::Module) => Object::Module(b, s),
            Some(SheetKind::Dialog) => Object::Dialog(b, s),
            _ => Object::Worksheet(b, s),
        })
    }

    pub(crate) fn active_chart(&mut self, b: BookId, s: SheetId) -> Variant {
        match self.sheet_object(b, s) {
            Variant::Dispatch(Some(id))
                if matches!(self.arena.get(id), Some(Object::Chart(..))) =>
            {
                Variant::Dispatch(Some(id))
            }
            _ => Variant::Dispatch(None),
        }
    }

    fn sheet_by_index(
        &self,
        b: BookId,
        kind: SheetsKind,
        v: &Variant,
        lcid: u32,
    ) -> Result<SheetId, OmError> {
        let list = self.kind_sheets(b, kind)?;
        if let Variant::Bstr(name) = v {
            return self
                .book(b)?
                .wb
                .model()
                .sheet_by_name(name)
                .map(|s| s.id)
                .filter(|id| list.contains(id))
                .ok_or_else(OmError::bad_index);
        }

        if matches!(v, Variant::R8(x) if x.abs() >= 2_147_483_647.5) {
            return Err(OmError::exception(0x8002_000A_u32 as i32, None));
        }
        let n = Args {
            values: vec![Some(v.clone())],
            put: None,
            lcid,
        }
        .i32(0)?
        .unwrap_or(0);
        usize::try_from(n - 1)
            .ok()
            .and_then(|i| list.get(i).copied())
            .ok_or_else(OmError::bad_index)
    }

    pub(crate) fn sheets_member(
        &mut self,
        b: BookId,
        kind: SheetsKind,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        match m.name {
            "Count" => Ok(Variant::I4(self.kind_sheets(b, kind)?.len() as i32)),
            "Parent" => Ok(self.alloc(Object::Workbook(b))),
            "Creator" => Ok(Variant::I4(0x5843_454C)),
            "Item" | "_Default" => {
                let v = a.get(0).ok_or_else(OmError::bad_index)?;

                if let (Variant::Array(_), "_Default") = (v, m.name) {
                    let (_, _, items) =
                        crate::conv::array_cells(v).ok_or_else(OmError::bad_index)?;
                    let mut mask = 0u128;
                    for item in &items {
                        let s = self.sheet_by_index(b, kind, item, a.lcid)?;
                        if s.0 >= 128 {
                            return Err(OmError::bad_index());
                        }
                        mask |= 1 << s.0;
                    }
                    return Ok(self.alloc(Object::Sheets(b, SheetsKind::Subset(mask))));
                }
                let s = self.sheet_by_index(b, kind, v, a.lcid)?;
                Ok(self.sheet_object(b, s))
            }
            "_NewEnum" => {
                let ids = self.kind_sheets(b, kind)?;
                let items = ids.into_iter().map(|s| self.sheet_object(b, s)).collect();
                Ok(self.alloc_enumerator(items))
            }
            "Add" => self.add_sheets(b, kind, a),
            "HPageBreaks" | "VPageBreaks" => {
                Ok(self.alloc(Object::PageBreaks(m.name == "HPageBreaks", None)))
            }
            "Visible" => self.sheets_visible(b, kind, m, a),
            "Select" => self.sheets_select(b, kind, a),
            "Delete" => self.sheets_delete(b, kind),
            "FillAcrossSheets" => self.sheets_fill_across(b, kind, a),
            "Copy" | "Move" => self.sheets_transfer(b, kind, m, a),

            "Add2" if kind == SheetsKind::Charts => {
                self.chart_add_failed = true;
                Err(OmError::app_defined())
            }
            "Add2" => Err(OmError::exception(0x8000_4001_u32 as i32, None)),
            _ => Err(unsupported("Sheets", m)),
        }
    }

    fn sheets_visible(
        &mut self,
        b: BookId,
        kind: SheetsKind,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        if m.kind != InvokeKind::Put {
            return Err(OmError::app_defined_with(
                "Unable to get the Visible property of the Sheets class",
            ));
        }
        let bad = || OmError::unable_to_set("Visible", "Sheets");

        let x =
            command_number(a.put.as_ref(), a.lcid, self.book(b)?.wb.read()).map_err(|()| bad())?;
        let v = x.map_or(0, sfix);
        let ids = self.kind_sheets(b, kind)?;
        let wb = &self.book(b)?.wb;
        let others_visible = wb.model().sheets().any(|s| {
            !ids.contains(&s.id) && wb.model().sheet_state(s.id) == Some(SheetState::Visible)
        });
        if !matches!(v, 0 | 2) || ids.is_empty() || self.book(b)?.protect.is_some() {
            return Err(bad());
        }
        let first = ids[0];
        if self.book(b)?.wb.model().sheet_state(first) == Some(SheetState::Visible) {
            self.book_mut(b)?
                .wb
                .own_mut()?
                .set_active_sheet(first)
                .map_err(edit_error)?;
        }

        if !others_visible || v == 2 {
            return Err(bad());
        }
        for id in ids {
            self.book_mut(b)?
                .wb
                .own_mut()?
                .set_sheet_state(id, SheetState::Hidden)
                .map_err(|_| bad())?;
        }
        Ok(Variant::Empty)
    }

    fn sheets_select(&mut self, b: BookId, kind: SheetsKind, a: &Args) -> Result<Variant, OmError> {
        if matches!(a.get(0), Some(Variant::Bstr(_))) {
            return Err(OmError::app_defined());
        }
        let add = matches!(a.get(0), Some(Variant::Bool(false)));
        let ids: Vec<SheetId> = self.kind_sheets(b, kind)?;
        let wb = &self.book(b)?.wb;

        if ids.is_empty()
            || ids
                .iter()
                .any(|s| wb.model().sheet_state(*s) != Some(SheetState::Visible))
        {
            return Err(OmError::app_defined());
        }

        if matches!(a.get(0), Some(Variant::Empty)) {
            return Ok(Variant::Bool(true));
        }
        for (i, id) in ids.into_iter().enumerate() {
            self.group_select(b, id, add || i > 0)?;
        }
        self.active = Some(b);
        Ok(Variant::Bool(true))
    }

    fn taken_sheets(&self, b: BookId, ids: Vec<SheetId>) -> Result<Vec<SheetId>, OmError> {
        let wb = &self.book(b)?.wb;
        Ok(ids
            .into_iter()
            .filter(|&id| {
                wb.model().sheet_state(id) != Some(SheetState::VeryHidden)
                    || wb
                        .model()
                        .sheet(id)
                        .is_some_and(|s| s.kind == SheetKind::Module)
            })
            .collect())
    }

    fn move_out_refused(
        &self,
        b: BookId,
        taken: &[SheetId],
        to_other_book: bool,
    ) -> Result<(), OmError> {
        let wb = &self.book(b)?.wb;
        let visible = |id: SheetId| wb.model().sheet_state(id) == Some(SheetState::Visible);
        let all_visible = wb.model().sheets().filter(|s| visible(s.id)).count();
        if !to_other_book && taken.len() == all_visible {
            return Err(OmError::app_defined_with(
                "There needs to be at least one visible sheet in the workbook.",
            ));
        }
        let taken_visible = taken.iter().filter(|&&id| visible(id)).count();
        if to_other_book && taken_visible == all_visible && taken.len() != wb.model().sheet_count()
        {
            return Err(OmError::app_defined_with(
                "A workbook must contain at least one visible worksheet. \n\nTo hide, delete, or \
                 move the selected sheet(s), you must first insert a new sheet or unhide a sheet \
                 that is already hidden.",
            ));
        }
        Ok(())
    }

    fn sheets_delete(&mut self, b: BookId, kind: SheetsKind) -> Result<Variant, OmError> {
        let ids = self.taken_sheets(b, self.kind_sheets(b, kind)?)?;
        let wb = &self.book(b)?.wb;
        let left = wb.model().sheets().any(|s| {
            !ids.contains(&s.id) && wb.model().sheet_state(s.id) == Some(SheetState::Visible)
        });
        if ids.is_empty() || !left {
            return Err(OmError::app_defined());
        }
        if self.display_alerts {
            return Ok(Variant::Bool(false));
        }
        self.refuse_if_protected(b, "Delete method of Sheets class failed")?;
        for id in ids {
            self.delete_one_sheet(b, id)?;
        }
        Ok(Variant::Bool(true))
    }

    pub(crate) fn delete_one_sheet(&mut self, b: BookId, id: SheetId) -> Result<(), OmError> {
        self.sheet_levels(b, id, "BeforeDelete", "SheetBeforeDelete", &[]);
        let wb = &self.book(b)?.wb;
        let successor = (wb.model().active_sheet() == id)
            .then(|| wb.model().sheet_after_delete(id))
            .flatten();
        if let Some(next) = successor {
            self.sheet_levels(b, id, "Deactivate", "SheetDeactivate", &[]);
            self.sheet_levels(b, next, "Activate", "SheetActivate", &[]);
        }
        let mark = self.notice_mark(b);
        let name = self
            .book(b)?
            .wb
            .model()
            .sheet(id)
            .map(|s| s.name.to_string());
        self.book_mut(b)?
            .wb
            .own_mut()?
            .delete_sheet(id)
            .map_err(edit_error)?;
        if let Some(name) = name {
            self.follow_source_sheet_deleted(b, &name);
        }
        let wb = &mut self.book_mut(b)?.wb;
        if successor.is_some() {
            let log = wb.own_mut()?.notices_mut();
            let mark = mark.min(log.len());
            let tail = log.split_off(mark);
            log.extend(
                tail.into_iter()
                    .filter(|n| !matches!(n, Notice::SheetActivated { .. })),
            );
        }
        Ok(())
    }

    fn sheets_fill_across(
        &mut self,
        b: BookId,
        kind: SheetsKind,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let Some(arg) = a.get(0) else {
            return Err(OmError::hresult(crate::error::DISP_E_PARAMNOTOPTIONAL));
        };
        let Variant::Dispatch(Some(id)) = arg else {
            return Err(OmError::app_defined());
        };
        let Some(Object::Range(r)) = self.arena.get(*id) else {
            return Err(OmError::app_defined());
        };
        let r = *r;
        if let Some(t) = a.get(1) {
            let ok = matches!(
                t,
                Variant::I4(-4104 | 2 | -4122) | Variant::I2(-4104 | 2 | -4122)
            );
            if !ok {
                return Err(OmError::app_defined());
            }
        }
        let ids = self.kind_sheets(b, kind)?;
        let (ss, rect) = self.resolve(&r)?;
        if r.book != b || !ids.contains(&ss) {
            return Err(OmError::app_defined());
        }

        let all = !matches!(
            a.get(1),
            Some(Variant::I4(2 | -4122) | Variant::I2(2 | -4122))
        );
        for d in ids.into_iter().filter(|d| *d != ss) {
            self.paste_copy(b, (ss, rect), (d, rect), false, all)?;
        }
        Ok(Variant::Bool(true))
    }

    fn sheets_transfer(
        &mut self,
        b: BookId,
        kind: SheetsKind,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let done = self.sheets_transfer_group(b, kind, m, a);
        self.moving_group = false;
        done
    }

    fn sheets_transfer_group(
        &mut self,
        b: BookId,
        kind: SheetsKind,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let moving = m.name == "Move";
        if a.values.len() > 2 {
            return Err(OmError::hresult(crate::error::DISP_E_BADPARAMCOUNT));
        }
        let ids = self.taken_sheets(b, self.kind_sheets(b, kind)?)?;
        let named = |i: usize| -> Result<Option<(BookId, SheetId)>, OmError> {
            match a.get(i) {
                None => Ok(None),
                Some(Variant::Dispatch(Some(id))) => match self.arena.get(*id) {
                    Some(
                        Object::Worksheet(ob, s)
                        | Object::Chart(ob, s)
                        | Object::Module(ob, s)
                        | Object::Dialog(ob, s),
                    ) => Ok(Some((*ob, *s))),
                    _ => Err(OmError::app_defined()),
                },
                Some(_) => Err(OmError::app_defined()),
            }
        };
        let (before, after) = (named(0)?, named(1)?);
        if (before.is_some() && after.is_some()) || ids.is_empty() {
            return Err(OmError::app_defined());
        }
        let call = |app: &mut Self, s: SheetId, first: Option<Variant>, second: Option<Variant>| {
            let args = Args {
                values: vec![first, second],
                put: None,
                lcid: a.lcid,
            };
            app.worksheet_member(b, s, m, &args)
        };
        let last_of = |app: &Self, ob: BookId| -> Result<SheetId, OmError> {
            let wb = &app.book(ob)?.wb;
            Ok(wb.model().sheet_at(wb.model().sheet_count() - 1).id)
        };

        let target_book = before.or(after).map(|(tb, _)| tb);
        if moving && target_book != Some(b) {
            self.move_out_refused(b, &ids, target_book.is_some())?;
            self.moving_group = true;
        }

        let mut hidden = Vec::new();
        if self.moving_group && ids.len() == self.book(b)?.wb.model().sheet_count() {
            for (i, &s) in ids.iter().enumerate() {
                if self.book(b)?.wb.model().sheet_state(s) == Some(SheetState::Hidden) {
                    hidden.push(i);
                    self.book_mut(b)?
                        .wb
                        .own_mut()?
                        .set_sheet_state(s, SheetState::Visible)
                        .map_err(edit_error)?;
                }
            }
        }

        let mut placed: Vec<(BookId, SheetId)> = Vec::new();
        let landed = |app: &Self| -> Result<(BookId, SheetId), OmError> {
            let tb = app.active.ok_or_else(OmError::app_defined)?;
            Ok((tb, app.book(tb)?.wb.model().active_sheet()))
        };
        let mut first: Option<(BookId, SheetId)> = None;
        match before.or(after) {
            None => {
                call(self, ids[0], None, None)?;
                placed.push(landed(self)?);
                if let Some(tb) = self.active {
                    first = Some((tb, self.book(tb)?.wb.model().active_sheet()));
                }
                for &s in &ids[1..] {
                    let tb = self.active.ok_or_else(OmError::app_defined)?;
                    let last = last_of(self, tb)?;
                    let h = self.sheet_object(tb, last);
                    call(self, s, None, Some(h))?;
                    placed.push(landed(self)?);
                }
            }
            Some((tb, t)) if tb != b => {
                for (i, &s) in ids.iter().enumerate() {
                    let at = if i == 0 {
                        t
                    } else {
                        self.book(tb)?.wb.model().active_sheet()
                    };
                    let h = self.sheet_object(tb, at);

                    if i == 0 && before.is_some() {
                        call(self, s, Some(h), None)?;
                    } else {
                        call(self, s, None, Some(h))?;
                    }
                    placed.push((tb, self.book(tb)?.wb.model().active_sheet()));
                    if i == 0 {
                        first = Some((tb, self.book(tb)?.wb.model().active_sheet()));
                    }
                }
            }
            Some((_, t)) => {
                let order: Vec<SheetId> = self.book(b)?.wb.model().sheets().map(|s| s.id).collect();
                let pos = order.iter().position(|s| *s == t).unwrap_or(0);
                let from = if before.is_some() { pos } else { pos + 1 };
                let anchor = if moving {
                    order[from.min(order.len())..]
                        .iter()
                        .copied()
                        .find(|s| !ids.contains(s))
                } else {
                    order.get(from).copied()
                };
                for (i, &s) in ids.iter().enumerate() {
                    if let Some(t) = anchor {
                        let h = self.sheet_object(b, t);
                        call(self, s, Some(h), None)?;
                    } else {
                        let last = last_of(self, b)?;
                        let h = self.sheet_object(b, last);
                        call(self, s, None, Some(h))?;
                    }
                    if i == 0 {
                        first = Some((b, self.book(b)?.wb.model().active_sheet()));
                    }
                }
            }
        }
        if let Some((fb, fs)) = first {
            self.book_mut(fb)?
                .wb
                .own_mut()?
                .set_active_sheet(fs)
                .map_err(edit_error)?;
            self.active = Some(fb);
        }
        for i in hidden {
            let &(pb, ps) = placed.get(i).ok_or_else(OmError::app_defined)?;
            self.book_mut(pb)?
                .wb
                .own_mut()?
                .set_sheet_state(ps, SheetState::Hidden)
                .map_err(edit_error)?;
        }
        Ok(Variant::Bool(true))
    }

    fn sheet_arg_any(&self, v: Option<&Variant>) -> Result<Option<(BookId, SheetId)>, OmError> {
        match v {
            None => Ok(None),
            Some(Variant::Dispatch(Some(id))) => match self.arena.get(*id) {
                Some(
                    Object::Worksheet(b, s)
                    | Object::Chart(b, s)
                    | Object::Module(b, s)
                    | Object::Dialog(b, s),
                ) => Ok(Some((*b, *s))),
                _ => Err(OmError::app_defined()),
            },
            Some(_) => Err(OmError::app_defined()),
        }
    }

    pub(crate) fn sheet_to_other_book(
        &mut self,
        b: BookId,
        s: SheetId,
        moving: bool,
        a: &Args,
    ) -> Result<Option<Variant>, OmError> {
        let before = self.sheet_arg_any(a.get(0))?;
        let after = self.sheet_arg_any(a.get(1))?;
        let (dest, at): (Option<BookId>, Option<SheetId>) = match (before, after) {
            (Some(_), Some(_)) => return Err(OmError::app_defined()),
            (None, None) => (None, None),
            (Some((tb, _)), None) | (None, Some((tb, _))) if tb == b => return Ok(None),
            (Some((tb, t)), None) => (Some(tb), Some(t)),
            (None, Some((tb, t))) => {
                let wb = &self.book(tb)?.wb;
                let p = wb
                    .model()
                    .sheet_position(t)
                    .ok_or_else(OmError::app_defined)?;
                (
                    Some(tb),
                    (p + 1 < wb.model().sheet_count()).then(|| wb.model().sheet_at(p + 1).id),
                )
            }
        };
        if dest.is_none() {
            let sh = self.book(b)?.wb.model().sheet(s).map(|x| x.kind);
            if sh == Some(xlcalc_model::workbook::SheetKind::Chart) && !moving {
                return self.chart_sheet_to_new_book(b, s).map(Some);
            }
        }
        if moving && !self.moving_group {
            self.move_out_refused(b, &[s], dest.is_some())?;
        }
        let tb = match dest {
            Some(tb) => tb,
            None => {
                let name = format!("Book{}", self.next_book_number());
                let id = self.open_new(Workbook::empty(), name, String::new());
                self.book_mut(id)?.saved = true;
                id
            }
        };
        self.sync_links();
        let src_name = self.book(b)?.name.clone();
        let dst_name = self.book(tb)?.name.clone();
        let mut dst = Workbook::empty();
        match &mut self.book_mut(tb)?.wb {
            crate::app::BookWb::Own(w) => std::mem::swap(&mut **w, &mut dst),
            crate::app::BookWb::View(_) => return Err(OmError::app_defined()),
        }
        let done = dst.import_sheet(self.book(b)?.wb.own()?, s, &src_name, at);
        let new_id = done.as_ref().ok().copied();
        let new_name = new_id
            .and_then(|n| dst.model().sheet(n).map(|x| x.name.to_string()))
            .unwrap_or_default();
        if let Some(n) = new_id {
            let drawing = self.book(b)?.wb.doc().drawing(s).cloned();
            if let Some(mut d) = drawing {
                let sw = &self.book(b)?.wb;
                for c in d.shapes.iter_mut().filter_map(|s| s.chart.as_mut()) {
                    crate::chart_copy::copy_with_sheet(self.grid, sw.read(), &src_name, c, (s, n));
                }
                *dst.doc_mut().drawing_mut(n) = d;
            }
        }
        if let crate::app::BookWb::Own(w) = &mut self.book_mut(tb)?.wb {
            std::mem::swap(&mut **w, &mut dst);
        }
        done.map_err(edit_error)?;
        self.book_mut(tb)?.saved = false;
        self.sync_links();
        if moving && self.book(b)?.wb.model().sheet_count() < 2 {
            let close = Args {
                values: vec![Some(Variant::Bool(false))],
                put: None,
                lcid: a.lcid,
            };
            self.close_book(b, &close)?;
        } else if moving {
            let ghost = self
                .book(b)?
                .wb
                .model()
                .external_sheet(&dst_name, &new_name);
            self.book_mut(b)?
                .wb
                .own_mut()?
                .leave_sheet(s, ghost)
                .map_err(edit_error)?;
            self.sync_links();
        }
        self.active = Some(tb);
        Ok(Some(Variant::Bool(true)))
    }

    fn sheet_arg(&self, b: BookId, v: Option<&Variant>) -> Result<Option<SheetId>, OmError> {
        match v {
            None => Ok(None),
            Some(Variant::Dispatch(Some(id))) => match self.arena.get(*id) {
                Some(
                    Object::Worksheet(ob, s)
                    | Object::Chart(ob, s)
                    | Object::Module(ob, s)
                    | Object::Dialog(ob, s),
                ) if *ob == b => Ok(Some(*s)),
                _ => Err(OmError::app_defined()),
            },
            Some(_) => Err(OmError::app_defined()),
        }
    }

    fn refuse_if_protected(&self, b: BookId, what: &str) -> Result<(), OmError> {
        if self.book(b)?.protect.is_some() {
            return Err(OmError::app_defined_with(what));
        }
        Ok(())
    }

    pub(crate) fn protect_workbook(&mut self, b: BookId, a: &Args) -> Result<(), OmError> {
        let invalid = || OmError::exception(0x8007_0057_u32 as i32, None);
        let password = match a.get(0) {
            Some(Variant::Null) => return Err(invalid()),

            Some(v @ Variant::Bool(_)) => a.variant_string(v)?.unwrap_or_default(),
            v => crate::sheetprot::er_value_text(v, a)?,
        };
        let flag = |i: usize| -> Result<Option<bool>, OmError> {
            match a.get(i) {
                None => Ok(None),
                Some(Variant::Bool(f)) => Ok(Some(*f)),
                Some(_) => Err(invalid()),
            }
        };
        let structure = flag(1)?;
        flag(2)?;
        let book = self.book_mut(b)?;
        let current = book.protect.is_some();
        let want = structure.unwrap_or(!current);
        if want == current {
            return Ok(());
        }
        if let Some(Some(p)) = &book.protect {
            if !p.matches(Some(password.as_str())) {
                return Err(OmError::app_defined());
            }
        }

        let units: Vec<u16> = password.encode_utf16().take(255).collect();
        let kept = String::from_utf16_lossy(&units);
        book.protect = want.then(|| (!kept.is_empty()).then_some(crate::sheetprot::Pw::Text(kept)));
        Ok(())
    }

    pub(crate) fn unprotect_workbook(&mut self, b: BookId, a: &Args) -> Result<(), OmError> {
        let given = a.string(0)?;

        if given
            .as_ref()
            .is_some_and(|g| g.encode_utf16().count() > 255)
        {
            return Err(OmError::app_defined_with(
                "Unprotect method of Workbook class failed",
            ));
        }
        let book = self.book_mut(b)?;
        match &book.protect {
            Some(Some(p)) if !p.matches(given.as_deref()) => Err(OmError::app_defined_with(
                "The password you supplied is not correct. Verify that the CAPS LOCK key is off and be sure to use the correct capitalization.",
            )),
            _ => {
                book.protect = None;
                Ok(())
            }
        }
    }

    fn add_sheets(&mut self, b: BookId, kind: SheetsKind, a: &Args) -> Result<Variant, OmError> {
        let failed = || OmError::app_defined_with("Add method of Sheets class failed");
        self.refuse_if_protected(b, "Add method of Sheets class failed")?;

        let peer = |i: usize| -> Result<Option<SheetId>, OmError> {
            if let Some(Variant::Dispatch(Some(id))) = a.get(i) {
                if let Some(
                    Object::Worksheet(ob, s)
                    | Object::Chart(ob, s)
                    | Object::Module(ob, s)
                    | Object::Dialog(ob, s),
                ) = self.arena.get(*id)
                {
                    if *ob != b {
                        let pos = self
                            .book(*ob)
                            .map_err(|_| failed())?
                            .wb
                            .model()
                            .sheet_position(*s);
                        let p = pos.ok_or_else(failed)?;
                        let wb = &self.book(b).map_err(|_| failed())?.wb;
                        if p < wb.model().sheet_count() {
                            return Ok(Some(wb.model().sheet_at(p).id));
                        }

                        return Err(if i == 0 {
                            OmError::unsupported("Add before a position past the end")
                        } else {
                            failed()
                        });
                    }
                }
            }
            self.sheet_arg(b, a.get(i)).map_err(|_| failed())
        };

        let given = |i: usize| a.get(i).filter(|v| **v != Variant::Null);
        let before = given(0).map_or(Ok(None), |_| peer(0))?;
        let after = given(1).map_or(Ok(None), |_| peer(1))?;
        if before.is_some() && after.is_some() {
            return Err(failed());
        }

        let wb = &self.book(b)?.wb;
        let number =
            |v: &Variant| command_number(Some(v), a.lcid, wb.read()).map_err(|()| failed());
        let count = match given(2) {
            None => 1,
            Some(v) => number(v)?.map_or(1, sfix),
        };
        if !(1..=255).contains(&count) {
            return Err(failed());
        }

        let sheet_type = match given(3).filter(|v| !is_missing(v)) {
            None => match kind {
                SheetsKind::Charts => 2,
                SheetsKind::Macro => 3,
                SheetsKind::MacroIntl => 4,
                SheetsKind::Modules => 6,
                SheetsKind::Dialogs => 7,
                _ => 1,
            },
            Some(_)
                if matches!(
                    kind,
                    SheetsKind::Charts | SheetsKind::Modules | SheetsKind::Dialogs
                ) =>
            {
                return Err(failed())
            }

            Some(Variant::Bstr(s)) if kind == SheetsKind::All => {
                let titles = [
                    ("Worksheet", 1),
                    ("Chart", 2),
                    ("MS Excel 4.0 Macro", 3),
                    ("MS Excel 5.0 Dialog", 7),
                ];
                titles
                    .iter()
                    .find(|(title, _)| title.eq_ignore_ascii_case(s))
                    .map(|&(_, number)| number)
                    .ok_or_else(failed)?
            }
            Some(Variant::Cy(_) | Variant::Date(_)) if kind == SheetsKind::All => {
                return Err(failed())
            }
            Some(v) => {
                let mut x = number(v)?.ok_or_else(failed)?;

                if !matches!(
                    v,
                    Variant::Bstr(_) | Variant::Cy(_) | Variant::Date(_) | Variant::Array(_)
                ) {
                    x = match x {
                        -4109.0 => 2.0,
                        -4141.0 => 6.0,
                        -4167.0 => 1.0,
                        -4116.0 => 7.0,
                        other => other,
                    };
                }

                if kind == SheetsKind::Worksheets && !matches!(sfix(x), 1 | 3 | 4) {
                    return Err(failed());
                }
                let x = x.floor();
                if !(1.0..8.0).contains(&x) || x == 5.0 {
                    return Err(failed());
                }
                x as i32
            }
        };
        let macro_kind = match sheet_type {
            3 => Some(false),
            4 => Some(true),
            _ => None,
        };
        let chart = sheet_type == 2;
        let legacy = match sheet_type {
            6 => Some(SheetKind::Module),
            7 => Some(SheetKind::Dialog),
            _ => None,
        };
        let mark = self.notice_mark(b);
        let book = self.book_mut(b)?;

        let active = book.wb.model().active_sheet();
        let source = (chart
            && book
                .wb
                .model()
                .sheet(active)
                .is_some_and(|x| x.kind == SheetKind::Worksheet))
        .then(|| book.wb.model().selection_of(active).areas.first().copied())
        .flatten()
        .filter(|r| r.rows() * r.cols() > 1)
        .map(|r| (active, r));

        let next_after = after.and_then(|s| {
            let wb = &book.wb;
            let pos = wb.model().sheet_position(s)?;
            (pos + 1 < wb.model().sheet_count()).then(|| wb.model().sheet_at(pos + 1).id)
        });
        let mut last = None;
        let mut made = Vec::new();
        for _ in 0..count {
            let anchor = match (last, before) {
                (Some(l), Some(_)) => l,
                (_, b) => b.unwrap_or_else(|| book.wb.model().active_sheet()),
            };
            let (prefix, counter) = if legacy == Some(SheetKind::Module) {
                ("Module", &mut book.next_legacy.0)
            } else if legacy.is_some() {
                ("Dialog", &mut book.next_legacy.1)
            } else if macro_kind.is_some() {
                ("Macro", &mut book.next_macro.0)
            } else if chart {
                ("Chart", &mut book.next_chart)
            } else {
                ("Sheet", &mut book.next_sheet)
            };
            let mut name = format!("{prefix}{counter}");
            *counter += 1;
            while book.wb.model().sheet_by_name(&name).is_some() {
                name = format!("{prefix}{counter}");
                *counter += 1;
            }
            let target = match after {
                Some(s) => {
                    let pos = book
                        .wb
                        .model()
                        .sheet_position(s)
                        .ok_or_else(OmError::app_defined)?;

                    if pos + 1 < book.wb.model().sheet_count() {
                        Some(book.wb.model().sheet_at(pos + 1).id)
                    } else {
                        chart.then(|| last.unwrap_or(s))
                    }
                }
                None => Some(anchor),
            };
            let id = if let Some(legacy) = legacy {
                book.wb
                    .own_mut()?
                    .add_legacy_sheet_before(&name, legacy, target)
            } else if let Some(intl) = macro_kind {
                book.wb
                    .own_mut()?
                    .add_macro_sheet_before(&name, intl, target)
            } else if chart {
                book.wb.own_mut()?.add_chart_sheet_before(&name, target)
            } else {
                book.wb.own_mut()?.add_sheet_before(&name, target)
            }
            .map_err(edit_error)?;
            last = Some(id);
            made.push(id);
        }
        let mut id = last.ok_or_else(OmError::app_defined)?;

        if legacy == Some(SheetKind::Module) {
            for &module in &made {
                book.wb
                    .own_mut()?
                    .set_sheet_state(module, SheetState::VeryHidden)
                    .map_err(edit_error)?;
            }
            book.wb
                .own_mut()?
                .set_active_sheet(active)
                .map_err(edit_error)?;
            if kind != SheetsKind::Modules {
                id = active;
            }
        }

        if let Some(named) = before.or(next_after).or(after) {
            let log = book.wb.own_mut()?.notices_mut();
            let mark = mark.min(log.len());
            if let Some(Notice::SheetActivated { previous, .. }) = log[mark..]
                .iter_mut()
                .find(|n| matches!(n, Notice::SheetActivated { .. }))
            {
                *previous = named;
            }
        }
        if let Some((ss, rect)) = source {
            for &c in &made {
                let r = self.chart_sheet_ref(b, c)?;
                let wb = &mut self.book_mut(b)?.wb;
                let (by, series) = xlcalc_model::chart_src::series_from_block(
                    wb.own()?.model(),
                    ss,
                    rect,
                    None,
                    51,
                    &[],
                );
                if let Some(ch) = wb
                    .own_mut()?
                    .doc_mut()
                    .drawing_mut(c)
                    .get_mut(r.id)
                    .and_then(|s| s.chart.as_mut())
                {
                    ch.plot_by = by;
                    ch.series = series;
                    ch.source = Some((ss, rect));
                }
            }
        }
        Ok(self.sheet_object(b, id))
    }

    pub(crate) fn chart_member(
        &mut self,
        b: BookId,
        s: SheetId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        if self.book(b)?.wb.model().sheet(s).is_none() {
            return Err(OmError::object_required());
        }
        match (m.name, m.kind) {
            (
                "Name" | "Index" | "Visible" | "Delete" | "Activate" | "Select" | "Move" | "Copy",
                _,
            ) => self.worksheet_member(b, s, m, a),

            ("Type", Get) => Ok(Variant::I4(3)),
            ("Next" | "Previous", Get) => self.sheet_neighbour(b, s, m.name == "Next"),
            ("Parent", Get) => Ok(self.alloc(Object::Workbook(b))),
            _ => {
                let r = self.chart_sheet_ref(b, s)?;
                self.chart_draw_member(&r, m, a)
            }
        }
    }

    fn sheet_neighbour(&mut self, b: BookId, s: SheetId, next: bool) -> Result<Variant, OmError> {
        let wb = &self.book(b)?.wb;
        let pos = wb
            .model()
            .sheet_position(s)
            .ok_or_else(OmError::object_required)?;
        let other = if next {
            (pos + 1 < wb.model().sheet_count()).then(|| wb.model().sheet_at(pos + 1).id)
        } else {
            pos.checked_sub(1).map(|p| wb.model().sheet_at(p).id)
        };
        Ok(match other {
            Some(o) => self.sheet_object(b, o),
            None => Variant::Dispatch(None),
        })
    }

    pub(crate) fn legacy_sheet_member(
        &mut self,
        b: BookId,
        s: SheetId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        let module = self.book(b)?.wb.model().sheet(s).map(|x| x.kind) == Some(SheetKind::Module);
        match m.name {
            "_CodeName" | "CodeName" => Err(OmError::app_defined()),
            "Shapes" if module => Err(OmError::app_defined()),
            _ => self.worksheet_member(b, s, m, a),
        }
    }

    pub(crate) fn worksheet_member(
        &mut self,
        b: BookId,
        s: SheetId,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        let sheet_gone = |wb: xlcalc_calc::host::BookRef<'_>| wb.model.sheet(s).is_none();
        if sheet_gone(self.book(b)?.wb.read()) {
            return Err(OmError::object_required());
        }
        if let Some(r) = self.sheet_stored_option(b, s, m, a) {
            return r;
        }
        match (m.name, m.kind) {
            ("Parent", Get) => Ok(self.alloc(Object::Workbook(b))),
            ("_CodeName", Get) => Ok(Variant::Bstr(
                self.has_vba_content(b)?
                    .then(|| self.code_name(b, Some(s)))
                    .transpose()?
                    .unwrap_or_default(),
            )),
            ("_CodeName", Put) => {
                self.put_string(a)?;
                Err(OmError::app_defined())
            }
            ("Name", Get) => Ok(Variant::Bstr(
                self.book(b)?
                    .wb
                    .model()
                    .sheet(s)
                    .map(|x| x.name.clone())
                    .unwrap_or_default(),
            )),
            ("Name", Put) => {
                match a.put.as_ref() {
                    Some(v) if crate::conv::is_missing(v) => {
                        return Err(OmError::hresult(crate::error::DISP_E_PARAMNOTOPTIONAL))
                    }
                    Some(Variant::Null | Variant::Error(_)) => {
                        return Err(OmError::arg(crate::error::DISP_E_TYPEMISMATCH, 0))
                    }
                    _ => {}
                }
                if self.book(b)?.protect.is_some() {
                    return Err(OmError::app_defined());
                }

                let name = match Application::put_value(a).get(0) {
                    Some(Variant::Bool(x)) => if *x { "True" } else { "False" }.to_string(),
                    Some(Variant::Dispatch(_) | Variant::Array(_)) => {
                        return Err(OmError::arg(crate::error::DISP_E_TYPEMISMATCH, 0))
                    }
                    _ => self.put_string(a)?,
                };

                if self
                    .book(b)?
                    .wb
                    .model()
                    .sheets()
                    .any(|x| x.id != s && x.name == name)
                {
                    let mut e = OmError::app_defined_with(
                        "That name is already taken. Try a different one.",
                    );
                    e.error_info = true;
                    return Err(e);
                }
                let was = self
                    .book(b)?
                    .wb
                    .model()
                    .sheet(s)
                    .map(|x| x.name.to_string());
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .rename_sheet(s, &name)
                    .map_err(edit_error)?;
                if let Some(was) = was {
                    self.follow_source_rename(b, false, &was, &name);
                }
                Ok(Variant::Empty)
            }
            ("Type", Get) => Ok(Variant::I4(
                match self.book(b)?.wb.model().sheet(s).map(|x| x.kind) {
                    Some(SheetKind::Macro) => 3,
                    Some(SheetKind::MacroIntl) => 4,
                    _ => -4167,
                },
            )),
            ("Next" | "Previous", Get) => self.sheet_neighbour(b, s, m.name == "Next"),
            ("Index", Get) => Ok(Variant::I4(
                self.book(b)?
                    .wb
                    .model()
                    .sheet_position(s)
                    .map_or(0, |p| p as i32 + 1),
            )),
            ("Range", Get) => self.range_of_args(b, s, a, true),
            ("Cells", Get) => self.sheet_range(b, s, Mode::Cells),
            ("Hyperlinks", Get) => Ok(self.alloc(Object::Hyperlinks(b, s, whole_sheet(self.grid)))),
            ("Comments", Get) => Ok(self.alloc(Object::Comments(b, s))),
            ("CommentsThreaded", Get) => Ok(self.alloc(Object::ThreadList(b, s, None))),
            ("Rows", Get) => self.sheet_range(b, s, Mode::Rows),
            ("Columns", Get) => self.sheet_range(b, s, Mode::Columns),
            ("UsedRange", Get) => {
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .recompute_used_range(Some(s));
                let rect = self
                    .book(b)?
                    .wb
                    .model()
                    .used_range_with_formats(s)
                    .unwrap_or_else(|| Rect::cell(0, 0));
                self.new_range(b, s, rect, Mode::Cells)
            }
            ("Evaluate" | "_Evaluate", Func) => self.evaluate_member(Some(b), Some(s), a),
            ("Calculate", Func) => {
                self.book_mut(b)?.wb.own_mut()?.calculate_sheet(s);
                Ok(Variant::Bool(true))
            }
            (
                "AutoFilter" | "_AutoFilter" | "AutoFilterMode" | "FilterMode" | "ShowAllData"
                | "StandardWidth" | "StandardHeight",
                _,
            ) => self.sheet_view_member(b, s, m, a),
            ("Shapes" | "ChartObjects", Get | Func) => self.sheet_draw_member(b, s, m, a),
            ("DrawingObjects", Get | Func) => self.drawing_object(b, s, m, a),
            (name, Get | Func) if crate::controls::is_collection_member(name) => {
                self.sheet_controls_member(b, s, m, a)
            }
            ("Names", Get) => Ok(self.alloc(Object::Names(b, Some(s)))),
            ("Scenarios", Func) => self.sheet_scenarios(b, s, a),
            ("CustomProperties", Get) => Ok(self.alloc(Object::CustomProperties(b, s))),
            ("OLEObjects", Get | Func) => {
                if a.get(0).is_some() {
                    return Err(OmError::app_defined_with(
                        "Unable to get the OLEObjects property of the Worksheet class",
                    ));
                }
                Ok(self.alloc(Object::OleObjects(b)))
            }
            ("Sort", Get) => Ok(self.alloc(Object::Sort(SortOwner::Sheet(b, s)))),
            ("ListObjects", Get) => Ok(self.alloc(Object::ListObjects(b, s))),
            ("Activate", Func) => {
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .set_active_sheet(s)
                    .map_err(edit_error)?;
                self.active = Some(b);
                Ok(Variant::Bool(true))
            }

            ("Select", Func) => {
                let wb = &mut self.book_mut(b)?.wb;
                if wb.model().sheet_state(s) != Some(SheetState::Visible) {
                    return Err(OmError::app_defined_with(
                        "Select method of Worksheet class failed",
                    ));
                }
                if matches!(a.get(0), Some(Variant::Bstr(_))) {
                    return Err(OmError::app_defined());
                }
                if matches!(a.get(0), Some(Variant::Empty)) {
                    return Ok(Variant::Bool(true));
                }
                let add = matches!(a.get(0), Some(Variant::Bool(false)));
                self.group_select(b, s, add)?;
                self.active = Some(b);
                Ok(Variant::Bool(true))
            }
            ("Visible", Get) => Ok(Variant::I4(
                match self.book(b)?.wb.model().sheet_state(s).unwrap_or_default() {
                    SheetState::Visible => -1,
                    SheetState::Hidden => 0,
                    SheetState::VeryHidden => 2,
                },
            )),

            ("Visible", Put) => {
                let bad = || OmError::unable_to_set("Visible", "Worksheet");
                let protected = self.book(b)?.protect.is_some();
                let x = command_number(a.put.as_ref(), a.lcid, self.book(b)?.wb.read())
                    .map_err(|()| bad())?;
                let state = match x.map_or(0, sfix) {
                    -1 | 1 => SheetState::Visible,

                    0 if x.is_some_and(|x| x.to_bits() >> 48 != 0) => SheetState::VeryHidden,
                    0 => SheetState::Hidden,
                    2 => SheetState::VeryHidden,
                    _ => return Err(bad()),
                };

                if protected {
                    return if self.book(b)?.wb.model().sheet_state(s) == Some(state) {
                        Ok(Variant::Empty)
                    } else {
                        Err(bad())
                    };
                }
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .set_sheet_state(s, state)
                    .map_err(|_| bad())?;
                Ok(Variant::Empty)
            }

            ("CodeName", Get) if !self.has_vba_content(b)? => Ok(Variant::Bstr(
                self.sheet_code_name(b, s).unwrap_or_default(),
            )),
            ("CodeName", Get) => Ok(Variant::Bstr(self.code_name(b, Some(s))?)),

            ("Delete" | "Move" | "Copy", Func)
                if self.book(b)?.wb.model().sheet_state(s) == Some(SheetState::VeryHidden) =>
            {
                Err(OmError::app_defined_with(&format!(
                    "{} method of Worksheet class failed",
                    m.name
                )))
            }
            ("Delete", Func) if self.display_alerts => Ok(Variant::Bool(false)),
            ("Delete", Func) => {
                self.refuse_if_protected(b, "Delete method of Worksheet class failed")?;
                self.delete_one_sheet(b, s)?;
                Ok(Variant::Bool(true))
            }
            ("HPageBreaks" | "VPageBreaks", Get) => {
                Ok(self.alloc(Object::PageBreaks(m.name == "HPageBreaks", Some((b, s)))))
            }
            ("ResetAllPageBreaks", Func) => {
                let bk = self.book_mut(b)?;
                bk.wb.own_mut()?.doc_mut().reset_page_breaks(s);

                if let Some(p) = bk.page_setup.get_mut(&s) {
                    p.zoom = p.zoom.map(|_| 100);
                    p.list_zoom = p.zoom.unwrap_or(0);
                }
                Ok(Variant::Empty)
            }
            ("Paste", Func) => self.sheet_paste(b, s, m, a),
            ("Move" | "Copy", Func) => {
                if self.book(b)?.protect.is_some() {
                    return Err(if m.name == "Move" {
                        OmError::app_defined_with("Move method of Worksheet class failed")
                    } else {
                        OmError::app_defined_with("Workbook is protected and cannot be changed.")
                    });
                }

                let a = &Args {
                    values: a
                        .values
                        .iter()
                        .map(|v| v.clone().filter(|v| *v != Variant::Null))
                        .collect(),
                    put: None,
                    lcid: a.lcid,
                };
                if let Some(r) = self.sheet_to_other_book(b, s, m.name == "Move", a)? {
                    return Ok(r);
                }
                let before = self.sheet_arg(b, a.get(0))?;
                let after = self.sheet_arg(b, a.get(1))?;

                if before.is_some() == after.is_some() {
                    return Err(OmError::app_defined());
                }
                let wb = &mut self.book_mut(b)?.wb;

                let want = match (before, after) {
                    (Some(t), _) => wb.model().sheet_position(t),
                    (None, Some(t)) => wb.model().sheet_position(t).map(|p| p + 1),
                    _ => None,
                }
                .ok_or_else(OmError::app_defined)?;
                let shown = |wb: &xlcalc::Workbook, i: usize| {
                    wb.model().sheet_state(wb.model().sheet_at(i).id)
                        == Some(xlcalc_model::workbook::SheetState::Visible)
                };
                let n = wb.model().sheet_count();
                let place = (want..n)
                    .find(|&i| {
                        shown(
                            wb.own()
                                .expect("a read-only view book is never borrowed mutably"),
                            i,
                        )
                    })
                    .unwrap_or_else(|| {
                        (0..n)
                            .rev()
                            .find(|&i| {
                                shown(
                                    wb.own()
                                        .expect("a read-only view book is never borrowed mutably"),
                                    i,
                                )
                            })
                            .map_or(n, |i| i + 1)
                    });
                let target = (place < n).then(|| wb.model().sheet_at(place).id);

                if m.name == "Move" {
                    wb.own_mut()?.move_sheet(s, target).map_err(edit_error)?;
                } else {
                    let copy = wb.own_mut()?.copy_sheet(s, target).map_err(edit_error)?;

                    self.book_mut(b)?.next_sheet += 1;
                    self.copy_document_module(b, s, copy)?;
                    self.copy_controls(b, s, copy)?;

                    let book = self.book_mut(b)?;
                    if let Some(p) = book.sheet_prot.get(&s).cloned() {
                        book.wb
                            .own_mut()?
                            .formats_edit(|e| e.set_contents_protected(copy, p.contents));
                        book.sheet_prot.insert(copy, p);
                    }
                    if let Some(p) = book.page_setup.get(&s).cloned() {
                        book.page_setup.insert(copy, p);
                    }
                }
                Ok(Variant::Bool(true))
            }
            ("ProtectContents", Get) => Ok(Variant::Bool(self.sheet_prot(b, s).contents)),
            ("ProtectDrawingObjects", Get) => Ok(Variant::Bool(self.sheet_prot(b, s).objects)),
            ("ProtectScenarios", Get) => Ok(Variant::Bool(self.sheet_prot(b, s).scenarios)),
            ("ProtectionMode", Get) => Ok(Variant::Bool(self.sheet_prot(b, s).ui_only)),
            ("EnableSelection", Get) => Ok(Variant::I4(self.sheet_prot(b, s).selection)),
            ("EnableSelection", Put) => {
                self.coerce_wb_put(m, a)?;
                let v = self.put_i32(a)?;
                let v = match v {
                    0 | 1 | -4142 => v,
                    2 => -4142,
                    _ => return Err(OmError::app_defined()),
                };
                self.set_enable_selection(b, s, v)?;
                Ok(Variant::Empty)
            }
            ("Protection", Get) => Ok(self.alloc(Object::Protection(b, s))),
            ("Outline", Get) => Ok(self.alloc(Object::Outline(b, s))),
            ("Tab", Get) => Ok(self.alloc(Object::Tab(b, s))),
            ("PageSetup", Get) => Ok(self.alloc(Object::PageSetup(b, s))),
            ("Protect", Func) => {
                self.protect_sheet(b, s, a)?;
                Ok(Variant::Empty)
            }
            ("Unprotect", Func) => Ok(if self.unprotect_sheet(b, s, a)? {
                Variant::Bool(true)
            } else {
                Variant::Null
            }),
            ("CircularReference", Get) => {
                let hit = self.book(b)?.wb.read().circular_ref_on(s);
                match hit {
                    Some(c) => self.new_range(b, s, Rect::cell(c.row, c.col), Mode::Cells),
                    None => Ok(Variant::Dispatch(None)),
                }
            }
            _ => Err(unsupported("_Worksheet", m)),
        }
    }

    fn name_list(&self, b: BookId, scope: Option<SheetId>) -> Result<Vec<NameEntry>, OmError> {
        let wb = &self.book(b)?.wb;
        let mut list: Vec<NameEntry> = wb
            .model()
            .names()
            .iter()
            .filter(|d| scope.is_none() || d.scope == scope)
            .map(|d| NameEntry {
                shown: match d.scope.and_then(|s| wb.model().sheet(s)) {
                    Some(sh) => {
                        format!("{}!{}", xlcalc::sheet_name_text(&sh.name), d.name)
                    }
                    None => d.name.clone(),
                },
                bare: d.name.clone(),
                scope: d.scope,
            })
            .collect();
        if scope.is_none() {
            for h in wb.model().names().hidden() {
                if wb
                    .model()
                    .names()
                    .get(&xlcalc_core::text::name_key(h), None)
                    .is_none()
                {
                    list.push(NameEntry {
                        shown: h.to_string(),
                        bare: h.to_string(),
                        scope: None,
                    });
                }
            }
        }

        list.sort_by(|x, y| {
            xlcalc_core::text::collate_compare(&x.bare, &y.bare)
                .then_with(|| x.scope.is_none().cmp(&y.scope.is_none()))
                .then_with(|| {
                    let key = |e: &NameEntry| {
                        e.scope
                            .and_then(|s| wb.model().sheet(s))
                            .map_or_else(|| e.shown.to_lowercase(), |s| s.name.to_lowercase())
                    };
                    key(x).cmp(&key(y))
                })
        });
        Ok(list)
    }

    fn name_handle(&mut self, b: BookId, e: &NameEntry) -> Variant {
        let key = xlcalc_core::text::name_key(&e.bare);
        let serial = self.book(b).map_or(0, |bk| {
            bk.wb.model().names().definition_serial(&key, e.scope)
        });
        self.alloc(Object::Name(b, e.scope, key, serial))
    }

    pub(crate) fn names_member(
        &mut self,
        b: BookId,
        scope: Option<SheetId>,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        match m.name {
            "Count" => Ok(Variant::I4(self.name_list(b, scope)?.len() as i32)),
            "Item" | "_Default" => {
                let list = self.name_list(b, scope)?;
                let found = match (a.get(0), a.get(1)) {
                    (Some(Variant::Bstr(t)), _) | (None, Some(Variant::Bstr(t))) => {
                        let wb = &self.book(b)?.wb;
                        let first = wb.model().sheets().next().map(|x| x.id);
                        let key = xlcalc_core::text::name_key(t);
                        let preferred = if scope.is_some() || t.contains('!') {
                            None
                        } else if first
                            .is_some_and(|f| wb.model().names().get(&key, Some(f)).is_some())
                        {
                            first
                        } else if wb.model().names().get(&key, None).is_some()
                            && wb
                                .model()
                                .names()
                                .get(&key, Some(wb.model().active_sheet()))
                                .is_some()
                        {
                            Some(wb.model().active_sheet())
                        } else {
                            None
                        };
                        match preferred.and_then(|p| {
                            list.iter().find(|e| {
                                e.scope == Some(p) && xlcalc_core::text::name_key(&e.bare) == key
                            })
                        }) {
                            Some(e) => e.clone(),

                            None => list
                                .iter()
                                .find(|e| {
                                    e.shown.eq_ignore_ascii_case(t)
                                        || (scope.is_some() || e.scope.is_none())
                                            && e.bare.eq_ignore_ascii_case(t)
                                        || scope.is_some()
                                            && e.scope == scope
                                            && t.rsplit_once('!')
                                                .is_some_and(|x| e.bare.eq_ignore_ascii_case(x.1))
                                })
                                .cloned()
                                .ok_or_else(OmError::app_defined)?,
                        }
                    }
                    (Some(v), _) => {
                        let n = Args {
                            values: vec![Some(v.clone())],
                            put: None,
                            lcid: a.lcid,
                        }
                        .i32(0)?
                        .unwrap_or(0);
                        usize::try_from(n - 1)
                            .ok()
                            .and_then(|i| list.get(i))
                            .cloned()
                            .ok_or_else(OmError::bad_index)?
                    }
                    (None, None) => {
                        if a.get(2).is_none() {
                            return Err(OmError::hresult(crate::error::DISP_E_MEMBERNOTFOUND));
                        }
                        let t = a.string(2)?.ok_or_else(OmError::app_defined)?;
                        let wb = &self.book(b)?.wb;
                        list.iter()
                            .find(|e| {
                                wb.model()
                                    .names()
                                    .get(&xlcalc_core::text::name_key(&e.bare), e.scope)
                                    .is_some_and(|d| {
                                        format!("={}", wb.read().name_refers_to(d))
                                            .eq_ignore_ascii_case(&t)
                                    })
                            })
                            .cloned()
                            .ok_or_else(OmError::app_defined)?
                    }
                    _ => return Err(OmError::app_defined()),
                };
                Ok(self.name_handle(b, &found))
            }
            "_NewEnum" => {
                let list = self.name_list(b, scope)?;
                let items = list.iter().map(|e| self.name_handle(b, e)).collect();
                Ok(self.alloc_enumerator(items))
            }
            "Add" => {
                if a.get(4) == Some(&Variant::Bool(true)) {
                    let mut e = OmError::app_defined_with("Shortcut key must be a letter.");
                    e.error_info = true;
                    return Err(e);
                }
                let name = a
                    .string(0)?
                    .or(a.string(6)?)
                    .ok_or_else(OmError::app_defined)?;
                let r1c1 = a.string(1)?.or(a.string(7)?).is_none();
                let refers = match a.string(1)?.or(a.string(7)?) {
                    Some(t) => t,

                    None => {
                        let t = a
                            .string(9)?
                            .or(a.string(10)?)
                            .ok_or_else(OmError::app_defined)?;
                        if t.starts_with('=') {
                            crate::range::r1c1_to_a1(self.grid, &t, 0, 0)
                                .ok_or_else(OmError::app_defined)?
                        } else {
                            t
                        }
                    }
                };

                let refers = if refers.trim().parse::<f64>().is_ok() {
                    format!("={}", refers.trim())
                } else {
                    refers
                };
                let wb = &mut self.book_mut(b)?.wb;
                if r1c1 {
                    wb.own_mut()?.define_name_active_r1c1(&name, &refers, scope)
                } else {
                    wb.own_mut()?.define_name_active(&name, &refers, scope)
                }
                .map_err(edit_error)?;

                let text = refers.trim().trim_start_matches('=');
                let active = wb.model().active_sheet();
                match crate::addr::parse_range_text(wb.read(), active, &text.replace('$', "")) {
                    Some((sheet, rect)) => {
                        wb.own_mut()?
                            .note_exact_cell_format(xlcalc_core::address::CellAddr::new(
                                sheet, rect.r0, rect.c0,
                            ))
                    }
                    None => wb.own_mut()?.note_number_format(None),
                }
                let bare = name.rsplit_once('!').map_or(name.as_str(), |x| x.1);

                let want = match name.rsplit_once('!') {
                    _ if scope.is_some() => scope,
                    Some((sh, _)) => wb
                        .model()
                        .sheet_by_name(sh.trim_matches('\''))
                        .map(|s| s.id),
                    None => {
                        let active = wb.model().active_sheet();
                        wb.model()
                            .names()
                            .get(&xlcalc_core::text::name_key(bare), Some(active))
                            .map(|_| active)
                    }
                };
                let def = wb
                    .model()
                    .names()
                    .iter()
                    .filter(|d| d.name.eq_ignore_ascii_case(bare))
                    .find(|d| d.scope == want)
                    .cloned()
                    .ok_or_else(OmError::app_defined)?;
                let entry = NameEntry {
                    shown: def.name.clone(),
                    bare: def.name.clone(),
                    scope: def.scope,
                };

                if let Some(t) = a.i32(3).ok().flatten().filter(|t| matches!(t, 1 | 2)) {
                    let key = xlcalc_core::text::name_key(&def.name);
                    self.book_mut(b)?
                        .wb
                        .own_mut()?
                        .names_edit(|e| e.set_macro_type(&key, def.scope, Some(t)));
                }
                if a.bool(2).ok().flatten() == Some(false) {
                    let key = xlcalc_core::text::name_key(&def.name);
                    self.book_mut(b)?
                        .wb
                        .own_mut()?
                        .names_edit(|e| e.set_visible(&key, def.scope, false));
                }
                Ok(self.name_handle(b, &entry))
            }
            _ => Err(unsupported("Names", m)),
        }
    }

    pub(crate) fn name_member(
        &mut self,
        b: BookId,
        scope: Option<SheetId>,
        key: &str,
        m: &'static Member,
        a: &Args,
    ) -> Result<Variant, OmError> {
        use InvokeKind::*;
        if m.name == "MacroType" && m.kind == Put {
            let t = Application::put_value(a)
                .i32(0)?
                .ok_or_else(OmError::app_defined)?;
            let wb = &mut self.book_mut(b)?.wb;
            if wb.model().names().get(key, scope).is_none() {
                return Err(OmError::object_required());
            }

            if !matches!(t, 1 | 2 | -4142) {
                return Err(OmError::app_defined());
            }
            wb.own_mut()?
                .names_edit(|e| e.set_macro_type(key, scope, (t != -4142).then_some(t)));
            return Ok(Variant::Empty);
        }

        if matches!(m.name, "Category" | "CategoryLocal") {
            let macro_name = self
                .book(b)?
                .wb
                .model()
                .names()
                .macro_type(key, scope)
                .is_some();
            if m.kind == InvokeKind::Get && macro_name {
                return Ok(Variant::Bstr("User Defined".into()));
            }
            return Err(OmError::app_defined());
        }
        let wb = &self.book(b)?.wb;
        let Some(def) = wb.model().names().get(key, scope).cloned() else {
            let h = scope
                .is_none()
                .then(|| wb.model().names().hidden_get(key).map(str::to_string))
                .flatten()
                .ok_or_else(OmError::object_required)?;
            return match (m.name, m.kind) {
                ("Name" | "NameLocal", Get) => Ok(Variant::Bstr(h)),
                ("RefersTo" | "RefersToLocal" | "Value" | "_Default", Get) => {
                    Ok(Variant::Bstr("=#NAME?".into()))
                }
                ("RefersToR1C1" | "RefersToR1C1Local", Get) => Ok(Variant::Bstr("=#NAME?".into())),
                ("Visible", Get) => Ok(Variant::Bool(false)),
                ("Parent", Get) => Ok(self.alloc(Object::Workbook(b))),
                ("Delete", Func) => {
                    self.book_mut(b)?
                        .wb
                        .own_mut()?
                        .names_edit(|e| e.delete_hidden(key));
                    Ok(Variant::Empty)
                }
                _ => Err(unsupported("Name", m)),
            };
        };
        let shown = match def.scope.and_then(|s| wb.model().sheet(s)) {
            Some(sh) => format!("{}!{}", xlcalc::sheet_name_text(&sh.name), def.name),
            None => def.name.clone(),
        };
        match (m.name, m.kind) {
            ("Comment", Get) => Ok(Variant::Bstr(
                wb.model()
                    .names()
                    .notes(key, scope)
                    .map(|n| n.comment.clone())
                    .unwrap_or_default(),
            )),
            ("Comment", Put) => {
                let text = Application::put_value(a)
                    .string(0)?
                    .ok_or_else(OmError::type_mismatch)?;

                let text: String = text.chars().take(255).collect();
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .names_edit(|e| e.set_notes(key, scope, Some(text), None));
                Ok(Variant::Empty)
            }

            ("ShortcutKey", Get | Put) if wb.model().names().macro_type(key, scope).is_none() => {
                Err(OmError::app_defined())
            }

            ("ShortcutKey", Get) => Ok(Variant::Bstr(
                wb.model()
                    .names()
                    .notes(key, scope)
                    .and_then(|n| n.shortcut.clone())
                    .unwrap_or_default(),
            )),

            ("ShortcutKey", Put) => {
                let put = Application::put_value(a);
                let text = match put.get(0) {
                    Some(Variant::Null | Variant::Empty) => String::new(),
                    Some(Variant::Bool(v)) => if *v { "True" } else { "False" }.to_string(),
                    _ => put.string(0)?.ok_or_else(OmError::type_mismatch)?,
                };
                let first = text.chars().next();
                if first.is_some_and(|c| !c.is_ascii_alphabetic()) {
                    return Err(OmError::app_defined());
                }
                let key_text: String = first.into_iter().collect();
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .names_edit(|e| e.set_notes(key, scope, None, Some(key_text)));
                Ok(Variant::Empty)
            }
            ("WorkbookParameter", Get) => Ok(Variant::Bool(false)),

            ("WorkbookParameter", Put) => Err(OmError::exception(0x8007_0057_u32 as i32, None)),
            (
                "RefersTo" | "RefersToR1C1" | "RefersToLocal" | "RefersToR1C1Local" | "Value",
                Put,
            ) => {
                let mut text = Application::put_value(a)
                    .string(0)?
                    .ok_or_else(OmError::type_mismatch)?;

                if let Some(Variant::Bool(v)) = a.put {
                    text = if v { "=TRUE" } else { "=FALSE" }.to_string();
                }

                if matches!(a.put, Some(Variant::Null | Variant::Empty)) {
                    text = "=#N/A".to_string();
                }

                if text.is_empty() {
                    self.book_mut(b)?.wb.own_mut()?.delete_name(key, scope);
                    return Ok(Variant::Empty);
                }

                if text.trim().parse::<f64>().is_ok() {
                    text = format!("={}", text.trim());
                }
                let name = def.name.clone();
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .define_name(&name, &text, def.scope)
                    .map_err(|e| match e {
                        EditError::Compile(_) | EditError::Parse(_) => formula_refusal(&text),
                        e => edit_error(e),
                    })?;
                Ok(Variant::Empty)
            }
            ("Visible", Put) => {
                let v = Application::put_value(a)
                    .bool(0)?
                    .ok_or_else(OmError::type_mismatch)?;
                self.book_mut(b)?
                    .wb
                    .own_mut()?
                    .names_edit(|e| e.set_visible(key, scope, v));
                Ok(Variant::Empty)
            }

            ("Name", Put) => {
                let new = Application::put_value(a)
                    .string(0)?
                    .ok_or_else(OmError::type_mismatch)?;
                let old = def.name.clone();
                let done = self
                    .book_mut(b)?
                    .wb
                    .own_mut()?
                    .rename_name(&old, def.scope, &new);
                if done.is_ok() && def.scope.is_none() {
                    self.follow_source_rename(b, true, &old, &new);
                }
                Ok(Variant::Empty)
            }
            ("Name" | "NameLocal", Get) => Ok(Variant::Bstr(shown)),
            ("RefersTo" | "RefersToLocal" | "Value" | "_Default", Get) => Ok(Variant::Bstr(
                format!("={}", wb.read().name_refers_to(&def)),
            )),
            ("RefersToR1C1" | "RefersToR1C1Local", Get) => Ok(Variant::Bstr(format!(
                "={}",
                wb.read().name_refers_to_r1c1(&def)
            ))),

            ("ValidWorkbookParameter", Get) => {
                let text = wb.read().name_refers_to(&def);
                let absolute = text
                    .rsplit('!')
                    .next()
                    .is_some_and(|t| t.matches('$').count() == 2 && !t.contains(':'));
                Ok(Variant::Bool(
                    def.scope.is_none()
                        && absolute
                        && parse_range_text(wb.read(), wb.model().active_sheet(), &text)
                            .is_some_and(|(_, rect)| rect.is_cell()),
                ))
            }
            ("RefersToRange", Get) => {
                let text = wb.read().name_refers_to(&def);
                let default = def.scope.unwrap_or(wb.model().active_sheet());
                let (sheet, rects) =
                    parse_areas_text(wb.read(), default, &text).ok_or_else(OmError::app_defined)?;
                self.new_multi(b, sheet, &rects, Mode::Cells)
            }
            ("Index", Get) => {
                let list = self.name_list(b, None)?;
                let at = list
                    .iter()
                    .position(|e| e.scope == def.scope && e.bare.eq_ignore_ascii_case(&def.name));
                Ok(Variant::I4(at.map_or(1, |i| i as i32 + 1)))
            }
            ("Visible", Get) => Ok(Variant::Bool(wb.model().names().is_visible(key, scope))),
            ("MacroType", Get) => Ok(Variant::I4(
                wb.model().names().macro_type(key, scope).unwrap_or(-4142),
            )),
            ("Parent", Get) => Ok(self.alloc(match def.scope {
                Some(s) => Object::Worksheet(b, s),
                None => Object::Workbook(b),
            })),
            ("Delete", Func) => {
                self.book_mut(b)?.wb.own_mut()?.delete_name(key, scope);
                Ok(Variant::Empty)
            }
            _ => Err(unsupported("Name", m)),
        }
    }

    pub(crate) fn range_name_get(
        &mut self,
        b: BookId,
        sheet: SheetId,
        rect: Rect,
    ) -> Result<Variant, OmError> {
        let wb = &self.book(b)?.wb;
        let want = self.range_refers_text(wb.own()?, sheet, rect);
        let found = wb.model().names().iter().find(|d| {
            d.scope.is_none_or(|s| s == sheet)
                && wb.read().name_refers_to(d).eq_ignore_ascii_case(&want)
        });
        let entry = found
            .map(|d| NameEntry {
                shown: d.name.clone(),
                bare: d.name.clone(),
                scope: d.scope,
            })
            .ok_or_else(OmError::app_defined)?;
        Ok(self.name_handle(b, &entry))
    }

    pub(crate) fn range_name_put(
        &mut self,
        b: BookId,
        sheet: SheetId,
        rect: Rect,
        name: &str,
    ) -> Result<Variant, OmError> {
        let refers = format!(
            "={}",
            self.range_refers_text(self.book(b)?.wb.own()?, sheet, rect)
        );
        self.book_mut(b)?
            .wb
            .own_mut()?
            .define_name_active(name, &refers, None)
            .map_err(edit_error)?;
        Ok(Variant::Empty)
    }

    pub(crate) fn range_create_names(
        &mut self,
        b: BookId,
        sheet: SheetId,
        rect: Rect,
        sides: [bool; 4],
    ) -> Result<(), OmError> {
        let [top, left, bottom, right] = sides;
        let r_lo = rect.r0 + u32::from(top);
        let r_hi = rect.r1.saturating_sub(u32::from(bottom));
        let c_lo = rect.c0 + u32::from(left);
        let c_hi = rect.c1.saturating_sub(u32::from(right));
        if r_lo > r_hi || c_lo > c_hi {
            return Ok(());
        }
        let mut defs: Vec<(Option<String>, Rect)> = Vec::new();
        {
            let wb = &self.book(b)?.wb;
            let label = |r: u32, c: u32| {
                label_name(
                    wb.read()
                        .shown_text(xlcalc_core::address::CellAddr::new(sheet, r, c))
                        .trim(),
                )
            };
            for c in c_lo..=c_hi {
                let col = Rect::new(r_lo, c, r_hi, c);
                if top {
                    defs.push((label(rect.r0, c), col));
                }
                if bottom {
                    defs.push((label(rect.r1, c), col));
                }
            }
            for r in r_lo..=r_hi {
                let row = Rect::new(r, c_lo, r, c_hi);
                if left {
                    defs.push((label(r, rect.c0), row));
                }
                if right {
                    defs.push((label(r, rect.c1), row));
                }
            }
        }
        for (name, area) in defs {
            let Some(name) = name else { continue };
            let refers = format!(
                "={}",
                self.range_refers_text(self.book(b)?.wb.own()?, sheet, area)
            );

            let _ = self
                .book_mut(b)?
                .wb
                .own_mut()?
                .define_name_active(&name, &refers, None);
        }
        Ok(())
    }

    fn range_refers_text(&self, wb: &xlcalc::Workbook, sheet: SheetId, rect: Rect) -> String {
        let st = crate::addr::AddressStyle {
            grid: self.grid,
            row_abs: true,
            col_abs: true,
            r1c1: false,
            relative_to: (0, 0),
        };
        let sh = wb
            .model()
            .sheet(sheet)
            .map(|s| xlcalc::sheet_name_text(&s.name))
            .unwrap_or_default();
        format!("{sh}!{}", crate::addr::range_text(rect, &st))
    }

    pub fn book_of(&self, handle: ObjectId) -> Option<BookId> {
        match self.arena.get(handle)? {
            Object::Workbook(b) => Some(*b),
            _ => None,
        }
    }
}

fn sheets_kind(property: &str) -> SheetsKind {
    match property {
        "Worksheets" => SheetsKind::Worksheets,
        "Charts" => SheetsKind::Charts,
        "Excel4MacroSheets" => SheetsKind::Macro,
        "Excel4IntlMacroSheets" => SheetsKind::MacroIntl,
        "Modules" => SheetsKind::Modules,
        "DialogSheets" => SheetsKind::Dialogs,
        _ => SheetsKind::All,
    }
}

fn label_name(raw: &str) -> Option<String> {
    xlcalc_parser::name_from_label(raw)
}

impl Application<'_> {
    pub(crate) fn custom_list(&self, n: i32) -> Option<Vec<String>> {
        let i = usize::try_from(n).ok()?.checked_sub(1)?;
        match BUILTIN_LISTS.get(i) {
            Some(l) => Some(l.split(',').map(String::from).collect()),
            None => self.user_lists.get(i - BUILTIN_LISTS.len()).cloned(),
        }
    }
}

pub(crate) fn processor_count() -> i32 {
    std::thread::available_parallelism()
        .map_or(1, |n| i32::try_from(n.get()).unwrap_or(1024))
        .clamp(1, 1024)
}
