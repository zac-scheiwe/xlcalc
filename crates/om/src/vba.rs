use std::collections::HashMap;
use std::sync::Arc;

use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::CellAddr;
use xlcalc_core::address::SheetId;
use xlcalc_core::{Value, XlError};
use xlcalc_model::evaluated::Evaluated;
use xlcalc_variant::{change_type, HResult, Locale, ObjectId, VarType, Variant};
use xlcalc_vba::{ExcelNames, InvokeKind, MacroLookup, ObjectHost, Project, SourceModule};
use xlcalc_vba::{Sink, VbaError};

use crate::app::{flags, Application, BookId, BookWb, Call, Mode, Object, DISPID_VALUE};
use crate::conv::{array_variant, cell_variant, error_scode, scode_error, Flavour};
use crate::error::{OmError, DISP_E_BADPARAMCOUNT, DISP_E_EXCEPTION, DISP_E_MEMBERNOTFOUND};
use crate::error::{DISP_E_PARAMNOTFOUND, DISP_E_UNKNOWNNAME, OBJECT_REQUIRED};

const VBA_STACK: usize = 16 * 1024 * 1024;
const RED_ZONE: usize = 8 * 1024 * 1024;

fn deep<R>(f: impl FnOnce() -> R) -> R {
    xlcalc_stack::maybe_grow(RED_ZONE, VBA_STACK, f)
}

#[derive(Default)]
pub(crate) struct BookVba {
    pub modules: Vec<SourceModule>,
    pub host: Option<Arc<VbaHost>>,

    pub workbook_code_name: Option<String>,

    pub sheet_code_names: Vec<(SheetId, String)>,

    pub chain: Option<ChainSig>,

    pub renew: bool,
}

pub(crate) struct ViewState {
    pub caller: CellAddr,

    pub volatile: Option<bool>,
}

pub struct VbaHost {
    project: Project,

    functions: HashMap<String, Signature>,

    book_name: String,

    pub(crate) is_addin: bool,
}

impl VbaHost {
    pub fn compile(
        modules: &[SourceModule],
        book_name: &str,
    ) -> (VbaHost, Vec<xlcalc_vba::CompileError>) {
        VbaHost::from_project(Project::compile(modules, &OmNames), book_name)
    }

    pub fn compile_appended(
        old: &VbaHost,
        modules: &[SourceModule],
    ) -> (VbaHost, Vec<xlcalc_vba::CompileError>) {
        let project = Project::compile_appended(&old.project, modules, &OmNames);
        VbaHost::from_project(project, &old.book_name)
    }

    fn from_project(project: Project, book_name: &str) -> (VbaHost, Vec<xlcalc_vba::CompileError>) {
        let errors = project.errors().to_vec();
        let all = project.functions();

        let once = |name: &str| {
            all.iter()
                .filter(|f| f.name.eq_ignore_ascii_case(name))
                .count()
                == 1
        };
        let functions = all
            .iter()
            .filter(|f| once(&f.name))
            .map(|f| {
                let params = f
                    .params
                    .iter()
                    .filter(|p| !p.param_array)
                    .map(param_kind)
                    .collect();
                let rest = match f.params.last() {
                    Some(p) if p.param_array => param_kind(p),
                    _ => ParamKind::Value,
                };
                let sig = Signature {
                    params,
                    rest,

                    volatile: false,
                };
                (f.name.to_uppercase(), sig)
            })
            .collect();
        let host = VbaHost {
            project,
            functions,
            book_name: book_name.to_string(),
            is_addin: false,
        };
        (host, errors)
    }

    pub fn function_names(&self) -> Vec<String> {
        let mut v: Vec<String> = self.functions.keys().cloned().collect();
        v.sort();
        v
    }

    pub fn project(&self) -> &Project {
        &self.project
    }

    fn with_objects<T>(
        &self,
        app: &mut Application<'_>,
        f: impl FnOnce(&Project, &mut Objects) -> Result<T, VbaError>,
        result_object: impl Fn(&T) -> Option<ObjectId>,
    ) -> Result<T, VbaError> {
        let outer = std::mem::replace(&mut app.in_vba, true);
        let mut objects = Objects::new(app);
        let r = deep(|| f(&self.project, &mut objects));
        objects.app.in_vba = outer;
        let mut keep = self.project.held_objects();
        keep.extend(objects.app.dictionary_held());
        if let Some(id) = r.as_ref().ok().and_then(&result_object) {
            keep.push(id);
        }
        for id in std::mem::take(&mut objects.made) {
            if !keep.contains(&id) {
                objects.app.release(id);
            }
        }
        r
    }

    pub fn run_macro(
        &self,
        name: &str,
        args: &mut [Variant],
        app: &mut Application<'_>,
    ) -> Result<Variant, VbaError> {
        self.with_objects(
            app,
            |p, o| p.run_macro(name, args, o),
            |v| match v {
                Variant::Dispatch(Some(id)) => Some(*id),
                _ => None,
            },
        )
    }

    pub fn call_sink(
        &self,
        sink: &Sink,
        args: &mut [Variant],
        app: &mut Application<'_>,
    ) -> Result<(), VbaError> {
        self.with_objects(app, |p, o| p.call_sink(sink, args, o), |_| None)
    }
}

struct OmNames;

impl xlcalc_vba::Library for OmNames {
    fn constant(&self, name: &str) -> Option<Variant> {
        ExcelNames.constant(name).or_else(|| {
            crate::typelib::ENUMERATIONS
                .iter()
                .flat_map(|e| e.constants.iter())
                .find(|(n, _)| n.eq_ignore_ascii_case(name))
                .map(|&(_, v)| Variant::I4(v))
        })
    }

    fn is_global(&self, name: &str) -> bool {
        ExcelNames.is_global(name)
    }
}

fn param_kind(p: &xlcalc_vba::ParamSig) -> ParamKind {
    if p.takes_reference() {
        ParamKind::Reference
    } else {
        ParamKind::Value
    }
}

impl xlcalc_model::workbook::HostNames for VbaHost {}
impl FunctionHost for VbaHost {
    fn signature(&self, name: &str) -> Option<Signature> {
        self.functions.get(name).cloned()
    }

    fn refused_after_host_call(&self, _name: &str) -> bool {
        false
    }

    fn call(
        &self,
        name: &str,
        args: &[Arg],
        cx: &mut CallContext<'_>,
    ) -> Result<Value, RuntimeError> {
        self.call_from(name, args, cx, None)
    }
}

impl VbaHost {
    pub(crate) fn call_from(
        &self,
        name: &str,
        args: &[Arg],
        cx: &mut CallContext<'_>,
        caller: Option<&str>,
    ) -> Result<Value, RuntimeError> {
        let view = cx.view();
        let project = &self.project;
        let mut app = Application::view_from(
            view.book(),
            &self.book_name,
            caller.filter(|c| !c.eq_ignore_ascii_case(&self.book_name)),
            view.caller(),
        );
        let book = app.active.ok_or(RuntimeError)?;
        if self.is_addin {
            if let Some(b) = app.books.iter_mut().find(|b| b.id == book) {
                b.is_addin = true;
            }
        }
        let values: Vec<Variant> = args.iter().map(|a| app.arg_variant(book, a)).collect();
        let r = deep(|| project.call_cell(name, &values, &mut Objects::new(&mut app)));
        if let Some(v) = app.view.as_ref().and_then(|v| v.volatile) {
            cx.set_volatile(v);
        }
        match r {
            Ok(v) => Ok(app.result_value(v, 0)),

            Err(e) if e.number == HResult::DISP_E_OVERFLOW.0 => Ok(Value::Error(XlError::NUM)),
            Err(_) => Err(RuntimeError),
        }
    }
}

impl<'v> Application<'v> {
    pub fn view(
        wb: xlcalc_calc::host::BookRef<'v>,
        name: &str,
        caller: CellAddr,
    ) -> Application<'v> {
        Application::view_from(wb, name, None, caller)
    }

    fn view_from(
        wb: xlcalc_calc::host::BookRef<'v>,
        name: &str,
        active: Option<&str>,
        caller: CellAddr,
    ) -> Application<'v> {
        let mut app = Application::new();
        let id = app.push_book_wb(BookWb::View(wb), name.to_string(), String::new());
        if let Some(a) = active {
            let other = app.push_book_wb(BookWb::View(wb), a.to_string(), String::new());
            app.active = Some(other);
        }
        app.view = Some(ViewState {
            caller,
            volatile: None,
        });
        app.running = Some(id);
        app
    }

    pub fn add_vba_module(
        &mut self,
        book: BookId,
        mut module: SourceModule,
    ) -> Result<Vec<xlcalc_vba::CompileError>, OmError> {
        if module.kind == xlcalc_vba::ModuleKind::Class {
            module.source = strip_class_header(&module.source);
        }

        let ids: Vec<SheetId> = self.book(book)?.wb.model().sheets().map(|s| s.id).collect();
        for s in ids {
            self.ensure_code_name(book, s)?;
        }
        let b = self.book_mut(book)?;
        let mods = &mut b.vba.modules;
        match mods
            .iter_mut()
            .find(|m| m.name.eq_ignore_ascii_case(&module.name))
        {
            Some(m) => *m = module,
            None => mods.push(module),
        }
        self.compile_vba(book)
    }

    pub(crate) fn compile_vba(
        &mut self,
        book: BookId,
    ) -> Result<Vec<xlcalc_vba::CompileError>, OmError> {
        let b = self.book_mut(book)?;

        let mut modules = b.vba.modules.clone();
        for (_, code) in &b.vba.sheet_code_names {
            if !modules.iter().any(|m| m.name.eq_ignore_ascii_case(code)) {
                modules.push(SourceModule {
                    name: code.clone(),
                    kind: xlcalc_vba::ModuleKind::Document,
                    source: String::new(),
                });
            }
        }
        let (mut host, errors) = VbaHost::compile(&modules, &b.name);
        host.is_addin = b.is_addin;
        let host = Arc::new(host);
        b.vba.host = Some(host);
        self.refresh_chains();
        Ok(errors)
    }

    pub fn vba_host(&self, book: BookId) -> Option<Arc<VbaHost>> {
        self.book(book).ok().and_then(|b| b.vba.host.clone())
    }

    pub fn import_warnings(&self, book: BookId) -> &[String] {
        self.book(book).map_or(&[], |b| &b.warnings)
    }

    fn arg_variant(&mut self, book: BookId, a: &Arg) -> Variant {
        match a {
            Arg::Missing => Variant::Error(HResult::DISP_E_PARAMNOTFOUND.0),
            Arg::Value(v) => value_variant(v),
            Arg::Ref(areas) | Arg::XRef(areas) => match areas.first() {
                Some(area) => self
                    .new_range(book, area.sheet, area.rect, Mode::Cells)
                    .unwrap_or(Variant::Error(error_scode(XlError::REF))),
                None => Variant::Error(error_scode(XlError::REF)),
            },
        }
    }

    pub(crate) fn result_value(&mut self, v: Variant, depth: u32) -> Value {
        let number = |v: &Variant| match change_type(v, VarType::R8, Locale::EN_US, 0) {
            Ok(Variant::R8(n)) => Value::Number(n),
            _ => Value::Error(XlError::VALUE),
        };
        match v {
            Variant::Empty => Value::Blank,

            Variant::Null => Value::Number(0.0),
            Variant::Bstr(s) => Value::Text(s.as_str().into()),

            Variant::BstrNull => Value::Text("".into()),
            Variant::Bool(b) => Value::Bool(b),
            Variant::Error(sc) => Value::Error(scode_error(sc).unwrap_or(XlError::VALUE)),
            Variant::Dispatch(Some(id)) if depth == 0 => {
                match self.invoke_dispid(id, DISPID_VALUE, Call::GET, &[], &[]) {
                    Ok(inner) => self.result_value(inner, depth + 1),
                    Err(_) => Value::Error(XlError::VALUE),
                }
            }
            Variant::Array(a) if depth < 2 => {
                if a.data.iter().any(|e| matches!(e, Variant::Null)) {
                    return Value::Error(XlError::VALUE);
                }
                if a.data.iter().any(|e| matches!(e, Variant::Array(_))) {
                    let inner: Option<Vec<&xlcalc_variant::SafeArray>> = a
                        .data
                        .iter()
                        .map(|e| match e {
                            Variant::Array(i) if i.bounds.len() == 1 => Some(&**i),
                            _ => None,
                        })
                        .collect();
                    let n = inner.as_ref().and_then(|v| v.first().map(|f| f.data.len()));
                    let (Some(inner), Some(n), [_]) = (inner, n, a.bounds.as_slice()) else {
                        return Value::Error(XlError::VALUE);
                    };
                    if n == 0 || inner.iter().any(|i| i.data.len() != n) {
                        return Value::Error(XlError::VALUE);
                    }
                    let mut data = Vec::with_capacity(inner.len() * n);
                    for i in &inner {
                        for e in &i.data {
                            data.push(match e {
                                Variant::Array(_)
                                | Variant::Dispatch(_)
                                | Variant::Unknown(_)
                                | Variant::Null => Value::Error(XlError::VALUE),
                                e => self.result_value(e.clone(), depth + 1),
                            });
                        }
                    }
                    return xlcalc_core::Array::new(inner.len() as u32, n as u32, data)
                        .into_value();
                }
                let (rows, cols) = match a.bounds.as_slice() {
                    [(_, n)] => (1, *n),
                    [(_, r), (_, c)] => (*r, *c),
                    _ => return Value::Error(XlError::VALUE),
                };
                if rows == 0 || cols == 0 {
                    return Value::Error(XlError::VALUE);
                }
                let mut data = Vec::with_capacity(a.data.len());
                for r in 0..rows as usize {
                    for c in 0..cols as usize {
                        let e = a.data[c * rows as usize + r].clone();
                        data.push(match e {
                            Variant::Array(_) | Variant::Dispatch(_) | Variant::Unknown(_) => {
                                Value::Error(XlError::VALUE)
                            }
                            e => self.result_value(e, depth + 1),
                        });
                    }
                }
                xlcalc_core::Array::new(rows, cols, data).into_value()
            }
            Variant::Dispatch(_) | Variant::Unknown(_) | Variant::Array(_) => {
                Value::Error(XlError::VALUE)
            }
            other => number(&other),
        }
    }

    pub(crate) fn app_caller(&mut self) -> Result<Variant, OmError> {
        if let Some(name) = &self.action_caller {
            return Ok(Variant::Bstr(name.clone()));
        }
        let Some(caller) = self.view.as_ref().map(|v| v.caller) else {
            return Ok(Variant::Error(error_scode(XlError::REF)));
        };
        let book = self.active.ok_or_else(OmError::object_required)?;
        let wb = &self.book(book)?.wb;
        let rect = wb
            .model()
            .current_array(caller)
            .unwrap_or(xlcalc_core::address::Rect::cell(caller.row, caller.col));
        self.new_range(book, caller.sheet, rect, Mode::Cells)
    }

    pub(crate) fn app_volatile(&mut self, on: bool) {
        if let Some(v) = self.view.as_mut() {
            v.volatile = Some(on);
        }
    }

    pub(crate) fn app_run(&mut self, a: &crate::conv::Args) -> Result<Variant, OmError> {
        let text = a.string(0)?.ok_or_else(OmError::app_defined)?;
        if let Some(r) = self.xlm_run(&text, a) {
            return r;
        }
        let cannot = || {
            OmError::app_defined_with(&format!(
                "Cannot run the macro '{text}'. The macro may not be available in this workbook \
                 or all macros may be disabled."
            ))
        };
        let (book, proc) = match text.rsplit_once('!') {
            Some((b, p)) => {
                if b.eq_ignore_ascii_case("SOLVER.XLAM") {
                    if let Some(r) = self.solver_run(p, a) {
                        return r;
                    }
                    return Err(cannot());
                }
                if b.eq_ignore_ascii_case("ATPVBAEN.XLAM") {
                    if let Some(r) = self.atp_run(p, a) {
                        return r;
                    }
                    return Err(cannot());
                }
                let quoted = b.len() > 1 && b.starts_with('\'') && b.ends_with('\'');
                let b = b.trim_matches('\'');
                let id = self
                    .books
                    .iter()
                    .find(|x| x.name.eq_ignore_ascii_case(b))
                    .map(|x| x.id);
                let Some(id) = id else {
                    return Err(if quoted {
                        let dir = self.default_file_path.trim_end_matches(['\\', '/']);
                        let ext = if b.contains('.') { "" } else { ".xlsx" };
                        OmError::app_defined_with(&format!(
                            "Sorry, we couldn't find {dir}\\{b}{ext}. Is it possible it was \
                             moved, renamed or deleted?"
                        ))
                    } else {
                        cannot()
                    });
                };
                (id, p.to_string())
            }
            None => {
                let active = match self.active_book() {
                    Ok(b) => Some(b.id),
                    Err(_) => None,
                };
                let has = |app: &Self, id: BookId| {
                    app.book(id)
                        .ok()
                        .and_then(|b| b.vba.host.clone())
                        .is_some_and(|h| {
                            matches!(h.project().lookup_macro(&text), MacroLookup::Found(_))
                        })
                };
                let id = active
                    .into_iter()
                    .chain(self.installed_addin_books())
                    .chain(self.books.iter().filter(|b| b.is_addin).map(|b| b.id))
                    .find(|&id| has(self, id))
                    .or(active)
                    .ok_or_else(cannot)?;
                (id, text.clone())
            }
        };

        self.flush_events();
        {
            let wb = &self.book(book)?.wb;
            let key = proc.to_uppercase();
            if let Some(def) = wb.model().names().lookup(&key, wb.model().active_sheet()) {
                let refers = wb.read().name_refers_to(def);
                return if refers.trim_start().to_uppercase().starts_with("LAMBDA(") {
                    Err(cannot())
                } else {
                    Ok(Variant::Error(error_scode(XlError::VALUE)))
                };
            }
        }
        #[cfg(windows)]
        if let Some(r) = self.run_xll_function(book, &proc, a)? {
            return Ok(r);
        }
        let host = self.book(book)?.vba.host.clone().ok_or_else(cannot)?;

        if !matches!(host.project().lookup_macro(&proc), MacroLookup::Found(_)) {
            return Err(cannot());
        }
        let mut args: Vec<Variant> = a.values[1..]
            .iter()
            .map(|v| {
                v.clone()
                    .unwrap_or(Variant::Error(HResult::DISP_E_PARAMNOTFOUND.0))
            })
            .collect();
        while args.last().is_some_and(crate::conv::is_missing) {
            args.pop();
        }
        let prev = self.running.replace(book);
        let r = host.run_macro(&proc, &mut args, self);
        self.running = prev;
        r.map_err(|e| {
            if e.number < 0 {
                OmError::exception(e.number, None)
            } else {
                OmError::exception(crate::error::vba_scode(e.number), Some(&e.description))
            }
        })
    }
}

impl Application<'_> {
    pub(crate) fn worksheet_function(
        &mut self,
        m: &'static crate::typelib::Member,
        a: &crate::conv::Args,
        raise: bool,
    ) -> Result<Variant, OmError> {
        let out = self.wsf_result(m, a, raise)?;
        match scalar_type(m.ret) {
            Some(to) if raise => change_type(&out, to, Locale::EN_NZ, flags_alpha())
                .map_err(|_| OmError::type_mismatch()),
            _ => Ok(out),
        }
    }

    fn wsf_result(
        &mut self,
        m: &'static crate::typelib::Member,
        a: &crate::conv::Args,
        raise: bool,
    ) -> Result<Variant, OmError> {
        let book = match self.running {
            Some(b) => b,
            None => self.active_book()?.id,
        };

        if raise && a.values.iter().any(|v| matches!(v, Some(Variant::Null))) {
            return Err(wsf_arguments());
        }

        if raise
            && a.values
                .iter()
                .any(|v| matches!(v, Some(Variant::Array(x)) if x.data.is_empty()))
        {
            return Err(OmError::type_mismatch());
        }
        let values = if raise {
            self.typed_wsf_args(m, &a.values)?
        } else {
            a.values.clone()
        };
        let mut args = Vec::new();
        for v in &values {
            args.push(match v {
                None => Arg::Missing,
                Some(v) => self.engine_arg(&cell_text(v))?,
            });
        }
        while matches!(args.last(), Some(Arg::Missing)) {
            args.pop();
        }

        let name = m.name.trim_start_matches('_');
        let upper = name.to_uppercase();
        if let Some((min, max)) = xlcalc_formula::meta::arity(&upper)
            .or_else(|| xlcalc_formula::meta::arity(&upper.replace('_', ".")))
        {
            if args.len() < min || args.len() > max {
                return Err(wsf_arguments());
            }
        }

        let home = book;
        let book = values
            .iter()
            .flatten()
            .find_map(|v| self.range_book(v))
            .unwrap_or(book);
        let wb = &self.book(book)?.wb;

        let at = match &self.view {
            Some(v) if home == book => v.caller,
            _ => {
                let sheet = wb.model().active_sheet();
                let (row, col) = wb.model().active_cell_of(sheet);
                CellAddr::new(sheet, row, col)
            }
        };

        if matches!(name, "VLookup" | "HLookup") {
            if let Some(Arg::Ref(areas)) = args.get(2) {
                if let Some(area) = areas.first() {
                    let first = CellAddr::new(area.sheet, area.rect.r0, area.rect.c0);
                    args[2] = Arg::Value(wb.read().value(first));
                }
            }
        }

        if raise && name == "CountIf" && matches!(a.values.first(), Some(Some(Variant::Array(_)))) {
            return Err(OmError::object_required());
        }

        if name == "MMult"
            && args
                .iter()
                .any(|a| matches!(a, Arg::Value(v) if !matches!(v, Value::Array(_))))
        {
            return wsf_error(raise, name, XlError::VALUE);
        }

        let us = xlcalc_core::locale::Locale::en_us();
        let r = wb
            .read()
            .call_function_in(at, name, &args, &us)
            .or_else(|| {
                wb.read()
                    .call_function_in(at, &name.replace('_', "."), &args, &us)
            })
            .ok_or_else(|| crate::app::unsupported("WorksheetFunction", m))?;

        let r = match r {
            Evaluated::Ref(areas) => {
                let sheet = areas
                    .first()
                    .map(|a| a.sheet)
                    .ok_or_else(OmError::app_defined)?;
                let rects: Vec<_> = areas
                    .iter()
                    .filter(|a| a.sheet == sheet)
                    .map(|a| a.rect)
                    .collect();
                return self.new_multi(book, sheet, &rects, crate::app::Mode::Cells);
            }
            Evaluated::Value(v) => v,
        };
        if raise && matches!(r, Value::Error(_)) {
            return Err(OmError::app_defined_with(&format!(
                "Unable to get the {name} property of the WorksheetFunction class"
            )));
        }

        if let (true, "Dollar", Value::Text(t)) = (raise, name, &r) {
            if let Some(rest) = t.strip_prefix('-') {
                return Ok(Variant::Bstr(format!("({rest})")));
            }
        }

        if let ("Index", Some(Some(first))) = (name, values.first()) {
            let zero = |i: usize| match values.get(i) {
                None | Some(None) => true,
                Some(Some(v)) => {
                    crate::conv::is_missing(v)
                        || matches!(v, Variant::Empty)
                        || change_type(v, VarType::R8, Locale::EN_US, 0)
                            .is_ok_and(|n| matches!(n, Variant::R8(x) if x == 0.0))
                }
            };
            let explicit_col = values
                .get(2)
                .is_some_and(|v| v.as_ref().is_some_and(|v| !crate::conv::is_missing(v)));
            let slice = zero(1) || explicit_col && zero(2);
            let plain = !matches!(
                first,
                Variant::Array(_) | Variant::Error(_) | Variant::Dispatch(_)
            );
            let integer = matches!(first, Variant::I2(_) | Variant::I4(_) | Variant::Ui1(_));
            if plain && !matches!(r, Value::Error(_) | Value::Array(_)) {
                let elem = if integer {
                    change_type(first, VarType::I4, Locale::EN_US, 0)
                        .unwrap_or_else(|_| value_variant(&r))
                } else {
                    value_variant(&r)
                };
                if !slice {
                    return Ok(elem);
                }
                return Ok(Variant::Array(Box::new(xlcalc_variant::SafeArray {
                    elem: VarType::Variant,
                    bounds: vec![(1, 1)],
                    data: vec![elem],
                })));
            }
        }

        if let Value::Array(arr) = &r {
            if arr.rows == 1
                && arr.cols > 1
                && (name == "Transpose"
                    || values.iter().any(|v| matches!(v, Some(Variant::Array(_)))))
            {
                let n = arr.data.len();
                return Ok(Variant::Array(Box::new(xlcalc_variant::SafeArray {
                    elem: VarType::Variant,
                    bounds: vec![(1, n as u32)],
                    data: arr.data.iter().map(value_variant).collect(),
                })));
            }
        }
        Ok(value_variant(&r))
    }

    fn typed_wsf_args(
        &mut self,
        m: &crate::typelib::Member,
        values: &[Option<Variant>],
    ) -> Result<Vec<Option<Variant>>, OmError> {
        let mut out = Vec::with_capacity(values.len());
        for (i, v) in values.iter().enumerate() {
            let to = m.params.get(i).and_then(|p| scalar_type(p.ty));
            out.push(match (v, to) {
                (Some(v), Some(to)) if !crate::conv::is_missing(v) => {
                    let v = match v {
                        Variant::Dispatch(Some(id)) => self
                            .invoke_dispid(*id, DISPID_VALUE, Call::GET, &[], &[])
                            .map_err(|_| OmError::type_mismatch())?,
                        v => v.clone(),
                    };
                    if matches!(v, Variant::Array(_) | Variant::Error(_)) {
                        return Err(OmError::type_mismatch());
                    }
                    Some(
                        change_type(&v, to, Locale::EN_NZ, flags_alpha())
                            .map_err(|_| OmError::type_mismatch())?,
                    )
                }
                (v, _) => v.clone(),
            });
        }
        Ok(out)
    }

    fn range_book(&self, v: &Variant) -> Option<BookId> {
        let Variant::Dispatch(Some(id)) = v else {
            return None;
        };
        match self.arena.get(*id)? {
            crate::app::Object::Range(r) => Some(r.book),
            crate::app::Object::Multi(rs) => rs.first().map(|r| r.book),
            _ => None,
        }
    }

    pub(crate) fn engine_arg(&self, v: &Variant) -> Result<Arg, OmError> {
        if let Variant::Dispatch(Some(id)) = v {
            if let Some(crate::app::Object::Range(r)) = self.arena.get(*id) {
                let (sheet, rect) = self.resolve(r)?;
                return Ok(Arg::Ref(vec![xlcalc_fnlib::types::Area { sheet, rect }]));
            }
            if let Some(crate::app::Object::Multi(rs)) = self.arena.get(*id) {
                let mut areas = Vec::with_capacity(rs.len());
                for r in rs {
                    let (sheet, rect) = self.resolve(r)?;
                    areas.push(xlcalc_fnlib::types::Area { sheet, rect });
                }
                return Ok(Arg::Ref(areas));
            }
            return Err(OmError::type_mismatch());
        }
        Ok(Arg::Value(variant_value(v)?))
    }
}

fn cell_text<'v>(v: &'v Variant) -> std::borrow::Cow<'v, Variant> {
    let (x, code, loc) = match v {
        Variant::Cy(c) => (
            *c as f64 / 10_000.0,
            "$#,##0.00_);($#,##0.00)".to_string(),
            xlcalc_core::locale::Locale::en_us(),
        ),
        Variant::Date(d) if *d >= 0.0 => {
            let secs = ((d - d.trunc()) * 86_400.0).round();
            let code = match (d.trunc() == 0.0, secs == 0.0 || secs == 86_400.0) {
                (true, _) => "[$-409]h:mm:ss AM/PM",
                (false, true) => "[$-409]m/d/yyyy",
                (false, false) => "[$-409]m/d/yyyy  h:mm:ss AM/PM",
            };
            (*d, code.to_string(), xlcalc_core::locale::Locale::en_us())
        }
        v => return std::borrow::Cow::Borrowed(v),
    };
    let text = xlcalc_numfmt::NumberFormat::parse(&code)
        .ok()
        .and_then(|f| {
            f.format_number(x, &loc, xlcalc_core::datetime::DateSystem::D1900)
                .ok()
        })
        .map(|r| r.text);
    match text {
        Some(t) => std::borrow::Cow::Owned(Variant::Bstr(t)),
        None => std::borrow::Cow::Borrowed(v),
    }
}

fn wsf_arguments() -> OmError {
    let mut e = OmError::app_defined_with("Invalid number of arguments.");
    e.error_info = true;
    e
}

fn flags_alpha() -> u16 {
    xlcalc_variant::flags::ALPHABOOL
}

fn wsf_error(raise: bool, name: &str, e: XlError) -> Result<Variant, OmError> {
    if raise {
        Err(OmError::app_defined_with(&format!(
            "Unable to get the {name} property of the WorksheetFunction class"
        )))
    } else {
        Ok(Variant::Error(error_scode(e)))
    }
}

fn scalar_type(ty: crate::typelib::Ty) -> Option<VarType> {
    use crate::typelib::Ty;
    match ty {
        Ty::R8 => Some(VarType::R8),
        Ty::Bstr => Some(VarType::Bstr),
        Ty::Bool => Some(VarType::Bool),
        Ty::I4 => Some(VarType::I4),
        _ => None,
    }
}

pub(crate) fn variant_value(v: &Variant) -> Result<Value, OmError> {
    Ok(match v {
        Variant::Empty => Value::Blank,
        Variant::Bstr(s) => Value::Text(s.as_str().into()),
        Variant::Bool(b) => Value::Bool(*b),
        Variant::Error(sc) => Value::Error(scode_error(*sc).unwrap_or(XlError::VALUE)),
        Variant::Array(_) => {
            let (rows, cols, cells) =
                crate::conv::array_cells(v).ok_or_else(OmError::type_mismatch)?;
            let data = cells
                .iter()
                .map(|c| match c {
                    Variant::Array(_) => Err(OmError::type_mismatch()),
                    Variant::Date(_) => Ok(Value::Text("".into())),
                    c => variant_value(c),
                })
                .collect::<Result<Vec<_>, _>>()?;
            xlcalc_core::Array::new(rows, cols, data).into_value()
        }
        other => match change_type(other, VarType::R8, Locale::EN_US, 0) {
            Ok(Variant::R8(n)) => Value::Number(n),
            _ => return Err(OmError::type_mismatch()),
        },
    })
}

pub(crate) fn import_modules(part: &xlcalc_xlsx::VbaPart) -> (Vec<SourceModule>, Vec<String>) {
    use xlcalc_vba::ModuleKind as K;
    use xlcalc_vbaproject::ModuleKind as P;
    let mut warnings = Vec::new();
    let project = match &part.project {
        Ok(p) => p,
        Err(e) => {
            warnings.push(format!(
                "vbaProject.bin cannot be read ({e}); its VBA functions are #NAME?"
            ));
            return (Vec::new(), warnings);
        }
    };
    let mut modules = Vec::new();
    for m in &project.modules {
        match &m.source {
            Ok(text) => modules.push(SourceModule {
                name: m.name.clone(),
                kind: match m.kind {
                    P::Standard => K::Standard,
                    P::Class => K::Class,
                    P::Document => K::Document,
                },
                source: text.clone(),
            }),
            Err(e) => warnings.push(format!(
                "VBA module {} cannot be read ({e}); its functions are #NAME?",
                m.name
            )),
        }
    }
    (modules, warnings)
}

pub(crate) fn value_variant(v: &Value) -> Variant {
    match v {
        Value::Array(a) => {
            array_variant(a.rows, a.cols, a.data.iter().map(value_variant).collect())
        }
        v => cell_variant(v, "General", Flavour::Value2, false),
    }
}

struct Objects<'a, 'v> {
    app: &'a mut Application<'v>,

    made: Vec<ObjectId>,

    error_source: Option<(i32, String, String)>,
}

impl<'a, 'v> Objects<'a, 'v> {
    fn raise(&mut self, e: OmError) -> VbaError {
        let (e, source) = vba_error(e);
        self.error_source = source.map(|s| (e.number, e.description.clone(), s.to_string()));
        e
    }

    fn new(app: &'a mut Application<'v>) -> Objects<'a, 'v> {
        Objects {
            app,
            made: Vec::new(),
            error_source: None,
        }
    }
}

const EARLY_BOUND_GENERIC: &[(&str, &str)] = &[
    ("_Application", "Union"),
    ("_Application", "Intersect"),
    ("_Application", "International"),
    ("_Application", "MaxIterations"),
    ("_Workbook", "Colors"),
    ("_Worksheet", "EnableSelection"),
    ("_Worksheet", "Name"),
    ("_Worksheet", "Range"),
];

const EARLY_BOUND_PLAIN: &[(&str, &str)] = &[("Names", "Add")];

fn early_bound_failure(class: &str, member: &str, e: &OmError) -> Option<VbaError> {
    if e.hresult == DISP_E_EXCEPTION
        && e.scode == crate::error::SCODE_BAD_INDEX
        && ((class == "DocumentProperties"
            && (member.is_empty() || member.eq_ignore_ascii_case("Item")))
            || (class == "_Workbook" && member.eq_ignore_ascii_case("BuiltinDocumentProperties")))
    {
        return Some(VbaError::new(5));
    }

    let mismatch = e.scode == crate::error::SCODE_TYPE_MISMATCH
        && class == "_Application"
        && member.eq_ignore_ascii_case("International");
    if e.hresult != DISP_E_EXCEPTION || e.error_info || (e.number != 1004 && !mismatch) {
        return None;
    }
    if EARLY_BOUND_PLAIN
        .iter()
        .any(|(c, m)| *c == class && m.eq_ignore_ascii_case(member))
    {
        return Some(VbaError {
            number: 1004,
            description: "Application-defined or object-defined error".to_string(),
        });
    }
    let (_, m) = EARLY_BOUND_GENERIC
        .iter()
        .find(|(c, m)| *c == class && m.eq_ignore_ascii_case(member))?;
    Some(VbaError {
        number: 1004,
        description: format!("Method '{m}' of object '{class}' failed"),
    })
}

fn vba_error(e: OmError) -> (VbaError, Option<&'static str>) {
    let number = match e.hresult {
        DISP_E_EXCEPTION => match e.scode as u32 {
            0x8002_0005 => 13,
            0x8002_000B => 9,
            0x8002_000A => 6,
            0x8007_0057 => 5,
            0x8002_000E => 450,
            0x8002_000F => 449,
            _ => e.number,
        },
        DISP_E_UNKNOWNNAME | DISP_E_MEMBERNOTFOUND => 438,
        DISP_E_BADPARAMCOUNT => 450,
        DISP_E_PARAMNOTFOUND => 449,
        OBJECT_REQUIRED => 424,
        h if h.0 as u32 == 0x8002_0005 => 13,
        h if h.0 as u32 == 0x8002_000A => 6,

        h if h.0 as u32 == 0x8007_0057 => 5,
        _ => e.number,
    };
    match e.description {
        Some(d) => {
            let e2 = VbaError {
                number,
                description: d,
            };

            let source = (e.source.is_some() && !e2.description.starts_with("Method '"))
                .then_some("Microsoft Excel");
            (e2, source)
        }
        None => (VbaError::new(number), None),
    }
}

impl ObjectHost for Objects<'_, '_> {
    fn take_error_source(&mut self, e: &VbaError) -> Option<String> {
        self.error_source
            .take()
            .filter(|(n, d, _)| *n == e.number && *d == e.description)
            .map(|(_, _, src)| src)
    }

    fn global(&mut self) -> Result<ObjectId, VbaError> {
        Ok(self.app.handle())
    }

    fn invoke(
        &mut self,
        obj: ObjectId,
        member: &str,
        kind: InvokeKind,
        positional: &[Variant],
        named: &[(&str, Variant)],
    ) -> Result<Variant, VbaError> {
        if crate::comobj::is_com(obj) {
            if !named.is_empty() {
                return Err(VbaError::new(448));
            }
            return self.app.com_invoke(obj, member, kind, positional);
        }
        let call = Call {
            flags: match kind {
                InvokeKind::Get => flags::METHOD | flags::GET,
                InvokeKind::Put => flags::PUT,
                InvokeKind::PutRef => flags::PUTREF,
            },
            lcid: 0x0409,
        };

        if kind == InvokeKind::Put && obj == self.app.handle() {
            match (member.to_ascii_lowercase().as_str(), positional.last()) {
                ("enableevents" | "screenupdating" | "displayalerts", Some(Variant::Null)) => {
                    return Err(VbaError::new(94));
                }
                ("calculation", Some(Variant::Bstr(t))) if t.trim().parse::<f64>().is_err() => {
                    return Err(VbaError::new(13));
                }
                _ => {}
            }
        }
        if kind == InvokeKind::Get
            && member.eq_ignore_ascii_case("Evaluate")
            && matches!(positional.first(), Some(Variant::Null))
        {
            return Err(VbaError {
                number: 1004,
                description: "The item with the specified name wasn't found.".to_string(),
            });
        }

        if kind == InvokeKind::Put
            && member.eq_ignore_ascii_case("Name")
            && matches!(positional.last(), Some(Variant::Null))
            && self.app.type_name(obj) == Some("_Worksheet")
        {
            return Err(VbaError::new(94));
        }

        let rounded: Vec<Variant>;
        let positional = if kind == InvokeKind::Put
            && obj == self.app.handle()
            && member.eq_ignore_ascii_case("MaxIterations")
        {
            rounded = positional
                .iter()
                .map(|v| match v {
                    Variant::R8(x) => Variant::R8(x.round_ties_even()),
                    v => v.clone(),
                })
                .collect();
            &rounded[..]
        } else {
            positional
        };
        let r = if member.is_empty() {
            if !named.is_empty() {
                return Err(VbaError::new(448));
            }
            self.app
                .invoke_dispid(obj, DISPID_VALUE, call, positional, &[])
        } else {
            self.app.invoke(obj, member, call, positional, named)
        };
        let class = self.app.type_name(obj).unwrap_or("");
        let v = match r {
            Ok(v) => v,
            Err(e) => {
                return Err(match early_bound_failure(class, member, &e) {
                    Some(f) => f,
                    None => self.raise(e),
                })
            }
        };

        if let (InvokeKind::Get, Variant::R8(x), true) = (
            kind,
            &v,
            member.eq_ignore_ascii_case("MaxIterations") && class == "_Application",
        ) {
            return Ok(Variant::I4(*x as i32));
        }
        if let Variant::Dispatch(Some(id)) | Variant::Unknown(Some(id)) = v {
            self.made.push(id);
        }
        Ok(v)
    }

    fn expression_call(&mut self, on: bool) {
        self.app.expr_call = on;
    }

    fn debug_print(&mut self, items: &[xlcalc_vba::DebugItem]) {
        let line = crate::host::debug_line(items);
        self.app.vba_debug_print(&line);
    }

    fn interaction(
        &mut self,
        what: xlcalc_vba::Interaction,
        args: &[Variant],
    ) -> Result<Variant, VbaError> {
        use xlcalc_vba::Interaction;
        match what {
            Interaction::MsgBox => self.app.vba_msg_box(args),
            Interaction::InputBox => self.app.vba_input_box(args),
            Interaction::Beep => {
                self.app.vba_beep();
                Ok(Variant::Empty)
            }
        }
        .map_err(|e| self.raise(e))
    }

    fn dll_call(&mut self, lib: &str, name: &str, args: &[Variant]) -> Result<Variant, VbaError> {
        self.app.dll_call(lib, name, args)
    }

    fn create_object(&mut self, progid: &str) -> Result<ObjectId, VbaError> {
        self.app.create_com_object(progid)
    }

    fn get_object(
        &mut self,
        path: Option<&str>,
        class: Option<&str>,
    ) -> Result<ObjectId, VbaError> {
        Application::get_com_object(path, class)
    }

    fn type_name(&mut self, obj: ObjectId) -> String {
        if crate::comobj::is_com(obj) {
            return self.app.com_type_name(obj).to_string();
        }
        self.app
            .type_name(obj)
            .map_or("Object", |n| n.trim_start_matches('_'))
            .to_string()
    }

    fn same_object(&mut self, a: ObjectId, b: ObjectId) -> bool {
        self.app.same_object(a, b)
    }

    fn document(&mut self, module: &str) -> Result<ObjectId, VbaError> {
        let book = match self.app.running {
            Some(b) => b,
            None => match self.app.active_book() {
                Ok(b) => b.id,
                Err(e) => return Err(self.raise(e)),
            },
        };
        let vba = match self.app.book(book) {
            Ok(b) => &b.vba,
            Err(e) => return Err(self.raise(e)),
        };
        let wb_name = vba.workbook_code_name.as_deref().unwrap_or("ThisWorkbook");
        let obj = if module.eq_ignore_ascii_case(wb_name) {
            Object::Workbook(book)
        } else {
            let sheet = vba
                .sheet_code_names
                .iter()
                .find(|(_, n)| n.eq_ignore_ascii_case(module))
                .map(|(s, _)| *s)
                .ok_or_else(|| VbaError::new(424))?;
            Object::Worksheet(book, sheet)
        };
        match self.app.alloc(obj) {
            Variant::Dispatch(Some(id)) => {
                self.made.push(id);
                Ok(id)
            }
            _ => Err(VbaError::new(424)),
        }
    }

    fn enumerate(&mut self, obj: ObjectId) -> Result<Vec<Variant>, VbaError> {
        if crate::comobj::is_com(obj) {
            return self.app.com_enumerate(obj);
        }
        let call = Call {
            flags: flags::METHOD | flags::GET,
            lcid: 0x0409,
        };
        let e = match self.app.invoke(obj, "_NewEnum", call, &[], &[]) {
            Ok(Variant::Unknown(Some(e)) | Variant::Dispatch(Some(e))) => e,
            Ok(_) => return Err(VbaError::new(438)),
            Err(e) => return Err(self.raise(e)),
        };
        let items = self.app.enum_next(e, usize::MAX);
        self.app.release(e);
        for v in &items {
            if let Variant::Dispatch(Some(id)) | Variant::Unknown(Some(id)) = v {
                self.made.push(*id);
            }
        }
        Ok(items)
    }
}

fn strip_class_header(source: &str) -> String {
    let mut lines = source.lines().peekable();
    while lines.peek().is_some_and(|l| l.trim().is_empty()) {
        lines.next();
    }
    if lines
        .peek()
        .is_some_and(|l| l.to_ascii_uppercase().starts_with("VERSION"))
    {
        lines.next();
        if lines
            .peek()
            .is_some_and(|l| l.trim().eq_ignore_ascii_case("begin"))
        {
            for l in lines.by_ref() {
                if l.trim().eq_ignore_ascii_case("end") {
                    break;
                }
            }
        }
    } else {
        return source.to_string();
    }
    let mut out = String::new();
    for l in lines {
        out.push_str(l);
        out.push_str("\r\n");
    }
    out
}

pub(crate) struct ChainSig {
    caller: String,
    own: Option<Arc<VbaHost>>,
    others: Vec<(String, Arc<VbaHost>)>,
}

impl ChainSig {
    pub(crate) fn new(
        caller: &str,
        own: Option<Arc<VbaHost>>,
        others: Vec<(String, Arc<VbaHost>)>,
    ) -> ChainSig {
        ChainSig {
            caller: caller.to_string(),
            own,
            others,
        }
    }

    pub(crate) fn same(&self, new: &ChainSig) -> bool {
        self.caller == new.caller
            && self.own.as_ref().map(Arc::as_ptr) == new.own.as_ref().map(Arc::as_ptr)
            && self.others.len() == new.others.len()
            && self
                .others
                .iter()
                .zip(&new.others)
                .all(|(x, y)| x.0 == y.0 && Arc::ptr_eq(&x.1, &y.1))
    }

    pub(crate) fn lost_only(&self, new: &ChainSig) -> bool {
        self.own.as_ref().map(Arc::as_ptr) == new.own.as_ref().map(Arc::as_ptr)
            && new.others.iter().all(|o| {
                self.others
                    .iter()
                    .any(|x| x.0 == o.0 && Arc::ptr_eq(&x.1, &o.1))
            })
    }
}

#[cfg(test)]
mod tests {
    use super::import_modules;
    use xlcalc_vbaproject::VbaError;

    fn part(project: Result<xlcalc_vbaproject::VbaProject, VbaError>) -> xlcalc_xlsx::VbaPart {
        xlcalc_xlsx::VbaPart {
            raw: Vec::new(),
            project,
            workbook_code_name: None,
            sheet_code_names: Vec::new(),
        }
    }

    #[test]
    fn unreadable_projects_and_modules_are_warnings() {
        let (m, w) = import_modules(&part(Err(VbaError::Cfb("bad header".into()))));
        assert!(m.is_empty());
        assert_eq!(w.len(), 1);
        assert!(w[0].contains("vbaProject.bin") && w[0].contains("bad header"));
        let project = xlcalc_vbaproject::VbaProject {
            name: "VBAProject".into(),
            code_page: 932,
            modules: vec![xlcalc_vbaproject::Module {
                name: "Module1".into(),
                stream_name: "Module1".into(),
                kind: xlcalc_vbaproject::ModuleKind::Standard,
                text_offset: 0,
                source: Err(VbaError::UnsupportedCodePage(932)),
            }],
        };
        let (m, w) = import_modules(&part(Ok(project)));
        assert!(m.is_empty());
        assert!(
            w[0].contains("Module1") && w[0].contains("code page 932"),
            "{w:?}"
        );
    }
}
