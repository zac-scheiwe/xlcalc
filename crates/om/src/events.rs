use std::sync::Arc;

use xlcalc_calc::calc_notes::Notice;
use xlcalc_core::address::{Rect, SheetId};
use xlcalc_variant::{ObjectId, Variant};
use xlcalc_vba::MacroLookup;

use crate::app::{Application, BookId, Mode, Object, RangeRef, Track};
use crate::cmdargs::Operands;
use crate::conv::Args;
use crate::error::OmError;
use crate::typelib::{self, Interface, Member};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EventSource {
    Application,

    Workbook(BookId),

    Worksheet(BookId, SheetId),
}

impl EventSource {
    pub fn interface(&self) -> &'static Interface {
        let name = match self {
            EventSource::Application => "AppEvents",
            EventSource::Workbook(_) => "WorkbookEvents",
            EventSource::Worksheet(..) => "DocEvents",
        };
        typelib::interface(name).expect("the event interfaces are in the type library")
    }
}

pub struct Event<'a> {
    pub source: EventSource,

    pub member: &'static Member,

    pub args: &'a mut [Variant],
}

pub trait EventSink: Send + Sync {
    fn deliver(&self, app: &mut Application<'_>, event: &mut Event<'_>) -> Result<(), SinkFailed>;
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SinkFailed;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct HandlerError {
    pub procedure: String,
    pub number: i32,
    pub description: String,
}

#[derive(Default)]
pub(crate) struct Bus {
    sinks: Vec<(u32, EventSource, Arc<dyn EventSink>)>,
    next_cookie: u32,
    errors: Vec<HandlerError>,
}

struct VbaSink;

impl EventSink for VbaSink {
    fn deliver(&self, app: &mut Application<'_>, event: &mut Event<'_>) -> Result<(), SinkFailed> {
        let name = event.member.name;

        let doc = match event.source {
            EventSource::Worksheet(b, s) => app
                .sheet_code_name(b, s)
                .map(|m| (b, format!("{m}.Worksheet_{name}"))),
            EventSource::Workbook(b) => app
                .book(b)
                .ok()
                .map(|bk| {
                    bk.vba
                        .workbook_code_name
                        .as_deref()
                        .unwrap_or("ThisWorkbook")
                })
                .map(|m| (b, format!("{m}.Workbook_{name}"))),
            EventSource::Application => None,
        };
        if let Some((b, proc)) = doc {
            if let Some(host) = app.vba_host(b) {
                if matches!(host.project().lookup_macro(&proc), MacroLookup::Found(_)) {
                    let prev = app.running.replace(b);
                    let r = host.run_macro(&proc, event.args, app);
                    app.running = prev;
                    app.handler_done(prev);
                    if let Err(e) = r {
                        app.handler_failed(HandlerError {
                            procedure: proc,
                            number: e.number,
                            description: e.description,
                        });
                    }
                }
            }
        }

        let books: Vec<BookId> = app.books.iter().map(|b| b.id).collect();
        for b in books {
            let Some(host) = app.vba_host(b) else {
                continue;
            };
            let held = host.project().held_objects();
            let mut seen: Vec<ObjectId> = Vec::new();
            for id in held {
                if seen.contains(&id) || !app.is_source(id, event.source) {
                    continue;
                }
                seen.push(id);
                for sink in host.project().sinks(id, name) {
                    let prev = app.running.replace(b);
                    let r = host.call_sink(&sink, event.args, app);
                    app.running = prev;
                    app.handler_done(prev);
                    if let Err(e) = r {
                        app.handler_failed(HandlerError {
                            procedure: sink.procedure.clone(),
                            number: e.number,
                            description: e.description,
                        });
                    }
                }
            }
        }
        Ok(())
    }
}

#[derive(Default)]
struct Ctx {
    book: Option<BookId>,
    sheet: Option<SheetId>,

    target: Vec<Rect>,

    values: Vec<(&'static str, Variant)>,

    win: Option<(BookId, u32)>,

    link: Option<u32>,
}

impl<'v> Application<'v> {
    pub fn advise(&mut self, source: EventSource, sink: Arc<dyn EventSink>) -> u32 {
        let bus = &mut self.events;
        bus.next_cookie += 1;
        let cookie = bus.next_cookie;
        bus.sinks.push((cookie, source, sink));
        cookie
    }

    pub fn unadvise(&mut self, cookie: u32) -> bool {
        let before = self.events.sinks.len();
        self.events.sinks.retain(|(c, ..)| *c != cookie);
        self.events.sinks.len() != before
    }

    pub fn event_source(&self, handle: ObjectId) -> Option<EventSource> {
        match self.arena.get(handle)? {
            Object::Application => Some(EventSource::Application),
            Object::Workbook(b) => Some(EventSource::Workbook(*b)),
            Object::Worksheet(b, s) => Some(EventSource::Worksheet(*b, *s)),
            _ => None,
        }
    }

    pub fn advised(&self, source: EventSource) -> Vec<u32> {
        self.events
            .sinks
            .iter()
            .filter(|(_, s, _)| *s == source)
            .map(|(c, ..)| *c)
            .collect()
    }

    pub fn duplicate(&mut self, handle: ObjectId) -> Option<ObjectId> {
        let mut obj = self.arena.get(handle)?.clone();
        let ranges: &mut [RangeRef] = match &mut obj {
            Object::Range(r) => std::slice::from_mut(r),
            Object::Multi(rs) | Object::Areas(rs) => rs,
            _ => &mut [],
        };
        for r in ranges {
            if let Track::Live(_) = r.track {
                let (sheet, rect) = self.resolve(r).ok()?;
                let t = self
                    .book_mut(r.book)
                    .ok()?
                    .wb
                    .own_mut()
                    .ok()?
                    .doc_mut()
                    .track(sheet, rect);
                r.track = Track::Live(t);
            }
        }
        match self.alloc(obj) {
            Variant::Dispatch(Some(id)) => Some(id),
            _ => None,
        }
    }

    fn is_source(&self, handle: ObjectId, source: EventSource) -> bool {
        self.event_source(handle) == Some(source)
    }

    pub fn handler_failed(&mut self, e: HandlerError) {
        self.host.unhandled_error(&e);
        self.events.errors.push(e);
    }

    pub fn take_handler_errors(&mut self) -> Vec<HandlerError> {
        std::mem::take(&mut self.events.errors)
    }

    fn handler_done(&mut self, prev: Option<BookId>) {
        if prev.is_none() {
            self.display_alerts = true;
        }
    }

    pub fn flush_events(&mut self) {
        if self.view.is_some() || self.hold_activation {
            return;
        }
        self.activation_events(self.event_win, self.current_window());
        let books: Vec<BookId> = self.books.iter().map(|b| b.id).collect();
        let mut due: Vec<(BookId, Notice)> = Vec::new();
        for b in books {
            let notices = match self.book_mut(b) {
                Ok(bk) => match bk.wb.own_mut() {
                    Ok(w) if !w.notices().is_empty() => w.take_notices(),
                    _ => continue,
                },
                _ => continue,
            };
            if !self.enable_events {
                if let Ok(bk) = self.book_mut(b) {
                    bk.wb
                        .own_mut()
                        .expect("a read-only view book is never borrowed mutably")
                        .unfired(&notices);
                }
                continue;
            }
            due.extend(notices.into_iter().map(|n| (b, n)));
        }

        let mut calc_books: Vec<BookId> = Vec::new();
        for (b, n) in &due {
            if matches!(n, Notice::Calculated { .. }) && !calc_books.contains(b) {
                calc_books.push(*b);
            }
        }
        if calc_books.len() > 1 {
            let mut calcs: Vec<(BookId, Notice)> = Vec::new();
            let mut rest: Vec<(BookId, Notice)> = Vec::new();
            let mut after = None;
            for (b, n) in due {
                match n {
                    Notice::Calculated { .. } => calcs.push((b, n)),
                    Notice::AfterCalculate => after = Some((b, n)),
                    _ => rest.push((b, n)),
                }
            }
            calcs.reverse();

            let sources: Vec<BookId> = calc_books
                .iter()
                .flat_map(|&d| {
                    let di = self.book_index(d);
                    let links = self
                        .book(d)
                        .map(|bk| bk.wb.model().ext_links())
                        .unwrap_or_default();
                    links
                        .iter()
                        .filter_map(|l| self.link_source(l, di))
                        .filter_map(|si| self.books.get(si).map(|x| x.id))
                        .collect::<Vec<_>>()
                })
                .collect();
            calcs.sort_by_key(|(b, _)| sources.contains(b));
            calcs.extend(after);
            calcs.extend(rest);
            due = calcs;
        } else {
            let mut i = 0;
            while i + 1 < due.len() {
                if matches!(due[i].1, Notice::AfterCalculate)
                    && matches!(
                        due[i + 1].1,
                        Notice::Calculated { .. } | Notice::AfterCalculate
                    )
                    && due[i].0 != due[i + 1].0
                {
                    due.remove(i);
                } else {
                    i += 1;
                }
            }
        }
        for (b, n) in due {
            self.fire_notice(b, n);
        }
    }

    pub(crate) fn activation_events(
        &mut self,
        old: Option<(BookId, u32)>,
        new: Option<(BookId, u32)>,
    ) {
        let held = std::mem::replace(&mut self.hold_activation, true);
        self.activation_events_inner(old, new);
        self.hold_activation = held;
    }

    fn activation_events_inner(&mut self, old: Option<(BookId, u32)>, new: Option<(BookId, u32)>) {
        self.event_win = new;

        let list = self.window_list();
        let old = old.filter(|w| list.contains(w));
        if old == new {
            return;
        }
        if let Some(o) = old {
            self.raise_window(o, "WindowDeactivate");
            if new.map(|n| n.0) != Some(o.0) {
                self.raise_book_activation(o.0, "Deactivate", "WorkbookDeactivate");
            }
        }
        if let Some(n) = new {
            if old.map(|o| o.0) != Some(n.0) {
                self.raise_book_activation(n.0, "Activate", "WorkbookActivate");
            }
            self.raise_window(n, "WindowActivate");
        }
    }

    pub(crate) fn window_swap_events(&mut self, old: Option<(BookId, u32)>, new: (BookId, u32)) {
        let held = std::mem::replace(&mut self.hold_activation, true);
        self.event_win = Some(new);
        if let Some(o) = old {
            self.raise_window(o, "WindowDeactivate");
        }
        self.raise_window(new, "WindowActivate");
        self.hold_activation = held;
    }

    fn raise_window(&mut self, w: (BookId, u32), name: &str) {
        if self.book(w.0).is_err() {
            return;
        }
        let cx = Ctx {
            book: Some(w.0),
            win: Some(w),
            ..Ctx::default()
        };
        self.raise(EventSource::Workbook(w.0), name, &cx);
        self.raise(EventSource::Application, name, &cx);
    }

    fn raise_book_activation(&mut self, b: BookId, wb_event: &str, app_event: &str) {
        let cx = Ctx {
            book: Some(b),
            ..Ctx::default()
        };
        if self.book(b).is_ok() {
            self.raise(EventSource::Workbook(b), wb_event, &cx);
        }
        self.raise(EventSource::Application, app_event, &cx);
    }

    pub(crate) fn raise_application(&mut self, name: &str) {
        self.raise(EventSource::Application, name, &Ctx::default());
    }

    fn fire_notice(&mut self, b: BookId, n: Notice) {
        match n {
            Notice::Changed { sheet, areas } => {
                for area in areas {
                    self.sheet_levels(b, sheet, "Change", "SheetChange", &[area]);
                }
            }
            Notice::ChangedAsOne { sheet, areas } => {
                self.sheet_levels(b, sheet, "Change", "SheetChange", &areas);
            }
            Notice::Calculated { sheets } => {
                for s in sheets {
                    self.sheet_levels(b, s, "Calculate", "SheetCalculate", &[]);
                }
            }
            Notice::AfterCalculate => {
                self.raise(EventSource::Application, "AfterCalculate", &Ctx::default());
            }
            Notice::SheetAdded(s) => {
                let cx = Ctx {
                    book: Some(b),
                    sheet: Some(s),
                    ..Ctx::default()
                };
                self.raise(EventSource::Workbook(b), "NewSheet", &cx);
                self.raise(EventSource::Application, "WorkbookNewSheet", &cx);
            }
            Notice::SheetActivated { sheet, previous } => {
                if self
                    .book(b)
                    .is_ok_and(|bk| bk.wb.model().sheet(previous).is_some())
                {
                    self.sheet_levels(b, previous, "Deactivate", "SheetDeactivate", &[]);
                }
                self.sheet_levels(b, sheet, "Activate", "SheetActivate", &[]);
            }
            Notice::SelectionChanged { sheet, areas } => {
                self.sheet_levels(b, sheet, "SelectionChange", "SheetSelectionChange", &areas);
            }

            Notice::SheetDeleting(_) | Notice::SheetMoved(_) => {}
        }
    }

    pub(crate) fn sheet_levels(
        &mut self,
        b: BookId,
        s: SheetId,
        sheet_event: &str,
        book_event: &str,
        target: &[Rect],
    ) {
        if self
            .book(b)
            .map_or(true, |bk| bk.wb.model().sheet(s).is_none())
        {
            return;
        }
        let cx = Ctx {
            book: Some(b),
            sheet: Some(s),
            target: target.to_vec(),
            values: Vec::new(),
            win: None,
            link: None,
        };
        let was_on = self.enable_events;
        self.raise(EventSource::Worksheet(b, s), sheet_event, &cx);
        if was_on && !self.enable_events && sheet_event == "Change" {
            self.deferred_changes.push((b, s, target.to_vec()));
            return;
        }
        self.raise(EventSource::Workbook(b), book_event, &cx);
        self.raise(EventSource::Application, book_event, &cx);
    }

    pub(crate) fn raise_follow_hyperlink(&mut self, b: BookId, s: SheetId, link: u32) {
        if self
            .book(b)
            .map_or(true, |bk| bk.wb.model().sheet(s).is_none())
        {
            return;
        }
        let cx = Ctx {
            book: Some(b),
            sheet: Some(s),
            link: Some(link),
            ..Ctx::default()
        };
        self.raise(EventSource::Worksheet(b, s), "FollowHyperlink", &cx);
        self.raise(EventSource::Workbook(b), "SheetFollowHyperlink", &cx);
        self.raise(EventSource::Application, "SheetFollowHyperlink", &cx);
    }

    pub(crate) fn release_deferred_changes(&mut self) {
        for (b, s, target) in std::mem::take(&mut self.deferred_changes) {
            if self
                .book(b)
                .map_or(true, |bk| bk.wb.model().sheet(s).is_none())
            {
                continue;
            }
            let cx = Ctx {
                book: Some(b),
                sheet: Some(s),
                target,
                values: Vec::new(),
                win: None,
                link: None,
            };
            self.raise(EventSource::Workbook(b), "SheetChange", &cx);
            self.raise(EventSource::Application, "SheetChange", &cx);
        }
    }

    fn raise(&mut self, source: EventSource, name: &str, cx: &Ctx) -> Vec<Variant> {
        let Some(member) = source.interface().named(name).first() else {
            return Vec::new();
        };
        if !self.enable_events {
            return Vec::new();
        }
        let mut made = Vec::new();
        let mut args: Vec<Variant> = member
            .params
            .iter()
            .map(|p| self.event_arg(p.name, cx, &mut made))
            .collect();

        let sinks: Vec<Arc<dyn EventSink>> = self
            .events
            .sinks
            .iter()
            .rev()
            .filter(|(_, s, _)| *s == source)
            .map(|(.., k)| k.clone())
            .collect();
        let mut failed = false;
        for sink in sinks {
            let mut ev = Event {
                source,
                member,
                args: &mut args,
            };
            failed |= sink.deliver(self, &mut ev).is_err();
        }
        if !failed {
            let mut ev = Event {
                source,
                member,
                args: &mut args,
            };

            let _ = VbaSink.deliver(self, &mut ev);
        }

        let mut kept: Vec<ObjectId> = self
            .books
            .iter()
            .filter_map(|b| b.vba.host.clone())
            .flat_map(|h| h.project().held_objects())
            .collect();
        kept.extend(self.dictionary_held());
        for id in made {
            if !kept.contains(&id) {
                self.release(id);
            }
        }
        args
    }

    fn event_arg(&mut self, param: &str, cx: &Ctx, made: &mut Vec<ObjectId>) -> Variant {
        let v = match param {
            "Sh" => match (cx.book, cx.sheet) {
                (Some(b), Some(s)) => self.alloc(Object::Worksheet(b, s)),
                _ => Variant::Dispatch(None),
            },
            "Wn" => match cx.win {
                Some((b, n)) => self.alloc(Object::Window(b, n)),
                None => Variant::Dispatch(None),
            },
            "Wb" => match cx.book {
                Some(b) => self.alloc(Object::Workbook(b)),
                None => Variant::Dispatch(None),
            },
            "Target" if cx.link.is_some() => match (cx.book, cx.sheet, cx.link) {
                (Some(b), Some(s), Some(l)) => self.alloc(Object::Hyperlink(b, s, l)),
                _ => Variant::Dispatch(None),
            },
            "Target" => match (cx.book, cx.sheet) {
                (Some(b), Some(s)) if !cx.target.is_empty() => self
                    .new_multi(b, s, &cx.target, Mode::Cells)
                    .unwrap_or(Variant::Dispatch(None)),
                _ => Variant::Dispatch(None),
            },
            _ => cx
                .values
                .iter()
                .find(|(n, _)| *n == param)
                .map_or(Variant::Bool(false), |(_, v)| v.clone()),
        };
        if let Variant::Dispatch(Some(id)) = v {
            made.push(id);
        }
        v
    }

    pub(crate) fn sheet_code_name(&self, b: BookId, s: SheetId) -> Option<String> {
        let vba = &self.book(b).ok()?.vba;
        vba.sheet_code_names
            .iter()
            .find(|(id, _)| *id == s)
            .map(|(_, n)| n.clone())
    }

    pub(crate) fn ensure_code_name(&mut self, b: BookId, s: SheetId) -> Result<String, OmError> {
        if let Some(n) = self.sheet_code_name(b, s) {
            return Ok(n);
        }
        let bk = self.book_mut(b)?;
        let pos = bk
            .wb
            .model()
            .sheet_position(s)
            .ok_or_else(OmError::app_defined)?
            + 1;
        let taken = |n: &str, bk: &crate::app::Book<'_>| {
            bk.vba
                .modules
                .iter()
                .any(|m| m.name.eq_ignore_ascii_case(n))
                || bk
                    .vba
                    .sheet_code_names
                    .iter()
                    .any(|(_, c)| c.eq_ignore_ascii_case(n))
        };
        let name = (pos..)
            .map(|k| format!("Sheet{k}"))
            .find(|n| !taken(n, bk))
            .unwrap_or_default();
        bk.vba.sheet_code_names.push((s, name.clone()));
        Ok(name)
    }

    pub fn add_document_module(
        &mut self,
        book: BookId,
        module: &str,
        source: &str,
    ) -> Result<(String, Vec<xlcalc_vba::CompileError>), OmError> {
        let bk = self.book(book)?;
        let wb_name = bk
            .vba
            .workbook_code_name
            .clone()
            .unwrap_or_else(|| "ThisWorkbook".to_string());
        let by_code = bk
            .vba
            .sheet_code_names
            .iter()
            .find(|(_, c)| c.eq_ignore_ascii_case(module))
            .map(|(_, c)| c.clone());
        let name = if module.eq_ignore_ascii_case(&wb_name) {
            wb_name
        } else if let Some(c) = by_code {
            c
        } else {
            let s = bk
                .wb
                .model()
                .sheet_by_name(module)
                .map(|s| s.id)
                .ok_or_else(OmError::bad_index)?;
            self.ensure_code_name(book, s)?
        };
        let mods = &mut self.book_mut(book)?.vba.modules;
        match mods.iter_mut().find(|m| m.name.eq_ignore_ascii_case(&name)) {
            Some(m) => {
                if !m.source.is_empty() && !m.source.ends_with('\n') {
                    m.source.push_str("\r\n");
                }
                m.source.push_str(source);
            }
            None => mods.push(xlcalc_vba::SourceModule {
                name: name.clone(),
                kind: xlcalc_vba::ModuleKind::Document,
                source: source.to_string(),
            }),
        }
        let errors = self.compile_vba(book)?;
        Ok((name, errors))
    }

    pub(crate) fn copy_document_module(
        &mut self,
        b: BookId,
        src: SheetId,
        copy: SheetId,
    ) -> Result<(), OmError> {
        let Some(code) = self.sheet_code_name(b, src) else {
            return Ok(());
        };
        let bk = self.book(b)?;
        let Some(source) = bk
            .vba
            .modules
            .iter()
            .find(|m| m.name.eq_ignore_ascii_case(&code))
            .map(|m| m.source.clone())
        else {
            return Ok(());
        };
        if copy == src {
            return Ok(());
        }
        let name = self.ensure_code_name(b, copy)?;
        self.book_mut(b)?
            .vba
            .modules
            .push(xlcalc_vba::SourceModule {
                name,
                kind: xlcalc_vba::ModuleKind::Document,
                source,
            });

        let bk = self.book_mut(b)?;
        let (host, _) = match &bk.vba.host {
            Some(old) => crate::vba::VbaHost::compile_appended(old, &bk.vba.modules),
            None => crate::vba::VbaHost::compile(&bk.vba.modules, &bk.name),
        };
        let host = std::sync::Arc::new(host);
        bk.vba.host = Some(host);

        bk.vba.renew = true;
        self.refresh_chains();
        Ok(())
    }

    pub(crate) fn save_with_events(
        &mut self,
        b: BookId,
        save: impl FnOnce(&mut Self) -> Result<(), OmError>,
    ) -> Result<Variant, OmError> {
        self.book(b)?;
        if !self.enable_events {
            save(self)?;
            return Ok(Variant::Bool(true));
        }
        let cancel = self.before(b, "BeforeSave", "WorkbookBeforeSave", true);
        let ok = !cancel;
        if ok {
            save(self)?;
        }
        let cx = Ctx {
            book: Some(b),
            values: vec![("Success", Variant::Bool(ok))],
            ..Ctx::default()
        };
        self.raise(EventSource::Workbook(b), "AfterSave", &cx);
        self.raise(EventSource::Application, "WorkbookAfterSave", &cx);
        Ok(Variant::Bool(ok))
    }

    fn before(&mut self, b: BookId, book_event: &str, app_event: &str, save: bool) -> bool {
        let mut cx = Ctx {
            book: Some(b),
            values: vec![("Cancel", Variant::Bool(false))],
            ..Ctx::default()
        };
        if save {
            cx.values.push(("SaveAsUI", Variant::Bool(false)));
        }
        let mut cancel = false;
        for (source, name) in [
            (EventSource::Workbook(b), book_event),
            (EventSource::Application, app_event),
        ] {
            cx.values[0].1 = Variant::Bool(cancel);
            let member = source.interface().named(name).first();
            let args = self.raise(source, name, &cx);
            let at = member.and_then(|m| m.params.iter().position(|p| p.name == "Cancel"));
            if let Some(v) = at.and_then(|i| args.get(i)) {
                cancel = truthy(v);
            }
        }
        cancel
    }

    pub(crate) fn raise_workbook(&mut self, b: BookId, name: &str) {
        let cx = Ctx {
            book: Some(b),
            ..Ctx::default()
        };
        self.raise(EventSource::Workbook(b), name, &cx);
    }

    pub(crate) fn raise_before_close(&mut self, b: BookId) {
        if self.enable_events {
            self.before(b, "BeforeClose", "WorkbookBeforeClose", false);
        }
    }

    pub(crate) fn close_with_events(&mut self, b: BookId, a: &Args) -> Result<Variant, OmError> {
        self.book(b)?;
        if self.enable_events && self.before(b, "BeforeClose", "WorkbookBeforeClose", false) {
            return Ok(Variant::Bool(true));
        }
        let list = self.window_list();
        let mine: Vec<usize> = (0..list.len()).filter(|i| list[*i].0 == b).collect();
        let (Some(&top), Some(&last)) = (mine.first(), mine.last()) else {
            let old = self.event_win;
            let r = self.close_book(b, a)?;
            self.activation_events(old, self.current_window());
            return Ok(r);
        };
        let next = (1..=list.len())
            .map(|k| list[(last + k) % list.len()])
            .find(|w| w.0 != b);
        let held = std::mem::replace(&mut self.hold_activation, true);
        self.event_win = Some(list[top]);
        self.raise_window(list[top], "WindowDeactivate");
        self.raise_book_activation(b, "Deactivate", "WorkbookDeactivate");
        let r = self.close_book(b, a);
        self.hold_activation = held;
        let r = r?;
        let first = self.current_window();
        self.event_win = None;
        if let (Some(nx), Some(f)) = (next, first) {
            self.activation_events(None, Some(nx));
            self.activation_events(Some(nx), Some(f));
        }
        self.event_win = first;
        Ok(r)
    }

    pub(crate) fn add_with_events(&mut self, a: &Args) -> Result<Variant, OmError> {
        self.hold_activation = true;
        let r = match self.workbooks_add(a) {
            Ok(r) => r,
            Err(e) => {
                self.hold_activation = false;
                return Err(e);
            }
        };
        if let Some(b) = self.opened_book(&r) {
            if let Ok(bk) = self.book_mut(b) {
                bk.wb.own_mut()?.take_notices();
            }
            let cx = Ctx {
                book: Some(b),
                ..Ctx::default()
            };
            self.raise(EventSource::Application, "NewWorkbook", &cx);
        }
        self.hold_activation = false;
        Ok(r)
    }

    pub(crate) fn open_with_events(&mut self, a: &Args) -> Result<Variant, OmError> {
        let operands = self.open_operands(a)?;
        let (_, mut done) = self.each_call(a.lcid, operands, |app, o| app.open_one(o, a.lcid))?;
        Ok(done.pop().unwrap_or(Variant::Empty))
    }

    fn open_one(&mut self, operands: Operands, lcid: u32) -> Result<Variant, OmError> {
        let before: Vec<BookId> = self.books.iter().map(|b| b.id).collect();
        self.hold_activation = true;
        let r = self.workbooks_open(operands, lcid);
        let (r, update_links) = match r {
            Ok(r) => r,
            Err(e) => {
                self.hold_activation = false;
                return Err(e);
            }
        };
        if let Some(b) = self.opened_book(&r).filter(|b| !before.contains(b)) {
            let mut refreshed = match update_links {
                Some(u) => u != 0,
                None => !self.ask_to_update_links,
            };

            let live = self.book(b).is_ok_and(|bk| {
                let bi = self.book_index(b);
                bk.wb
                    .model()
                    .ext_links()
                    .iter()
                    .any(|l| self.link_source(l, bi).is_some())
            });
            refreshed |= live;
            if let Ok(bk) = self.book_mut(b) {
                let linked = bk.wb.model().has_ext_links();
                let calc = bk
                    .wb
                    .own_mut()?
                    .notices()
                    .iter()
                    .find(|n| matches!(n, Notice::Calculated { .. }))
                    .cloned();
                let log = bk.wb.own_mut()?.notices_mut();
                log.clear();
                if linked && refreshed {
                    log.extend(calc);
                }
                log.push(Notice::AfterCalculate);
            }
            let cx = Ctx {
                book: Some(b),
                ..Ctx::default()
            };

            if self.host.run_open_macros() {
                self.raise(EventSource::Workbook(b), "Open", &cx);
            }
            self.raise(EventSource::Application, "WorkbookOpen", &cx);
        }
        self.hold_activation = false;
        Ok(r)
    }

    pub(crate) fn count_large(&mut self, r: &RangeRef) -> Result<Variant, OmError> {
        let (_, rect) = self.resolve(r)?;
        let n = match r.mode {
            Mode::Cells => rect.cell_count(),
            Mode::Rows => u64::from(rect.rows()),
            Mode::Columns => u64::from(rect.cols()),
        };
        Ok(Variant::I8(n as i64))
    }

    pub(crate) fn range_list_object(&mut self, r: &RangeRef) -> Result<Variant, OmError> {
        let (sheet, rect) = self.resolve(r)?;
        let id = self
            .book(r.book)?
            .wb
            .model()
            .table_at(xlcalc_core::address::CellAddr::new(sheet, rect.r0, rect.c0))
            .map(|t| t.id);
        Ok(match id {
            Some(id) => self.alloc(Object::Table(r.book, id, false)),
            None => Variant::Dispatch(None),
        })
    }

    fn opened_book(&self, v: &Variant) -> Option<BookId> {
        match v {
            Variant::Dispatch(Some(id)) => self.book_of(*id),
            _ => None,
        }
    }
}

fn truthy(v: &Variant) -> bool {
    match v {
        Variant::Bool(b) => *b,
        Variant::I2(n) => *n != 0,
        Variant::I4(n) => *n != 0,
        Variant::R8(x) => *x != 0.0,
        _ => false,
    }
}
