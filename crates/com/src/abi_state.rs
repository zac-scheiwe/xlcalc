use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::sync::OnceLock;

use windows::Win32::System::Com::{IDispatch, ITypeLib};
use xlcalc_om::Application;
use xlcalc_variant::ObjectId;

thread_local! {

    pub(crate) static APP: RefCell<Option<Application<'static>>> = const { RefCell::new(None) };

    pub(crate) static PENDING: RefCell<Vec<ObjectId>> = const { RefCell::new(Vec::new()) };

    pub(crate) static TYPELIB: RefCell<Option<ITypeLib>> = const { RefCell::new(None) };

    pub(crate) static VBIDE: RefCell<Option<ITypeLib>> = const { RefCell::new(None) };

    pub(crate) static LENT: Cell<*mut Application<'static>> = const { Cell::new(std::ptr::null_mut()) };

    pub(crate) static SINKS: RefCell<HashMap<u32, IDispatch>> = RefCell::new(HashMap::new());
}

pub(crate) struct Options {
    pub(crate) open_macros: bool,

    pub(crate) excel_books: bool,
}

static OPTIONS: OnceLock<Options> = OnceLock::new();

pub(crate) fn set_options(open_macros: bool, excel_books: bool) {
    let _ = OPTIONS.set(Options {
        open_macros,
        excel_books,
    });
}

pub(crate) fn options() -> &'static Options {
    OPTIONS.get_or_init(|| Options {
        open_macros: false,
        excel_books: false,
    })
}
