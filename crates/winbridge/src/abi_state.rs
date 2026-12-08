use std::cell::Cell;

use crate::proxy::Callback;

thread_local! {
    pub(crate) static CURRENT: Cell<Option<*mut (dyn Callback + 'static)>> = const { Cell::new(None) };
}
