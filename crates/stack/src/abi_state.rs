use std::cell::Cell;

use crate::fiber::{Link, Pool};

thread_local! {

    pub(crate) static LIMIT: Cell<usize> = const { Cell::new(0) };

    pub(crate) static LINK: Cell<*const Link> = const { Cell::new(std::ptr::null()) };

    pub(crate) static IDLE: Pool = const { Pool(std::cell::RefCell::new(Vec::new())) };
}
