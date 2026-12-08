use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::sync::atomic::AtomicU32;
use std::sync::{Condvar, LazyLock, Mutex};

use xlcalc_core::Value;

use crate::host::Frame;
use crate::xloper::Alloc;

pub(crate) static NEXT_HANDLE: AtomicU32 = AtomicU32::new(0);

pub(crate) static LATE: LazyLock<(Mutex<HashMap<u64, Value>>, Condvar)> =
    LazyLock::new(|| (Mutex::new(HashMap::new()), Condvar::new()));

pub(crate) static LIVE: Mutex<Option<HashMap<usize, Alloc>>> = Mutex::new(None);

thread_local! {

    pub(crate) static FRAMES: RefCell<Vec<Frame>> = const { RefCell::new(Vec::new()) };

    pub(crate) static OLD_CALL: Cell<bool> = const { Cell::new(false) };
}
