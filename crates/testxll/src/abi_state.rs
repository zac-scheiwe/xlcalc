use std::sync::atomic::AtomicU32;
use std::sync::OnceLock;

pub(crate) static CALLBACK: OnceLock<usize> = OnceLock::new();

pub(crate) static VOL: AtomicU32 = AtomicU32::new(0);

pub(crate) static CALC_ENDS: AtomicU32 = AtomicU32::new(0);

pub(crate) static LAST_CODE: AtomicU32 = AtomicU32::new(0);

pub(crate) static BOOL_OUT: AtomicU32 = AtomicU32::new(0);

thread_local! {

    pub(crate) static BUF: std::cell::RefCell<Vec<u16>> = const { std::cell::RefCell::new(Vec::new()) };
}
