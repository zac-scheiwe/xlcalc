use std::sync::OnceLock;

use crate::MdCallBack;

pub(crate) static CALLBACK: OnceLock<MdCallBack> = OnceLock::new();
