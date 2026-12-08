pub mod adjust;
pub mod deadref;
pub mod edit_geom;
pub mod formula;
pub mod formula_print;
pub mod legacy_classes;
pub mod legacy_single;
pub mod meta;
pub mod refsum;
pub mod tspec;

#[inline]
pub fn deep<R>(f: impl FnOnce() -> R) -> R {
    xlcalc_stack::maybe_grow(64 * 1024, 1024 * 1024, f)
}
