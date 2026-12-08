use xlcalc_formula::edit_geom::ShiftOpts;

#[derive(Clone, Debug, Default)]
pub struct EditOptions {
    pub shift: ShiftOpts,

    pub no_rewrite_memo: bool,

    pub no_summary: bool,

    pub no_inert: bool,

    pub no_redirty_inert: bool,

    pub no_lazy_text: bool,

    pub no_multi: bool,

    pub no_fill_memo: bool,

    pub no_visibility_prefilter: bool,

    pub text_shadow: bool,

    pub no_bulk_clear: bool,

    pub no_retained_relink: bool,

    pub no_copy_share: bool,

    pub no_bulk_paste: bool,
}

impl EditOptions {
    pub fn from_env() -> EditOptions {
        EditOptions {
            text_shadow: std::env::var_os("XLCALC_TEXT_SHADOW").is_some(),
            ..EditOptions::default()
        }
    }

    #[inline]
    pub fn force_full(&self) -> bool {
        self.shift.force_full
    }

    #[inline]
    pub fn fast_shift_off(&self) -> bool {
        self.shift.fast_off()
    }

    #[inline]
    pub fn inert_off(&self) -> bool {
        self.no_inert || self.shift.fast_off()
    }

    #[inline]
    pub fn rewrite_memo_off(&self) -> bool {
        self.no_rewrite_memo || self.shift.fast_off()
    }

    #[inline]
    pub fn summary_off(&self) -> bool {
        self.no_summary || self.shift.fast_off()
    }
}

#[derive(Clone, Debug, Default)]
pub struct EditStats {
    pub rewrite_hits: u64,

    pub visibility_prefilter_skips: u64,

    pub names_rewritten: u64,

    pub tree_walks: u64,

    pub inert_skipped: u64,

    pub inert_skipped_ranges: u64,

    pub multi_runs: u64,

    pub fill_memo_hits: u64,

    pub bulk_clears: u64,
    pub bulk_clear_rects: u64,

    pub retained_relinks: u64,
    pub retained_kept: u64,

    pub copy_shared_trees: u64,
    pub copy_shared_texts: u64,

    pub bulk_pastes: u64,
    pub bulk_paste_rects: u64,
}
