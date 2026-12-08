use xlcalc_core::address::SheetId;

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Loaded {
    pub lists: Vec<Vec<String>>,

    pub captions: Vec<(usize, String)>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Slicer {
    pub name: String,
    pub caption: String,
    pub sheet: SheetId,

    pub shape: u32,
    pub columns: i32,
    pub style: String,
    pub header: bool,

    pub position_locked: bool,

    pub row_h: i64,

    pub tv: TimelineView,
}

#[derive(Clone, Debug, PartialEq)]
pub struct TimelineView {
    pub level: i32,
    pub header: bool,
    pub hscroll: bool,
    pub label: bool,
    pub time_level: bool,
}
impl Default for TimelineView {
    fn default() -> Self {
        TimelineView {
            level: 2,
            header: true,
            hscroll: true,
            label: true,
            time_level: true,
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq)]
pub struct Timeline {
    pub range: Option<(f64, f64)>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct SlicerCache {
    pub name: String,

    pub table: String,
    pub pivot: bool,
    pub field: String,

    pub sort: i32,
    pub cross: i32,
    pub manual: bool,
    pub custom_lists: bool,

    pub show_all: bool,

    pub loaded: Loaded,

    pub off: Vec<String>,
    pub slicers: Vec<Slicer>,

    pub timeline: Option<Timeline>,

    pub pivots: Vec<String>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct SlicerClip {
    pub index: usize,
    pub cache: SlicerCache,
    pub slicer: Slicer,
}

pub const DEFAULT_ROW_HEIGHT: i64 = 251_883;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SlicerError {
    Invalid,

    BadIndex,

    AppDefined,

    NotFound,
}
impl crate::doc::DocData {
    pub fn slicer_caches(&self) -> &[SlicerCache] {
        &self.slicer_caches
    }

    pub fn slicer_cache_mut(&mut self, i: usize) -> Option<&mut SlicerCache> {
        self.slicer_caches.get_mut(i)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct SlicerFile {
    pub name: String,
    pub field: String,

    pub table: String,
    pub pivot: bool,

    pub pivots: Vec<String>,
    pub sort: i32,
    pub cross: i32,
    pub custom_lists: bool,

    pub timeline: Option<Option<(f64, f64)>>,

    pub off: Vec<String>,
    pub slicers: Vec<Slicer>,
}
