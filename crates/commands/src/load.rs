use xlcalc::{Loaded, Workbook};
use xlcalc_model::Built;

pub fn from_model(built: Built) -> Loaded {
    let mut loaded = Workbook::from_model(built);
    finish(&mut loaded);
    loaded
}

pub fn finish(loaded: &mut Loaded) {
    let files = std::mem::take(&mut loaded.slicer_files);
    crate::slicer::slicer_import(&mut loaded.workbook, &files);
}
