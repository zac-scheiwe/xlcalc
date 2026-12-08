use xlcalc_model::drawing::{BagVal, ShapeKind};
use xlcalc_variant::Variant;

use super::{to_variant, Store};
use crate::app::Application;
use crate::error::OmError;
use crate::typelib::{Member, Ty};

const EMU: f64 = 12700.0;

const MAX_COORD: f32 = 169_056.0;

const MAX_LINE_EMU: i64 = 20_116_800;

const DEFAULT_DIST: f64 = 37_357.0;
const DEFAULT_DIR: f64 = 2_700_000.0;
const DEFAULT_ALIGN: i32 = 7;

struct Preset {
    dist: f32,
    dir: f32,
    blur: f32,
    skew_x: f32,
    skew_y: f32,
    alpha: f32,
    scale_x: i32,
    scale_y: i32,

    kind: i32,
    align: i32,
}

const fn p(
    (dist, dir, blur): (f32, f32, f32),
    (skew_x, alpha): (f32, f32),
    (scale_x, scale_y): (i32, i32),
    kind: i32,
    align: i32,
) -> Preset {
    Preset {
        dist,
        dir,
        blur,
        skew_x,
        skew_y: 0.0,
        alpha,
        scale_x,
        scale_y,
        kind,
        align,
    }
}

const FIRST_PRESET: i32 = 21;

const PRESETS: [Preset; 23] = [
    p((3.0, 45.0, 4.0), (0.0, 0.4), (100, 100), 2, 0),
    p((3.0, 90.0, 4.0), (0.0, 0.4), (100, 100), 2, 1),
    p((3.0, 135.0, 4.0), (0.0, 0.4), (100, 100), 2, 2),
    p((3.0, 0.0, 4.0), (0.0, 0.4), (100, 100), 2, 3),
    p((0.0, 0.0, 5.0), (0.0, 0.4), (102, 102), 2, 4),
    p((3.0, 180.0, 4.0), (0.0, 0.4), (100, 100), 2, 5),
    p((3.0, 315.0, 4.0), (0.0, 0.4), (100, 100), 2, 6),
    p((3.0, 270.0, 4.0), (0.0, 0.4), (100, 100), 2, 7),
    p((3.0, 225.0, 4.0), (0.0, 0.4), (100, 100), 2, 8),
    p((4.0, 225.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((4.0, 270.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((4.0, 315.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((4.0, 180.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((0.0, 0.0, 9.0), (0.0, 1.0), (100, 100), 1, 0),
    p((4.0, 0.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((4.0, 135.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((4.0, 90.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((4.0, 45.0, 5.0), (0.0, 0.5), (100, 100), 1, 0),
    p((0.0, 225.0, 6.0), (20.0, 0.2), (100, 23), 2, 8),
    p((0.0, 315.0, 6.0), (-20.0, 0.2), (100, 23), 2, 6),
    p((25.0, 90.0, 12.0), (0.0, 0.15), (90, -19), 2, 7),
    p((1.0, 135.0, 6.0), (13.34, 0.2), (100, -23), 2, 8),
    p((1.0, 45.0, 6.0), (-13.34, 0.2), (100, -23), 2, 6),
];

const PRESET_OFFSETS: [(f32, f32); 20] = [
    (-6.0, -6.0),
    (6.0, -6.0),
    (0.0, 0.0),
    (0.0, 0.0),
    (-6.0, 6.0),
    (6.0, 6.0),
    (0.0, 0.0),
    (0.0, 0.0),
    (-6.0, -6.0),
    (-6.0, -6.0),
    (0.0, 0.0),
    (0.0, 0.0),
    (-3.0, -3.0),
    (2.0, 2.0),
    (0.0, 0.0),
    (0.0, 0.0),
    (1.0, 1.0),
    (-1.0, -1.0),
    (0.0, 0.0),
    (0.0, 0.0),
];

fn preset(t: i32) -> Option<&'static Preset> {
    usize::try_from(t - FIRST_PRESET)
        .ok()
        .and_then(|i| PRESETS.get(i))
}

fn out_of_range() -> OmError {
    OmError::exception(
        0x8007_0057_u32 as i32,
        Some("The specified value is out of range."),
    )
}

fn emu(points: f32) -> i64 {
    (f64::from(points) * EMU).round() as i64
}

fn points(emu: f64) -> f64 {
    f64::from((emu / EMU) as f32)
}

fn line_weight(x: f32) -> Option<f64> {
    if !(-MAX_COORD..=MAX_COORD).contains(&x) {
        return None;
    }
    let e = emu(x);
    (0..=MAX_LINE_EMU).contains(&e).then(|| points(e as f64))
}

fn blur(x: f32) -> Option<f64> {
    (0.0..=MAX_COORD)
        .contains(&x)
        .then(|| points(emu(x) as f64))
}

fn transparency(x: f32) -> Option<f64> {
    (0.0..=1.0).contains(&x).then(|| f64::from(1.0 - (1.0 - x)))
}

fn shadow_size(x: f32) -> Option<f64> {
    (0.0..=200.0)
        .contains(&x)
        .then(|| f64::from((f64::from(x) * 1000.0).round() as f32 / 1000.0))
}

fn offsets(dist: f64, dir: f64) -> (f64, f64) {
    let rad = dir / 60000.0 * std::f64::consts::PI / 180.0;
    let d = dist / EMU;
    (rad.cos() * d, rad.sin() * d)
}

fn put_offset(dist: f64, dir: f64, x_axis: bool, v: f32) -> Option<(f64, f64)> {
    let (cx, cy) = offsets(dist, dir);
    let (x, y) = if x_axis {
        (f64::from(v), cy)
    } else {
        (cx, f64::from(v))
    };
    let r = (x * x + y * y).sqrt();
    let angle = if (r as f32).abs() > 1e-6 {
        let a = (x / r).clamp(-1.0, 1.0).acos();
        if y < 0.0 {
            std::f64::consts::TAU - a
        } else {
            a
        }
    } else {
        0.0
    };
    if r > f64::from(MAX_COORD) || r.is_nan() {
        return None;
    }
    let r = r as f32;
    let turn = (angle * 180.0 / std::f64::consts::PI * 60000.0).round();
    Some((emu(r) as f64, turn))
}

fn toggled(v: i32, on: bool) -> Option<i32> {
    match v {
        -2 => None,
        -3 => Some(if on { 0 } else { -1 }),
        v => Some(v),
    }
}

struct Effect {
    kind: i32,
    blur: f64,
    dist: f64,
    dir: f64,
    transparency: f64,
    size: f64,
    scale_y: f64,
    skew_x: f64,
    skew_y: f64,
    align: i32,
}

fn infer_type(e: &Effect) -> i32 {
    let alpha = 1.0 - e.transparency as f32;
    let angle = |deg: f32| (f64::from(deg.rem_euclid(360.0)) * 60000.0).round();
    PRESETS
        .iter()
        .zip(FIRST_PRESET..)
        .find(|(q, _)| {
            q.kind == e.kind
                && emu(q.blur) == emu(e.blur as f32)
                && angle(q.dir) == e.dir
                && emu(q.dist) as f64 == e.dist
                && (q.alpha - alpha).abs() <= 1e-6
                && (q.kind != 2
                    || (f64::from(q.scale_x) == e.size
                        && f64::from(q.scale_y) == e.scale_y
                        && angle(q.skew_x) == angle(e.skew_x as f32)
                        && angle(q.skew_y) == angle(e.skew_y as f32)
                        && q.align == e.align))
        })
        .map_or(-2, |(_, t)| t)
}

fn int_of(v: &BagVal) -> i32 {
    match v {
        BagVal::I(n) => *n,
        BagVal::D(x) => x.round_ties_even() as i32,
        BagVal::B(b) => -i32::from(*b),
        BagVal::S(_) => 0,
    }
}

fn single_of(v: &BagVal) -> f32 {
    match v {
        BagVal::D(x) => *x as f32,
        other => int_of(other) as f32,
    }
}

impl Application<'_> {
    fn fmt_num(&self, st: &Store, slot: &str, name: &str) -> Result<Option<f64>, OmError> {
        Ok(match self.bag_read(st, &format!("{slot}.{name}"))? {
            Some(BagVal::D(x)) => Some(x),
            Some(BagVal::I(n)) => Some(f64::from(n)),
            _ => None,
        })
    }

    fn fmt_set(&mut self, st: &Store, slot: &str, vals: &[(&str, BagVal)]) -> Result<(), OmError> {
        self.bag_write(st, |b| {
            for (k, v) in vals {
                b.insert(format!("{slot}.{k}"), v.clone());
            }
        })
    }

    fn open_geometry(&self, st: &Store) -> Result<bool, OmError> {
        Ok(match st {
            Store::Shape(r) => self.shape_clone(r)?.kind == ShapeKind::Line,
            _ => false,
        })
    }

    fn format_visible(&self, st: &Store, key: &str, slot: &str) -> Result<bool, OmError> {
        Ok(match self.fmt_num(st, slot, "Visible")? {
            Some(x) => x != 0.0,
            None => !(key == "Fill" && self.family_of(st, key, slot)? == "line"),
        })
    }

    fn shadow_effect(&self, st: &Store, slot: &str) -> Result<Effect, OmError> {
        let n = |k: &str, d: f64| -> Result<f64, OmError> {
            Ok(self.fmt_num(st, slot, k)?.unwrap_or(d))
        };
        let base = preset(n("#geom", 0.0)? as i32);
        let size = n("Size", 100.0)?;

        let scale_y = match base {
            _ if self.fmt_num(st, slot, "#sized")?.is_some() => size,
            Some(q) => f64::from(q.scale_y),
            None => size,
        };
        Ok(Effect {
            kind: n("Style", 2.0)? as i32,
            blur: n("Blur", 5.0)?,
            dist: n("#dist", DEFAULT_DIST)?,
            dir: n("#dir", DEFAULT_DIR)?,
            transparency: n("Transparency", 0.0)?,
            size,
            scale_y,
            skew_x: base.map_or(0.0, |q| f64::from(q.skew_x)),
            skew_y: base.map_or(0.0, |q| f64::from(q.skew_y)),
            align: base.map_or(DEFAULT_ALIGN, |q| q.align),
        })
    }

    fn has_shadow(&self, st: &Store, slot: &str) -> Result<bool, OmError> {
        Ok(self.fmt_num(st, slot, "#mat")?.is_some())
    }

    fn ensure_shadow(&mut self, st: &Store, slot: &str) -> Result<(), OmError> {
        if self.has_shadow(st, slot)? {
            return Ok(());
        }
        self.bag_write(st, |b| {
            for (k, v) in [
                ("#mat", BagVal::I(1)),
                ("Style", BagVal::I(2)),
                ("Transparency", BagVal::D(0.0)),
            ] {
                b.entry(format!("{slot}.{k}")).or_insert(v);
            }
        })
    }

    fn shadow_offset(&mut self, st: &Store, slot: &str, x: bool, v: f32) -> Result<(), OmError> {
        let e = self.shadow_effect(st, slot)?;
        let (dist, dir) = put_offset(e.dist, e.dir, x, v).ok_or_else(out_of_range)?;
        self.ensure_shadow(st, slot)?;
        self.fmt_set(
            st,
            slot,
            &[("#dist", BagVal::D(dist)), ("#dir", BagVal::D(dir))],
        )
    }

    fn shadow_type(&mut self, st: &Store, slot: &str, t: i32) -> Result<(), OmError> {
        if let Some(q) = preset(t) {
            self.ensure_shadow(st, slot)?;
            self.bag_write(st, |b| {
                b.remove(&format!("{slot}.#prst"));
                b.remove(&format!("{slot}.#sized"));
            })?;
            return self.fmt_set(
                st,
                slot,
                &[
                    ("#geom", BagVal::I(t)),
                    ("Blur", BagVal::D(points(emu(q.blur) as f64))),
                    ("#dist", BagVal::D(emu(q.dist) as f64)),
                    ("#dir", BagVal::D((f64::from(q.dir) * 60000.0).round())),
                    (
                        "RotateWithShape",
                        BagVal::I(if q.kind == 2 { -1 } else { -2 }),
                    ),
                    ("Size", BagVal::D(f64::from(q.scale_x))),
                    ("Style", BagVal::I(q.kind)),
                    ("Transparency", BagVal::D(f64::from(1.0 - q.alpha))),
                    ("Visible", BagVal::I(-1)),
                ],
            );
        }
        let Some((x, y)) = usize::try_from(t - 1)
            .ok()
            .and_then(|i| PRESET_OFFSETS.get(i))
            .copied()
        else {
            return Err(out_of_range());
        };
        self.ensure_shadow(st, slot)?;
        self.bag_write(st, |b| {
            b.remove(&format!("{slot}.#geom"));
            b.remove(&format!("{slot}.#sized"));
        })?;
        self.fmt_set(
            st,
            slot,
            &[("#dist", BagVal::D(0.0)), ("#dir", BagVal::D(0.0))],
        )?;
        self.fmt_set(
            st,
            slot,
            &[
                ("#prst", BagVal::I(t)),
                ("Blur", BagVal::D(5.0)),
                ("RotateWithShape", BagVal::I(-2)),
                ("Size", BagVal::D(100.0)),
                ("Style", BagVal::I(0)),
                ("Transparency", BagVal::D(0.5)),
                ("Visible", BagVal::I(-1)),
            ],
        )?;
        self.shadow_offset(st, slot, true, x)?;
        self.shadow_offset(st, slot, false, y)?;
        if matches!(t, 17 | 18) && matches!(st, Store::Shape(_)) {
            self.fmt_set(st, "Line", &[("Visible", BagVal::I(0))])?;
        }
        Ok(())
    }

    fn shadow_visible(&mut self, st: &Store, slot: &str, v: i32) -> Result<(), OmError> {
        let on = self.fmt_num(st, slot, "Visible")?.unwrap_or(0.0) != 0.0;
        if v == 0 && !on {
            return Ok(());
        }
        let v = if v == -3 { -i32::from(!on) } else { v };
        self.ensure_shadow(st, slot)?;
        if v == 0 {
            return self.fmt_set(st, slot, &[("Visible", BagVal::I(0))]);
        }
        self.bag_write(st, |b| {
            for k in ["#prst", "#geom", "#sized"] {
                b.remove(&format!("{slot}.{k}"));
            }
        })?;
        self.fmt_set(
            st,
            slot,
            &[
                ("Blur", BagVal::D(5.0)),
                ("#dist", BagVal::D(DEFAULT_DIST)),
                ("#dir", BagVal::D(DEFAULT_DIR)),
                ("RotateWithShape", BagVal::I(0)),
                ("Size", BagVal::D(100.0)),
                ("Style", BagVal::I(2)),
                ("Visible", BagVal::I(-1)),
            ],
        )
    }

    fn shadow_style(&mut self, st: &Store, slot: &str, v: i32) -> Result<(), OmError> {
        if !matches!(v, 1 | 2) {
            return Err(out_of_range());
        }
        let other = self.fmt_num(st, slot, "Style")?.unwrap_or(2.0) != f64::from(v);
        self.ensure_shadow(st, slot)?;
        self.bag_write(st, |b| {
            b.remove(&format!("{slot}.#prst"));
        })?;
        if other {
            self.fmt_set(
                st,
                slot,
                &[
                    ("Blur", BagVal::D(0.0)),
                    ("#dist", BagVal::D(0.0)),
                    ("#dir", BagVal::D(0.0)),
                    ("Transparency", BagVal::D(0.0)),
                ],
            )?;
        }
        self.fmt_set(st, slot, &[("Style", BagVal::I(v))])
    }

    fn shadow_put(
        &mut self,
        st: &Store,
        slot: &str,
        member: &str,
        bv: &BagVal,
    ) -> Option<Result<(), OmError>> {
        let kept = match member {
            "Blur" => blur(single_of(bv)),
            "Size" => shadow_size(single_of(bv)),
            "Transparency" => transparency(single_of(bv)),
            "OffsetX" | "OffsetY" => {
                let x = member == "OffsetX";
                return Some(self.shadow_offset(st, slot, x, single_of(bv)));
            }
            "Type" => return Some(self.shadow_type(st, slot, int_of(bv))),
            "Visible" => return Some(self.shadow_visible(st, slot, int_of(bv))),
            "Style" => return Some(self.shadow_style(st, slot, int_of(bv))),

            "Obscured" | "RotateWithShape" => {
                return Some((|| {
                    let on = self.fmt_num(st, slot, member)? == Some(-1.0);
                    let v = toggled(int_of(bv), on).ok_or_else(out_of_range)?;
                    let set = if member == "Obscured" {
                        matches!(v, -1 | 1)
                    } else {
                        v != 0
                    };
                    self.ensure_shadow(st, slot)?;
                    self.fmt_set(st, slot, &[(member, BagVal::I(-i32::from(set)))])
                })());
            }
            _ => return None,
        };
        Some((|| {
            let v = kept.ok_or_else(out_of_range)?;
            self.ensure_shadow(st, slot)?;
            if member == "Size" {
                if self.fmt_num(st, slot, "Style")? == Some(1.0) {
                    return Ok(());
                }
                self.fmt_set(st, slot, &[("#sized", BagVal::I(1))])?;
            }
            self.fmt_set(st, slot, &[(member, BagVal::D(v))])
        })())
    }

    fn line_put(
        &mut self,
        st: &Store,
        key: &str,
        slot: &str,
        member: &str,
        bv: &BagVal,
    ) -> Option<Result<(), OmError>> {
        let within = |hi: i32| (1..=hi).contains(&int_of(bv));
        let kept: Result<BagVal, OmError> = match member {
            "Weight" => line_weight(single_of(bv))
                .map(BagVal::D)
                .ok_or_else(out_of_range),
            "Transparency" => transparency(single_of(bv))
                .map(BagVal::D)
                .ok_or_else(out_of_range),

            "DashStyle" | "Pattern" | "Style" => {
                let hi = match member {
                    "DashStyle" => 12,
                    "Pattern" => 54,
                    _ => 5,
                };
                if within(hi) {
                    Ok(BagVal::I(int_of(bv)))
                } else {
                    Err(out_of_range())
                }
            }

            "BeginArrowheadStyle"
            | "EndArrowheadStyle"
            | "BeginArrowheadLength"
            | "EndArrowheadLength"
            | "BeginArrowheadWidth"
            | "EndArrowheadWidth"
                if key == "Line" =>
            {
                let hi = if member.ends_with("Style") { 6 } else { 3 };
                match self.open_geometry(st) {
                    Ok(true) if within(hi) => Ok(BagVal::I(int_of(bv))),
                    Ok(_) => Err(out_of_range()),
                    Err(e) => Err(e),
                }
            }

            "InsetPen" if key == "Line" => self.fmt_num(st, slot, member).and_then(|cur| {
                let v = toggled(int_of(bv), cur == Some(-1.0)).ok_or_else(out_of_range)?;
                Ok(BagVal::I(-i32::from(v == -1)))
            }),

            "Visible" => self.format_visible(st, key, slot).map(|on| {
                let v = int_of(bv);
                let set = if v == -3 { !on } else { v != 0 };
                BagVal::I(-i32::from(set))
            }),
            _ => return None,
        };
        Some(kept.and_then(|v| self.fmt_set(st, slot, &[(member, v)])))
    }

    fn fill_put(
        &mut self,
        st: &Store,
        key: &str,
        slot: &str,
        member: &str,
        bv: &BagVal,
    ) -> Option<Result<(), OmError>> {
        match member {
            "Transparency" => Some((|| {
                let v = transparency(single_of(bv)).ok_or_else(out_of_range)?;
                if key == "Fill" && self.open_geometry(st)? {
                    return Err(out_of_range());
                }
                self.fmt_set(
                    st,
                    slot,
                    &[("Transparency", BagVal::D(v)), ("Visible", BagVal::I(-1))],
                )
            })()),

            "Visible" => Some((|| {
                let v = match int_of(bv) {
                    1 => -1,
                    v @ (-3 | -1 | 0) => v,
                    _ => {
                        return Err(OmError::exception(
                            0x8007_0057_u32 as i32,
                            Some("The specified parameter has an invalid value."),
                        ))
                    }
                };
                let on = self.format_visible(st, key, slot)?;
                let set = if v == -3 { !on } else { v != 0 };
                if set && key == "Fill" && self.open_geometry(st)? {
                    return Err(out_of_range());
                }
                self.fmt_set(st, slot, &[("Visible", BagVal::I(-i32::from(set)))])
            })()),
            _ => None,
        }
    }

    pub(super) fn format_put(
        &mut self,
        st: &Store,
        key: &str,
        slot: &str,
        member: &str,
        bv: &BagVal,
    ) -> Option<Result<Variant, OmError>> {
        let done = match key {
            "ShadowFormat" => self.shadow_put(st, slot, member, bv),
            "Line" | "AreaLine" => self.line_put(st, key, slot, member, bv),
            "Fill" | "AreaFill" => self.fill_put(st, key, slot, member, bv),
            _ => None,
        };
        done.map(|r| r.map(|()| Variant::Empty))
    }

    pub(super) fn format_get(
        &self,
        st: &Store,
        key: &str,
        slot: &str,
        m: &Member,
    ) -> Result<Option<Variant>, OmError> {
        let out = |v: BagVal, ret: Ty| Ok(Some(to_variant(&v, ret)));
        match (key, m.name) {
            ("ShadowFormat", "OffsetX" | "OffsetY") => {
                let (Some(dist), Some(dir)) = (
                    self.fmt_num(st, slot, "#dist")?,
                    self.fmt_num(st, slot, "#dir")?,
                ) else {
                    return Ok(None);
                };
                let (x, y) = offsets(dist, dir);
                out(BagVal::D(if m.name == "OffsetX" { x } else { y }), m.ret)
            }

            ("ShadowFormat", "Style") if self.fmt_num(st, slot, "Style")? == Some(0.0) => {
                Err(out_of_range())
            }
            ("ShadowFormat", "Type") if self.has_shadow(st, slot)? => {
                let t = match self.fmt_num(st, slot, "#prst")? {
                    Some(t) => t as i32,
                    None => infer_type(&self.shadow_effect(st, slot)?),
                };
                out(BagVal::I(t), m.ret)
            }

            ("Fill", "Transparency") if self.fmt_num(st, slot, "Visible")? == Some(0.0) => {
                out(BagVal::D(1.0), m.ret)
            }
            _ => Ok(None),
        }
    }

    pub(super) fn shadow_increment(
        &mut self,
        st: &Store,
        slot: &str,
        x_axis: bool,
        by: f32,
    ) -> Result<Variant, OmError> {
        let e = self.shadow_effect(st, slot)?;
        let (x, y) = offsets(e.dist, e.dir);
        let cur = if x_axis { x } else { y } as f32;
        self.shadow_offset(st, slot, x_axis, cur + by)?;
        Ok(Variant::Empty)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn line_weight_edges() {
        assert_eq!(line_weight(0.0), Some(0.0));
        assert_eq!(line_weight(1584.0), Some(1584.0));
        assert_eq!(line_weight(1584.001), None);
        assert_eq!(line_weight(-0.001), None);

        assert_eq!(line_weight(-0.000_01), Some(0.0));
        assert_eq!(line_weight(0.1), Some(f64::from(0.1_f32)));
        assert_eq!(line_weight(200_000.0), None);
    }

    #[test]
    fn coordinate_transparency_and_size_edges() {
        assert_eq!(blur(0.0), Some(0.0));
        assert_eq!(blur(169_056.0), Some(169_056.0));
        assert_eq!(blur(169_057.0), None);
        assert_eq!(blur(-1.0), None);
        assert_eq!(transparency(0.0), Some(0.0));
        assert_eq!(transparency(1.0), Some(1.0));
        assert_eq!(transparency(1.000_1), None);
        assert_eq!(transparency(-0.000_1), None);
        assert_eq!(shadow_size(200.0), Some(200.0));
        assert_eq!(shadow_size(200.01), None);
        assert_eq!(shadow_size(-0.01), None);
        assert_eq!(shadow_size(1.5), Some(1.5));
    }

    #[test]
    fn offsets_go_through_the_polar_form() {
        let (x, y) = offsets(DEFAULT_DIST, DEFAULT_DIR);
        assert_eq!(x as f32, 2.079_951_8_f32);
        assert_eq!(y as f32, 2.079_951_8_f32);
        let (d, a) = put_offset(0.0, 0.0, true, -6.0).expect("in range");
        let (d, a) = put_offset(d, a, false, -6.0).expect("in range");
        assert_eq!((d, a), (107_763.0, 13_500_000.0));
        assert_eq!(put_offset(0.0, 0.0, true, 0.0), Some((0.0, 0.0)));
        assert!(put_offset(0.0, 0.0, true, 169_056.0).is_some());
        assert_eq!(put_offset(0.0, 0.0, true, 169_100.0), None);
    }

    #[test]
    fn toggles() {
        assert_eq!(toggled(-2, true), None);
        assert_eq!(toggled(-3, true), Some(0));
        assert_eq!(toggled(-3, false), Some(-1));
        assert_eq!(toggled(7, false), Some(7));
    }

    #[test]
    fn a_shadow_equal_to_a_preset_reads_its_type() {
        let mut e = Effect {
            kind: 2,
            blur: 4.0,
            dist: 38_100.0,
            dir: 16_200_000.0,
            transparency: f64::from(1.0 - 0.4_f32),
            size: 100.0,
            scale_y: 100.0,
            skew_x: 0.0,
            skew_y: 0.0,
            align: DEFAULT_ALIGN,
        };

        assert_eq!(infer_type(&e), 28);
        e.align = 0;
        assert_eq!(infer_type(&e), -2);

        e.kind = 1;
        (e.blur, e.dist, e.transparency) = (5.0, 50_800.0, 0.5);
        assert_eq!(infer_type(&e), 31);
        assert_eq!(preset(20).map(|q| q.kind), None);
        assert_eq!(preset(43).map(|q| q.align), Some(6));
        assert_eq!(preset(44).map(|q| q.kind), None);
    }
}
