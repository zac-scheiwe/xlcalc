use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::cfv_hosed::{minimize, R4};
use xlcalc_model::cfv::{CfRule, Dv, Dxf};
use xlcalc_model::cfv_edit::*;
impl crate::host::BookRef<'_> {
    pub fn cfv_special_cells(&self, sheet: SheetId, rects: &[Rect], ty: i32) -> Vec<Rect> {
        let Some(sh) = self.model.doc().cfv.get(&sheet) else {
            return Vec::new();
        };
        let Some(first) = rects.first() else {
            return Vec::new();
        };
        let single = rects.len() == 1 && first.rows() == 1 && first.cols() == 1;
        let within = |r: &Rect| -> Vec<Rect> {
            if single {
                vec![*r]
            } else {
                rects.iter().filter_map(|x| r.intersection(x)).collect()
            }
        };
        let (ref_r, ref_c) = (first.r0, first.c0);
        let mut found: Vec<Rect> = Vec::new();
        let mut take = |applies: &[Rect], limit: bool| {
            let mut mine: Vec<Rect> = Vec::new();
            for a in applies {
                let pieces = if limit { within(a) } else { vec![*a] };
                for p in pieces {
                    for x in subtract_all(&p, &found) {
                        mine.push(x);
                    }
                }
            }
            found.extend(coalesce(mine));
        };
        match ty {
            -4172 | -4174 => {
                let lists: Vec<&[Rect]> = if ty == -4172 {
                    sh.blocks.iter().map(|b| b.areas.as_slice()).collect()
                } else {
                    sh.dvs.iter().map(|d| d.applies.as_slice()).collect()
                };
                let mut all: Vec<R4> = Vec::new();
                for a in lists.into_iter().flatten() {
                    for p in within(a) {
                        all.push([p.r0.into(), p.r1.into(), p.c0.into(), p.c1.into()]);
                    }
                }
                minimize(&mut all);
                found.extend(
                    all.iter()
                        .map(|x| Rect::new(x[0] as u32, x[2] as u32, x[1] as u32, x[3] as u32)),
                );
            }
            -4173 => {
                let hits: Vec<&CfRule> = sh
                    .rules
                    .iter()
                    .filter(|r| sh.covers(r.id, ref_r, ref_c))
                    .collect();
                if let [one] = hits[..] {
                    if one.dxf == Dxf::default() {
                        take(sh.areas(one.id), false);
                    }
                }
            }
            _ => {
                let at = CellAddr::new(sheet, ref_r, ref_c);
                if let Some(me) = sh
                    .dvs
                    .iter()
                    .find(|d| d.applies.iter().any(|a| a.contains(ref_r, ref_c)))
                {
                    let norm = |d: &Dv| -> Dv {
                        let (ar, ac) = d.anchor();
                        let from = CellAddr::new(sheet, ar, ac);
                        let mut n = d.clone();
                        n.applies = Vec::new();
                        for f in [&mut n.f1, &mut n.f2] {
                            if let Some(t) = f.as_deref().filter(|t| t.starts_with('=')) {
                                *f = self.cfv_retarget(t, from, at);
                            }
                        }
                        n
                    };
                    let mine = norm(me);
                    for d in &sh.dvs {
                        if norm(d) == mine {
                            take(&d.applies, true);
                        }
                    }
                }
            }
        }
        found
    }
}
