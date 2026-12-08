use crate::workbook::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId, MAX_COLS, MAX_ROWS};
use xlcalc_core::cfv_hosed::{split_hosed, Tok};
use xlcalc_formula::edit_geom::{
    map_refs, resolve, shift_cref, targets_sheet, within_limit, Axis, Shift,
};
use xlcalc_formula::formula::{CRef, Node, Rc, SheetRef};
use xlcalc_model::cfblock::{minimized, Placed};
use xlcalc_model::cfv::{CfKind, Dv};
use xlcalc_model::cfv_edit::*;

impl Workbook {
    pub(crate) fn cfv_groups(
        &self,
        home: SheetId,
        core: &Core,
        pieces: &[Piece],
        how: Rewrite,
    ) -> Vec<Group> {
        self.cfv_groups_in(home, core, pieces, how, None)
    }

    fn cfv_groups_in(
        &self,
        home: SheetId,
        core: &Core,
        pieces: &[Piece],
        how: Rewrite,
        class: Option<&[usize]>,
    ) -> Vec<Group> {
        let (ar, ac) = bbox_tl(&core.applies);
        let anchor = CellAddr::new(home, ar, ac);
        let compiled: [Option<Node>; 2] = std::array::from_fn(|i| {
            let t = core.f[i].as_deref()?.strip_prefix('=')?;
            self.model
                .compile_normalized(t, anchor, self.book().compile_env())
                .ok()
                .map(|(f, _)| f.root.clone())
        });
        let hosed: Vec<usize> = pieces
            .iter()
            .filter(|p| p.unit.is_some())
            .map(|p| p.area)
            .collect();
        let grown: Vec<usize> = pieces.iter().filter(|p| p.fresh).map(|p| p.area).collect();
        let mut built: Vec<Built> = Vec::new();
        for (k, p) in pieces.iter().enumerate() {
            let sheet = p.sheet.unwrap_or(home);
            let (or, oc, nr, nc) = p.read.unwrap_or((p.old.r0, p.old.c0, p.new.r0, p.new.c0));
            let old = CellAddr::new(home, or, oc);
            let new = CellAddr::new(sheet, nr, nc);
            let roots: [Option<Node>; 2] = std::array::from_fn(|i| {
                let root = compiled[i].as_ref()?;
                Some(match how {
                    _ if p.fresh => root.clone(),
                    Rewrite::Copy => root.clone(),
                    Rewrite::Shift(s) => map_refs(root, &mut |sr: &SheetRef, cref: &CRef| {
                        if targets_sheet(sr, old.sheet, s.sheet) && within_limit(cref, old, &s) {
                            Some(shift_cref(cref, old, new, &s).ok())
                        } else if let Some(c) = targets_sheet(sr, old.sheet, s.sheet)
                            .then(|| s.straddle(cref, old, new))
                            .flatten()
                        {
                            Some(Some(c))
                        } else if old != new {
                            Some(shift_cref(cref, old, new, &Shift { count: 0, ..s }).ok())
                        } else {
                            None
                        }
                    }),
                    Rewrite::Cut(src_sheet, src, d) => {
                        map_refs(root, &mut |sr: &SheetRef, cref: &CRef| {
                            if targets_sheet(sr, old.sheet, src_sheet) {
                                Some(cut_cref(cref, old, new, src, d))
                            } else if old != new {
                                Some(cut_cref(cref, old, new, Rect::new(1, 1, 0, 0), d))
                            } else {
                                None
                            }
                        })
                    }
                })
            });
            let lit: [Option<String>; 2] = std::array::from_fn(|i| {
                core.f[i]
                    .clone()
                    .filter(|t| compiled[i].is_none() || !t.starts_with('='))
            });

            let joins = |b: &Built| {
                class.is_some_and(|c| c[b.first] == c[k]) && p.fresh && !pieces[b.first].fresh
            };
            let same = |b: &Built| {
                joins(b)
                    || b.sheet == sheet
                        && class.is_none_or(|c| c[b.first] == c[k])
                        && (0..2).all(|i| match (&b.roots[i], &roots[i]) {
                            (Some(x), Some(y)) => {
                                self.book().print_node(x, new) == self.book().print_node(y, new)
                            }
                            (None, None) => true,
                            _ => false,
                        })
                        && b.lit == lit
            };
            let rect = (p.area, p.new);
            if let Some(b) = built.iter_mut().find(|b| same(b)) {
                b.rects.push(rect);
            } else {
                built.push(Built {
                    first: k,
                    sheet,
                    rects: vec![rect],
                    roots,
                    lit,
                });
            }
        }
        built
            .into_iter()
            .map(|b| {
                let areas: Vec<Rect> = if b.rects.iter().any(|x| hosed.contains(&x.0)) {
                    let (kept, moved): (Vec<&(usize, Rect)>, Vec<_>) =
                        b.rects.iter().partition(|x| {
                            !hosed.contains(&x.0) && core.applies.get(x.0) == Some(&x.1)
                        });
                    minimized(&kept.iter().chain(&moved).map(|x| x.1).collect::<Vec<_>>())
                } else {
                    let mut by: Vec<usize> = b.rects.iter().map(|x| x.0).collect();
                    by.dedup();
                    let mut all = Vec::new();

                    let deleting =
                        matches!(how, Rewrite::Shift(s) if !s.insert && s.limit.is_none());
                    let mut classed: Vec<(u8, Vec<Rect>)> = Vec::new();
                    for a in by {
                        let rects: Vec<Rect> =
                            b.rects.iter().filter(|x| x.0 == a).map(|x| x.1).collect();
                        let class = match (core.applies.get(a), rects.as_slice()) {
                            (Some(o), [r]) if r == o => 0,
                            (Some(o), [r]) if r.rows() == o.rows() && r.cols() == o.cols() => 1,
                            _ => 2,
                        };

                        classed.push((
                            class,
                            if grown.contains(&a) {
                                minimized(&rects)
                            } else {
                                coalesce(rects)
                            },
                        ));
                    }
                    if deleting && classed.iter().any(|c| c.0 > 0) {
                        classed.sort_by_key(|c| c.0);
                        all = minimized(&classed.into_iter().flat_map(|c| c.1).collect::<Vec<_>>());
                    } else {
                        all.extend(classed.into_iter().flat_map(|c| c.1));
                    }
                    all
                };
                let (nr, nc) = bbox_tl(&areas);
                let host = CellAddr::new(b.sheet, nr, nc);
                let f = std::array::from_fn(|i| match &b.roots[i] {
                    Some(root) => Some(format!("={}", self.book().print_node(root, host))),
                    None => b.lit[i].clone(),
                });
                let abs = matches!(how, Rewrite::Cut(..));
                let orig = b.sheet == home
                    && (0..2).all(|i| match (&compiled[i], &b.roots[i]) {
                        (Some(x), Some(y)) => rel_sig(x, abs) == rel_sig(y, abs),
                        (None, None) => true,
                        _ => false,
                    });
                Group {
                    sheet: b.sheet,
                    applies: areas,
                    f,
                    first: b.first,
                    orig,
                }
            })
            .collect()
    }

    fn dv_refs_straddle(&self, home: SheetId, core: &Core, s: &Shift) -> bool {
        if s.limit.is_none() && s.insert {
            return false;
        }
        let (ar, ac) = bbox_tl(&core.applies);
        let anchor = CellAddr::new(home, ar, ac);
        let mut bounds: Option<Rect> = None;
        let mut each: Vec<Rect> = Vec::new();
        for t in core.f.iter().flatten() {
            let Some(t) = t.strip_prefix('=') else {
                continue;
            };
            let Ok((f, _)) = self
                .model
                .compile_normalized(t, anchor, self.book().compile_env())
            else {
                continue;
            };

            for h in core
                .applies
                .iter()
                .flat_map(|a| [(a.r0, a.c0), (a.r1, a.c1)])
            {
                map_refs(&f.root, &mut |sr: &SheetRef, cref: &CRef| {
                    if targets_sheet(sr, home, s.sheet) {
                        let rect = match *cref {
                            CRef::Cell { row, col } => resolve(row, h.0, MAX_ROWS)
                                .zip(resolve(col, h.1, MAX_COLS))
                                .map(|(r, c)| Rect::new(r, c, r, c)),
                            CRef::Area { r0, c0, r1, c1 } => {
                                let r =
                                    |a, b| resolve(a, h.0, MAX_ROWS).zip(resolve(b, h.0, MAX_ROWS));
                                let c =
                                    |a, b| resolve(a, h.1, MAX_COLS).zip(resolve(b, h.1, MAX_COLS));
                                r(r0, r1).zip(c(c0, c1)).map(|((a, b), (x, y))| {
                                    Rect::new(a.min(b), x.min(y), a.max(b), x.max(y))
                                })
                            }
                            _ => None,
                        };
                        if let Some(rect) = rect {
                            bounds = Some(bounds.map_or(rect, |b| b.union_bounds(&rect)));
                            each.push(rect);
                        }
                    }
                    None
                });
            }
        }
        let Some(b) = bounds else {
            return false;
        };
        let (l0, l1) = s.limit.unwrap_or((0, u32::MAX));
        let moved = match s.axis {
            Axis::Rows => Rect::new(s.at, l0, MAX_ROWS - 1, l1.min(MAX_COLS - 1)),
            Axis::Cols => Rect::new(l0, s.at, l1.min(MAX_ROWS - 1), MAX_COLS - 1),
        };

        let gone = (!s.insert).then(|| match s.axis {
            Axis::Rows => Rect::new(s.at, l0, s.at + s.count - 1, l1.min(MAX_COLS - 1)),
            Axis::Cols => Rect::new(l0, s.at, l1.min(MAX_ROWS - 1), s.at + s.count - 1),
        });
        b.intersection(&moved).is_some() && !moved.contains_rect(&b)
            || gone.is_some_and(|g| each.iter().any(|r| r.intersection(&g).is_some()))
    }
}
impl Workbook {
    fn cfv_subpieces(
        &self,
        home: SheetId,
        cores: &[Core],
        pieces: &[Piece],
        how: Rewrite,
    ) -> Vec<Vec<(Piece, Vec<u8>)>> {
        let whole = |p: &Piece| vec![(*p, Vec::new())];
        let Some((rsheet, regions)) = xlcalc_model::workbook::Model::edit_regions(how) else {
            return pieces.iter().map(whole).collect();
        };
        let mut refs: Vec<CRef> = Vec::new();
        for core in cores {
            let (ar, ac) = bbox_tl(&core.applies);
            let anchor = CellAddr::new(home, ar, ac);
            for t in core.f.iter().flatten() {
                let Some(t) = t.strip_prefix('=') else {
                    continue;
                };
                let Ok((f, _)) =
                    self.model
                        .compile_normalized(t, anchor, self.book().compile_env())
                else {
                    continue;
                };
                map_refs(&f.root, &mut |sr: &SheetRef, cref: &CRef| {
                    if targets_sheet(sr, home, rsheet) {
                        refs.push(*cref);
                    }
                    None
                });
            }
        }
        let ends = |c: &CRef| -> Vec<(Option<Rc>, Option<Rc>)> {
            match *c {
                CRef::Cell { row, col } => vec![(Some(row), Some(col))],
                CRef::Area { r0, c0, r1, c1 } => vec![(Some(r0), Some(c0)), (Some(r1), Some(c1))],
                CRef::Rows { r0, r1 } => vec![(Some(r0), None), (Some(r1), None)],
                CRef::Cols { c0, c1 } => vec![(None, Some(c0)), (None, Some(c1))],
            }
        };
        let sig = |r: u32, c: u32| -> Vec<u8> {
            let host = CellAddr::new(home, r, c);
            let mut out = Vec::new();
            for cref in &refs {
                let on = match how {
                    Rewrite::Shift(s) => within_limit(cref, host, &s),
                    _ => true,
                };
                for (er, ec) in ends(cref) {
                    let rr = er.map(|x| resolve(x, r, MAX_ROWS));
                    let cc = ec.map(|x| resolve(x, c, MAX_COLS));
                    let k = regions.iter().position(|g| {
                        on && match (rr, cc) {
                            (Some(Some(a)), Some(Some(b))) => g.contains(a, b),
                            (Some(Some(a)), None) => {
                                g.c0 == 0 && g.c1 >= MAX_COLS - 1 && (g.r0..=g.r1).contains(&a)
                            }
                            (None, Some(Some(b))) => {
                                g.r0 == 0 && g.r1 >= MAX_ROWS - 1 && (g.c0..=g.c1).contains(&b)
                            }
                            _ => false,
                        }
                    });
                    out.push(k.map_or(0, |k| k as u8 + 1));
                }
            }
            out
        };
        let mut out = Vec::new();
        for p in pieces {
            let size = |r: &Rect| (r.r1 - r.r0, r.c1 - r.c0);
            if p.fresh || size(&p.old) != size(&p.new) {
                out.push(whole(p));
                continue;
            }
            let o = p.old;
            let (mut rl, mut cl): (Vec<u32>, Vec<u32>) = (Vec::new(), Vec::new());
            for cref in &refs {
                for (er, ec) in ends(cref) {
                    for g in &regions {
                        for (rc, lines, lo, hi, a, b) in [
                            (er, &mut rl, o.r0, o.r1, g.r0, g.r1),
                            (ec, &mut cl, o.c0, o.c1, g.c0, g.c1),
                        ] {
                            let Some(rc) = rc.filter(|x| !x.abs) else {
                                continue;
                            };
                            for e in [i64::from(a), i64::from(b) + 1] {
                                let x = e - i64::from(rc.v);
                                if x > i64::from(lo) && x <= i64::from(hi) {
                                    lines.push(x as u32);
                                }
                            }
                        }
                    }
                }
            }
            for l in [&mut rl, &mut cl] {
                l.sort_unstable();
                l.dedup();
            }
            let starts = |lo: u32, l: &[u32]| -> Vec<u32> {
                std::iter::once(lo).chain(l.iter().copied()).collect()
            };

            let (rs, cs) = (starts(o.r0, &rl), starts(o.c0, &cl));
            let rl: Vec<u32> = rl
                .iter()
                .copied()
                .filter(|&x| cs.iter().any(|&c| sig(x - 1, c) != sig(x, c)))
                .collect();
            let cl: Vec<u32> = cl
                .iter()
                .copied()
                .filter(|&x| rs.iter().any(|&r| sig(r, x - 1) != sig(r, x)))
                .collect();
            let bounds = |lo: u32, hi: u32, l: &[u32]| -> Vec<(u32, u32)> {
                let st = starts(lo, l);
                st.iter()
                    .enumerate()
                    .map(|(i, &a)| (a, st.get(i + 1).map_or(hi, |&b| b - 1)))
                    .collect()
            };
            let (dr, dc) = (
                i64::from(p.new.r0) - i64::from(o.r0),
                i64::from(p.new.c0) - i64::from(o.c0),
            );
            let sh = |v: u32, d: i64| (i64::from(v) + d) as u32;
            let mut subs = Vec::new();
            for (r0, r1) in bounds(o.r0, o.r1, &rl) {
                for (c0, c1) in bounds(o.c0, o.c1, &cl) {
                    let old = Rect::new(r0, c0, r1, c1);
                    let new = Rect::new(sh(r0, dr), sh(c0, dc), sh(r1, dr), sh(c1, dc));
                    subs.push((Piece { old, new, ..*p }, sig(r0, c0)));
                }
            }
            out.push(subs);
        }
        out
    }

    fn cf_hosed(
        &self,
        home: SheetId,
        cores: &[Core],
        how: Rewrite,
        (area, r): (usize, Rect),
        first: usize,
    ) -> Option<Vec<Piece>> {
        let (gone, moved, dest, (dr, dc)) = match how {
            Rewrite::Shift(s) if s.sheet == home => {
                let (gone, moved, dest) = delete_regions(&s)?;
                let d = match s.axis {
                    Axis::Rows => (-i64::from(s.count), 0),
                    Axis::Cols => (0, -i64::from(s.count)),
                };
                (Some(gone), moved, dest, d)
            }

            Rewrite::Cut(sheet, src, d) if sheet == home => {
                let at = |v: u32, d: i64| u32::try_from(i64::from(v) + d).ok();
                let dest = Rect::new(
                    at(src.r0, d.0)?,
                    at(src.c0, d.1)?,
                    at(src.r1, d.0)?,
                    at(src.c1, d.1)?,
                );
                (None, src, dest, d)
            }
            _ => return None,
        };
        let mut toks: Vec<Tok> = Vec::new();

        let mut lands = false;
        for core in cores {
            let (ar, ac) = bbox_tl(&core.applies);
            let anchor = CellAddr::new(home, ar, ac);
            for t in core.f.iter().flatten() {
                let Some(t) = t.strip_prefix('=') else {
                    continue;
                };
                let Ok((f, _)) =
                    self.model
                        .compile_normalized(t, anchor, self.book().compile_env())
                else {
                    continue;
                };
                map_refs(&f.root, &mut |sr: &SheetRef, cref: &CRef| {
                    if targets_sheet(sr, home, home) {
                        toks.push(hosed_tok(cref));
                        lands |= ref_span(cref, &r)
                            .is_some_and(|x| x.intersects(&moved) && !moved.contains_rect(&x));
                    }
                    None
                });
            }
        }

        let touched = gone.is_some_and(|g| r.intersects(&g)) || r.intersects(&moved);
        let inside = gone.is_some_and(|g| g.contains_rect(&r)) || moved.contains_rect(&r);
        if !(touched && !inside || lands && !inside) {
            return None;
        }
        let shift = |v: u32, d: i64| (i64::from(v) + d) as u32;
        let mut out = Vec::new();
        let mut unit = first;
        for piece in split_hosed(r4(&r), &toks, &r4(&moved), &r4(&dest)) {
            let rects: Vec<(Rect, Rect)> = piece
                .iter()
                .map(|x| Rect::new(x[0] as u32, x[2] as u32, x[1] as u32, x[3] as u32))
                .filter(|x| !gone.is_some_and(|g| g.contains_rect(x)))
                .map(|x| {
                    let to = if moved.contains_rect(&x) {
                        Rect::new(
                            shift(x.r0, dr),
                            shift(x.c0, dc),
                            shift(x.r1, dr),
                            shift(x.c1, dc),
                        )
                    } else {
                        x
                    };
                    (x, to)
                })
                .collect();
            let Some(&(o, n)) = rects.first() else {
                continue;
            };
            let read = Some((o.r0, o.c0, n.r0, n.c0));
            out.extend(rects.into_iter().map(|(old, new)| Piece {
                old,
                new,
                sheet: None,
                area,
                fresh: false,
                read,
                unit: Some(unit),
            }));
            unit += 1;
        }
        Some(out)
    }
}
impl Workbook {
    fn cf_line_insert_hosed(&self, home: SheetId, cores: &[Core], s: &Shift) -> bool {
        if !s.insert || s.limit.is_some() || s.sheet != home {
            return false;
        }
        let mut hit = false;
        for core in cores {
            let (ar, ac) = bbox_tl(&core.applies);
            let anchor = CellAddr::new(home, ar, ac);
            for t in core.f.iter().flatten() {
                let Some(t) = t.strip_prefix('=') else {
                    continue;
                };
                let Ok((f, _)) =
                    self.model
                        .compile_normalized(t, anchor, self.book().compile_env())
                else {
                    continue;
                };
                map_refs(&f.root, &mut |_: &SheetRef, cref: &CRef| {
                    let rcs = match (*cref, s.axis) {
                        (CRef::Cell { row, .. }, Axis::Rows) => vec![row],
                        (CRef::Cell { col, .. }, Axis::Cols) => vec![col],
                        (CRef::Area { r0, r1, .. }, Axis::Rows) => vec![r0, r1],
                        (CRef::Area { c0, c1, .. }, Axis::Cols) => vec![c0, c1],
                        (CRef::Rows { r0, r1 }, Axis::Rows) => vec![r0, r1],
                        (CRef::Cols { c0, c1 }, Axis::Cols) => vec![c0, c1],
                        _ => vec![],
                    };
                    hit |= rcs.iter().any(|rc| !rc.abs && rc.v != 0);
                    None
                });
            }
        }
        hit
    }

    pub(crate) fn cf_same_rule(&self, sheet: SheetId, a: &Placed, b: &Placed) -> bool {
        let (x, y) = (&a.rule, &b.rule);
        if x.kind != y.kind || x.stop != y.stop || x.dxf != y.dxf {
            return false;
        }
        let at = |r: &Placed| {
            let (row, col) = r.anchor();
            CellAddr::new(sheet, row, col)
        };
        let (ha, hb) = (at(a), at(b));
        let read = |t: &str, host: CellAddr| {
            let f = t.strip_prefix('=')?;
            let (f, _) = self
                .model
                .compile_normalized(f, host, self.book().compile_env())
                .ok()?;
            Some(self.book().print_node_r1c1(&f.root, host))
        };
        [(&x.f1, &y.f1), (&x.f2, &y.f2)]
            .into_iter()
            .all(|(x, y)| match (x, y) {
                (Some(x), Some(y)) => match (read(x, ha), read(y, hb)) {
                    (Some(p), Some(q)) => p == q,
                    _ => x == y,
                },
                (None, None) => true,
                _ => false,
            })
    }

    fn cfv_rewrite_sheet(
        &mut self,
        sheet: SheetId,
        mut pieces_of: impl FnMut(&Core, usize, Rect) -> Vec<Piece>,
        how: Rewrite,
    ) {
        let Some(sh) = self.model.doc().cfv.get(&sheet) else {
            return;
        };
        let mut rules = sh.placed();

        for i in 0..rules.len() {
            let b = rules[i].block;
            let first = rules.iter().filter(|r| r.block == b).map(|r| r.seq).min();
            rules[i].seq = first.unwrap_or(0);
        }
        let dvs = sh.dvs.clone();
        let mut next_seq = rules.iter().map(|r| r.seq).max().unwrap_or(0) + 1;
        let mut grown_dvs: Vec<Dv> = Vec::new();
        let mut out_rules: Vec<Placed> = Vec::new();
        let mut extra: Vec<(SheetId, Placed)> = Vec::new();
        let mut placed: Vec<(Placed, i32)> = Vec::new();

        let mut wholes: Vec<(i32, i32, i32)> = Vec::new();
        let core_of = |r: &Placed| Core {
            applies: r.areas.clone(),
            f: [r.rule.f1.clone(), r.rule.f2.clone()],
        };

        let mut blocks: Vec<Vec<usize>> = vec![Vec::new(); sh.blocks.len()];
        for (i, r) in rules.iter().enumerate() {
            if let Some(b) = blocks.get_mut(r.block) {
                b.push(i);
            }
        }
        blocks.retain(|b| !b.is_empty());
        let mut top = rules.iter().map(|r| r.rule.prio).max().unwrap_or(0);

        let mut done: Vec<Outcome> = (0..rules.len()).map(|_| None).collect();
        for b in &blocks {
            let cores: Vec<Core> = b.iter().map(|&i| core_of(&rules[i])).collect();

            let leaves = (cores[0].applies.iter().enumerate())
                .flat_map(|(i, r)| pieces_of(&cores[0], i, *r))
                .any(|p| p.sheet.is_some_and(|s| s != sheet));

            let mut raw: Vec<Piece> = Vec::new();
            let mut units = 0;
            for (i, r) in cores[0].applies.iter().enumerate() {
                let emu = match how {
                    Rewrite::Shift(_) | Rewrite::Cut(..) if !leaves => {
                        self.cf_hosed(sheet, &cores, how, (i, *r), units)
                    }
                    _ => None,
                };
                match emu {
                    Some(ps) => {
                        units = ps
                            .iter()
                            .filter_map(|p| p.unit)
                            .max()
                            .map_or(units, |u| u + 1);
                        raw.extend(ps);
                    }
                    None => raw.extend(pieces_of(&cores[0], i, *r)),
                }
            }

            let hosed =
                matches!(how, Rewrite::Shift(s) if self.cf_line_insert_hosed(sheet, &cores, &s));
            let raw = match how {
                Rewrite::Shift(s) if hosed => split_line_insert(&s, raw),
                _ => raw,
            };
            let subs: Vec<Vec<(Piece, Vec<u8>)>> = if hosed {
                raw.iter().map(|p| vec![(*p, Vec::new())]).collect()
            } else {
                let subs = self.cfv_subpieces(sheet, &cores, &raw, how);
                raw.iter()
                    .zip(subs)
                    .map(|(p, sub)| match p.unit {
                        Some(_) => vec![(*p, Vec::new())],
                        None => sub,
                    })
                    .collect()
            };

            let moved = |p: &Piece| !p.fresh && (p.old != p.new || p.sheet.is_some());
            let mut flat: Vec<Piece> = Vec::new();
            let mut bases: Bases = Vec::new();
            for (i, (p, sub)) in raw.iter().zip(&subs).enumerate() {
                let key = match p.unit {
                    Some(u) => (u, 2),
                    None if hosed => (i, 1),
                    None => (p.area, usize::from(moved(p))),
                };
                let k = match bases.iter().position(|x| x.0 == key) {
                    Some(k) => k,
                    None => {
                        bases.push((key, Vec::new()));
                        bases.len() - 1
                    }
                };
                for (q, sig) in sub {
                    bases[k].1.push((flat.len(), sig.clone()));
                    flat.push(*q);
                }
            }
            let mut slot = vec![0usize; flat.len()];
            let mut slots = bases.len();
            for (k, (_, members)) in bases.iter().enumerate() {
                let calm = |s: &[u8]| s.iter().all(|&x| x == 0);

                let any_calm = members.iter().any(|m| !flat[m.0].fresh && calm(&m.1));
                let mut own: Option<&[u8]> = None;
                let mut extra: Vec<(&[u8], usize)> = Vec::new();
                for (i, sig) in members {
                    let sig = sig.as_slice();
                    slot[*i] = if flat[*i].fresh || (any_calm && calm(sig)) || own == Some(sig) {
                        k
                    } else if !any_calm && own.is_none() {
                        own = Some(sig);
                        k
                    } else if let Some(&(_, s)) = extra.iter().find(|e| e.0 == sig) {
                        s
                    } else {
                        extra.push((sig, slots));
                        slots += 1;
                        slots - 1
                    };
                }
            }

            let whole = b.len() > 1
                || b.iter()
                    .any(|&i| self.model.cf_area_hidden(sheet, &rules[i], how));
            let class: Option<Vec<usize>> = whole.then(|| {
                let mut fold = vec![true; slots];
                for (j, c) in cores.iter().enumerate() {
                    let hidden = self.model.cf_area_hidden(sheet, &rules[b[j]], how);
                    for g in self.cfv_groups_in(sheet, c, &flat, how, Some(&slot)) {
                        if !g.orig || hidden {
                            fold[slot[g.first]] = false;
                        }
                    }
                }
                slot.iter()
                    .map(|&s| if fold[s] { usize::MAX } else { s })
                    .collect()
            });
            let groups: Vec<Vec<Group>> = cores
                .iter()
                .map(|c| {
                    let mut gs = self.cfv_groups_in(sheet, c, &flat, how, class.as_deref());
                    if let Some(cl) = &class {
                        for g in &mut gs {
                            g.orig &= cl[g.first] == usize::MAX;
                        }
                    }
                    gs
                })
                .collect();
            let size = |r: &Rect| (r.r1 - r.r0, r.c1 - r.c0);

            let cell_grown = raw
                .iter()
                .filter(|p| match how {
                    Rewrite::Shift(s) if s.limit.is_some() => {
                        let end = match s.axis {
                            Axis::Rows => p.old.r1,
                            Axis::Cols => p.old.c1,
                        };
                        size(&p.old) != size(&p.new) && s.at <= end
                    }
                    _ => false,
                })
                .count();
            slots += cell_grown;
            let split = units > 0
                || flat.len() != raw.len()
                || raw.len() != cores[0].applies.len()
                || cell_grown > 0
                || raw
                    .iter()
                    .any(|p| p.fresh || size(&p.old) != size(&cores[0].applies[p.area]));

            let lands = |x: u8| match how {
                Rewrite::Cut(..) => x != 0,
                Rewrite::Shift(s) => !s.insert && x == 1 && s.limit.is_some(),
                Rewrite::Copy => false,
            };
            let landed = subs
                .iter()
                .flatten()
                .any(|(_, sig)| sig.iter().any(|&x| lands(x)));
            let affected = split || landed;
            let n = b.len() as i32;
            for ((j, &i), g) in b.iter().enumerate().zip(groups) {
                let prio = affected.then(|| {
                    g.iter()
                        .map(|g| top + 1 + slot[g.first] as i32 * n + j as i32)
                        .collect()
                });
                done[i] = Some((g, prio));
            }

            let still = if units > 0 {
                bases.iter().filter(|x| x.0 .1 == 0).count()
            } else {
                0
            };
            let slots = slots - still;
            if affected {
                if whole {
                    wholes.push((top + 1, top + slots as i32 * n, n));
                }
                top += slots as i32 * n;
            }
        }

        let mut block_of = vec![0usize; rules.len()];
        for (bi, b) in blocks.iter().enumerate() {
            for &i in b {
                block_of[i] = bi;
            }
        }
        let mut out_block: Vec<(usize, bool)> = Vec::new();
        for (ri, rule) in rules.into_iter().enumerate() {
            let Some((groups, prio)) = done[ri].take() else {
                continue;
            };
            for (k, g) in groups.into_iter().enumerate() {
                let mut r = rule.clone();

                let line = matches!(how, Rewrite::Shift(s) if s.limit.is_none());
                if !line && grew(&rule.areas, &g.applies) {
                    r.seq = next_seq;
                    next_seq += 1;
                }
                r.areas = g.applies;
                r.rule.f1 = g.f[0].clone();
                r.rule.f2 = g.f[1].clone();
                match &prio {
                    Some(_) if g.orig => {
                        out_rules.push(r);
                        out_block.push((block_of[ri], true));
                    }
                    Some(p) if g.sheet == sheet => placed.push((r, p[k])),
                    None if k == 0 && g.sheet == sheet => {
                        out_rules.push(r);
                        out_block.push((block_of[ri], false));
                    }
                    _ => extra.push((g.sheet, r)),
                }
            }
        }

        let mut keep = vec![true; out_rules.len()];
        for bi in 0..blocks.len() {
            let of = |b: usize, keep: &[bool]| -> Vec<usize> {
                let mut v: Vec<usize> = (0..out_block.len())
                    .filter(|&k| keep[k] && out_block[k].0 == b)
                    .collect();
                v.sort_by_key(|&k| out_rules[k].rule.prio);
                v
            };
            let mine = of(bi, &keep);
            if mine.is_empty() || !mine.iter().all(|&k| out_block[k].1) {
                continue;
            }
            let into = (0..bi).map(|ai| of(ai, &keep)).find(|theirs| {
                theirs.len() == mine.len()
                    && theirs
                        .iter()
                        .zip(&mine)
                        .all(|(&t, &m)| self.cf_same_rule(sheet, &out_rules[t], &out_rules[m]))
            });
            if let Some(theirs) = into {
                for (&t, &m) in theirs.iter().zip(&mine) {
                    let more = std::mem::take(&mut out_rules[m].areas);
                    self.cf_join(sheet, &mut out_rules[t], more);
                    keep[m] = false;
                }
            }
        }
        let mut k = 0;
        out_rules.retain(|_| {
            k += 1;
            keep[k - 1]
        });
        let mut k = 0;
        out_block.retain(|_| {
            k += 1;
            keep[k - 1]
        });

        placed.sort_by_key(|x| x.1);
        let unit_of = |p: i32| {
            wholes
                .iter()
                .find(|w| w.0 <= p && p <= w.1)
                .map(|w| w.0 + (p - w.0) / w.2 * w.2)
        };
        let mut units: Vec<(i32, Vec<usize>)> = Vec::new();
        let mut merged: Vec<(Placed, i32)> = Vec::new();
        let mut copies: Vec<(i32, Vec<(Placed, i32)>)> = Vec::new();
        for (r, p) in placed {
            match unit_of(p) {
                Some(u) => match copies.iter_mut().find(|c| c.0 == u) {
                    Some(c) => match c.1.iter_mut().find(|m| self.cf_same_rule(sheet, &m.0, &r)) {
                        Some(m) => self.cf_join(sheet, &mut m.0, r.areas),
                        None => c.1.push((r, p)),
                    },
                    None => copies.push((u, vec![(r, p)])),
                },
                None => match merged.iter_mut().enumerate().find(|(k, m)| {
                    !units.iter().any(|u| u.1.contains(k)) && self.cf_same_rule(sheet, &m.0, &r)
                }) {
                    Some((_, m)) => self.cf_join(sheet, &mut m.0, r.areas),
                    None => merged.push((r, p)),
                },
            }
        }
        for (u, copy) in copies {
            let into = units.iter().find(|x| {
                x.1.len() == copy.len()
                    && x.1
                        .iter()
                        .zip(&copy)
                        .all(|(&k, c)| self.cf_same_rule(sheet, &merged[k].0, &c.0))
            });
            match into {
                Some(x) => {
                    for (&k, (r, _)) in x.1.clone().iter().zip(copy) {
                        self.cf_join(sheet, &mut merged[k].0, r.areas);
                    }
                }
                None => {
                    let ks = (merged.len()..merged.len() + copy.len()).collect();
                    merged.extend(copy);
                    units.push((u, ks));
                }
            }
        }

        let hidden = |r: &Placed| {
            matches!(
                r.rule.kind,
                CfKind::AboveAverage { .. } | CfKind::Top10 { .. }
            )
        };
        let mut gone = vec![false; merged.len()];
        let singles = (0..merged.len())
            .filter(|k| !units.iter().any(|u| u.1.contains(k)))
            .map(|k| vec![k]);
        let copies: Vec<Vec<usize>> = units.iter().map(|u| u.1.clone()).chain(singles).collect();
        for copy in copies {
            if copy.iter().any(|&k| hidden(&merged[k].0)) {
                continue;
            }
            let into = (0..blocks.len()).find_map(|b| {
                let mut theirs: Vec<usize> = (0..out_block.len())
                    .filter(|&k| out_block[k].0 == b)
                    .collect();
                theirs.sort_by_key(|&k| out_rules[k].rule.prio);
                let same = theirs.len() == copy.len()
                    && (theirs.iter().zip(&copy))
                        .all(|(&t, &c)| self.cf_same_rule(sheet, &out_rules[t], &merged[c].0));
                same.then_some(theirs)
            });
            if let Some(theirs) = into {
                for (&t, &c) in theirs.iter().zip(&copy) {
                    let more = std::mem::take(&mut merged[c].0.areas);
                    self.cf_join(sheet, &mut out_rules[t], more);
                    gone[c] = true;
                }
            }
        }
        let mut placed: Vec<(Placed, i32)> = (merged.into_iter().zip(gone))
            .filter_map(|(m, gone)| (!gone).then_some(m))
            .collect();
        placed.sort_by_key(|x| x.1);
        let mut out_dvs: Vec<Dv> = Vec::new();
        let mut extra_dv: Vec<(SheetId, Dv)> = Vec::new();
        for dv in dvs {
            let core = Core {
                applies: dv.applies.clone(),
                f: [dv.f1.clone(), dv.f2.clone()],
            };
            let pieces: Vec<Piece> = core
                .applies
                .iter()
                .enumerate()
                .flat_map(|(i, r)| pieces_of(&core, i, *r))
                .collect();
            let groups = self.cfv_groups(sheet, &core, &pieces, how);
            let all: Vec<Rect> = groups.iter().flat_map(|g| g.applies.clone()).collect();

            let moved_only = pieces.len() == dv.applies.len()
                && pieces.iter().all(|p| {
                    !p.fresh
                        && p.sheet.is_none()
                        && p.old == dv.applies[p.area]
                        && p.new.rows() == p.old.rows()
                        && p.new.cols() == p.old.cols()
                });
            let rereg = match how {
                Rewrite::Shift(s) if s.insert && s.limit.is_none() => {
                    grew(&dv.applies, &all)
                        && self.cf_line_insert_hosed(sheet, std::slice::from_ref(&core), &s)
                }
                Rewrite::Shift(s) => !moved_only || self.dv_refs_straddle(sheet, &core, &s),
                _ => false,
            };
            for (k, g) in groups.into_iter().enumerate() {
                let rereg =
                    rereg || !matches!(how, Rewrite::Shift(_)) && grew(&dv.applies, &g.applies);
                let mut d = dv.clone();
                d.applies = g.applies;
                d.f1 = g.f[0].clone();
                d.f2 = g.f[1].clone();
                if g.sheet == sheet && (k == 0 || rereg && matches!(how, Rewrite::Shift(_))) {
                    if rereg {
                        grown_dvs.push(d);
                    } else {
                        out_dvs.push(d);
                    }
                } else {
                    extra_dv.push((g.sheet, d));
                }
            }
        }
        let sh = self.model.doc_mut().cfv_sheet_mut(sheet);

        for (mut r, p) in placed {
            (r.rule.id, r.rule.prio, r.seq) = (sh.fresh_id(), p, next_seq);
            next_seq += 1;
            out_rules.push(r);
        }
        out_rules.sort_by_key(|r| r.rule.prio);
        sh.set_placed(out_rules);
        out_dvs.extend(grown_dvs);
        sh.dvs = out_dvs;
        let (away, here): (Vec<_>, Vec<_>) = extra.into_iter().partition(|x| x.0 != sheet);
        for (_, r) in here {
            self.model
                .doc_mut()
                .cfv_sheet_mut(sheet)
                .add_rule_skipping(r.rule, 2, r.areas);
        }
        if let Some(&(to, _)) = away.first() {
            self.model
                .cfv_put_top(to, away.into_iter().map(|x| x.1).collect());
        }
        for (to, d) in extra_dv {
            self.model.doc_mut().cfv_sheet_mut(to).dvs.push(d);
        }
    }

    fn cf_join(&self, sheet: SheetId, into: &mut Placed, more: Vec<Rect>) {
        let at = |p: &Placed| {
            let (row, col) = p.anchor();
            CellAddr::new(sheet, row, col)
        };
        let from = at(into);
        join_areas(&mut into.areas, more);
        let to = at(into);
        if from != to {
            for f in [&mut into.rule.f1, &mut into.rule.f2] {
                if let Some(t) = f.as_deref().filter(|t| t.starts_with('=')) {
                    if let Some(x) = self.book().cfv_retarget(t, from, to) {
                        *f = Some(x);
                    }
                }
            }
        }
    }
}
impl Workbook {
    pub(crate) fn cfv_shift_all(&mut self, s: &Shift) {
        let sheets: Vec<SheetId> = self.model.doc().cfv.keys().copied().collect();
        for sheet in sheets {
            let s = *s;
            self.cfv_rewrite_sheet(
                sheet,
                |_, area, r| {
                    if sheet == s.sheet {
                        shift_pieces(&s, r, area)
                    } else {
                        vec![Piece {
                            old: r,
                            new: r,
                            sheet: None,
                            area,
                            fresh: false,
                            read: None,
                            unit: None,
                        }]
                    }
                },
                Rewrite::Shift(s),
            );
        }
        let sh = s.sheet;
        if let Some(c) = self.model.doc_mut().cfv.get_mut(&sh) {
            c.dvs.retain(|d| !d.applies.is_empty());
        }
    }

    pub fn cfv_clear(&mut self, sheet: SheetId, hole: Rect, with_dv: bool) {
        if !self.model.doc().cfv.contains_key(&sheet) {
            return;
        }
        self.cfv_clear_range(sheet, &[hole]);
        if with_dv {
            let sh = self.model.doc_mut().cfv_sheet_mut(sheet);
            let (blocks, rules) = (
                std::mem::take(&mut sh.blocks),
                std::mem::take(&mut sh.rules),
            );
            let tree = std::mem::take(&mut sh.tree);
            self.cfv_rewrite_sheet(
                sheet,
                |_, area, r| {
                    r.subtract(&hole)
                        .into_iter()
                        .map(|p| Piece {
                            old: p,
                            new: p,
                            sheet: None,
                            area,
                            fresh: false,
                            read: None,
                            unit: None,
                        })
                        .collect()
                },
                Rewrite::Copy,
            );
            let sh = self.model.doc_mut().cfv_sheet_mut(sheet);
            (sh.blocks, sh.rules, sh.tree) = (blocks, rules, tree);
        }
    }

    pub(crate) fn cfv_cut(&mut self, src_sheet: SheetId, src: Rect, dst: CellAddr) {
        let d = (
            i64::from(dst.row) - i64::from(src.r0),
            i64::from(dst.col) - i64::from(src.c0),
        );
        let dst_rect = Rect::new(
            dst.row,
            dst.col,
            dst.row.saturating_add(src.rows() - 1),
            dst.col.saturating_add(src.cols() - 1),
        );

        if dst.sheet != src_sheet {
            if self.model.doc().cfv.contains_key(&dst.sheet) {
                self.cfv_clear_range(dst.sheet, &[dst_rect]);
                for v in &mut self.model.doc_mut().cfv_sheet_mut(dst.sheet).dvs {
                    v.applies = subtract_all_of(&v.applies, &[dst_rect]);
                }
            }
        } else if let Some(sh) = self.model.doc_mut().cfv.get_mut(&src_sheet) {
            let landed: Vec<Rect> = (sh.dvs.iter().flat_map(|v| &v.applies))
                .filter_map(|a| a.intersection(&src))
                .flat_map(|x| {
                    let to = move_pieces(src, d.0, d.1, dst.sheet, x, 0);
                    to.into_iter().map(|p| p.new)
                })
                .flat_map(|x| x.subtract(&src))
                .collect();
            for v in &mut sh.dvs {
                v.applies = subtract_all_of(&v.applies, &landed);
            }
        }
        let mut others: Vec<SheetId> = self.model.doc().cfv.keys().copied().collect();

        others.sort_by_key(|&s| (s == src_sheet, s.0));

        for sheet in others {
            if sheet == src_sheet {
                self.cfv_rewrite_sheet(
                    sheet,
                    |_, area, r| move_pieces(src, d.0, d.1, dst.sheet, r, area),
                    Rewrite::Cut(src_sheet, src, d),
                );
            } else {
                self.cfv_rewrite_sheet(
                    sheet,
                    |_, area, r| {
                        vec![Piece {
                            old: r,
                            new: r,
                            sheet: None,
                            area,
                            fresh: false,
                            read: None,
                            unit: None,
                        }]
                    },
                    Rewrite::Cut(src_sheet, src, d),
                );
            }
        }
        for sh in self.model.doc_mut().cfv.values_mut() {
            sh.dvs.retain(|d| !d.applies.is_empty());
        }
    }

    pub(crate) fn cfv_copy(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst_rect: Rect,
        fill: bool,
        with_dv: bool,
    ) {
        let Some(sh) = self.model.doc().cfv.get(&src_sheet) else {
            return;
        };
        let rules = sh.placed();
        let dvs = if with_dv { sh.dvs.clone() } else { Vec::new() };

        let mut tiles: Vec<(Rect, Rect)> = Vec::new();
        let mut r = dst_rect.r0;
        while r <= dst_rect.r1 {
            let mut c = dst_rect.c0;
            while c <= dst_rect.c1 {
                let h = src.rows().min(dst_rect.r1 - r + 1);
                let w = src.cols().min(dst_rect.c1 - c + 1);
                tiles.push((
                    Rect::new(src.r0, src.c0, src.r0 + h - 1, src.c0 + w - 1),
                    Rect::new(r, c, r + h - 1, c + w - 1),
                ));
                c += src.cols();
            }
            r += src.rows();
        }
        let make = |wb: &Workbook, applies: &[Rect], f: [Option<String>; 2]| -> Vec<Group> {
            let core = Core {
                applies: applies.to_vec(),
                f,
            };
            let mut pieces = Vec::new();
            for (t_src, t_dst) in &tiles {
                for (i, a) in applies.iter().enumerate() {
                    if let Some(x) = a.intersection(t_src) {
                        let dr = i64::from(t_dst.r0) - i64::from(t_src.r0);
                        let dc = i64::from(t_dst.c0) - i64::from(t_src.c0);
                        let sh = |v: u32, d: i64| (i64::from(v) + d) as u32;
                        pieces.push(Piece {
                            old: x,
                            new: Rect::new(sh(x.r0, dr), sh(x.c0, dc), sh(x.r1, dr), sh(x.c1, dc)),
                            sheet: Some(dst_sheet),
                            area: i,
                            fresh: false,
                            read: None,
                            unit: None,
                        });
                    }
                }
            }
            wb.cfv_groups(src_sheet, &core, &pieces, Rewrite::Copy)
        };
        let mut new_rules: Vec<Placed> = Vec::new();
        let mut fills: Vec<(usize, Vec<Rect>)> = Vec::new();
        for (i, rule) in rules.iter().enumerate() {
            let areas = paste_areas(&rule.areas, src, dst_rect);
            if areas.is_empty() {
                continue;
            }
            if fill && src_sheet == dst_sheet {
                fills.push((i, areas));
                continue;
            }
            let mut n = rule.clone();

            let (r, c) = bbox_tl(&areas);
            let (or, oc) = rule.anchor();
            let at = Piece {
                old: Rect::new(or, oc, or, oc),
                new: Rect::new(r, c, r, c),
                sheet: Some(dst_sheet),
                area: 0,
                fresh: false,
                read: None,
                unit: None,
            };
            let core = Core {
                applies: rule.areas.clone(),
                f: [rule.rule.f1.clone(), rule.rule.f2.clone()],
            };
            if let Some(g) = self
                .cfv_groups(src_sheet, &core, &[at], Rewrite::Copy)
                .pop()
            {
                [n.rule.f1, n.rule.f2] = g.f;
            }
            n.areas = areas;
            new_rules.push(n);
        }
        let mut new_dvs: Vec<Dv> = Vec::new();
        let mut dv_fills: Vec<(usize, Vec<Rect>)> = Vec::new();
        for (i, dv) in dvs.iter().enumerate() {
            let groups = make(self, &dv.applies, [dv.f1.clone(), dv.f2.clone()]);
            for g in groups {
                if fill && src_sheet == dst_sheet {
                    dv_fills.push((i, g.applies));
                } else {
                    let mut n = dv.clone();
                    n.applies = g.applies;
                    n.f1 = g.f[0].clone();
                    n.f2 = g.f[1].clone();
                    new_dvs.push(n);
                }
            }
        }
        if fill && src_sheet == dst_sheet {
            self.cfv_clear_range(dst_sheet, &[dst_rect]);
            let mut grown: Vec<usize> = Vec::new();
            for (i, rects) in fills {
                if !grown.contains(&rules[i].block) {
                    grown.push(rules[i].block);
                    self.cfv_grow_block(dst_sheet, rules[i].rule.id, &rects);
                }
            }
            let sh = self.model.doc_mut().cfv_sheet_mut(dst_sheet);
            for (i, rects) in dv_fills {
                let key = dvs[i].applies.clone();
                for d in &mut sh.dvs {
                    if d.applies != key {
                        d.applies = d
                            .applies
                            .iter()
                            .flat_map(|a| subtract_all(a, &rects))
                            .collect();
                    }
                }
                if let Some(d) = sh.dvs.iter_mut().find(|d| d.applies == key) {
                    d.applies.extend(rects);
                    d.applies = coalesce(std::mem::take(&mut d.applies));
                }
            }
            sh.dvs.retain(|d| !d.applies.is_empty());
            return;
        }
        self.cfv_clear_range(dst_sheet, &[dst_rect]);
        let sh = self.model.doc_mut().cfv_sheet_mut(dst_sheet);
        for d in &mut sh.dvs {
            d.applies = d
                .applies
                .iter()
                .flat_map(|a| a.subtract(&dst_rect))
                .collect();
        }
        sh.dvs.retain(|d| !d.applies.is_empty());
        self.model.cfv_put_top(dst_sheet, new_rules);

        for n in new_dvs {
            let into = self
                .model
                .doc()
                .cfv
                .get(&dst_sheet)
                .and_then(|sh| sh.dvs.iter().position(|d| self.dv_same(dst_sheet, d, &n)));
            match into {
                Some(k) => {
                    let mut d = self.model.doc_mut().cfv_sheet_mut(dst_sheet).dvs[k].clone();
                    let (r0, c0) = d.anchor();
                    join_areas(&mut d.applies, n.applies);
                    let (r1, c1) = d.anchor();
                    if (r0, c0) != (r1, c1) {
                        let (from, to) = (
                            CellAddr::new(dst_sheet, r0, c0),
                            CellAddr::new(dst_sheet, r1, c1),
                        );
                        for f in [&mut d.f1, &mut d.f2] {
                            if let Some(t) = f.as_deref().filter(|t| t.starts_with('=')) {
                                if let Some(x) = self.book().cfv_retarget(t, from, to) {
                                    *f = Some(x);
                                }
                            }
                        }
                    }
                    self.model.doc_mut().cfv_sheet_mut(dst_sheet).dvs[k] = d;
                }
                None => self.model.doc_mut().cfv_sheet_mut(dst_sheet).dvs.push(n),
            }
        }
    }

    fn dv_same(&self, sheet: SheetId, a: &Dv, b: &Dv) -> bool {
        let (ar, ac) = a.anchor();
        let (br, bc) = b.anchor();
        let (ha, hb) = (CellAddr::new(sheet, ar, ac), CellAddr::new(sheet, br, bc));
        let mut x = b.clone();
        x.applies.clone_from(&a.applies);
        for f in [&mut x.f1, &mut x.f2] {
            if let Some(t) = f.as_deref().filter(|t| t.starts_with('=')) {
                if let Some(n) = self.book().cfv_retarget(t, hb, ha) {
                    *f = Some(n);
                }
            }
        }
        let mut y = a.clone();
        for f in [&mut y.f1, &mut y.f2] {
            if let Some(t) = f.as_deref().filter(|t| t.starts_with('=')) {
                if let Some(n) = self.book().cfv_retarget(t, ha, ha) {
                    *f = Some(n);
                }
            }
        }
        x == y
    }
}
impl Workbook {}
impl Workbook {
    pub(crate) fn cfv_apply_roots(&mut self, roots: CfvRoots, map: &mut dyn FnMut(&Node) -> Node) {
        for s in roots.0 {
            let text = format!("={}", self.book().print_node(&map(&s.root), s.anchor));
            let Some(sh) = self.model.doc_mut().cfv.get_mut(&s.sheet) else {
                continue;
            };
            let target = if s.dv {
                sh.dvs.get_mut(s.index).map(|d| [&mut d.f1, &mut d.f2])
            } else {
                sh.rules.get_mut(s.index).map(|r| [&mut r.f1, &mut r.f2])
            };
            if let Some(t) = target {
                *t[s.slot] = Some(text);
            }
        }
    }
}
impl Workbook {
    pub fn paste_validation(
        &mut self,
        src_sheet: SheetId,
        src: Rect,
        dst_sheet: SheetId,
        dst: Rect,
    ) {
        let formats = self
            .model
            .doc()
            .cfv
            .get(&dst_sheet)
            .map(|s| (s.rules.clone(), s.blocks.clone(), s.tree.clone()));
        let to = Rect::new(
            dst.r0,
            dst.c0,
            dst.r1.max(dst.r0 + src.rows() - 1),
            dst.c1.max(dst.c0 + src.cols() - 1),
        );
        if let Some(sh) = self.model.doc_mut().cfv.get_mut(&dst_sheet) {
            for d in &mut sh.dvs {
                d.applies = d
                    .applies
                    .iter()
                    .flat_map(|x| subtract_all(x, &[to]))
                    .collect();
            }
            sh.dvs.retain(|d| !d.applies.is_empty());
        }
        self.cfv_copy(src_sheet, src, dst_sheet, to, false, true);
        if let (Some((rules, blocks, tree)), Some(sh)) =
            (formats, self.model.doc_mut().cfv.get_mut(&dst_sheet))
        {
            (sh.rules, sh.blocks, sh.tree) = (rules, blocks, tree);
        }
    }
}
