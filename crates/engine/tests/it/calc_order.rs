use std::sync::{Arc, Mutex};

use xlcalc::Workbook;
use xlcalc_calc::host::{Arg, CallContext, FunctionHost, ParamKind, RuntimeError, Signature};
use xlcalc_core::address::{CellAddr, Rect};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;
use xlcalc_model::workbook::RecalcReport;

#[derive(Default)]
struct Logger {
    log: Mutex<Vec<String>>,
}

impl xlcalc_model::workbook::HostNames for Logger {}
impl FunctionHost for Logger {
    fn signature(&self, name: &str) -> Option<Signature> {
        match name {
            "LOGIT" => Some(Signature {
                params: vec![ParamKind::Value],
                rest: ParamKind::Value,
                volatile: false,
            }),
            "REFIT" => Some(Signature {
                params: vec![ParamKind::Reference],
                rest: ParamKind::Value,
                volatile: false,
            }),
            "VOLIT" => Some(Signature {
                params: vec![],
                rest: ParamKind::Value,
                volatile: true,
            }),
            _ => None,
        }
    }

    fn call(
        &self,
        name: &str,
        args: &[Arg],
        cx: &mut CallContext<'_>,
    ) -> Result<Value, RuntimeError> {
        let c = cx.view().caller();
        self.log
            .lock()
            .unwrap()
            .push(format!("{name}@{}:{}:{}", c.sheet.0, c.row, c.col));
        Ok(match args.first() {
            Some(Arg::Ref(areas)) => {
                let mut sum = 0.0;
                for a in areas {
                    for r in a.rect.r0..=a.rect.r1 {
                        for c in a.rect.c0..=a.rect.c1 {
                            if let Value::Number(n) = cx.view().value(CellAddr::new(a.sheet, r, c))
                            {
                                sum += n;
                            }
                        }
                    }
                }
                Value::Number(sum)
            }
            Some(Arg::Value(Value::Number(n))) => Value::Number(*n),
            _ => Value::Number(1.0),
        })
    }
}

struct Rng(u64);
impl Rng {
    fn next(&mut self, m: u32) -> u32 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        ((self.0 >> 33) % m as u64) as u32
    }
}

struct Hasher(u64);
impl Hasher {
    fn feed(&mut self, s: &str) {
        for b in s.bytes().chain(std::iter::once(0xff)) {
            self.0 = (self.0 ^ b as u64).wrapping_mul(0x100000001b3);
        }
    }
}

const ROWS: u32 = 24;
const COLS: u32 = 4;

fn col_name(c: u32) -> char {
    (b'A' + c as u8) as char
}

fn a1(r: u32, c: u32) -> String {
    format!("{}{}", col_name(c), r + 1)
}

fn formula(g: &mut Rng) -> String {
    let r = |g: &mut Rng| a1(g.next(ROWS), g.next(COLS));
    match g.next(17) {
        0 | 1 => format!("={}+1", r(g)),
        2 => format!("=LOGIT({})+{}", g.next(9), r(g)),
        3 => format!("=LOGIT({})", g.next(9)),
        4 => format!("=VOLIT()+{}", r(g)),
        5 => {
            let (r0, c0) = (g.next(ROWS - 4), g.next(COLS - 1));
            format!(
                "=SUM({}:{})",
                a1(r0, c0),
                a1(r0 + g.next(4), c0 + g.next(2))
            )
        }
        6 => format!("=Sheet2!{}*2", r(g)),
        7 => format!("=IF({}>5,{},{})", r(g), r(g), r(g)),
        8 => format!("=INDIRECT(\"{}\")+1", a1(g.next(ROWS), g.next(COLS))),
        9 => format!("=SEQUENCE({})", 2 + g.next(3)),
        10 => format!("={}+{}", r(g), r(g)),
        11 => format!("=Sheet1!{}+LOGIT({})", r(g), g.next(5)),
        12 => format!(
            "=SUM({}:{})+LOGIT(1)",
            a1(0, g.next(COLS)),
            a1(5, g.next(COLS))
        ),
        13 => format!("=COUNT({})", r(g)),
        14 | 15 => {
            let (r0, c0) = (g.next(ROWS - 4), g.next(COLS - 1));
            format!(
                "=REFIT({}:{})+1",
                a1(r0, c0),
                a1(r0 + g.next(4), c0 + g.next(2))
            )
        }
        _ => format!("=REFIT({})", r(g)),
    }
}

struct Run {
    wb: Workbook,
    host: Arc<Logger>,
    h: Hasher,
    s: [xlcalc_core::address::SheetId; 2],
}

impl Run {
    fn addr(&self, g: &mut Rng) -> CellAddr {
        CellAddr::new(self.s[g.next(2) as usize], g.next(ROWS), g.next(COLS))
    }

    fn observe(&mut self, what: &str, rep: Option<&RecalcReport>) {
        self.h.feed(what);
        if let Some(r) = rep {
            self.h.feed(&format!(
                "n={} changed={:?} circ={:?} sheets={:?}",
                r.evaluations, r.changed, r.circular, r.sheets
            ));
        }
        let log: Vec<String> = std::mem::take(&mut *self.host.log.lock().unwrap());
        self.h.feed(&log.join(","));
        self.h.feed(&self.wb.debug_chain());
        for &s in &self.s {
            for r in 0..ROWS + 6 {
                for c in 0..COLS + 2 {
                    let v = self.wb.book().value(CellAddr::new(s, r, c));
                    self.h.feed(&format!("{v:?}"));
                }
            }
        }
    }
}

fn scenario(seed: u64) -> u64 {
    let mut g = Rng(seed.wrapping_mul(0x9e3779b97f4a7c15) ^ 0x5eed);
    let mut wb = Workbook::new();
    let host = Arc::new(Logger::default());

    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.set_function_host(Some(host.clone()));
    let s2 = wb.add_sheet("Sheet2").unwrap();
    let s = [wb.model().sheet_at(0).id, s2];
    if seed % 3 == 1 {
        wb.settings_edit(|e| e.set_multi_threaded(false));
    }
    wb.set_mode(if seed.is_multiple_of(4) {
        CalcMode::Manual
    } else {
        CalcMode::Automatic
    });
    let mut run = Run {
        wb,
        host,
        h: Hasher(0xcbf29ce484222325),
        s,
    };
    let dense = 30 + g.next(90);
    for _ in 0..dense {
        let at = run.addr(&mut g);
        let text = if g.next(5) == 0 {
            format!("{}", g.next(12))
        } else {
            formula(&mut g)
        };
        let rep = run.wb.set_input(at, &text);
        run.observe(&format!("enter {at:?} {text}"), rep.as_ref().ok());
    }
    for _ in 0..14 {
        let at = run.addr(&mut g);
        match g.next(12) {
            0..=2 => {
                let v = g.next(12);
                let rep = run.wb.set_value(at, Value::Number(v as f64));
                run.observe(&format!("value {at:?} {v}"), Some(&rep));
            }
            3 | 4 => {
                let text = formula(&mut g);
                let rep = run.wb.set_input(at, &text);
                run.observe(&format!("input {at:?} {text}"), rep.as_ref().ok());
            }
            5 => {
                let rep = run.wb.clear(at);
                run.observe(&format!("clear {at:?}"), Some(&rep));
            }
            6 => {
                let rep = run.wb.full_recalc();
                run.observe("full", Some(&rep));
            }
            7 => {
                let rep = run.wb.recalc();
                run.observe("recalc", Some(&rep));
            }
            8 => {
                let rep = run.wb.calculate_sheet(at.sheet);
                run.observe("sheet", Some(&rep));
            }
            9 => {
                let rep = run
                    .wb
                    .calculate_range(at.sheet, Rect::new(at.row, 0, at.row + 3, 3));
                run.observe("range", Some(&rep));
            }
            10 => {
                let mode = if g.next(2) == 0 {
                    CalcMode::Manual
                } else {
                    CalcMode::Automatic
                };
                let rep = run.wb.set_mode(mode);
                run.observe(&format!("mode {mode:?}"), Some(&rep));
            }
            _ => {
                if g.next(2) == 0 {
                    let rep = run.wb.rebuild();
                    run.observe("rebuild", Some(&rep));
                } else {
                    let r = g.next(ROWS - 2);
                    let res = run.wb.insert_rows(at.sheet, r, 1);
                    run.observe(&format!("insert {r} {}", res.is_ok()), None);
                }
            }
        }
    }
    let rep = run.wb.full_recalc();
    run.observe("final", Some(&rep));
    run.h.0
}

fn big(seed: u64) -> u64 {
    let mut g = Rng(seed ^ 0xb16);
    let mut wb = Workbook::new();
    let host = Arc::new(Logger::default());

    wb.settings_edit(|e| e.options().no_mtr = true);
    wb.set_function_host(Some(host.clone()));
    let s = wb.model().sheet_at(0).id;
    wb.set_mode(CalcMode::Manual);
    let mut h = Hasher(0xcbf29ce484222325);
    let n = 2600u32;
    for r in 0..n {
        wb.set_value(CellAddr::new(s, r, 0), Value::Number((r % 13) as f64));
        wb.set_formula(CellAddr::new(s, r, 1), &format!("=A{}*2", r + 1))
            .unwrap();
        let prev = if r == 0 { 1 } else { r };
        wb.set_formula(CellAddr::new(s, r, 2), &format!("=B{}+C{}", r + 1, prev))
            .unwrap();
        let f = match g.next(4) {
            0 => format!("=SUM(B{}:B{})", r + 1, r + 1 + g.next(20)),
            1 => format!("=LOGIT({})+B{}", g.next(5), r + 1),
            2 => format!("=C{}+D{}", r + 1, g.next(n) + 1),
            _ => format!("=B{}-A{}", r + 1, r + 1),
        };
        wb.set_formula(CellAddr::new(s, r, 3), &f).unwrap();
    }
    let mut run = Run {
        wb,
        host,
        h: Hasher(0),
        s: [s, s],
    };
    let mut dump = |run: &mut Run, what: &str, rep: &RecalcReport| {
        h.feed(what);
        h.feed(&format!(
            "n={} changed={} circ={:?} sheets={:?}",
            rep.evaluations,
            rep.changed.len(),
            rep.circular,
            rep.sheets
        ));
        for c in &rep.changed {
            h.feed(&format!("{},{},{}", c.sheet.0, c.row, c.col));
        }
        let log = std::mem::take(&mut *run.host.log.lock().unwrap());
        h.feed(&log.join(","));
        h.feed(&run.wb.debug_chain());
        for r in 0..n {
            for c in 0..4 {
                h.feed(&format!(
                    "{:?}",
                    run.wb.book().value(CellAddr::new(s, r, c))
                ));
            }
        }
    };
    let rep = run.wb.full_recalc();
    dump(&mut run, "full", &rep);
    run.wb.set_mode(CalcMode::Automatic);
    for i in 0..3u32 {
        let r = g.next(n);
        let rep = run
            .wb
            .set_value(CellAddr::new(s, r, 0), Value::Number(100.0 + i as f64));
        dump(&mut run, "edit", &rep);
    }
    let rep = run.wb.full_recalc();
    dump(&mut run, "full2", &rep);
    h.0
}

const EXPECTED: &[u64] = &[
    14914865433283885358,
    14646606180806964287,
    8154807299556939484,
    3756194340394983312,
    7362557979368422799,
    2998459216662661480,
    9908467505801260774,
    10539750753927310131,
    9793528765473482573,
    13481529072528273576,
    9668616472527473076,
    10066953680471059933,
    16305596030430893479,
    15291609338260154099,
    325253445470017172,
    8921074219191851148,
    12755360521510146455,
    7940345599159228675,
    10735826196406136213,
    15807686692993331016,
    15847115727795803237,
    5166634912417061682,
    1097148483671330207,
    18118998564409627175,
    3942862855942555640,
    13635111756486129733,
    2583412025496936913,
    14783280800086400606,
    3163035176435627255,
    10956399533082595835,
    18236394304160054918,
    9125102622309019906,
    1084172926375752806,
    12037495571885851825,
    4378570756610247734,
    9063269601107338061,
    15172319455529692518,
    12324822377256252602,
    11431613014513333079,
    4638299334587518681,
    14526301542666828490,
    11561215514124398490,
    1586489710002705953,
    4518106215146920457,
    1148875742983219335,
    11292933482337612519,
    1523692811179708688,
    2835611211340338935,
    10308100420858551110,
    11173622688355625462,
    4794637507620593523,
    3505266983727841351,
    9409084962149476379,
    2195674694750669421,
    4320523903773010286,
    3894912493083161360,
    10434919179491099420,
    10063019878594189186,
    16625770544994854757,
    1242676720798944925,
    8278992958585066132,
    12891916296803844971,
    10735096352736709669,
    12870773795861728982,
    7619466224694066704,
    5353911322976543838,
    8994180872345629385,
    9042797927303703423,
    4997351018903834014,
    6269405103703764866,
    11014527116477465985,
    7817832684146535989,
    8059037678421031657,
    3118913958668677606,
    1499520871540262544,
    4990571492879236762,
    15481572423901446908,
    3882368522604227460,
    3028845702238481867,
    3805456991089154156,
    4877215573247372698,
    7849335095240906874,
    2702032019803718542,
    14077792237100278579,
    9471123554881185953,
    16480639523368059861,
    15232242791002665795,
    11980136450565545873,
    5936547804652246559,
    7391057205503595142,
    10411185306841453730,
    2013358609701044072,
    2233168924832613336,
    5645407611155922550,
    12450210459061879833,
    11723190857733930818,
    10466454833260705922,
    3372412054629530088,
    13650241155252612035,
    14324451411756050170,
    6363316621559615263,
    793593916533614694,
    7242500400185822902,
    3112076797680196095,
    9005123691992310965,
    9596397903791478197,
    1460378370578200011,
    1310404229219645050,
    4125391393445840451,
    18429764220352789233,
    10274841260546938192,
    8748462185272398352,
    8345906615548303388,
    9310758971931530198,
    12659305173027935059,
    7787754469943211140,
    7792574394638818775,
    4734979824486082091,
    7644381180152152434,
    3421886001965865237,
    8682501297260919961,
    7512072431155399207,
];

#[test]
fn calc_order_is_pinned() {
    let mut got: Vec<u64> = (0..120).map(scenario).collect();
    got.extend((0..2).map(big));
    if std::env::var_os("XLCALC_PRINT_HASHES").is_some() {
        for (i, v) in got.iter().enumerate() {
            println!("HASH {i} {v}");
        }
    }
    assert_eq!(got.len(), EXPECTED.len(), "record the hashes");
    for (i, (g, e)) in got.iter().zip(EXPECTED).enumerate() {
        assert_eq!(g, e, "scenario {i}: calculation order or results changed");
    }
}
