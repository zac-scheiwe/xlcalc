use std::fmt::Write;
use std::path::{Path, PathBuf};

use xlcalc_xlsx::{ReadOptions, SaveOptions};

fn files_under(dirs: &[&str]) -> Vec<PathBuf> {
    fn walk(p: &Path, out: &mut Vec<PathBuf>) {
        if p.is_dir() {
            for e in std::fs::read_dir(p).unwrap().flatten() {
                walk(&e.path(), out);
            }
        } else if p
            .extension()
            .is_some_and(|e| e.eq_ignore_ascii_case("xlsb") || e.eq_ignore_ascii_case("xls"))
        {
            out.push(p.to_path_buf());
        }
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut out = Vec::new();
    for d in dirs {
        walk(&root.join(d), &mut out);
    }
    out.sort();
    out
}

const DIRS: [&str; 4] = [
    "conformance/files",
    "conformance/workbooks",
    "conformance/xls",
    "crates/it/tests/data",
];

#[derive(PartialEq)]
struct Arm {
    warnings: Vec<String>,
    before: String,
    after: String,
    xlsx: Result<Vec<u8>, String>,
    xlsb: Result<Vec<(String, Vec<u8>)>, String>,

    xlsb_warnings: Vec<String>,
    xls: Result<Vec<u8>, String>,
}

fn zip_entries(bytes: &[u8]) -> Result<Vec<(String, Vec<u8>)>, String> {
    use std::io::Read;
    let mut z = zip::ZipArchive::new(std::io::Cursor::new(bytes)).map_err(|e| e.to_string())?;
    let mut out = Vec::new();
    for i in 0..z.len() {
        let mut f = z.by_index(i).map_err(|e| e.to_string())?;
        let mut b = Vec::new();
        f.read_to_end(&mut b).map_err(|e| e.to_string())?;
        out.push((f.name().map_err(|e| e.to_string())?.to_string(), b));
    }
    Ok(out)
}

fn run_arm(bytes: &[u8], compat: bool, via_xlsx: bool) -> Result<Arm, String> {
    let ropts = ReadOptions {
        via_xlsx,
        ..Default::default()
    };
    let mut imp = xlcalc_it::common::import_with(bytes.to_vec(), &ropts)?;
    let before = xlcalc_it::common::state_dump(&imp.workbook);
    let wb = &imp.workbook;
    let calc = wb.book().save_data();
    let xlsx = xlcalc_xlsx::save(
        wb.model(),
        &calc,
        Some(&imp.package),
        &SaveOptions {
            kind: Some(xlcalc_xlsx::FileKind::Xlsx),
            compat,
            via_xlsx,
            ..Default::default()
        },
    )
    .map(|s| s.bytes);

    let sopts = SaveOptions {
        kind: Some(xlcalc_xlsx::FileKind::Xlsx),
        via_xlsx,
        ..Default::default()
    };
    let saved = xlcalc_xlsx::save_xlsb(wb.model(), &calc, Some(&imp.package), &sopts);
    let xlsb_warnings = saved
        .as_ref()
        .map(|s| s.warnings.clone())
        .unwrap_or_default();
    let xlsb = saved.and_then(|s| zip_entries(&s.bytes));
    let pkg = xlcalc_xlsx::save_package(wb.model(), &calc, Some(&imp.package), &sopts);
    let xls = match &pkg {
        Ok((pkg, _)) => {
            xlcalc_xlsx::package_to_xls_of(pkg, wb.model(), &calc, compat).map(|(b, _)| b)
        }
        Err(e) => Err(e.clone()),
    };
    imp.workbook.full_recalc();
    let after = xlcalc_it::common::state_dump(&imp.workbook);
    Ok(Arm {
        warnings: imp.warnings,
        before,
        after,
        xlsx,
        xlsb,
        xlsb_warnings,
        xls,
    })
}

fn first_diff(a: &str, b: &str) -> String {
    for (i, (x, y)) in a.lines().zip(b.lines()).enumerate() {
        if x != y {
            return format!("line {}: {x:?} vs {y:?}", i + 1);
        }
    }
    format!("{} vs {} lines", a.lines().count(), b.lines().count())
}

fn compare(r: &Result<Arm, String>, d: &Result<Arm, String>) -> String {
    let mut out = String::new();
    let (r, d) = match (r, d) {
        (Ok(r), Ok(d)) => (r, d),
        (Err(a), Err(b)) if a == b => return out,
        (a, b) => {
            let _ = write!(
                out,
                "load: {:?} vs {:?}",
                a.as_ref().err(),
                b.as_ref().err()
            );
            return out;
        }
    };
    if r.warnings != d.warnings {
        let _ = write!(out, " warnings {:?} vs {:?};", r.warnings, d.warnings);
    }
    if r.before != d.before {
        let _ = write!(out, " state {};", first_diff(&r.before, &d.before));
    }
    if r.after != d.after {
        let _ = write!(
            out,
            " state after recalc {};",
            first_diff(&r.after, &d.after)
        );
    }
    let bytes = |what: &str, a: &Result<Vec<u8>, String>, b: &Result<Vec<u8>, String>| {
        if a == b {
            return String::new();
        }
        match (a, b) {
            (Ok(_), Ok(_)) => format!(" {what} save bytes differ;"),
            _ => format!(
                " {what} save {:?} vs {:?};",
                a.as_ref().err(),
                b.as_ref().err()
            ),
        }
    };
    if r.xlsx != d.xlsx {
        let parts = match (&r.xlsx, &d.xlsx) {
            (Ok(a), Ok(b)) => match (zip_entries(a), zip_entries(b)) {
                (Ok(a), Ok(b)) => a
                    .iter()
                    .zip(&b)
                    .filter(|(x, y)| x != y)
                    .map(|(x, _)| x.0.clone())
                    .collect::<Vec<_>>()
                    .join(","),
                _ => String::new(),
            },
            _ => String::new(),
        };
        let _ = write!(out, "{} [{parts}]", bytes(".xlsx", &r.xlsx, &d.xlsx));
    }
    if r.xlsb != d.xlsb {
        let what = match (&r.xlsb, &d.xlsb) {
            (Ok(a), Ok(b)) => a
                .iter()
                .zip(b)
                .filter(|(x, y)| x != y)
                .map(|(x, _)| x.0.clone())
                .chain((a.len() != b.len()).then(|| format!("{} vs {} entries", a.len(), b.len())))
                .collect::<Vec<_>>()
                .join(","),
            (a, b) => format!("{:?} vs {:?}", a.as_ref().err(), b.as_ref().err()),
        };
        let _ = write!(out, " .xlsb save differs: {what};");
    }
    if r.xlsb_warnings != d.xlsb_warnings {
        let _ = write!(
            out,
            " .xlsb save warnings {:?} vs {:?};",
            r.xlsb_warnings, d.xlsb_warnings
        );
    }
    out.push_str(&bytes(".xls", &r.xls, &d.xls));
    out
}

fn gate(dir: &str) {
    let all = files_under(&DIRS);
    assert!(all.len() >= 100, "only {} binary files found", all.len());
    let files = files_under(&[dir]);
    assert!(!files.is_empty(), "no binary files under {dir}");
    let mut failed = Vec::new();
    for f in &files {
        let bytes = std::fs::read(f).unwrap();
        let compat = f.extension().is_some_and(|e| e.eq_ignore_ascii_case("xls"));
        let r = run_arm(&bytes, compat, true);
        let d = run_arm(&bytes, compat, false);
        let diff = compare(&r, &d);
        if !diff.is_empty() {
            failed.push(format!("{}: {diff}", f.display()));
        }
    }
    assert!(
        failed.is_empty(),
        "{} of {} files differ between the arms:\n{}",
        failed.len(),
        files.len(),
        failed.join("\n")
    );
}

#[test]
fn named_file() {
    let Some(p) = std::env::var_os("BIN_DIRECT_FILE") else {
        return;
    };
    let p = PathBuf::from(p);
    let bytes = std::fs::read(&p).unwrap();
    let compat = p.extension().is_some_and(|e| e.eq_ignore_ascii_case("xls"));
    let diff = compare(
        &run_arm(&bytes, compat, true),
        &run_arm(&bytes, compat, false),
    );
    assert!(diff.is_empty(), "{}: {diff}", p.display());
}

#[test]
fn xls_of_drawings() {
    fn walk(p: &Path, out: &mut Vec<PathBuf>) {
        if p.is_dir() {
            for e in std::fs::read_dir(p).unwrap().flatten() {
                walk(&e.path(), out);
            }
        } else if p
            .extension()
            .is_some_and(|e| e.eq_ignore_ascii_case("xlsx"))
        {
            out.push(p.to_path_buf());
        }
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
    let mut files = Vec::new();
    for d in DIRS {
        walk(&root.join(d), &mut files);
    }
    files.sort();
    let mut checked = 0;
    let mut bad = String::new();
    for p in files {
        let bytes = std::fs::read(&p).unwrap();
        let has_drawing = zip_entries(&bytes)
            .is_ok_and(|e| e.iter().any(|(n, _)| n.starts_with("xl/drawings/drawing")));
        if !has_drawing {
            continue;
        }
        let Ok(imp) = xlcalc_it::common::import_with(bytes, &ReadOptions::default()) else {
            continue;
        };
        let wb = &imp.workbook;
        let calc = wb.book().save_data();
        let sopts = SaveOptions {
            kind: Some(xlcalc_xlsx::FileKind::Xlsx),
            ..Default::default()
        };
        let Ok((pkg, _)) = xlcalc_xlsx::save_package(wb.model(), &calc, Some(&imp.package), &sopts)
        else {
            continue;
        };
        let parts = pkg
            .part_names()
            .map(|n| {
                let b = pkg.part(n).unwrap().to_vec();
                let sheet = n.starts_with("xl/worksheets/sheet") && n.ends_with(".xml");
                (n.to_string(), if sheet { auto_heights(&b) } else { b })
            })
            .collect();
        let pkg = xlcalc_xlsx::Package::from_parts(parts).unwrap();
        let Ok((xls, _)) = xlcalc_xlsx::package_to_xls_of(&pkg, wb.model(), &calc, false) else {
            continue;
        };
        checked += 1;
        let diff = compare(&run_arm(&xls, true, true), &run_arm(&xls, true, false));
        if !diff.is_empty() {
            let _ = writeln!(bad, "{} (as .xls): {diff}", p.display());
        }
    }
    assert!(checked > 0, "no .xlsx with a drawing saved as .xls");
    assert!(bad.is_empty(), "{bad}");
}

fn auto_heights(xml: &[u8]) -> Vec<u8> {
    let Ok(s) = std::str::from_utf8(xml) else {
        return xml.to_vec();
    };
    let mut out = String::with_capacity(s.len() + 1024);
    let mut rest = s;
    while let Some(i) = rest.find("<row ") {
        out.push_str(&rest[..i]);
        let end = i + rest[i..].find('>').unwrap();
        let tag = rest[i..end].replace(" customHeight=\"1\"", "");
        let r: u32 = tag
            .split("r=\"")
            .nth(1)
            .and_then(|v| v.split('"').next())
            .and_then(|v| v.parse().ok())
            .unwrap_or(u32::MAX);
        out.push_str(&tag);
        if r <= 40 && !tag.contains(" ht=\"") {
            out.push_str(" ht=\"21.75\"");
        }
        rest = &rest[end..];
    }
    out.push_str(rest);
    out.into_bytes()
}

#[test]
fn conformance_files() {
    gate(DIRS[0]);
}

#[test]
fn conformance_workbooks() {
    gate(DIRS[1]);
}

#[test]
fn conformance_xls() {
    gate(DIRS[2]);
}

#[test]
fn it_data() {
    gate(DIRS[3]);
}
