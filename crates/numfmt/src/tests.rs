use super::*;

fn t(x: f64, code: &str) -> String {
    let loc = Locale::en_nz();
    match NumberFormat::parse(code) {
        Ok(f) => match f.format_number(x, &loc, DateSystem::D1900) {
            Ok(r) => r.text,
            Err(e) => e.to_string(),
        },
        Err(e) => e.to_string(),
    }
}

fn ts(s: &str, code: &str) -> String {
    let loc = Locale::en_nz();
    match NumberFormat::parse(code) {
        Ok(f) => f
            .format_text(s, &loc)
            .map(|r| r.text)
            .unwrap_or_else(|e| e.to_string()),
        Err(e) => e.to_string(),
    }
}

#[test]
fn numbers() {
    assert_eq!(t(1234.5678, "0.00"), "1234.57");
    assert_eq!(t(1.005, "0.00"), "1.01");
    assert_eq!(t(-0.001, "0"), "0");
    assert_eq!(t(-0.001, "0;(0)"), "(0)");
    assert_eq!(t(1e20, "0"), "100000000000000000000");
    assert_eq!(t(1234567.0, "#,##0,"), "1,235");
    assert_eq!(t(1234567.0, "0.0,,"), "1.2");
    assert_eq!(t(0.5, "0%%"), "5000%%");
    assert_eq!(t(1.5, "??.??"), " 1.5 ");
    assert_eq!(t(0.0, "?.??"), " .  ");
    assert_eq!(t(5551234567.0, "(000) 000-0000"), "(555) 123-4567");
    assert_eq!(t(12345678.0, "#,##0 x 0"), "12,345,67 x 8");
    assert_eq!(t(5.0, "?,???"), "    5");
    assert_eq!(t(12.5, "x.00"), "x12.50");
    assert_eq!(t(1.0, "0.0.0"), "1.0.0");
}

#[test]
fn scientific() {
    assert_eq!(t(12345.0, "0.00E+00"), "1.23E+04");
    assert_eq!(t(12345.0, "##0.0E+0"), "12.3E+3");
    assert_eq!(t(12345.0, "000.0E+00"), "012.3E+03");
    assert_eq!(t(0.00012345, "0.00E-00"), "1.23E-04");
    assert_eq!(t(12345.0, "0.00E-00"), "1.23E04");
    assert_eq!(t(9.999, "0.00E+00"), "1.00E+01");
    assert_eq!(t(12345.0, "0.00E+?0"), "1.23E+ 4");
}

#[test]
fn scientific_without_mantissa_placeholder() {
    assert_eq!(t(1234.5, "1E+00"), "1E+01");
    assert_eq!(t(5.0, "1E+00"), "1E+02");
    assert_eq!(t(4.0, "1E+00"), "1E+01");
    assert_eq!(t(99.0, "1E+00"), "1E+03");
    assert_eq!(t(0.0, "1E+00"), "1E+00");
    assert_eq!(t(-5.0, "1E+0"), "-1E+2");
    assert_eq!(t(1234.5, "1E+300"), "1E+301");
    assert!(NumberFormat::parse("E+00").is_err());
    assert!(NumberFormat::parse("a E+00").is_err());
    assert!(NumberFormat::parse("1E+0,0").is_err());
}

#[test]
fn fractions() {
    assert_eq!(t(1.5, "# ?/?"), "1 1/2");
    assert_eq!(t(0.333, "# ?/?"), " 1/3");
    assert_eq!(t(0.0, "# ?/?"), "0    ");
    assert_eq!(t(1.375, "?/8"), "11/8");
    assert_eq!(t(1.4, "# ??/16"), "1  6/16");
    assert_eq!(t(std::f64::consts::PI, "# ???/???"), "3  16/113");
    assert_eq!(t(0.91, "# ??/??"), " 81/89");
    assert_eq!(t(0.123, "# ???/???"), "  23/187");
    assert_eq!(t(5.0, "# #/#"), "5");
    assert_eq!(t(-0.5, "# ?/?"), "- 1/2");
    assert_eq!(t(-0.04, "?/?"), "0/1");
    assert_eq!(t(1.5, "# ?/0?"), "1 1/02");
    assert_eq!(t(1.5, "# ?/?0"), "1 1/20");
}

#[test]
fn fraction_tail_placeholders() {
    assert_eq!(t(0.5, "# ?/? ?"), " 1/2  ");
    assert_eq!(t(0.5, "# ?/? #"), " 1/2 0");
    assert_eq!(t(0.5, "# ?/? ? ?"), " 1/2   0");
    assert_eq!(t(0.5, "# ?/? ?,?"), " 1/2   ");
    assert_eq!(t(0.5, "# ?/? ?.0"), " 1/2  .0");
    assert_eq!(t(0.5, "# ??/?? ?"), "  1/2  0");
    assert_eq!(t(0.5, "# ??/?? #"), "  1/2  ");
    assert_eq!(t(1234.56, "# ??/?? ?"), "1234 14/25  ");
    assert_eq!(t(1234.56, "# ??/?? #"), "1234 14/25 0");
    assert_eq!(t(std::f64::consts::PI, "# ?/? ?%"), "314 1/6  %");
}

#[test]
fn fraction_denominator_layout_edges() {
    assert_eq!(t(0.5, "# ?/? 00"), " 1/2 00");
    assert_eq!(t(0.5, "# ?/? 0 0"), " 1/2 0 0");
    assert_eq!(t(0.5, "# ?/? ? 0"), " 1/2   0");

    assert_eq!(t(0.5, "# ??/?? 0"), "  1/2  0");
    assert_eq!(t(-1.5, "# ??/?? 0"), "-1  1/2  0");
    assert_eq!(t(0.015, "# ??/?? 0"), "  1/67 0");
    assert_eq!(t(0.5, "# ???/??? ?"), "   1/2   0");
    assert_eq!(t(0.015, "# ???/??? ?"), "   3/200  ");

    assert_eq!(t(0.5, "# #/# ?"), "1/2  ");
    assert_eq!(t(0.5, "# 0/0 ?"), "1/2  ");
    assert_eq!(t(0.99999, "# 0/0 ?"), "1 0/1  ");

    assert_eq!(t(0.5, "?/? 0"), "1/2 0");
    assert_eq!(t(-1.5, "?/? 0"), "-3/2 0");

    assert_eq!(t(0.99999, "# ?/? 00"), "1       ");
    assert_eq!(t(0.99999, "# ?/? ."), "1     .");
    assert_eq!(t(0.5, "# ?/? ."), " 1/2 .");

    assert_eq!(t(0.5, "# ?/8 5"), " 3/8 5");
    assert_eq!(t(1.5, "# ?/8 ?5"), "1 3/8  5");
    assert_eq!(t(1.5, "# ?/8 5?"), "1 3/8 5 ");
    assert_eq!(t(0.5, "# ?/8 50"), " 25/8 500");
    assert_eq!(t(0.5, "# ?/8 57"), " 29/8 57");
    assert_eq!(t(0.5, "# ?/? 5"), " 1/2 5");

    assert_eq!(t(0.5, "# ?/8 ."), " 1/8 .");
    assert_eq!(t(0.99999, "# ?/8 ."), " 99999/8 00000.");
    assert_eq!(t(0.99999, "# ?/16 0"), " 99999/16 00000");
    assert_eq!(t(0.5, "# ?/16 0"), " 1/1  0");

    assert_eq!(t(1234567.5, "#,##0 ?/? 0000"), "1,234,567 1/2 0,000,");
    assert_eq!(t(0.5, "#,##0 ??/?? ?"), "0  1/2  0");

    assert_eq!(t(0.0, "# ?/?,?"), "#VALUE!");
    assert_eq!(t(0.0, "# ?/?,0"), "#VALUE!");
    assert_eq!(t(0.5, "# ?/?, ?"), " 1/2  ");
    assert_eq!(t(1.5, "# ?/? ,?"), "1 1/2 , ");
}

#[test]
fn sections_and_conditions() {
    assert_eq!(t(-5.0, "[<0]0;0"), "5");
    assert_eq!(t(-2.0, "[>3]\"big\";\"small\""), "-small");
    assert_eq!(t(-15.0, "[>-10]0;0"), "15");
    assert_eq!(t(-5.0, "[>-10]0;0"), "-5");
    assert_eq!(t(5.0, "[>10]0;[<-20]0"), "#VALUE!");
    assert_eq!(t(-5.0, "\"x\"0"), "-x5");
    assert_eq!(t(-5.0, ""), "-");
    assert_eq!(ts("abc", "0;(0);\"zero\";\"<\"@\">\""), "<abc>");
    assert_eq!(ts("x", "0;0;0;"), "");
    assert_eq!(ts("x", ";;"), "x");
    assert_eq!(t(1.0, "@;0"), "#VALUE!");
}

#[test]
fn stored_spelling_is_the_compiled_stream() {
    let code = "am/pm [h][hhhhhhhhhhhhhhhhhhhhhhhh]";
    assert!(NumberFormat::parse(code).is_err());
    let f = NumberFormat::parse_stored(code).unwrap();
    let r = f.format_number(0.25, &Locale::en_nz(), DateSystem::D1900);
    assert_eq!(r.unwrap().text, "am 12000000000000000000000012");
}

#[test]
fn general() {
    assert_eq!(t(1234567890123.0, "General"), "1.23457E+12");
    assert_eq!(t(-1.5, "General;General"), "1.5");
    assert_eq!(t(1.5, "General%"), "1.5%");
    assert_eq!(t(1.0 / 3.0, "@"), "0.333333333");
    assert_eq!(t(1.5, "0 General"), "#VALUE!");
}

#[test]
fn dates() {
    assert_eq!(
        t(45000.75, "dd/mm/yyyy hh:mm:ss AM/PM"),
        "15/03/2023 06:00:00 pm"
    );
    assert_eq!(t(45000.75, "ddd mmmmm"), "Wed M");
    assert_eq!(t(60.0, "dd/mm/yyyy"), "29/02/1900");
    assert_eq!(t(0.0, "dd/mm/yyyy dddd"), "00/01/1900 Saturday");
    assert_eq!(t(1.75, "[h]:mm:ss"), "42:00:00");
    assert_eq!(t(0.123456, "hh:mm:ss.000"), "02:57:46.598");
    assert_eq!(t(0.99999999, "hh:mm:ss"), "00:00:00");
    assert_eq!(t(45000.6789, "h d m"), "16 15 17");
    assert_eq!(t(45000.6789, "m d s"), "3 15 37");
    assert_eq!(t(45000.5, "h:mm mm"), "12:00 03");
    assert_eq!(t(-1.0, "dd/mm/yyyy"), "#VALUE!");
    assert_eq!(t(2958466.0, "yyyy"), "#VALUE!");
    assert_eq!(t(2958466.0, "[h]"), "71003184");
    assert_eq!(t(45000.6789, "b bbbb e"), "66 2566 2023");
    assert_eq!(t(1.5, "[h]:mm AM/PM"), "#VALUE!");
    assert_eq!(t(45000.0, "[$-407]dddd mmmm"), "Mittwoch März");
    assert_eq!(t(45000.0, "[$-F800]dddd"), "Wednesday, 15 March 2023");
}

#[test]
fn invalid_codes() {
    for code in [
        "0.00e+00",
        "[Red",
        "0;0;0;0;0",
        "0 abc",
        "\"x",
        "0\\",
        "0_",
        "0*",
        "[Purple]0",
        "[Red][Blue]0",
        "d0",
        "0d",
        "ss.0000",
        "# ?/?/?",
        "/?",
        "[ >1]0",
        "Gen",
    ] {
        assert!(
            NumberFormat::parse(code).is_err(),
            "{code} should be invalid"
        );
    }
}

fn fixed_text_reference(x: f64, decimals: i32, grouping: bool, loc: &Locale) -> (String, bool) {
    let d = decimal::Dec::from_f64(x).round_to(decimals);
    let mut int = d.int_digits();
    if int.is_empty() {
        int.push(0);
    }
    let mut out = String::new();
    for (i, &digit) in int.iter().enumerate() {
        out.push((b'0' + digit) as char);
        let pos = int.len() - 1 - i;
        if grouping && pos > 0 && pos.is_multiple_of(3) {
            out.push(loc.thousands_sep);
        }
    }
    if decimals > 0 {
        out.push(loc.decimal_sep);
        for f in d.frac_digits(decimals as usize) {
            out.push((b'0' + f) as char);
        }
    }
    (out, d.is_zero())
}

fn fixed_text_stack(x: f64, decimals: i32, grouping: bool, loc: &Locale) -> (String, bool) {
    let f = FixedDigits::new(x, decimals);
    let mut out = smallvec::SmallVec::<[u8; 64]>::new();
    f.write(decimals, grouping, loc, &mut out);
    (String::from_utf8(out.into_vec()).unwrap(), f.is_zero())
}

#[test]
fn fixed_digits_match_the_decimal_path() {
    let mut loc_fr = Locale::en_nz();
    loc_fr.thousands_sep = '\u{a0}';
    loc_fr.decimal_sep = ',';
    let locs = [Locale::en_nz(), loc_fr];
    let mut seed = 0x2545_f491_4f6c_dd1du64;
    let mut next = || {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        seed
    };
    let check = |x: f64, d: i32| {
        for loc in &locs {
            for g in [true, false] {
                assert_eq!(
                    fixed_text_stack(x, d, g, loc),
                    fixed_text_reference(x, d, g, loc),
                    "{x:e} {d} {g}"
                );
            }
        }
    };
    let ds = [
        -400, -20, -16, -15, -14, -6, -3, -2, -1, 0, 1, 2, 3, 5, 9, 14, 15, 16, 20, 127,
    ];
    let specials = [
        0.0,
        -0.0,
        0.5,
        -0.5,
        1.005,
        999.995,
        0.4,
        0.6,
        1234.5,
        -1234.5,
        1e15,
        1e15 - 1.0,
        999_999_999_999_999.0,
        999_999_999_999_999.5,
        9_007_199_254_740_993.0,
        1e300,
        f64::MAX,
        f64::MIN_POSITIVE,
        5e-324,
        1e-8,
        0.000_000_005,
        2.0 - 2f64.powi(-15),
        707_106_781_186_441.5,
        99_999.0,
        -99_999.0,
        500.0,
        -500.0,
        4_999.0,
        f64::NAN,
        f64::INFINITY,
    ];
    for &x in &specials {
        for &d in &ds {
            check(x, d);
        }
    }
    for i in 0..100_000u64 {
        let r = next();
        let d = ds[(r % ds.len() as u64) as usize];
        let d2 = (next() % 40) as i32 - 20;

        let sh = next() % 64;
        let int = ((next() >> sh) as f64).copysign(if r & 1 == 0 { 1.0 } else { -1.0 });
        check(int, d);
        check(int, d2);
        check((next() % 100_000) as f64, d2);
        check((next() % 1_000_000) as f64 / 8.0, d2);
        check((next() % 1_000_000_000) as f64 / 3.0, d);
        if i % 4 == 0 {
            check(f64::from_bits(next() & 0x7fff_ffff_ffff_ffff), d);
            check(f64::from_bits(next()), d2);
        }
    }
}
