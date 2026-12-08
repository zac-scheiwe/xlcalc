use super::*;

pub const SYS: DateSystem = DateSystem::D1900;

pub fn number(v: f64, format: &str) -> Cell {
    Cell::Item(parse_number(v, Fm::of(format, false), false, SYS))
}

pub fn nums(values: &[f64]) -> Vec<Cell> {
    values.iter().map(|&v| number(v, "General")).collect()
}

pub fn texts(values: &[&str]) -> Vec<Cell> {
    values.iter().map(|v| parse_text(v)).collect()
}

pub fn dates(values: &[f64]) -> Vec<Cell> {
    values.iter().map(|&v| number(v, "d/m/yyyy")).collect()
}

pub fn fill(cells: &[Cell], ty: FillType, n: i64) -> Vec<Option<String>> {
    let scan = scan_directions(ty, true);
    let prescan = Prescan::new(cells, 1, scan, ty, SYS);
    let len = cells.len() as i64;
    (0..n.abs())
        .map(|k| {
            let (slot, period) = if n > 0 {
                (k % len, k / len + 1)
            } else {
                (len - 1 - k % len, -(k / len + 1))
            };
            prescan.value(slot as usize, 0, period, true).map(shown)
        })
        .collect()
}

pub fn shown(v: Value) -> String {
    match v {
        Value::Number(n) => n.to_string(),
        Value::Text(t) => t.to_string(),
        other => format!("{other:?}"),
    }
}

pub fn numbers(values: &[f64]) -> Vec<Option<String>> {
    values.iter().map(|v| Some(v.to_string())).collect()
}

pub fn strings(values: &[&str]) -> Vec<Option<String>> {
    values.iter().map(|v| Some(v.to_string())).collect()
}

#[track_caller]
pub fn text_fill(source: &[&str], n: i64, want: &[&str]) {
    assert_eq!(
        fill(&texts(source), FillType::Default, n),
        strings(want),
        "{source:?}"
    );
}

#[test]
pub fn list_words_keep_their_case_and_leading_spaces() {
    text_fill(&["Mon"], 1, &["Tue"]);
    text_fill(&["mon"], 1, &["tue"]);
    text_fill(&["MON"], 1, &["TUE"]);
    text_fill(&["MOnday"], 1, &["TUESDAY"]);
    text_fill(&["mOn"], 1, &["tue"]);
    text_fill(&["  Jan. "], 1, &["  Feb"]);
    text_fill(&["Sunday"], 1, &["Monday"]);
    text_fill(&["Monday"], -1, &["Sunday"]);
}

#[test]
pub fn a_word_takes_the_first_list_holding_it_and_a_series_the_first_holding_all() {
    text_fill(&["May"], 1, &["June"]);
    text_fill(&["Aug"], 1, &["Sept"]);
    text_fill(&["Aug", "Sep"], 2, &["Oct", "Nov"]);
}

#[test]
pub fn quarter_forms() {
    text_fill(&["Q1"], 4, &["Q2", "Q3", "Q4", "Q1"]);
    text_fill(&["Qtr 4"], 1, &["Qtr 1"]);
    text_fill(&["Quarter.1"], 1, &["Quarter.2"]);

    text_fill(&["Q5"], 1, &["Q6"]);
    text_fill(&["Qx4"], 1, &["Qx5"]);
    text_fill(&["Q103"], 1, &["Q203"]);
    text_fill(&["Q499"], 1, &["Q100"]);
    text_fill(
        &["1Q 2020"],
        4,
        &["2Q 2020", "3Q 2020", "4Q 2020", "1Q 2021"],
    );
    text_fill(
        &["1st Quarter"],
        4,
        &["2nd Quarter", "3rd Quarter", "4th Quarter", "1st Quarter"],
    );
    text_fill(&["1st Quarter"], -1, &["4th Quarter"]);
    text_fill(&["1st Qtr 99"], 1, &["2nd Qtr 99"]);
    text_fill(&["1st Qtr 99"], -1, &["4th Qtr 98"]);
    text_fill(&["1 Q 98"], 1, &["2 Q 98"]);
    text_fill(&["Q4", "Q1"], 2, &["Q2", "Q3"]);
}

#[test]
pub fn leading_numbers() {
    text_fill(&["1st"], 3, &["2nd", "3rd", "4th"]);
    text_fill(&["10th x"], 3, &["11th x", "12th x", "13th x"]);
    text_fill(&["2 apples"], 1, &["3 apples"]);
    assert!(matches!(parse_text("1sx"), Cell::Stop));
    assert!(matches!(parse_text("65536 a"), Cell::Stop));
    assert!(matches!(parse_text("123456 a"), Cell::Stop));
}

#[test]
pub fn trailing_numbers() {
    text_fill(&["a007"], 1, &["a008"]);
    text_fill(&["a99"], 1, &["a100"]);
    text_fill(&["x4294967295"], 1, &["x0"]);
    text_fill(&["a-1"], -3, &["a-0", "a-1", "a-2"]);
    text_fill(&["item 1", "Item. 3"], 1, &["item 5"]);
    assert!(matches!(parse_text("x4294967296"), Cell::Stop));
    assert!(matches!(parse_text("x1234567890123456"), Cell::Stop));
    assert!(matches!(parse_text("   "), Cell::Blank));
    assert_eq!(smart_fill_next("Column1").as_deref(), Some("Column2"));
    assert_eq!(smart_fill_next("Column"), None);
}

#[test]
pub fn a_number_series_is_a_line_to_within_half_a_second() {
    let line = nums(&[1.0, 2.0, 3.000005]);
    assert_eq!(fill(&line, FillType::Default, 2), numbers(&[4.0, 5.0]));

    let bent = nums(&[1.0, 2.0, 3.000006]);
    let got = fill(&bent, FillType::Default, 1);
    let v: f64 = got[0].as_deref().unwrap_or("0").parse().unwrap_or(0.0);
    assert!(v > 4.000001 && v < 4.00001, "{v}");
}

#[test]
pub fn a_lone_number_copies_only_when_the_source_is_one_cell() {
    assert_eq!(fill(&nums(&[5.0]), FillType::Default, 1), vec![None]);
    assert_eq!(fill(&nums(&[5.0]), FillType::Series, 1), numbers(&[6.0]));
    let two = [number(5.0, "General"), Cell::Stop];
    assert_eq!(
        fill(&two, FillType::Default, 2),
        vec![Some("6".into()), None]
    );
}

#[test]
pub fn blanks_count_in_the_spacing_of_a_series() {
    let cells = [number(1.0, "General"), Cell::Blank, number(3.0, "General")];
    assert_eq!(
        fill(&cells, FillType::Default, 3),
        vec![Some("5".into()), None, Some("7".into())]
    );

    let mixed = [
        number(1.0, "General"),
        Cell::Blank,
        number(3.0, "General"),
        number(4.0, "General"),
    ];
    assert_eq!(fill(&mixed, FillType::Default, 1), numbers(&[5.0]),);
}

#[test]
pub fn month_series() {
    assert_eq!(
        fill(&dates(&[45688.0, 45716.0]), FillType::Default, 2),
        numbers(&[45747.0, 45777.0])
    );

    assert_eq!(
        fill(&dates(&[45672.0, 45703.0]), FillType::Default, 1),
        numbers(&[45731.0])
    );

    assert_eq!(
        fill(&dates(&[45672.0, 45703.0, 45734.0]), FillType::Default, 1),
        numbers(&[45765.0])
    );
    assert_eq!(fill(&dates(&[45672.0]), FillType::Linear, 1), vec![None]);
}

#[test]
pub fn weekdays() {
    assert_eq!(delta_weekday(7, 1, true), 2);
    assert_eq!(delta_weekday(1, 1, true), 1);
    assert_eq!(delta_weekday(2, -1, false), -3);
    assert_eq!(delta_weekday(6, 5, true), 7);

    assert_eq!(
        fill(&dates(&[45660.0]), FillType::Weekdays, 1),
        numbers(&[45663.0])
    );
    assert_eq!(
        fill(&dates(&[45660.0]), FillType::Weekdays, -1),
        numbers(&[45659.0])
    );
    assert_eq!(
        fill(&texts(&["Fri"]), FillType::Weekdays, 2),
        strings(&["Mon", "Tue"])
    );
}

#[test]
pub fn a_negative_time_wraps_into_the_day_before() {
    let midnight = [number(0.0, "h:mm")];
    assert_eq!(
        fill(&midnight, FillType::Default, -1),
        numbers(&[round15(1.0 - round15(1.0 / 24.0))])
    );
}
