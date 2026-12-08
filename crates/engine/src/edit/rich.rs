#[cfg(test)]
mod tests {

    use crate::Workbook;
    use xlcalc_core::address::CellAddr;
    use xlcalc_core::Value;
    use xlcalc_model::rich::*;

    #[test]
    fn runs_follow_their_cell_and_die_with_the_text() {
        let mut wb = Workbook::new();
        let sheet = wb.model.active_sheet();
        let at = CellAddr::new(sheet, 0, 0);
        wb.set_value(at, Value::Text("abcd".into()));
        let mut bold = wb.model.cell_style(at).font.clone();
        bold.bold = true;
        let bold = RunFont {
            font: bold,
            extra: FontExtra::default(),
        };
        let text = wb.model.rich_constant_text(at);
        wb.model
            .doc_mut()
            .rich_load(text, at, &[(0, 2, None), (2, 4, Some(bold))], None);
        let pieces = wb.book().rich_segments(at).unwrap();
        assert_eq!(pieces.len(), 2);
        assert!(pieces[0].0 == "ab" && pieces[0].1.is_none());
        assert!(pieces[1].0 == "cd" && pieces[1].1.as_ref().unwrap().font.bold);
        wb.model.doc_mut().rich_unset(at, &["Bold"]);
        assert!(wb.book().rich_segments(at).is_none());
        wb.set_value(at, Value::Text("x".into()));
        assert!(wb.book().rich_text(at).is_none());
    }

    #[test]
    fn positions_are_utf16_units_and_extras_make_a_piece() {
        let mut wb = Workbook::new();
        let sheet = wb.model.active_sheet();
        let at = CellAddr::new(sheet, 0, 0);
        wb.set_value(at, Value::Text("ab\u{1F600}cdef".into()));
        let mut font = wb.model.cell_style(at).font.clone();
        font.bold = true;
        let bold = RunFont {
            font,
            extra: FontExtra::default(),
        };
        let text = wb.model.rich_constant_text(at);
        wb.model
            .doc_mut()
            .rich_load(text, at, &[(0, 4, None), (4, 6, Some(bold.clone()))], None);
        let pieces = wb.book().rich_segments(at).unwrap();
        let texts: Vec<&str> = pieces.iter().map(|p| p.0.as_str()).collect();
        assert_eq!(texts, ["ab\u{1F600}", "cd", "ef"]);

        let text = wb.model.rich_constant_text(at);
        wb.model
            .doc_mut()
            .rich_load(text, at, &[(0, 3, None), (3, 8, Some(bold.clone()))], None);
        let pieces = wb.book().rich_segments(at).unwrap();
        assert_eq!(pieces.len(), 2);
        let units = |i: usize| xlcalc_core::text::wide::units(&pieces[i].0).collect::<Vec<u16>>();
        assert_eq!(units(0), [0x61, 0x62, 0xD83D]);
        assert_eq!(units(1)[0], 0xDE00);

        let charset = RunFont {
            font: wb.model.cell_style(at).font.clone(),
            extra: FontExtra {
                charset: Some(128),
                ..FontExtra::default()
            },
        };
        let text = wb.model.rich_constant_text(at);
        wb.model
            .doc_mut()
            .rich_load(text, at, &[(0, 4, None), (4, 8, Some(charset))], None);
        let pieces = wb.book().rich_segments(at).unwrap();
        assert_eq!(pieces[1].1.as_ref().unwrap().extra.charset, Some(128));

        let mut rich = wb.book().rich_text(at).unwrap().clone();
        rich.runs = vec![Run {
            from: 0,
            to: 2,
            parts: vec![("Size", RunValue::Int(20))],
            file: None,
        }];
        wb.model.doc_mut().rich_set(at, rich);
        let pieces = wb.book().rich_segments(at).unwrap();
        assert_eq!(pieces[0].1.as_ref().unwrap().font.size_twips, 400);
    }
}
