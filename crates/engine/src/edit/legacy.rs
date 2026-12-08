#[cfg(test)]
mod tests {

    use xlcalc_model::legacy::*;
    use xlcalc_parser::ast::Expr;
    use xlcalc_parser::parse;

    fn dyn_of(t: &str) -> String {
        legacy_to_dynamic_in(
            &crate::workbook::Workbook::new().model,
            Default::default(),
            t,
        )
    }

    #[test]
    fn let_variable_ends_with_its_let() {
        assert_eq!(dyn_of("LET(q,A1:A3,q)+q"), "=@LET(q,A1:A3,q)+@q");
        assert_eq!(dyn_of("LET(q,1,q)+q"), "=LET(q,1,q)+@q");
        assert_eq!(dyn_of("q+LET(q,1,q)"), "=@q+LET(q,1,q)");
    }

    #[test]
    fn xlookup_over_one_dimensional_arrays_is_not_wrapped() {
        for t in [
            "XLOOKUP(1,A1:A9,B1:B9)",
            "XLOOKUP(1,T[a],T[b])",
            "XLOOKUP(1,T[[#Data],[a]],T[b])",
        ] {
            assert_eq!(dyn_of(t), format!("={t}"), "{t}");
        }
        for t in [
            "XLOOKUP(1,T[a],U[b])",
            "XLOOKUP(1,A1:A9,T[b])",
            "XLOOKUP(1,T[[a]:[b]],T[c])",
            "XLOOKUP(1,T[[#All],[a]],T[b])",
            "XLOOKUP(TRUE,C2:C9>1,A2:A9)",
        ] {
            assert_eq!(dyn_of(t), format!("=@{t}"), "{t}");
        }
    }

    #[test]
    fn struct_kind_follows_cicol_and_grbit() {
        let single = |s: &str| matches!(struct_kind(s), StructKind::Single);
        for s in [
            "@a",
            "@[a b]",
            "[#This Row],[a]",
            "[#Headers],[a]",
            "[#Totals],[a]",
            "[#Headers],[a,b]",
        ] {
            assert!(single(s), "{s}");
        }
        for s in [
            "a",
            "[a]",
            "@",
            "@[a]:[b]",
            "@[a]:[A]",
            "[#Headers],[a]:[A]",
            "@[a],[b]",
            "#All",
            "#Headers",
            "[#Data],[a]",
            "[#All],[a]",
            "[#Headers],[#Data],[a]",
            "[#Totals],[#Headers],[a]",
            "[#Headers],[#This Row],[a]",
            "[#Headers],[a]:[b]",
            "[#Headers],[a],[b]",
            "[#Bogus],[a]",
        ] {
            assert!(!single(s), "{s}");
        }
        assert!(matches!(struct_kind("[a b]"), StructKind::Column(n) if n == "a b"));
        assert!(matches!(struct_kind("a"), StructKind::Column(n) if n == "a"));
        assert!(matches!(struct_kind("[#Data],[a]"), StructKind::Multi));
    }

    fn def(t: &str) -> Expr {
        parse(t).unwrap()
    }

    #[test]
    fn array_class_call_is_not_wrapped() {
        assert_eq!(
            dyn_of("TYPE(LEN(MMULT(A1,{1})))"),
            "=TYPE(LEN(MMULT(A1,{1})))"
        );
        assert_eq!(
            dyn_of("TYPE(TEXT(MMULT(LEN(LAMBDA(p,ROW(p)/0)(A1)),{1}),\"0\"))"),
            "=TYPE(TEXT(MMULT(LEN(LAMBDA(p,@ROW(p)/0)(A1)),{1}),\"0\"))"
        );
        assert_eq!(dyn_of("N({1;2;3})"), "=N(@{1;2;3})");
    }

    #[test]
    fn let_result_is_not_an_undefined_name() {
        assert_eq!(
            dyn_of("INDEX(LET(x,A1:A3,x*2),2)"),
            "=INDEX(LET(x,A1:A3,@x*2),2)"
        );
    }

    #[test]
    fn name_ptg_info() {
        assert_eq!(name_def_info(&def("Sheet1!#REF!")), 0);
        assert!(name_def_can_multi(&def("Sheet1!#REF!")));
        assert!(!name_def_can_multi(&def("Sheet2!$A$2")));
        assert!(name_def_can_multi(&def("Sheet1:Sheet3!$A$2")));
        assert!(name_def_can_multi(&def("Sheet2!$A$2:$A$4")));
        assert!(!name_def_can_multi(&def("5")));
        assert_eq!(name_def_info(&def("5")), 4);
        assert_eq!(name_def_info(&def("1")), 0xc);
        assert_eq!(name_def_info(&def("0")), 0);
        assert_eq!(name_def_info(&def("1.5")), 0);
        assert_eq!(name_def_info(&def("70000")), 0);
        assert_eq!(name_def_info(&def("\"a\"")), 0);
        assert_eq!(name_def_info(&def("Sheet2!$A$2")), 0);
        assert_eq!(name_def_info(&def("Sheet1:Sheet3!$A$2")), 3);
        assert_eq!(name_def_info(&def("Sheet2!$A$2:$A$4")), 2);
        assert_eq!(name_def_info(&def("{5}")), 1);

        assert_eq!(name_def_info(&def("(Sheet2!$A$2)")), 3);
        assert_eq!(name_def_info(&def("Sheet2!$A$2:$A$4*1")), 3);
        assert_eq!(name_def_info(&def("NOW()")), 3);
        assert_eq!(name_def_info(&def("nRng")), 3);
    }

    #[test]
    fn name_first_ptg_one_dimensional() {
        assert!(name_def_1d(&def("Sheet2!$A$2:$A$4")).is_some());
        assert!(name_def_1d(&def("Sheet2!$A$2:$C$2")).is_some());
        assert!(name_def_1d(&def("Sheet2!$A:$A")).is_some());

        assert!(name_def_1d(&def("INDEX(Sheet2!$B$2:$B$11,{1;2;3})")).is_some());
        assert!(name_def_1d(&def("Sheet2!$A$2:$A$4*1")).is_some());
        assert!(!name_def_1d(&def("Sheet2!$A$2:$B$4")).is_some());
        assert!(!name_def_1d(&def("Sheet2!$A$2:$A$2")).is_some());
        assert!(!name_def_1d(&def("Sheet2!$A$2")).is_some());

        assert!(!name_def_1d(&def("Sheet2!$A2:A$4")).is_some());

        assert!(!name_def_1d(&def("(Sheet2!$A$2:$A$4,Sheet2!$B$2:$B$4)")).is_some());
        assert!(!name_def_1d(&def("nRng")).is_some());
    }

    #[test]
    fn array_constant_in_value_parameter() {
        assert_eq!(dyn_of("DISC({1,2},A5,A5,A5)"), "=DISC(@{1,2},A5,A5,A5)");
        assert_eq!(dyn_of("INDEX(A1:B3,1,1,A1:A3)"), "=INDEX(A1:B3,1,1,@A1:A3)");
        assert_eq!(dyn_of("INDEX(A1:B3,1,1,A:A)"), "=INDEX(A1:B3,1,1,@A:A)");
        assert_eq!(
            dyn_of("INDEX(A1:B3,1,1,{1;2;3})"),
            "=INDEX(A1:B3,1,1,@{1;2;3})"
        );
        assert_eq!(
            dyn_of("INDEX(A1:B3,1,1,OFFSET(A1,0,0,3,1))"),
            "=INDEX(A1:B3,1,1,@OFFSET(A1,0,0,3,1))"
        );
        assert_eq!(dyn_of("INDEX(A1:A3,B1)"), "=@INDEX(A1:A3,B1)");
    }
}
