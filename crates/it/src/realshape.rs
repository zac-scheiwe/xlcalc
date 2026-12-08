use xlcalc::Workbook;
use xlcalc_core::address::{CellAddr, Rect, SheetId};
use xlcalc_core::Value;
use xlcalc_model::workbook::CalcMode;

pub struct Lcg(pub u64);
impl Lcg {
    pub fn draw(&mut self) -> u64 {
        self.0 = self
            .0
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        self.0 >> 33
    }
}

pub struct Shape {
    pub wb: Workbook,
    pub orders: SheetId,
    pub report: SheetId,
    pub calc: SheetId,
}

fn a(s: SheetId, row: u32, col: u32) -> CellAddr {
    CellAddr::new(s, row, col)
}

pub const REGIONS: [&str; 8] = [
    "North", "South", "East", "West", "Central", "Nordic", "Iberia", "Pacific",
];
pub const CUSTOMERS: u32 = 400;
pub const PRODUCTS: u32 = 150;

pub fn build(rows: u32) -> Shape {
    let t0 = std::time::Instant::now();
    let phase = |what: &str| {
        if std::env::var_os("REALSHAPE_PHASES").is_some() {
            println!("    [{:>9.1} ms] {what}", t0.elapsed().as_secs_f64() * 1e3);
        }
    };
    let mut wb = Workbook::new();
    let orders = wb.model().sheet_at(0).id;
    wb.rename_sheet(orders, "Orders").unwrap();
    let customers = wb.add_sheet("Customers").unwrap();
    let products = wb.add_sheet("Products").unwrap();
    let report = wb.add_sheet("Report").unwrap();
    let calc = wb.add_sheet("Calc").unwrap();
    wb.set_mode(CalcMode::Manual);
    if let Some(n) = std::env::var("SCALE_THREADS")
        .ok()
        .and_then(|v| v.parse().ok())
    {
        wb.settings_edit(|e| e.set_threads(n));
    }
    let mut g = Lcg(2026);

    for (c, h) in ["CustID", "Name", "Region", "Tier"].iter().enumerate() {
        wb.set_input(a(customers, 0, c as u32), h).unwrap();
    }
    for r in 0..CUSTOMERS {
        wb.set_value(a(customers, r + 1, 0), Value::Number((1000 + r) as f64));
        wb.set_value(
            a(customers, r + 1, 1),
            Value::from(format!("Customer {r}").as_str()),
        );
        wb.set_value(
            a(customers, r + 1, 2),
            Value::from(REGIONS[(g.draw() % REGIONS.len() as u64) as usize]),
        );
        wb.set_value(
            a(customers, r + 1, 3),
            Value::Number((g.draw() % 3 + 1) as f64),
        );
    }
    for (c, h) in ["ProdID", "Product", "Price", "Category"]
        .iter()
        .enumerate()
    {
        wb.set_input(a(products, 0, c as u32), h).unwrap();
    }
    for r in 0..PRODUCTS {
        wb.set_value(a(products, r + 1, 0), Value::Number((5000 + r) as f64));
        wb.set_value(
            a(products, r + 1, 1),
            Value::from(format!("Product {r}").as_str()),
        );
        wb.set_value(
            a(products, r + 1, 2),
            Value::Number((g.draw() % 20_000) as f64 / 100.0 + 1.0),
        );
        wb.set_value(
            a(products, r + 1, 3),
            Value::from(format!("Cat{}", g.draw() % 12).as_str()),
        );
    }

    phase("lookup tables");

    wb.set_value(a(report, 0, 0), Value::Number(0.2));
    wb.set_value(a(report, 1, 0), Value::Number(100.0));
    wb.define_name("TaxRate", "=Report!$A$1", None).unwrap();
    wb.define_name("BigOrder", "=Report!$A$2", None).unwrap();
    wb.define_name("CustTable", "=Customers!$A$2:$D$401", None)
        .unwrap();

    let heads = [
        "OrderID", "Date", "CustID", "ProdID", "Qty", "Price", "Region", "Total", "Status",
        "Month", "Balance", "Name",
    ];
    for (c, h) in heads.iter().enumerate() {
        wb.set_input(a(orders, 0, c as u32), h).unwrap();
    }
    for r in 1..=rows {
        let n = r + 1;
        wb.set_value(a(orders, r, 0), Value::Number(r as f64));
        wb.set_value(
            a(orders, r, 1),
            Value::Number(45_292.0 + (g.draw() % 365) as f64),
        );
        wb.set_value(
            a(orders, r, 2),
            Value::Number((1000 + g.draw() % CUSTOMERS as u64) as f64),
        );
        wb.set_value(
            a(orders, r, 3),
            Value::Number((5000 + g.draw() % PRODUCTS as u64) as f64),
        );
        wb.set_value(a(orders, r, 4), Value::Number((g.draw() % 20 + 1) as f64));
        wb.set_formula(
            a(orders, r, 5),
            &format!("=INDEX(Products!$C$2:$C$151,MATCH(D{n},Products!$A$2:$A$151,0))"),
        )
        .unwrap();
        wb.set_formula(
            a(orders, r, 6),
            &format!("=XLOOKUP(C{n},Customers!$A$2:$A$401,Customers!$C$2:$C$401,\"?\")"),
        )
        .unwrap();
        wb.set_formula(a(orders, r, 7), &format!("=ROUND(E{n}*F{n}*(1+TaxRate),2)"))
            .unwrap();
        wb.set_formula(
            a(orders, r, 8),
            &format!(
                "=IFERROR(IF(H{n}>BigOrder,\"big\",IF(WEEKDAY(B{n},2)>5,\"weekend\",\"std\")),\"err\")"
            ),
        )
        .unwrap();
        wb.set_formula(a(orders, r, 9), &format!("=TEXT(B{n},\"yyyy-mm\")"))
            .unwrap();
        let prev = if r == 1 {
            "0".to_string()
        } else {
            format!("K{}", n - 1)
        };
        wb.set_formula(a(orders, r, 10), &format!("={prev}+H{n}"))
            .unwrap();
        wb.set_formula(
            a(orders, r, 11),
            &format!("=VLOOKUP(C{n},CustTable,2,FALSE)"),
        )
        .unwrap();
    }
    phase("order rows");
    wb.add_table("Orders", orders, Rect::new(0, 0, rows, 11))
        .unwrap();

    phase("add_table");

    for (i, reg) in REGIONS.iter().enumerate() {
        wb.set_value(a(report, 4 + i as u32, 0), Value::from(*reg));
    }
    for m in 0..12u32 {
        wb.set_value(
            a(report, 3, 1 + m),
            Value::from(format!("2024-{:02}", m + 1).as_str()),
        );
    }
    for i in 0..REGIONS.len() as u32 {
        let r = 4 + i;
        for m in 0..12u32 {
            let col = (b'B' + m as u8) as char;
            wb.set_formula(
                a(report, r, 1 + m),
                &format!(
                    "=SUMIFS(Orders[Total],Orders[Region],$A{},Orders[Month],{col}$4)",
                    r + 1
                ),
            )
            .unwrap();
        }
        wb.set_formula(
            a(report, r, 14),
            &format!(
                "=COUNTIFS(Orders[Region],$A{},Orders[Status],\"big\")",
                r + 1
            ),
        )
        .unwrap();
        wb.set_formula(a(report, r, 15), &format!("=SUM(B{0}:M{0})", r + 1))
            .unwrap();
    }
    wb.set_formula(a(report, 13, 0), "=SUM(Orders[Total])")
        .unwrap();
    wb.set_formula(a(report, 14, 0), "=AVERAGE(Orders[Qty])")
        .unwrap();
    wb.set_formula(a(report, 15, 0), "=COUNTIF(Orders[Status],\"weekend\")")
        .unwrap();
    for p in 0..PRODUCTS {
        let r = 20 + p;
        wb.set_value(a(report, r, 0), Value::Number((5000 + p) as f64));
        wb.set_formula(
            a(report, r, 1),
            &format!("=SUMIFS(Orders[Total],Orders[ProdID],$A{})", r + 1),
        )
        .unwrap();
        wb.set_formula(
            a(report, r, 2),
            &format!("=COUNTIFS(Orders[ProdID],$A{},Orders[Qty],\">=10\")", r + 1),
        )
        .unwrap();
        wb.set_formula(
            a(report, r, 3),
            &format!("=IFERROR(B{0}/SUM($B$21:$B${1}),0)", r + 1, 20 + PRODUCTS),
        )
        .unwrap();
        wb.set_formula(
            a(report, r, 4),
            &format!(
                "=VLOOKUP(A{},Products!$A$2:$B$151,2,FALSE)&\" (\"&TEXT(D{},\"0.0%\")&\")\"",
                r + 1,
                r + 1
            ),
        )
        .unwrap();
    }

    phase("report");

    wb.set_formula(
        a(calc, 0, 0),
        "=SORT(UNIQUE(FILTER(Orders[Region],Orders[Total]>BigOrder)))",
    )
    .unwrap();
    wb.set_formula(
        a(calc, 0, 2),
        "=SORT(FILTER(Orders[[OrderID]:[Total]],Orders[Status]=\"big\"),8,-1)",
    )
    .unwrap();
    wb.set_formula(a(calc, 0, 12), "=COUNTA(A1#)").unwrap();
    wb.set_formula(a(calc, 1, 12), "=SUM(INDEX(C1#,0,8))")
        .unwrap();
    wb.set_formula(
        a(calc, 2, 12),
        "=EOMONTH(MAX(Orders[Date]),0)-MIN(Orders[Date])",
    )
    .unwrap();
    phase("spills");
    Shape {
        wb,
        orders,
        report,
        calc,
    }
}
