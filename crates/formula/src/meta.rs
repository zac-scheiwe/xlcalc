use std::sync::LazyLock;

use rustc_hash::FxHashMap;

pub type FuncId = u16;

pub const FIELD_FN: &str = "\u{1}FIELD";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ParamClass {
    Value,

    Raw,

    Reference,
}

#[derive(Clone, Copy, Debug)]
pub struct FnMeta {
    pub name: &'static str,
    pub min_args: u8,
    pub max_args: u8,

    pub params: &'static str,

    pub check: Option<ArgCheck>,
}

pub type ArgCheck = fn(&[xlcalc_parser::ast::Expr]) -> Result<(), &'static str>;

fn pivot_pairs(a: &[xlcalc_parser::ast::Expr]) -> Result<(), &'static str> {
    if a.len() < 5 || a.len().is_multiple_of(2) {
        Ok(())
    } else {
        Err("field and item come in pairs")
    }
}

fn aggregate_form(a: &[xlcalc_parser::ast::Expr]) -> Result<(), &'static str> {
    if a.iter().skip(4).any(|e| !is_reference_expr(e)) {
        return Err("AGGREGATE reference arguments");
    }
    if let xlcalc_parser::ast::Expr::Number(n) = *a[0].unwrap_ws() {
        if (14.0..20.0).contains(&n) && a.len() > 4 {
            return Err("functions 14-19 take an array and k");
        }
    }
    Ok(())
}

impl FnMeta {
    pub const fn new(name: &'static str, min_args: u8, max_args: u8, params: &'static str) -> Self {
        FnMeta {
            name,
            min_args,
            max_args,
            params,
            check: None,
        }
    }

    const fn checked(mut self, f: ArgCheck) -> Self {
        self.check = Some(f);
        self
    }

    pub fn param_letter(&self, i: usize) -> u8 {
        param_letter(self.params, i)
    }

    pub fn volatile(&self) -> bool {
        volatile(self.name, &cls_of(self))
    }

    pub fn param_class(&self, i: usize) -> ParamClass {
        param_class(self.params, &cls_of(self), i)
    }
}

pub fn param_letter(params: &str, i: usize) -> u8 {
    let b = params.as_bytes();
    if b.is_empty() {
        b'V'
    } else {
        b[i.min(b.len() - 1)]
    }
}

pub fn volatile(name: &str, cls: &FnCls) -> bool {
    matches!(name, "GETPIVOTDATA" | "RTD") || volatile_record(cls)
}

pub fn volatile_record(cls: &FnCls) -> bool {
    cls.ftab.is_some_and(|f| f.attrs & 0x200 != 0)
}

fn is_ref_required_arg(cls: &FnCls, i: usize) -> bool {
    cls.flags.map(|e| {
        crate::legacy_classes::class_of_arg_mask(crate::legacy_classes::mask_in(e, i, usize::MAX))
    }) == Some(b'Q')
}

pub fn param_class(params: &str, cls: &FnCls, i: usize) -> ParamClass {
    if is_ref_required_arg(cls, i) {
        return ParamClass::Reference;
    }
    let b = params.as_bytes();
    if b.is_empty() {
        return ParamClass::Value;
    }
    match b[i.min(b.len() - 1)] {
        b'R' | b'E' | b'X' | b'M' => ParamClass::Raw,

        b'Q' if cls.flags.is_none() => ParamClass::Reference,
        _ => ParamClass::Value,
    }
}

pub mod fl {

    pub const IS_FN: u32 = 1;
    pub const TYPE: u32 = 2;
    pub const N: u32 = 4;
    pub const SUBTOTAL: u32 = 8;

    pub const PLAIN_EMPTY: u32 = 16;

    pub const LAM_BLANK: u32 = 32;

    pub const LAMBDA_ARR: u32 = 64;

    pub const GHOST: u32 = 128;
}

pub fn flags_of(name: &str) -> u32 {
    use fl::*;
    let mut f = 0;
    if matches!(
        name,
        "ISBLANK"
            | "ISERR"
            | "ISERROR"
            | "ISLOGICAL"
            | "ISNA"
            | "ISNONTEXT"
            | "ISNUMBER"
            | "ISTEXT"
    ) {
        f |= IS_FN;
    }
    match name {
        "TYPE" => f |= TYPE,
        "N" => f |= N,
        "SUBTOTAL" => f |= SUBTOTAL,
        _ => {}
    }
    if matches!(
        name,
        "SORT"
            | "VSTACK"
            | "HSTACK"
            | "UNIQUE"
            | "FILTER"
            | "CHOOSEROWS"
            | "CHOOSECOLS"
            | "MAP"
            | "TOCOL"
            | "TOROW"
    ) {
        f |= PLAIN_EMPTY;
    }
    if matches!(
        name,
        "SUM"
            | "MIN"
            | "MAX"
            | "AVERAGE"
            | "PRODUCT"
            | "LARGE"
            | "SMALL"
            | "MEDIAN"
            | "STDEV"
            | "STDEV.S"
            | "STDEV.P"
            | "STDEVP"
            | "VAR"
            | "VAR.S"
            | "VAR.P"
            | "VARP"
            | "SUMSQ"
            | "MODE"
            | "MODE.SNGL"
            | "GEOMEAN"
            | "HARMEAN"
            | "DEVSQ"
            | "AVEDEV"
            | "KURT"
            | "SKEW"
            | "MINA"
            | "MAXA"
            | "AVERAGEA"
            | "XOR"
            | "AND"
            | "OR"
    ) {
        f |= LAM_BLANK;
    }
    if matches!(name, "BYROW" | "BYCOL" | "MAP" | "REDUCE" | "SCAN") {
        f |= LAMBDA_ARR;
    }
    if matches!(
        name,
        "ROW" | "COLUMN" | "ROWS" | "COLUMNS" | "AREAS" | "OFFSET" | "CELL" | "ISREF"
    ) {
        f |= GHOST;
    }
    f
}

pub fn returns_ref(upper_name: &str) -> bool {
    crate::legacy_single::ftab(upper_name).is_some_and(|f| f.flags & 8 != 0)
}

pub fn returns_array(upper_name: &str) -> bool {
    crate::legacy_single::ftab(upper_name).is_none_or(|f| f.flags & 0x40 != 0)
}

pub fn can_be_called(e: &xlcalc_parser::ast::Expr) -> bool {
    crate::deep(|| {
        use xlcalc_parser::ast::Expr;
        match e.unwrap_ws() {
            Expr::Number(_)
            | Expr::Text(_)
            | Expr::Bool(_)
            | Expr::Array(_)
            | Expr::Unary {
                op: xlcalc_parser::ast::UnaryOp::Neg | xlcalc_parser::ast::UnaryOp::Plus,
                ..
            }
            | Expr::Percent(_) => false,
            Expr::Error(err) => *err == xlcalc_core::XlError::REF,
            Expr::DeadRef(_) | Expr::DeadTable { .. } => true,
            Expr::Binary { op, .. } => matches!(
                op,
                xlcalc_parser::ast::BinOp::Range
                    | xlcalc_parser::ast::BinOp::Intersect
                    | xlcalc_parser::ast::BinOp::Union
            ),
            Expr::Paren(x) => can_be_called(x),
            Expr::Func { name, .. } => {
                let up = xlcalc_parser::strip_prefixes(name).to_uppercase();
                up == "LAMBDA" || up == "LET" || returns_ref(&up) || lookup(&up).is_none()
            }
            _ => true,
        }
    })
}

pub fn is_reference_expr(e: &xlcalc_parser::ast::Expr) -> bool {
    crate::deep(|| {
        use xlcalc_parser::ast::{BinOp, Expr, UnaryOp};
        match e.unwrap_ws() {
            Expr::Ref { .. }
            | Expr::Name { .. }
            | Expr::StructRef { .. }
            | Expr::Spill(_)
            | Expr::Call { .. } => true,
            Expr::Unary {
                op: UnaryOp::Implicit,
                ..
            } => true,
            Expr::Error(xlcalc_core::XlError::REF) | Expr::DeadRef(_) | Expr::DeadTable { .. } => {
                true
            }

            Expr::Field { expr, .. } => {
                let mut b = expr.unwrap_ws();
                while let Expr::Field { expr, .. } | Expr::Unary { expr, .. } = b {
                    b = expr.unwrap_ws();
                }
                matches!(b, Expr::Ref { .. })
            }
            Expr::Paren(x) => is_reference_expr(x),
            Expr::Binary {
                op: BinOp::Range | BinOp::Intersect | BinOp::Union,
                ..
            } => true,
            Expr::Func { name, .. } => {
                let up = xlcalc_parser::strip_prefixes(name).to_uppercase();
                returns_ref(&up) || lookup(&up).is_none()
            }
            _ => false,
        }
    })
}

#[derive(Clone, Copy)]
pub struct FnCls {
    pub ftab: Option<&'static xlcalc_legacy_tables::legacy_ftab::Ftab>,
    pub flags: Option<&'static xlcalc_legacy_tables::legacy_arg_mask::ArgMask>,
}

impl FnCls {
    pub fn of_name(name: &str) -> FnCls {
        FnCls {
            ftab: crate::legacy_single::ftab(name),
            flags: crate::legacy_classes::entry(name),
        }
    }
}

struct Index {
    by_name: FxHashMap<&'static str, FuncId>,

    cls: Vec<FnCls>,
}

static INDEX: LazyLock<Index> = LazyLock::new(|| {
    let mut by_name = FxHashMap::default();
    for (i, d) in TABLE.iter().enumerate() {
        let prev = by_name.insert(d.name, i as FuncId);
        assert!(prev.is_none(), "function {} listed twice", d.name);
    }
    let cls = TABLE.iter().map(|d| FnCls::of_name(d.name)).collect();
    Index { by_name, cls }
});

pub fn cls_at(i: usize) -> FnCls {
    INDEX.cls[i]
}

pub fn cls_of(d: &FnMeta) -> FnCls {
    let at = std::ptr::from_ref(d) as usize;
    let r = TABLE.as_ptr_range();
    let (lo, hi) = (r.start as usize, r.end as usize);
    if at >= lo && at < hi {
        INDEX.cls[(at - lo) / std::mem::size_of::<FnMeta>()]
    } else {
        FnCls::of_name(d.name)
    }
}

pub fn lookup(upper_name: &str) -> Option<FuncId> {
    INDEX.by_name.get(upper_name).copied()
}

#[inline]
pub fn of(id: FuncId) -> &'static FnMeta {
    &TABLE[id as usize]
}

#[inline]
pub fn count() -> usize {
    TABLE.len()
}

pub fn arity(upper_name: &str) -> Option<(usize, usize)> {
    let d = of(lookup(upper_name)?);
    Some((usize::from(d.min_args), usize::from(d.max_args)))
}

#[derive(Clone, Copy, Debug)]
pub struct FunctionInfo {
    pub min_args: u8,
    pub max_args: u8,

    pub volatile: bool,
}

pub fn function_info(upper_name: &str) -> Option<FunctionInfo> {
    let d = of(lookup(upper_name)?);
    Some(FunctionInfo {
        min_args: d.min_args,
        max_args: d.max_args,
        volatile: volatile_record(&cls_of(d)),
    })
}

pub fn names() -> Vec<&'static str> {
    let mut v: Vec<_> = TABLE.iter().map(|d| d.name).collect();
    v.sort_unstable();
    v
}

pub const SHADOWING: &[&str] = &["SORT", "FILTER"];

pub const NAME_ONLY: &[&str] = &["GET.CELL", "EVALUATE"];

pub const MAIN_THREAD_FNS: &[&str] = &[
    "INDIRECT",
    "FORMULATEXT",
    "PHONETIC",
    "FLOOR.PRECISE",
    "FORECAST.ETS",
    "FORECAST.ETS.CONFINT",
    "FORECAST.ETS.SEASONALITY",
    "FORECAST.ETS.STAT",
    "GETPIVOTDATA",
    "CUBEVALUE",
    "CUBEMEMBER",
    "CUBEMEMBERPROPERTY",
    "CUBERANKEDMEMBER",
    "CUBEKPIMEMBER",
    "CUBESET",
    "CUBESETCOUNT",
    "CALL",
    "REGISTER.ID",
    "STOCKHISTORY",
    "TRANSLATE",
    "DETECTLANGUAGE",
    "PY",
    "COPILOT",
];

pub fn max_args(name: &str) -> Option<usize> {
    match name {
        "FORMAT.NUMBER" | "SET.PRINT.AREA" | "ZOOM" | "WINDOW.TITLE" => Some(1),
        "DISPLAY" => Some(9),
        "CELL.PROTECTION" => Some(2),
        _ => None,
    }
}

pub const XLM_ONLY: &[&str] = &[
    "CALL",
    "ANCHORARRAY",
    "ABSREF",
    "ACTIVATE",
    "ACTIVATE.NEXT",
    "ACTIVATE.PREV",
    "ACTIVE.CELL",
    "ADD.ARROW",
    "ADD.BAR",
    "ADD.CHART.AUTOFORMAT",
    "ADD.COMMAND",
    "ADD.LIST.ITEM",
    "ADD.MENU",
    "ADD.OVERLAY",
    "ADD.TOOLBAR",
    "ADDIN.MANAGER",
    "ALERT",
    "ALIGNMENT",
    "APP.ACTIVATE",
    "APP.ACTIVATE.MICROSOFT",
    "APP.MAXIMIZE",
    "APP.MINIMIZE",
    "APP.MOVE",
    "APP.RESTORE",
    "APP.SIZE",
    "APP.TITLE",
    "APPLY.NAMES",
    "APPLY.STYLE",
    "ARGUMENT",
    "ARRANGE.ALL",
    "ASSIGN.TO.OBJECT",
    "ASSIGN.TO.TOOL",
    "ATTACH.TEXT",
    "ATTACH.TOOLBARS",
    "AUTO.OUTLINE",
    "AXES",
    "BEEP",
    "BORDER",
    "BREAK",
    "BRING.TO.FRONT",
    "CALCULATE.DOCUMENT",
    "CALCULATE.NOW",
    "CALCULATION",
    "CALLER",
    "CANCEL.COPY",
    "CANCEL.KEY",
    "CELL.PROTECTION",
    "CHANGE.LINK",
    "CHART.ADD.DATA",
    "CHART.TREND",
    "CHECK.COMMAND",
    "CHECKBOX.PROPERTIES",
    "CLEAR",
    "CLEAR.OUTLINE",
    "CLOSE",
    "CLOSE.ALL",
    "COLOR.PALETTE",
    "COLUMN.WIDTH",
    "COMBINATION",
    "CONSOLIDATE",
    "CONSTRAIN.NUMERIC",
    "COPY",
    "COPY.CHART",
    "COPY.PICTURE",
    "COPY.TOOL",
    "CREATE.NAMES",
    "CREATE.OBJECT",
    "CREATE.PUBLISHER",
    "CUSTOM.REPEAT",
    "CUSTOM.UNDO",
    "CUSTOMIZE.TOOLBAR",
    "CUT",
    "DATA.DELETE",
    "DATA.FIND",
    "DATA.FIND.NEXT",
    "DATA.FIND.PREV",
    "DATA.FORM",
    "DATA.LABEL",
    "DATA.SERIES",
    "DEFINE.NAME",
    "DEFINE.STYLE",
    "DELETE.ARROW",
    "DELETE.BAR",
    "DELETE.CHART.AUTOFORMAT",
    "DELETE.COMMAND",
    "DELETE.FORMAT",
    "DELETE.MENU",
    "DELETE.NAME",
    "DELETE.OVERLAY",
    "DELETE.STYLE",
    "DELETE.TOOL",
    "DELETE.TOOLBAR",
    "DEMOTE",
    "DIALOG.BOX",
    "DIRECTORY",
    "DISABLE.INPUT",
    "DISPLAY",
    "DOCUMENTS",
    "DUPLICATE",
    "ECHO",
    "EDIT.COLOR",
    "EDIT.DELETE",
    "EDIT.OBJECT",
    "EDIT.REPEAT",
    "EDIT.SERIES",
    "EDITBOX.PROPERTIES",
    "ELSE",
    "ELSE.IF",
    "ENABLE.COMMAND",
    "ENABLE.OBJECT",
    "ENABLE.TIPWIZARD",
    "END.IF",
    "ENTER.DATA",
    "ERROR",
    "ERRORBAR.X",
    "ERRORBAR.Y",
    "EVALUATE",
    "EXEC",
    "EXECUTE",
    "EXTEND.POLYGON",
    "EXTRACT",
    "FCLOSE",
    "FILE.CLOSE",
    "FILE.DELETE",
    "FILES",
    "FILL.AUTO",
    "FILL.DOWN",
    "FILL.GROUP",
    "FILL.LEFT",
    "FILL.RIGHT",
    "FILL.UP",
    "FILTER.ADVANCED",
    "FILTER.SHOW.ALL",
    "FIND.FILE",
    "FONT",
    "FONT.PROPERTIES",
    "FOPEN",
    "FOR",
    "FOR.CELL",
    "FORMAT.AUTO",
    "FORMAT.CHART",
    "FORMAT.CHARTTYPE",
    "FORMAT.FONT",
    "FORMAT.LEGEND",
    "FORMAT.MAIN",
    "FORMAT.MOVE",
    "FORMAT.NUMBER",
    "FORMAT.OVERLAY",
    "FORMAT.SHAPE",
    "FORMAT.SIZE",
    "FORMAT.TEXT",
    "FORMULA",
    "FORMULA.ARRAY",
    "FORMULA.CONVERT",
    "FORMULA.FILL",
    "FORMULA.FIND",
    "FORMULA.FIND.NEXT",
    "FORMULA.FIND.PREV",
    "FORMULA.GOTO",
    "FORMULA.REPLACE",
    "FPOS",
    "FREAD",
    "FREADLN",
    "FREEZE.PANES",
    "FSIZE",
    "FULL",
    "FULL.SCREEN",
    "FUNCTION.WIZARD",
    "FWRITE",
    "FWRITELN",
    "GALLERY.3D.AREA",
    "GALLERY.3D.BAR",
    "GALLERY.3D.COLUMN",
    "GALLERY.3D.LINE",
    "GALLERY.3D.PIE",
    "GALLERY.3D.SURFACE",
    "GALLERY.AREA",
    "GALLERY.BAR",
    "GALLERY.COLUMN",
    "GALLERY.CUSTOM",
    "GALLERY.DOUGHNUT",
    "GALLERY.LINE",
    "GALLERY.PIE",
    "GALLERY.RADAR",
    "GALLERY.SCATTER",
    "GET.BAR",
    "GET.CELL",
    "GET.CHART.ITEM",
    "GET.DEF",
    "GET.DOCUMENT",
    "GET.FORMULA",
    "GET.LINK.INFO",
    "GET.NAME",
    "GET.NOTE",
    "GET.OBJECT",
    "GET.PIVOT.FIELD",
    "GET.PIVOT.ITEM",
    "GET.PIVOT.TABLE",
    "GET.TOOL",
    "GET.TOOLBAR",
    "GET.WINDOW",
    "GET.WORKBOOK",
    "GET.WORKSPACE",
    "GOAL.SEEK",
    "GOTO",
    "GRIDLINES",
    "HALT",
    "HELP",
    "HIDE",
    "HIDE.DIALOG",
    "HIDE.OBJECT",
    "HLINE",
    "HPAGE",
    "HSCROLL",
    "INITIATE",
    "INPUT",
    "INSERT",
    "INSERT.OBJECT",
    "INSERT.PICTURE",
    "INSERT.TITLE",
    "JUSTIFY",
    "LABEL.PROPERTIES",
    "LAST.ERROR",
    "LAYOUT",
    "LEGEND",
    "LINE.PRINT",
    "LINK.COMBO",
    "LINK.FORMAT",
    "LINKS",
    "LIST.NAMES",
    "LISTBOX.PROPERTIES",
    "MACRO.OPTIONS",
    "MAIL.ADD.MAILER",
    "MAIL.DELETE.MAILER",
    "MAIL.FORWARD",
    "MAIL.LOGOFF",
    "MAIL.LOGON",
    "MAIL.NEXT.LETTER",
    "MAIL.REPLY",
    "MAIL.REPLY.ALL",
    "MAIL.SEND.MAILER",
    "MAIN.CHART",
    "MAIN.CHART.TYPE",
    "MERGE.STYLES",
    "MESSAGE",
    "MOVE",
    "MOVE.TOOL",
    "NAMES",
    "NEW",
    "NEW.WINDOW",
    "NEXT",
    "NOTE",
    "OBJECT.PROPERTIES",
    "OBJECT.PROTECTION",
    "ON.DATA",
    "ON.DOUBLECLICK",
    "ON.ENTRY",
    "ON.KEY",
    "ON.RECALC",
    "ON.SHEET",
    "ON.TIME",
    "ON.WINDOW",
    "OPEN",
    "OPEN.LINKS",
    "OPEN.MAIL",
    "OPEN.TEXT",
    "OPTIONS.CALCULATION",
    "OPTIONS.CHART",
    "OPTIONS.EDIT",
    "OPTIONS.GENERAL",
    "OPTIONS.LISTS.ADD",
    "OPTIONS.LISTS.DELETE",
    "OPTIONS.ME",
    "OPTIONS.SAVE",
    "OPTIONS.TRANSITION",
    "OPTIONS.VIEW",
    "OUTLINE",
    "OVERLAY",
    "PAGE.SETUP",
    "PARSE",
    "PASTE",
    "PASTE.LINK",
    "PASTE.PICTURE",
    "PASTE.PICTURE.LINK",
    "PASTE.SPECIAL",
    "PASTE.TOOL",
    "PATTERNS",
    "PAUSE",
    "PIVOT.ADD.DATA",
    "PIVOT.ADD.FIELDS",
    "PIVOT.FIELD",
    "PIVOT.FIELD.GROUP",
    "PIVOT.FIELD.PROPERTIES",
    "PIVOT.FIELD.UNGROUP",
    "PIVOT.ITEM",
    "PIVOT.ITEM.PROPERTIES",
    "PIVOT.SHOW.PAGES",
    "PIVOT.TABLE.CHART",
    "PLACEMENT",
    "POKE",
    "PRECISION",
    "PREFERRED",
    "PRESS.TOOL",
    "PRINT",
    "PRINT.PREVIEW",
    "PRINTER.SETUP",
    "PROMOTE",
    "PROTECT.DOCUMENT",
    "PROTECT.REVISIONS",
    "PUSHBUTTON.PROPERTIES",
    "QUIT",
    "REFTEXT",
    "REGISTER",
    "REGISTER.ID",
    "RELREF",
    "REMOVE.LIST.ITEM",
    "REMOVE.PAGE.BREAK",
    "RENAME.COMMAND",
    "REPLACE.FONT",
    "REQUEST",
    "RESET.TOOLBAR",
    "RESTART",
    "RESULT",
    "RESUME",
    "RETURN",
    "ROW.HEIGHT",
    "RUN",
    "SAVE",
    "SAVE.AS",
    "SORT",
    "FILTER",
    "SAVE.TOOLBAR",
    "SAVE.WORKBOOK",
    "SAVE.WORKSPACE",
    "SCALE",
    "SCENARIO.ADD",
    "SCENARIO.CELLS",
    "SCENARIO.DELETE",
    "SCENARIO.GET",
    "SCENARIO.SHOW",
    "SCENARIO.SHOW.NEXT",
    "SCENARIO.SUMMARY",
    "SCROLLBAR.PROPERTIES",
    "SELECT",
    "SELECT.ALL",
    "SELECT.CHART",
    "SELECT.END",
    "SELECT.LAST.CELL",
    "SELECT.LIST.ITEM",
    "SELECT.PLOT.AREA",
    "SELECTION",
    "SEND.KEYS",
    "SEND.TO.BACK",
    "SERIES.AXES",
    "SERIES.ORDER",
    "SERIES.X",
    "SERIES.Y",
    "SET.CONTROL.VALUE",
    "SET.CRITERIA",
    "SET.DATABASE",
    "SET.DIALOG.DEFAULT",
    "SET.EXTRACT",
    "SET.LIST.ITEM",
    "SET.NAME",
    "SET.PAGE.BREAK",
    "SET.PREFERRED",
    "SET.PRINT.AREA",
    "SET.PRINT.TITLES",
    "SET.UPDATE.STATUS",
    "SET.VALUE",
    "SHEET.BACKGROUND",
    "SHOW.ACTIVE.CELL",
    "SHOW.BAR",
    "SHOW.CLIPBOARD",
    "SHOW.DETAIL",
    "SHOW.DIALOG",
    "SHOW.INFO",
    "SHOW.LEVELS",
    "SHOW.TOOLBAR",
    "SIZE",
    "SPELLING.CHECK",
    "SPLIT",
    "STANDARD.FONT",
    "STANDARD.WIDTH",
    "STEP",
    "STYLE",
    "TERMINATE",
    "TEXT.BOX",
    "TEXTREF",
    "TRACER.DISPLAY",
    "TRACER.ERROR",
    "TRACER.NAVIGATE",
    "UNDO",
    "UNGROUP",
    "UNHIDE",
    "UNLOCKED.NEXT",
    "UNLOCKED.PREV",
    "UNREGISTER",
    "UPDATE.LINK",
    "VIEW.3D",
    "VIEW.DEFINE",
    "VIEW.DELETE",
    "VIEW.SHOW",
    "VLINE",
    "VOLATILE",
    "VPAGE",
    "VSCROLL",
    "WAIT",
    "WHILE",
    "WINDOW.MAXIMIZE",
    "WINDOW.MINIMIZE",
    "WINDOW.MOVE",
    "WINDOW.RESTORE",
    "WINDOW.SIZE",
    "WINDOW.TITLE",
    "WINDOWS",
    "WORKBOOK.ACTIVATE",
    "WORKBOOK.ADD",
    "WORKBOOK.COPY",
    "WORKBOOK.DELETE",
    "WORKBOOK.HIDE",
    "WORKBOOK.INSERT",
    "WORKBOOK.MOVE",
    "WORKBOOK.NAME",
    "WORKBOOK.NEW",
    "WORKBOOK.OPTIONS",
    "WORKBOOK.PROTECT",
    "WORKBOOK.SCROLL",
    "WORKBOOK.SELECT",
    "WORKBOOK.TAB.SPLIT",
    "WORKBOOK.UNHIDE",
    "WORKSPACE",
    "ZOOM",
];

pub const REF_FUNCTIONS: &[&str] = &[
    "TEXTREF",
    "REFTEXT",
    "ABSREF",
    "RELREF",
    "DEREF",
    "SELECTION",
    "ACTIVE.CELL",
];

pub static TABLE: &[FnMeta] = &[
    FnMeta::new("SUM", 1, 255, "R"),
    FnMeta::new("PRODUCT", 1, 255, "R"),
    FnMeta::new("SUMSQ", 1, 255, "R"),
    FnMeta::new("SUMPRODUCT", 1, 255, "R"),
    FnMeta::new("GCD", 1, 255, "R"),
    FnMeta::new("LCM", 1, 255, "R"),
    FnMeta::new("ABS", 1, 1, ""),
    FnMeta::new("SIGN", 1, 1, ""),
    FnMeta::new("INT", 1, 1, ""),
    FnMeta::new("TRUNC", 1, 2, ""),
    FnMeta::new("ROUND", 2, 2, ""),
    FnMeta::new("ROUNDUP", 2, 2, ""),
    FnMeta::new("ROUNDDOWN", 2, 2, ""),
    FnMeta::new("MROUND", 2, 2, "R"),
    FnMeta::new("CEILING", 2, 2, ""),
    FnMeta::new("FLOOR", 2, 2, ""),
    FnMeta::new("CEILING.MATH", 1, 3, "VVV"),
    FnMeta::new("FLOOR.MATH", 1, 3, "VVV"),
    FnMeta::new("CEILING.PRECISE", 1, 2, "VV"),
    FnMeta::new("FLOOR.PRECISE", 1, 2, "VV"),
    FnMeta::new("ISO.CEILING", 1, 2, "VV"),
    FnMeta::new("EVEN", 1, 1, ""),
    FnMeta::new("ODD", 1, 1, ""),
    FnMeta::new("MOD", 2, 2, ""),
    FnMeta::new("QUOTIENT", 2, 2, "R"),
    FnMeta::new("POWER", 2, 2, ""),
    FnMeta::new("SQRT", 1, 1, ""),
    FnMeta::new("SQRTPI", 1, 1, "R"),
    FnMeta::new("EXP", 1, 1, ""),
    FnMeta::new("LN", 1, 1, ""),
    FnMeta::new("LOG10", 1, 1, ""),
    FnMeta::new("LOG", 1, 2, ""),
    FnMeta::new("PI", 0, 0, ""),
    FnMeta::new("FACT", 1, 1, ""),
    FnMeta::new("FACTDOUBLE", 1, 1, "R"),
    FnMeta::new("COMBIN", 2, 2, ""),
    FnMeta::new("PERMUT", 2, 2, ""),
    FnMeta::new("SIN", 1, 1, ""),
    FnMeta::new("COS", 1, 1, ""),
    FnMeta::new("TAN", 1, 1, ""),
    FnMeta::new("ASIN", 1, 1, ""),
    FnMeta::new("ACOS", 1, 1, ""),
    FnMeta::new("ATAN", 1, 1, ""),
    FnMeta::new("ATAN2", 2, 2, ""),
    FnMeta::new("SINH", 1, 1, ""),
    FnMeta::new("COSH", 1, 1, ""),
    FnMeta::new("TANH", 1, 1, ""),
    FnMeta::new("ASINH", 1, 1, ""),
    FnMeta::new("ACOSH", 1, 1, ""),
    FnMeta::new("ATANH", 1, 1, ""),
    FnMeta::new("DEGREES", 1, 1, ""),
    FnMeta::new("RADIANS", 1, 1, ""),
    FnMeta::new("RAND", 0, 0, ""),
    FnMeta::new("RANDBETWEEN", 2, 2, "R"),
    FnMeta::new("COUNT", 1, 255, "R"),
    FnMeta::new("COUNTA", 1, 255, "R"),
    FnMeta::new("COUNTBLANK", 1, 1, "R"),
    FnMeta::new("AVERAGE", 1, 255, "R"),
    FnMeta::new("AVERAGEA", 1, 255, "R"),
    FnMeta::new("MIN", 1, 255, "R"),
    FnMeta::new("MAX", 1, 255, "R"),
    FnMeta::new("MINA", 1, 255, "R"),
    FnMeta::new("MAXA", 1, 255, "R"),
    FnMeta::new("MEDIAN", 1, 255, "R"),
    FnMeta::new("VAR.S", 1, 254, "R"),
    FnMeta::new("VAR", 1, 255, "R"),
    FnMeta::new("VAR.P", 1, 254, "R"),
    FnMeta::new("VARP", 1, 255, "R"),
    FnMeta::new("VARA", 1, 255, "R"),
    FnMeta::new("VARPA", 1, 255, "R"),
    FnMeta::new("STDEV.S", 1, 254, "R"),
    FnMeta::new("STDEV", 1, 255, "R"),
    FnMeta::new("STDEV.P", 1, 254, "R"),
    FnMeta::new("STDEVP", 1, 255, "R"),
    FnMeta::new("STDEVA", 1, 255, "R"),
    FnMeta::new("STDEVPA", 1, 255, "R"),
    FnMeta::new("DEVSQ", 1, 255, "R"),
    FnMeta::new("AVEDEV", 1, 255, "R"),
    FnMeta::new("GEOMEAN", 1, 255, "R"),
    FnMeta::new("HARMEAN", 1, 255, "R"),
    FnMeta::new("LARGE", 2, 2, "XV"),
    FnMeta::new("SMALL", 2, 2, "XV"),
    FnMeta::new("IF", 2, 3, "R"),
    FnMeta::new("IFS", 2, 254, "R"),
    FnMeta::new("IFERROR", 2, 2, "R"),
    FnMeta::new("IFNA", 2, 2, "R"),
    FnMeta::new("SWITCH", 3, 254, "R"),
    FnMeta::new("AND", 1, 255, "R"),
    FnMeta::new("OR", 1, 255, "R"),
    FnMeta::new("XOR", 1, 254, "R"),
    FnMeta::new("NOT", 1, 1, ""),
    FnMeta::new("TRUE", 0, 0, ""),
    FnMeta::new("FALSE", 0, 0, ""),
    FnMeta::new("GET.CELL", 1, 2, "R"),
    FnMeta::new("EVALUATE", 1, 1, "R"),
    FnMeta::new("TEXTREF", 1, 2, "V"),
    FnMeta::new("REFTEXT", 1, 2, "QV"),
    FnMeta::new("ABSREF", 2, 2, "VQ"),
    FnMeta::new("RELREF", 2, 2, "Q"),
    FnMeta::new("DEREF", 1, 1, "Q"),
    FnMeta::new("SELECTION", 0, 0, "V"),
    FnMeta::new("ACTIVE.CELL", 0, 0, "V"),
    FnMeta::new("\u{1}TABLE", 0, 5, "R"),
    FnMeta::new("ISBLANK", 1, 1, ""),
    FnMeta::new("ISNUMBER", 1, 1, ""),
    FnMeta::new("ISTEXT", 1, 1, ""),
    FnMeta::new("ISNONTEXT", 1, 1, ""),
    FnMeta::new("ISLOGICAL", 1, 1, ""),
    FnMeta::new("ISERROR", 1, 1, ""),
    FnMeta::new("ISERR", 1, 1, ""),
    FnMeta::new("ISNA", 1, 1, ""),
    FnMeta::new("ISEVEN", 1, 1, "R"),
    FnMeta::new("ISODD", 1, 1, "R"),
    FnMeta::new("ISREF", 1, 1, "R"),
    FnMeta::new("ISFORMULA", 1, 1, "R"),
    FnMeta::new("\u{1}FIELD", 2, 3, "RRR"),
    FnMeta::new("NA", 0, 0, ""),
    FnMeta::new("ERROR.TYPE", 1, 1, ""),
    FnMeta::new("N", 1, 1, "R"),
    FnMeta::new("TYPE", 1, 1, "R"),
    FnMeta::new("SHEET", 0, 1, "R"),
    FnMeta::new("SHEETS", 0, 1, "R"),
    FnMeta::new("CELL", 1, 2, "VR"),
    FnMeta::new("INFO", 1, 1, ""),
    FnMeta::new("SINGLE", 1, 1, ""),
    FnMeta::new("WEBSERVICE", 1, 1, ""),
    FnMeta::new("CUBEVALUE", 1, 255, "VR"),
    FnMeta::new("CUBEMEMBER", 2, 3, "VRV"),
    FnMeta::new("CUBEKPIMEMBER", 3, 4, ""),
    FnMeta::new("CUBEMEMBERPROPERTY", 3, 3, ""),
    FnMeta::new("CUBERANKEDMEMBER", 3, 4, ""),
    FnMeta::new("CUBESET", 2, 5, "VRV"),
    FnMeta::new("CUBESETCOUNT", 1, 1, ""),
    FnMeta::new("RTD", 3, 255, ""),
    FnMeta::new("FIELDVALUE", 2, 2, ""),
    FnMeta::new("STOCKHISTORY", 2, 254, ""),
    FnMeta::new("IMAGE", 1, 5, ""),
    FnMeta::new("GETPIVOTDATA", 2, 255, "R").checked(pivot_pairs),
    FnMeta::new("PHONETIC", 1, 1, "R"),
    FnMeta::new("LEN", 1, 1, ""),
    FnMeta::new("LEFT", 1, 2, ""),
    FnMeta::new("RIGHT", 1, 2, ""),
    FnMeta::new("MID", 3, 3, ""),
    FnMeta::new("UPPER", 1, 1, ""),
    FnMeta::new("LOWER", 1, 1, ""),
    FnMeta::new("PROPER", 1, 1, ""),
    FnMeta::new("TRIM", 1, 1, ""),
    FnMeta::new("CLEAN", 1, 1, ""),
    FnMeta::new("CONCATENATE", 1, 255, ""),
    FnMeta::new("CONCAT", 1, 254, "R"),
    FnMeta::new("TEXTJOIN", 3, 254, "RVR"),
    FnMeta::new("REPT", 2, 2, ""),
    FnMeta::new("EXACT", 2, 2, ""),
    FnMeta::new("SUBSTITUTE", 3, 4, ""),
    FnMeta::new("REPLACE", 4, 4, ""),
    FnMeta::new("FIND", 2, 3, ""),
    FnMeta::new("SEARCH", 2, 3, ""),
    FnMeta::new("VALUE", 1, 1, ""),
    FnMeta::new("NUMBERVALUE", 1, 3, ""),
    FnMeta::new("CHAR", 1, 1, ""),
    FnMeta::new("CODE", 1, 1, ""),
    FnMeta::new("UNICHAR", 1, 1, ""),
    FnMeta::new("UNICODE", 1, 1, ""),
    FnMeta::new("ASC", 1, 1, ""),
    FnMeta::new("DBCS", 1, 1, ""),
    FnMeta::new("ENCODEURL", 1, 1, ""),
    FnMeta::new("HYPERLINK", 1, 2, ""),
    FnMeta::new("THAINUMSOUND", 1, 1, ""),
    FnMeta::new("THAINUMSTRING", 1, 1, ""),
    FnMeta::new("ROUNDBAHTDOWN", 1, 1, ""),
    FnMeta::new("ROUNDBAHTUP", 1, 1, ""),
    FnMeta::new("THAIDAYOFWEEK", 1, 1, ""),
    FnMeta::new("THAIMONTHOFYEAR", 1, 1, ""),
    FnMeta::new("THAIYEAR", 1, 1, ""),
    FnMeta::new("THAIDIGIT", 1, 1, ""),
    FnMeta::new("ISTHAIDIGIT", 1, 1, ""),
    FnMeta::new("THAISTRINGLENGTH", 1, 1, ""),
    FnMeta::new("DATESTRING", 1, 1, ""),
    FnMeta::new("NUMBERSTRING", 2, 2, ""),
    FnMeta::new("T", 1, 1, "R"),
    FnMeta::new("ROW", 0, 1, "R"),
    FnMeta::new("COLUMN", 0, 1, "R"),
    FnMeta::new("ROWS", 1, 1, "R"),
    FnMeta::new("COLUMNS", 1, 1, "R"),
    FnMeta::new("AREAS", 1, 1, "R"),
    FnMeta::new("INDEX", 2, 4, "RVVV"),
    FnMeta::new("MATCH", 2, 3, "RRR"),
    FnMeta::new("VLOOKUP", 3, 4, "RRRR"),
    FnMeta::new("HLOOKUP", 3, 4, "RRRR"),
    FnMeta::new("CHOOSE", 2, 255, "R"),
    FnMeta::new("OFFSET", 3, 5, "RRRRR"),
    FnMeta::new("INDIRECT", 1, 2, "RR"),
    FnMeta::new("ADDRESS", 2, 5, "VVVVV"),
    FnMeta::new("TRANSPOSE", 1, 1, "R"),
    FnMeta::new("DATE", 3, 3, ""),
    FnMeta::new("TIME", 3, 3, ""),
    FnMeta::new("YEAR", 1, 1, ""),
    FnMeta::new("MONTH", 1, 1, ""),
    FnMeta::new("DAY", 1, 1, ""),
    FnMeta::new("HOUR", 1, 1, ""),
    FnMeta::new("MINUTE", 1, 1, ""),
    FnMeta::new("SECOND", 1, 1, ""),
    FnMeta::new("WEEKDAY", 1, 2, ""),
    FnMeta::new("DATEVALUE", 1, 1, ""),
    FnMeta::new("TIMEVALUE", 1, 1, ""),
    FnMeta::new("EDATE", 2, 2, "R"),
    FnMeta::new("EOMONTH", 2, 2, "R"),
    FnMeta::new("DAYS", 2, 2, ""),
    FnMeta::new("TODAY", 0, 0, ""),
    FnMeta::new("NOW", 0, 0, ""),
    FnMeta::new("SEQUENCE", 1, 4, "VVVV"),
    FnMeta::new("RANDARRAY", 0, 5, "VVVVV"),
    FnMeta::new("ISOMITTED", 1, 1, "R"),
    FnMeta::new("MAP", 2, 254, "R"),
    FnMeta::new("REDUCE", 3, 3, "R"),
    FnMeta::new("SCAN", 3, 3, "R"),
    FnMeta::new("MAKEARRAY", 3, 3, "VVR"),
    FnMeta::new("BYROW", 1, 2, "R"),
    FnMeta::new("BYCOL", 1, 2, "R"),
    FnMeta::new("FILTER", 2, 3, "MMR"),
    FnMeta::new("VSTACK", 1, 254, "M"),
    FnMeta::new("HSTACK", 1, 254, "M"),
    FnMeta::new("COUNTIF", 2, 2, "RV"),
    FnMeta::new("SUMIF", 2, 3, "RVR"),
    FnMeta::new("AVERAGEIF", 2, 3, "RVR"),
    FnMeta::new("COUNTIFS", 2, 255, "RVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV"),
    FnMeta::new("SUMIFS", 3, 255, "RRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV"),
    FnMeta::new("AVERAGEIFS", 3, 255, "RRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV"),
    FnMeta::new("MAXIFS", 3, 254, "RRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV"),
    FnMeta::new("MINIFS", 3, 254, "RRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRVRV"),
    FnMeta::new("DSUM", 3, 3, "RRR"),
    FnMeta::new("DAVERAGE", 3, 3, "RRR"),
    FnMeta::new("DCOUNT", 3, 3, "RRR"),
    FnMeta::new("DCOUNTA", 3, 3, "RRR"),
    FnMeta::new("DGET", 3, 3, "RRR"),
    FnMeta::new("DMAX", 3, 3, "RRR"),
    FnMeta::new("DMIN", 3, 3, "RRR"),
    FnMeta::new("DPRODUCT", 3, 3, "RRR"),
    FnMeta::new("DSTDEV", 3, 3, "RRR"),
    FnMeta::new("DSTDEVP", 3, 3, "RRR"),
    FnMeta::new("DVAR", 3, 3, "RRR"),
    FnMeta::new("DVARP", 3, 3, "RRR"),
    FnMeta::new("SUBTOTAL", 2, 255, "VR"),
    FnMeta::new("AGGREGATE", 3, 254, "RRR").checked(aggregate_form),
    FnMeta::new("XLOOKUP", 3, 6, "R"),
    FnMeta::new("XMATCH", 2, 4, "R"),
    FnMeta::new("LOOKUP", 2, 3, "R"),
    FnMeta::new("SORT", 1, 4, "RRRR"),
    FnMeta::new("SORTBY", 2, 254, "R"),
    FnMeta::new("UNIQUE", 1, 3, "RRR"),
    FnMeta::new("TAKE", 2, 3, "RRR"),
    FnMeta::new("DROP", 2, 3, "RRR"),
    FnMeta::new("CHOOSEROWS", 2, 254, "MR"),
    FnMeta::new("CHOOSECOLS", 2, 254, "MR"),
    FnMeta::new("EXPAND", 2, 4, "RVVR"),
    FnMeta::new("TOCOL", 1, 3, "MVV"),
    FnMeta::new("TOROW", 1, 3, "MVV"),
    FnMeta::new("WRAPROWS", 2, 3, "MVV"),
    FnMeta::new("WRAPCOLS", 2, 3, "MVV"),
    FnMeta::new("MMULT", 2, 2, "RR"),
    FnMeta::new("MINVERSE", 1, 1, "R"),
    FnMeta::new("MDETERM", 1, 1, "R"),
    FnMeta::new("MUNIT", 1, 1, "V"),
    FnMeta::new("FORMULATEXT", 1, 1, "R"),
    FnMeta::new("TEXT", 2, 2, ""),
    FnMeta::new("FIXED", 1, 3, "VVV"),
    FnMeta::new("DOLLAR", 1, 2, ""),
    FnMeta::new("USDOLLAR", 1, 2, ""),
    FnMeta::new("VALUETOTEXT", 1, 2, ""),
    FnMeta::new("ARRAYTOTEXT", 1, 2, "MV"),
    FnMeta::new("TEXTBEFORE", 2, 6, "VRVVVV"),
    FnMeta::new("TEXTAFTER", 2, 6, "VRVVVV"),
    FnMeta::new("TEXTSPLIT", 2, 6, "VRRVVR"),
    FnMeta::new("BAHTTEXT", 1, 1, ""),
    FnMeta::new("LENB", 1, 1, ""),
    FnMeta::new("LEFTB", 1, 2, ""),
    FnMeta::new("RIGHTB", 1, 2, ""),
    FnMeta::new("MIDB", 3, 3, ""),
    FnMeta::new("FINDB", 2, 3, ""),
    FnMeta::new("SEARCHB", 2, 3, ""),
    FnMeta::new("REPLACEB", 4, 4, ""),
    FnMeta::new("PMT", 3, 5, ""),
    FnMeta::new("IPMT", 4, 6, ""),
    FnMeta::new("PPMT", 4, 6, ""),
    FnMeta::new("PV", 3, 5, ""),
    FnMeta::new("FV", 3, 5, ""),
    FnMeta::new("NPER", 3, 5, ""),
    FnMeta::new("RATE", 3, 6, ""),
    FnMeta::new("ISPMT", 4, 4, ""),
    FnMeta::new("PDURATION", 3, 3, ""),
    FnMeta::new("RRI", 3, 3, ""),
    FnMeta::new("CUMIPMT", 6, 6, "R"),
    FnMeta::new("CUMPRINC", 6, 6, "R"),
    FnMeta::new("EFFECT", 2, 2, "R"),
    FnMeta::new("NOMINAL", 2, 2, "R"),
    FnMeta::new("FVSCHEDULE", 2, 2, "R"),
    FnMeta::new("NPV", 2, 255, "VR"),
    FnMeta::new("IRR", 1, 2, "RV"),
    FnMeta::new("MIRR", 3, 3, "RVV"),
    FnMeta::new("XNPV", 3, 3, "R"),
    FnMeta::new("XIRR", 2, 3, "R"),
    FnMeta::new("SLN", 3, 3, ""),
    FnMeta::new("SYD", 4, 4, ""),
    FnMeta::new("DDB", 4, 5, ""),
    FnMeta::new("DB", 4, 5, ""),
    FnMeta::new("VDB", 5, 7, ""),
    FnMeta::new("AMORDEGRC", 6, 7, "R"),
    FnMeta::new("AMORLINC", 6, 7, "R"),
    FnMeta::new("DOLLARDE", 2, 2, "R"),
    FnMeta::new("DOLLARFR", 2, 2, "R"),
    FnMeta::new("YEARFRAC", 2, 3, "R"),
    FnMeta::new("DAYS360", 2, 3, ""),
    FnMeta::new("COUPDAYBS", 3, 4, "R"),
    FnMeta::new("COUPDAYS", 3, 4, "R"),
    FnMeta::new("COUPDAYSNC", 3, 4, "R"),
    FnMeta::new("COUPNCD", 3, 4, "R"),
    FnMeta::new("COUPNUM", 3, 4, "R"),
    FnMeta::new("COUPPCD", 3, 4, "R"),
    FnMeta::new("ACCRINT", 6, 8, "R"),
    FnMeta::new("ACCRINTM", 4, 5, "R"),
    FnMeta::new("DISC", 4, 5, "R"),
    FnMeta::new("INTRATE", 4, 5, "R"),
    FnMeta::new("RECEIVED", 4, 5, "R"),
    FnMeta::new("PRICEDISC", 4, 5, "R"),
    FnMeta::new("YIELDDISC", 4, 5, "R"),
    FnMeta::new("PRICEMAT", 5, 6, "R"),
    FnMeta::new("YIELDMAT", 5, 6, "R"),
    FnMeta::new("TBILLEQ", 3, 3, "R"),
    FnMeta::new("TBILLPRICE", 3, 3, "R"),
    FnMeta::new("TBILLYIELD", 3, 3, "R"),
    FnMeta::new("PRICE", 6, 7, "R"),
    FnMeta::new("YIELD", 6, 7, "R"),
    FnMeta::new("DURATION", 5, 6, "R"),
    FnMeta::new("MDURATION", 5, 6, "R"),
    FnMeta::new("ODDFPRICE", 8, 9, "R"),
    FnMeta::new("ODDFYIELD", 8, 9, "R"),
    FnMeta::new("ODDLPRICE", 7, 8, "R"),
    FnMeta::new("ODDLYIELD", 7, 8, "R"),
    FnMeta::new("CORREL", 2, 2, "RR"),
    FnMeta::new("PEARSON", 2, 2, "RR"),
    FnMeta::new("RSQ", 2, 2, "RR"),
    FnMeta::new("SLOPE", 2, 2, "RR"),
    FnMeta::new("INTERCEPT", 2, 2, "RR"),
    FnMeta::new("STEYX", 2, 2, "RR"),
    FnMeta::new("FORECAST", 3, 3, "VRR"),
    FnMeta::new("FORECAST.LINEAR", 3, 3, "VRR"),
    FnMeta::new("FORECAST.ETS", 3, 6, "VRRV"),
    FnMeta::new("FORECAST.ETS.CONFINT", 3, 7, "VRRV"),
    FnMeta::new("FORECAST.ETS.SEASONALITY", 2, 4, "RRV"),
    FnMeta::new("FORECAST.ETS.STAT", 3, 6, "RRV"),
    FnMeta::new("COVAR", 2, 2, "RR"),
    FnMeta::new("COVARIANCE.P", 2, 2, "RR"),
    FnMeta::new("COVARIANCE.S", 2, 2, "RR"),
    FnMeta::new("PERCENTILE", 2, 2, "XV"),
    FnMeta::new("PERCENTILE.INC", 2, 2, "XV"),
    FnMeta::new("PERCENTILE.EXC", 2, 2, "XV"),
    FnMeta::new("QUARTILE", 2, 2, "XV"),
    FnMeta::new("QUARTILE.INC", 2, 2, "XV"),
    FnMeta::new("QUARTILE.EXC", 2, 2, "XV"),
    FnMeta::new("PERCENTRANK", 2, 3, "XVB"),
    FnMeta::new("PERCENTRANK.INC", 2, 3, "XVB"),
    FnMeta::new("PERCENTRANK.EXC", 2, 3, "XVB"),
    FnMeta::new("RANK", 2, 3, "VRV"),
    FnMeta::new("RANK.EQ", 2, 3, "VRV"),
    FnMeta::new("RANK.AVG", 2, 3, "VRV"),
    FnMeta::new("MODE", 1, 255, "R"),
    FnMeta::new("MODE.SNGL", 1, 254, "R"),
    FnMeta::new("MODE.MULT", 1, 254, "R"),
    FnMeta::new("TRIMMEAN", 2, 2, "XV"),
    FnMeta::new("FREQUENCY", 2, 2, "MM"),
    FnMeta::new("KURT", 1, 255, "R"),
    FnMeta::new("SKEW", 1, 255, "R"),
    FnMeta::new("SKEW.P", 1, 254, "R"),
    FnMeta::new("STANDARDIZE", 3, 3, ""),
    FnMeta::new("FISHER", 1, 1, ""),
    FnMeta::new("FISHERINV", 1, 1, ""),
    FnMeta::new("PROB", 3, 4, "RRVV"),
    FnMeta::new("ERF", 1, 2, "RR"),
    FnMeta::new("ERF.PRECISE", 1, 1, "R"),
    FnMeta::new("ERFC", 1, 1, "R"),
    FnMeta::new("ERFC.PRECISE", 1, 1, "R"),
    FnMeta::new("GAMMA", 1, 1, ""),
    FnMeta::new("GAMMALN", 1, 1, ""),
    FnMeta::new("GAMMALN.PRECISE", 1, 1, ""),
    FnMeta::new("PHI", 1, 1, ""),
    FnMeta::new("GAUSS", 1, 1, ""),
    FnMeta::new("NORM.DIST", 4, 4, ""),
    FnMeta::new("NORMDIST", 4, 4, ""),
    FnMeta::new("NORM.INV", 3, 3, ""),
    FnMeta::new("NORMINV", 3, 3, ""),
    FnMeta::new("NORM.S.DIST", 2, 2, ""),
    FnMeta::new("NORMSDIST", 1, 1, ""),
    FnMeta::new("NORM.S.INV", 1, 1, ""),
    FnMeta::new("NORMSINV", 1, 1, ""),
    FnMeta::new("LOGNORM.DIST", 4, 4, ""),
    FnMeta::new("LOGNORMDIST", 3, 3, ""),
    FnMeta::new("LOGNORM.INV", 3, 3, ""),
    FnMeta::new("LOGINV", 3, 3, ""),
    FnMeta::new("T.DIST", 3, 3, ""),
    FnMeta::new("T.DIST.2T", 2, 2, ""),
    FnMeta::new("T.DIST.RT", 2, 2, ""),
    FnMeta::new("TDIST", 3, 3, ""),
    FnMeta::new("T.INV", 2, 2, ""),
    FnMeta::new("T.INV.2T", 2, 2, ""),
    FnMeta::new("TINV", 2, 2, ""),
    FnMeta::new("CHISQ.DIST", 3, 3, ""),
    FnMeta::new("CHISQ.DIST.RT", 2, 2, ""),
    FnMeta::new("CHIDIST", 2, 2, ""),
    FnMeta::new("CHISQ.INV", 2, 2, ""),
    FnMeta::new("CHISQ.INV.RT", 2, 2, ""),
    FnMeta::new("CHIINV", 2, 2, ""),
    FnMeta::new("F.DIST", 4, 4, ""),
    FnMeta::new("F.DIST.RT", 3, 3, ""),
    FnMeta::new("FDIST", 3, 3, ""),
    FnMeta::new("F.INV", 3, 3, ""),
    FnMeta::new("F.INV.RT", 3, 3, ""),
    FnMeta::new("FINV", 3, 3, ""),
    FnMeta::new("BETA.DIST", 4, 6, "VVVVBB"),
    FnMeta::new("BETADIST", 3, 5, "VVVBB"),
    FnMeta::new("BETA.INV", 3, 5, "VVVBB"),
    FnMeta::new("BETAINV", 3, 5, "VVVBB"),
    FnMeta::new("GAMMA.DIST", 4, 4, ""),
    FnMeta::new("GAMMADIST", 4, 4, ""),
    FnMeta::new("GAMMA.INV", 3, 3, ""),
    FnMeta::new("GAMMAINV", 3, 3, ""),
    FnMeta::new("EXPON.DIST", 3, 3, ""),
    FnMeta::new("EXPONDIST", 3, 3, ""),
    FnMeta::new("WEIBULL.DIST", 4, 4, ""),
    FnMeta::new("WEIBULL", 4, 4, ""),
    FnMeta::new("BINOM.DIST", 4, 4, ""),
    FnMeta::new("BINOMDIST", 4, 4, ""),
    FnMeta::new("BINOM.DIST.RANGE", 3, 4, "VVVB"),
    FnMeta::new("BINOM.INV", 3, 3, ""),
    FnMeta::new("CRITBINOM", 3, 3, ""),
    FnMeta::new("NEGBINOM.DIST", 4, 4, ""),
    FnMeta::new("NEGBINOMDIST", 3, 3, ""),
    FnMeta::new("HYPGEOM.DIST", 5, 5, ""),
    FnMeta::new("HYPGEOMDIST", 4, 4, ""),
    FnMeta::new("POISSON.DIST", 3, 3, ""),
    FnMeta::new("POISSON", 3, 3, ""),
    FnMeta::new("CONFIDENCE", 3, 3, ""),
    FnMeta::new("CONFIDENCE.NORM", 3, 3, ""),
    FnMeta::new("CONFIDENCE.T", 3, 3, ""),
    FnMeta::new("Z.TEST", 2, 3, "EVV"),
    FnMeta::new("ZTEST", 2, 3, "EVV"),
    FnMeta::new("T.TEST", 4, 4, "EEVV"),
    FnMeta::new("TTEST", 4, 4, "EEVV"),
    FnMeta::new("F.TEST", 2, 2, "RR"),
    FnMeta::new("FTEST", 2, 2, "RR"),
    FnMeta::new("CHISQ.TEST", 2, 2, "RR"),
    FnMeta::new("CHITEST", 2, 2, "RR"),
    FnMeta::new("LINEST", 1, 4, "RRRR"),
    FnMeta::new("LOGEST", 1, 4, "RRRR"),
    FnMeta::new("TREND", 1, 4, "RRRR"),
    FnMeta::new("GROWTH", 1, 4, "RRRR"),
    FnMeta::new("BIN2DEC", 1, 1, "R"),
    FnMeta::new("BIN2HEX", 1, 2, "R"),
    FnMeta::new("BIN2OCT", 1, 2, "R"),
    FnMeta::new("DEC2BIN", 1, 2, "R"),
    FnMeta::new("DEC2HEX", 1, 2, "R"),
    FnMeta::new("DEC2OCT", 1, 2, "R"),
    FnMeta::new("HEX2BIN", 1, 2, "R"),
    FnMeta::new("HEX2DEC", 1, 1, "R"),
    FnMeta::new("HEX2OCT", 1, 2, "R"),
    FnMeta::new("OCT2BIN", 1, 2, "R"),
    FnMeta::new("OCT2DEC", 1, 1, "R"),
    FnMeta::new("OCT2HEX", 1, 2, "R"),
    FnMeta::new("BASE", 2, 3, "R"),
    FnMeta::new("DECIMAL", 2, 2, ""),
    FnMeta::new("ROMAN", 1, 2, ""),
    FnMeta::new("ARABIC", 1, 1, ""),
    FnMeta::new("BITAND", 2, 2, ""),
    FnMeta::new("BITOR", 2, 2, ""),
    FnMeta::new("BITXOR", 2, 2, ""),
    FnMeta::new("BITLSHIFT", 2, 2, ""),
    FnMeta::new("BITRSHIFT", 2, 2, ""),
    FnMeta::new("DELTA", 1, 2, "R"),
    FnMeta::new("GESTEP", 1, 2, "R"),
    FnMeta::new("CONVERT", 3, 3, "R"),
    FnMeta::new("BESSELJ", 2, 2, "R"),
    FnMeta::new("BESSELY", 2, 2, "R"),
    FnMeta::new("BESSELI", 2, 2, "R"),
    FnMeta::new("BESSELK", 2, 2, "R"),
    FnMeta::new("COMPLEX", 2, 3, "R"),
    FnMeta::new("IMABS", 1, 1, "R"),
    FnMeta::new("IMREAL", 1, 1, "R"),
    FnMeta::new("IMAGINARY", 1, 1, "R"),
    FnMeta::new("IMARGUMENT", 1, 1, "R"),
    FnMeta::new("IMCONJUGATE", 1, 1, "R"),
    FnMeta::new("IMSQRT", 1, 1, "R"),
    FnMeta::new("IMEXP", 1, 1, "R"),
    FnMeta::new("IMLN", 1, 1, "R"),
    FnMeta::new("IMLOG10", 1, 1, "R"),
    FnMeta::new("IMLOG2", 1, 1, "R"),
    FnMeta::new("IMSIN", 1, 1, "R"),
    FnMeta::new("IMCOS", 1, 1, "R"),
    FnMeta::new("IMTAN", 1, 1, "R"),
    FnMeta::new("IMCOT", 1, 1, "R"),
    FnMeta::new("IMSEC", 1, 1, "R"),
    FnMeta::new("IMCSC", 1, 1, "R"),
    FnMeta::new("IMSINH", 1, 1, "R"),
    FnMeta::new("IMCOSH", 1, 1, "R"),
    FnMeta::new("IMSECH", 1, 1, "R"),
    FnMeta::new("IMCSCH", 1, 1, "R"),
    FnMeta::new("IMPOWER", 2, 2, "R"),
    FnMeta::new("IMSUB", 2, 2, "R"),
    FnMeta::new("IMDIV", 2, 2, "R"),
    FnMeta::new("IMSUM", 1, 255, "R"),
    FnMeta::new("IMPRODUCT", 1, 255, "R"),
    FnMeta::new("MULTINOMIAL", 1, 255, "R"),
    FnMeta::new("SERIESSUM", 4, 4, "R"),
    FnMeta::new("SUMX2MY2", 2, 2, "RR"),
    FnMeta::new("SUMX2PY2", 2, 2, "RR"),
    FnMeta::new("SUMXMY2", 2, 2, "RR"),
    FnMeta::new("COMBINA", 2, 2, ""),
    FnMeta::new("PERMUTATIONA", 2, 2, ""),
    FnMeta::new("COT", 1, 1, ""),
    FnMeta::new("COTH", 1, 1, ""),
    FnMeta::new("CSC", 1, 1, ""),
    FnMeta::new("CSCH", 1, 1, ""),
    FnMeta::new("SEC", 1, 1, ""),
    FnMeta::new("SECH", 1, 1, ""),
    FnMeta::new("ACOT", 1, 1, ""),
    FnMeta::new("ACOTH", 1, 1, ""),
    FnMeta::new("NETWORKDAYS", 2, 3, "R"),
    FnMeta::new("NETWORKDAYS.INTL", 2, 4, "R"),
    FnMeta::new("WORKDAY", 2, 3, "R"),
    FnMeta::new("WORKDAY.INTL", 2, 4, "R"),
    FnMeta::new("WEEKNUM", 1, 2, "R"),
    FnMeta::new("ISOWEEKNUM", 1, 1, ""),
    FnMeta::new("DATEDIF", 3, 3, ""),
    FnMeta::new("FILTERXML", 2, 2, ""),
];

#[cfg(test)]
mod record_rules {
    use super::*;

    #[test]
    fn from_the_function_record() {
        let volatile = |n: &str| of(lookup(n).unwrap()).volatile();
        for n in [
            "RAND",
            "NOW",
            "OFFSET",
            "CELL",
            "INDIRECT",
            "SHEET",
            "FORMULATEXT",
        ] {
            assert!(volatile(n), "{n}");
        }
        assert!(!volatile("SUM") && !volatile("GET.CELL"));
        assert!(returns_ref("INDEX") && returns_ref("OFFSET") && !returns_ref("SUM"));
        let q = |n: &str, i| of(lookup(n).unwrap()).param_class(i) == ParamClass::Reference;
        assert!(q("COUNTIF", 0) && !q("COUNTIF", 1) && q("ROW", 0) && !q("SUM", 0));
    }
}
