use std::fmt;
use std::sync::Arc;

pub type Text = Arc<str>;

pub const MAX_TEXT_LEN: usize = 32_767;

static CELL_EMPTY: std::sync::LazyLock<Text> = std::sync::LazyLock::new(|| Arc::from(""));

pub fn cell_empty() -> Text {
    CELL_EMPTY.clone()
}

pub fn is_cell_empty(t: &Text) -> bool {
    Arc::ptr_eq(t, &CELL_EMPTY)
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct XlError(Code);

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
enum Code {
    Null,
    Div0,
    Value,
    Ref,
    Name,
    Num,
    NA,
    GettingData,
    Spill,
    Connect,
    Blocked,
    Unknown,
    Field,
    Calc,
    Busy,

    Circ,
}

impl fmt::Debug for XlError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.0, f)
    }
}

impl XlError {
    pub const NULL: XlError = XlError(Code::Null);

    pub const DIV0: XlError = XlError(Code::Div0);

    pub const VALUE: XlError = XlError(Code::Value);

    pub const REF: XlError = XlError(Code::Ref);

    pub const NAME: XlError = XlError(Code::Name);

    pub const NUM: XlError = XlError(Code::Num);

    pub const NA: XlError = XlError(Code::NA);

    pub const GETTING_DATA: XlError = XlError(Code::GettingData);

    pub const SPILL: XlError = XlError(Code::Spill);

    pub const CONNECT: XlError = XlError(Code::Connect);

    pub const BLOCKED: XlError = XlError(Code::Blocked);

    pub const UNKNOWN: XlError = XlError(Code::Unknown);

    pub const FIELD: XlError = XlError(Code::Field);

    pub const CALC: XlError = XlError(Code::Calc);

    pub const BUSY: XlError = XlError(Code::Busy);

    pub const CIRC: XlError = XlError(Code::Circ);

    pub const ALL: [XlError; 15] = [
        XlError::NULL,
        XlError::DIV0,
        XlError::VALUE,
        XlError::REF,
        XlError::NAME,
        XlError::NUM,
        XlError::NA,
        XlError::GETTING_DATA,
        XlError::SPILL,
        XlError::CONNECT,
        XlError::BLOCKED,
        XlError::UNKNOWN,
        XlError::FIELD,
        XlError::CALC,
        XlError::BUSY,
    ];

    pub fn as_str(self) -> &'static str {
        match self.0 {
            Code::Null => "#NULL!",
            Code::Div0 => "#DIV/0!",
            Code::Value => "#VALUE!",
            Code::Ref => "#REF!",
            Code::Name => "#NAME?",
            Code::Num => "#NUM!",
            Code::NA => "#N/A",
            Code::GettingData => "#GETTING_DATA",
            Code::Spill => "#SPILL!",
            Code::Connect => "#CONNECT!",
            Code::Blocked => "#BLOCKED!",
            Code::Unknown => "#UNKNOWN!",
            Code::Field => "#FIELD!",
            Code::Calc => "#CALC!",
            Code::Busy => "#BUSY!",
            Code::Circ => "#CIRC!",
        }
    }

    pub fn parse(s: &str) -> Option<XlError> {
        XlError::ALL
            .iter()
            .copied()
            .find(|e| e.as_str().eq_ignore_ascii_case(s))
    }

    pub fn type_number(self) -> u32 {
        self.0 as u32 + 1
    }
}

impl fmt::Display for XlError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.as_str())
    }
}

pub trait LambdaBody: fmt::Debug + Send + Sync + std::any::Any {
    fn arity(&self) -> usize;

    fn as_any(&self) -> &dyn std::any::Any;
}

#[derive(Debug)]
pub struct LambdaValue(Box<dyn LambdaBody>);

impl LambdaValue {
    pub fn new(body: impl LambdaBody) -> LambdaValue {
        LambdaValue(Box::new(body))
    }

    pub fn arity(&self) -> usize {
        self.0.arity()
    }

    pub fn body<T: LambdaBody>(&self) -> &T {
        match self.0.as_any().downcast_ref::<T>() {
            Some(t) => t,
            None => unreachable!("a lambda body of another type"),
        }
    }
}

#[derive(Clone, Debug)]
pub enum Value {
    Blank,

    Number(f64),

    Text(Text),

    Bool(bool),

    Error(XlError),

    Array(Arc<Array>),

    Lambda(Arc<LambdaValue>),
}

impl Value {
    pub const ZERO: Value = Value::Number(0.0);

    pub fn contains_circ(&self) -> bool {
        match self {
            Value::Error(XlError::CIRC) => true,
            Value::Array(a) => a
                .data
                .iter()
                .any(|x| matches!(x, Value::Error(XlError::CIRC))),
            _ => false,
        }
    }

    pub fn text(s: impl Into<Text>) -> Value {
        Value::Text(s.into())
    }

    pub fn empty_text() -> Value {
        Value::Text(Arc::from(""))
    }

    pub fn num(n: f64) -> Value {
        if n.is_finite() {
            Value::Number(crate::number::normalize(n))
        } else {
            Value::Error(XlError::NUM)
        }
    }

    pub fn is_blank(&self) -> bool {
        matches!(self, Value::Blank)
    }

    pub fn is_cell_empty(&self) -> bool {
        matches!(self, Value::Text(t) if is_cell_empty(t))
    }

    pub fn plain_empty(self) -> Value {
        match self {
            Value::Text(t) if is_cell_empty(&t) => Value::empty_text(),
            Value::Array(a) if a.data.iter().any(Value::is_cell_empty) => {
                let mut a = Arc::unwrap_or_clone(a);
                for v in a.data.iter_mut() {
                    if v.is_cell_empty() {
                        *v = Value::empty_text();
                    }
                }
                Value::Array(Arc::new(a))
            }
            v => v,
        }
    }

    pub fn is_error(&self) -> bool {
        matches!(self, Value::Error(_))
    }

    pub fn as_error(&self) -> Option<XlError> {
        match self {
            Value::Error(e) => Some(*e),
            _ => None,
        }
    }

    pub fn is_array(&self) -> bool {
        matches!(self, Value::Array(_))
    }

    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Blank => "blank",
            Value::Number(_) => "number",
            Value::Text(_) => "text",
            Value::Bool(_) => "bool",
            Value::Error(_) => "error",
            Value::Array(_) => "array",
            Value::Lambda(_) => "lambda",
        }
    }

    pub fn same_as(&self, other: &Value) -> bool {
        match (self, other) {
            (Value::Blank, Value::Blank) => true,
            (Value::Number(a), Value::Number(b)) => a.to_bits() == b.to_bits(),
            (Value::Text(a), Value::Text(b)) => a == b,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::Error(a), Value::Error(b)) => a == b,
            (Value::Array(a), Value::Array(b)) => {
                Arc::ptr_eq(a, b)
                    || (a.rows == b.rows
                        && a.cols == b.cols
                        && a.data.iter().zip(b.data.iter()).all(|(x, y)| x.same_as(y)))
            }
            (Value::Lambda(a), Value::Lambda(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }
}

impl From<f64> for Value {
    fn from(n: f64) -> Self {
        Value::num(n)
    }
}

impl From<bool> for Value {
    fn from(b: bool) -> Self {
        Value::Bool(b)
    }
}

impl From<XlError> for Value {
    fn from(e: XlError) -> Self {
        Value::Error(e)
    }
}

impl From<&str> for Value {
    fn from(s: &str) -> Self {
        Value::Text(Arc::from(s))
    }
}

impl From<String> for Value {
    fn from(s: String) -> Self {
        Value::Text(Arc::from(s))
    }
}

#[derive(Clone, Debug)]
pub struct Array {
    pub rows: u32,

    pub cols: u32,

    pub data: Vec<Value>,

    pub lam_blank: bool,

    pub scalar_slice: bool,
}

impl Array {
    pub fn new(rows: u32, cols: u32, data: Vec<Value>) -> Array {
        debug_assert_eq!(data.len(), rows as usize * cols as usize);
        debug_assert!(rows > 0 && cols > 0);
        Array {
            rows,
            cols,
            data,
            lam_blank: false,
            scalar_slice: false,
        }
    }

    pub fn with_lam(mut self, hard: bool) -> Array {
        self.lam_blank = hard && self.data.iter().any(|v| matches!(v, Value::Blank));
        self
    }

    pub fn filled(rows: u32, cols: u32, v: Value) -> Array {
        Array::new(rows, cols, vec![v; rows as usize * cols as usize])
    }

    pub fn from_fn(rows: u32, cols: u32, mut f: impl FnMut(u32, u32) -> Value) -> Array {
        let mut data = Vec::with_capacity(rows as usize * cols as usize);
        for r in 0..rows {
            for c in 0..cols {
                data.push(f(r, c));
            }
        }
        Array::new(rows, cols, data)
    }

    pub fn column(values: Vec<Value>) -> Array {
        let n = values.len() as u32;
        Array::new(n, 1, values)
    }

    pub fn row(values: Vec<Value>) -> Array {
        let n = values.len() as u32;
        Array::new(1, n, values)
    }

    #[inline]
    pub fn get(&self, r: u32, c: u32) -> &Value {
        &self.data[(r * self.cols + c) as usize]
    }

    pub fn len(&self) -> usize {
        self.data.len()
    }

    pub fn is_empty(&self) -> bool {
        self.data.is_empty()
    }

    pub fn into_value(self) -> Value {
        Value::Array(Arc::new(self))
    }

    pub fn broadcast_get(&self, r: u32, c: u32) -> Value {
        let rr = if self.rows == 1 { 0 } else { r };
        let cc = if self.cols == 1 { 0 } else { c };
        if rr >= self.rows || cc >= self.cols {
            Value::Error(XlError::NA)
        } else {
            self.get(rr, cc).clone()
        }
    }
}
