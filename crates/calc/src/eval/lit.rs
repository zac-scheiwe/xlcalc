use std::sync::Arc;
use xlcalc_core::Value;

const SLOTS: usize = 64;

type Slot = Option<(usize, Value, Value)>;

#[derive(Default)]
pub struct LitCopies {
    slots: Vec<Slot>,
}

impl LitCopies {
    pub fn value(&mut self, v: &Value) -> Value {
        let p = match v {
            Value::Text(t) => Arc::as_ptr(t) as *const u8 as usize,
            Value::Array(a) => Arc::as_ptr(a) as *const u8 as usize,
            v => return v.clone(),
        };
        if let Some(Some((k, _, copy))) = self.slots.get(Self::index(p)) {
            if *k == p {
                return copy.clone();
            }
        }
        self.miss(p, v)
    }

    fn index(p: usize) -> usize {
        ((p >> 4) ^ (p >> 10)) % SLOTS
    }

    #[cold]
    fn miss(&mut self, p: usize, v: &Value) -> Value {
        let copy = match v {
            Value::Text(t) if xlcalc_core::is_cell_empty(t) => return v.clone(),
            Value::Text(t) => Value::Text(Arc::from(&**t)),
            Value::Array(a) => Value::Array(Arc::new((**a).clone())),
            v => return v.clone(),
        };
        if self.slots.is_empty() {
            self.slots.resize(SLOTS, None);
        }
        self.slots[Self::index(p)] = Some((p, v.clone(), copy.clone()));
        copy
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use xlcalc_core::Text;

    fn text(c: &mut LitCopies, t: &Value) -> Text {
        match c.value(t) {
            Value::Text(t) => t,
            _ => unreachable!(),
        }
    }

    #[test]
    fn a_copy_is_equal_and_private() {
        let t: Text = Arc::from("key");
        let v = Value::Text(t.clone());
        let mut c = LitCopies::default();
        let a = text(&mut c, &v);
        let b = text(&mut c, &v);
        assert_eq!(&*a, "key");
        assert!(!Arc::ptr_eq(&a, &t), "the worker's own copy");
        assert!(Arc::ptr_eq(&a, &b), "the copy is reused");
        let other = text(&mut LitCopies::default(), &v);
        assert!(!Arc::ptr_eq(&other, &a), "another worker has its own");
        assert_eq!(&*other, "key");
    }

    #[test]
    fn an_array_constant_is_copied_once() {
        let a = xlcalc_core::Array::new(1, 2, vec![Value::Number(1.0), Value::from("x")]);
        let v = a.into_value();
        let mut c = LitCopies::default();
        let (Value::Array(x), Value::Array(y), Value::Array(s)) = (c.value(&v), c.value(&v), &v)
        else {
            unreachable!()
        };
        assert!(Arc::ptr_eq(&x, &y) && !Arc::ptr_eq(&x, s));
        assert!(Value::Array(x).same_as(&v));
    }

    #[test]
    fn the_cell_empty_string_and_scalars_stay_themselves() {
        let e = Value::Text(xlcalc_core::cell_empty());
        let mut c = LitCopies::default();
        assert!(c.value(&e).is_cell_empty());
        assert!(matches!(c.value(&Value::Number(2.0)), Value::Number(x) if x == 2.0));
    }
}
