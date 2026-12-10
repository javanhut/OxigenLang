//! Tests for the hash-backed Map/Set backing stores
//! (`core/src/vm/collections.rs`).

use oxigen_core::vm::collections::{OxMap, OxSet};
use oxigen_core::vm::value::{Value, rc_str};
use std::rc::Rc;

fn s(x: &str) -> Value {
    Value::String(rc_str(x))
}

#[test]
fn map_insert_get_overwrite_preserves_order() {
    let mut m = OxMap::new();
    m.insert(s("a"), Value::Integer(1));
    m.insert(s("b"), Value::Integer(2));
    m.insert(s("a"), Value::Integer(3));

    assert_eq!(m.get(&s("a")), Some(&Value::Integer(3)));
    assert_eq!(m.get(&s("b")), Some(&Value::Integer(2)));
    assert_eq!(m.len(), 2);

    let order: Vec<&Value> = m.keys().collect();
    assert_eq!(order, vec![&s("a"), &s("b")]);
}

#[test]
fn map_int_vs_float_keys_distinct() {
    let mut m = OxMap::new();
    m.insert(Value::Integer(1), s("int"));
    m.insert(Value::Float(1.0), s("float"));
    assert_eq!(m.len(), 2, "Integer(1) and Float(1.0) are distinct keys");
    assert_eq!(m.get(&Value::Integer(1)), Some(&s("int")));
    assert_eq!(m.get(&Value::Float(1.0)), Some(&s("float")));
}

#[test]
fn map_nan_key_is_stable() {
    let mut m = OxMap::new();
    m.insert(Value::Float(f64::NAN), Value::Integer(42));
    assert_eq!(m.get(&Value::Float(f64::NAN)), Some(&Value::Integer(42)));
    m.insert(Value::Float(f64::NAN), Value::Integer(43));
    assert_eq!(m.len(), 1);
    assert_eq!(m.get(&Value::Float(f64::NAN)), Some(&Value::Integer(43)));
}

#[test]
fn map_neg_zero_and_zero_unify() {
    let mut m = OxMap::new();
    m.insert(Value::Float(0.0), Value::Integer(1));
    m.insert(Value::Float(-0.0), Value::Integer(2));
    assert_eq!(m.len(), 1);
    assert_eq!(m.get(&Value::Float(0.0)), Some(&Value::Integer(2)));
}

#[test]
fn map_non_hashable_key_falls_back_to_linear() {
    let mut m = OxMap::new();
    let arr = Value::array(vec![Value::Integer(1), Value::Integer(2)]);
    m.insert(arr.clone(), s("found"));
    m.insert(s("plain"), Value::Integer(9));
    assert_eq!(m.get(&arr), Some(&s("found")));
    assert_eq!(m.get(&s("plain")), Some(&Value::Integer(9)));
}

#[test]
fn map_remove_preserves_order_and_reindexes() {
    let mut m = OxMap::new();
    for (k, v) in [("a", 1), ("b", 2), ("c", 3)] {
        m.insert(s(k), Value::Integer(v));
    }
    assert_eq!(m.remove(&s("a")), Some(Value::Integer(1)));
    assert_eq!(m.len(), 2);
    assert_eq!(m.get(&s("b")), Some(&Value::Integer(2)));
    assert_eq!(m.get(&s("c")), Some(&Value::Integer(3)));
    let order: Vec<&Value> = m.keys().collect();
    assert_eq!(order, vec![&s("b"), &s("c")]);
}

#[test]
fn map_eq_is_order_insensitive() {
    let mut a = OxMap::new();
    a.insert(s("x"), Value::Integer(1));
    a.insert(s("y"), Value::Integer(2));
    let mut b = OxMap::new();
    b.insert(s("y"), Value::Integer(2));
    b.insert(s("x"), Value::Integer(1));
    assert_eq!(a, b, "maps with same entries in different order are equal");
}

#[test]
fn set_dedup_and_membership() {
    let s_ = OxSet::from_iter_dedup(vec![
        Value::Integer(1),
        Value::Integer(2),
        Value::Integer(1),
        Value::Integer(3),
    ]);
    assert_eq!(s_.len(), 3);
    assert!(s_.contains(&Value::Integer(2)));
    assert!(!s_.contains(&Value::Integer(9)));
    let order: Vec<&Value> = s_.iter().collect();
    assert_eq!(
        order,
        vec![&Value::Integer(1), &Value::Integer(2), &Value::Integer(3)]
    );
}

#[test]
fn set_eq_is_order_insensitive() {
    let a = OxSet::from_iter_dedup(vec![Value::Integer(1), Value::Integer(2)]);
    let b = OxSet::from_iter_dedup(vec![Value::Integer(2), Value::Integer(1)]);
    assert_eq!(a, b);
}

#[test]
fn map_large_is_not_linear() {
    let mut m = OxMap::new();
    for i in 0..100_000 {
        m.insert(Value::Integer(i), Value::Integer(i * 2));
    }
    let mut acc = 0i64;
    for i in 0..100_000 {
        if let Some(Value::Integer(v)) = m.get(&Value::Integer(i)) {
            acc += v;
        }
    }
    assert_eq!(acc, (0..100_000i64).map(|i| i * 2).sum::<i64>());
}

#[test]
fn set_pop_keeps_index_in_step() {
    let mut st = OxSet::new();
    st.insert(Value::Integer(1));
    st.insert(Value::Integer(2));
    assert_eq!(st.pop(), Some(Value::Integer(2)));
    assert!(!st.contains(&Value::Integer(2)));
    assert!(st.insert(Value::Integer(2)));
    assert!(st.remove(&Value::Integer(1)));
    assert_eq!(st.iter().collect::<Vec<_>>(), vec![&Value::Integer(2)]);
    assert_eq!(st.pop(), Some(Value::Integer(2)));
    assert_eq!(st.pop(), None);
}

#[test]
fn map_mass_remove_is_not_quadratic() {
    let mut m = OxMap::new();
    for i in 0..200_000 {
        m.insert(Value::Integer(i), Value::Integer(i));
    }
    for i in 0..200_000 {
        assert_eq!(m.remove(&Value::Integer(i)), Some(Value::Integer(i)));
    }
    assert!(m.is_empty());
    assert_eq!(m.iter().count(), 0);
}

#[test]
fn map_remove_from_middle_keeps_order_lookup_and_positions() {
    let mut m = OxMap::new();
    for i in 0..100 {
        m.insert(Value::Integer(i), Value::Integer(i * 10));
    }
    for i in (0..100).filter(|i| i % 3 == 0) {
        m.remove(&Value::Integer(i));
    }
    let keys: Vec<i64> = m
        .keys()
        .map(|k| match k {
            Value::Integer(n) => *n,
            _ => unreachable!(),
        })
        .collect();
    let want: Vec<i64> = (0..100).filter(|i| i % 3 != 0).collect();
    assert_eq!(keys, want);
    for &k in &want {
        assert_eq!(m.get(&Value::Integer(k)), Some(&Value::Integer(k * 10)));
    }
    for (pos, &k) in want.iter().enumerate() {
        assert_eq!(m.get_index(pos).map(|(k, _)| k), Some(&Value::Integer(k)));
    }
    m.compact();
    for (pos, &k) in want.iter().enumerate() {
        assert_eq!(m.get_index(pos).map(|(k, _)| k), Some(&Value::Integer(k)));
    }
    assert_eq!(m.get_index(want.len()), None);
}

#[test]
fn map_reinsert_after_remove_goes_last() {
    let mut m = OxMap::new();
    for k in ["a", "b", "c"] {
        m.insert(s(k), Value::Integer(1));
    }
    m.remove(&s("a"));
    m.insert(s("a"), Value::Integer(2));
    let order: Vec<&Value> = m.keys().collect();
    assert_eq!(order, vec![&s("b"), &s("c"), &s("a")]);
    assert_eq!(m.get(&s("a")), Some(&Value::Integer(2)));
}

#[test]
fn map_tuple_and_nan_keys_remove() {
    let mut m = OxMap::new();
    let t = |a: i64, b: f64| Value::Tuple(Rc::new(vec![Value::Integer(a), Value::Float(b)].into()));
    m.insert(t(1, f64::NAN), Value::Integer(1));
    m.insert(t(1, -0.0), Value::Integer(2));
    assert_eq!(m.get(&t(1, f64::NAN)), Some(&Value::Integer(1)));
    assert_eq!(m.get(&t(1, 0.0)), Some(&Value::Integer(2)));
    assert_eq!(m.remove(&t(1, f64::NAN)), Some(Value::Integer(1)));
    assert_eq!(m.len(), 1);
    assert_eq!(m.get(&t(1, f64::NAN)), None);
}

#[test]
fn map_non_hashable_key_remove() {
    let mut m = OxMap::new();
    let arr = Value::array(vec![Value::Integer(1)]);
    m.insert(s("x"), Value::Integer(0));
    m.insert(arr.clone(), Value::Integer(1));
    assert_eq!(m.remove(&arr), Some(Value::Integer(1)));
    assert_eq!(m.get(&arr), None);
    assert_eq!(m.get(&s("x")), Some(&Value::Integer(0)));
}

#[test]
fn set_remove_then_pop_skips_holes() {
    let mut st = OxSet::new();
    for i in 0..5 {
        st.insert(Value::Integer(i));
    }
    assert!(st.remove(&Value::Integer(4)));
    assert!(st.remove(&Value::Integer(3)));
    assert!(st.remove(&Value::Integer(1)));
    assert_eq!(st.pop(), Some(Value::Integer(2)));
    assert!(!st.contains(&Value::Integer(2)));
    assert_eq!(st.iter().collect::<Vec<_>>(), vec![&Value::Integer(0)]);
    assert_eq!(st.get_index(0), Some(&Value::Integer(0)));
    assert!(st.insert(Value::Integer(2)));
    assert_eq!(st.len(), 2);
}

#[test]
fn map_clone_is_independent() {
    let mut a = OxMap::new();
    a.insert(s("k"), Value::Integer(1));
    a.insert(s("j"), Value::Integer(2));
    a.remove(&s("k"));
    let mut b = a.clone();
    b.insert(s("k"), Value::Integer(3));
    assert_eq!(a.len(), 1);
    assert_eq!(b.len(), 2);
    assert_eq!(b.get(&s("j")), Some(&Value::Integer(2)));
}
