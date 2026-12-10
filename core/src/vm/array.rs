//! The elements of an array.
//!
//! An array whose every element is an integer stores them as plain `i64`s,
//! eight bytes each with nothing to free. Storing anything else switches it,
//! once and for good, to general [`Value`] storage. Which storage an array
//! uses never shows: every method reads and writes [`Value`]s.

use crate::vm::value::{LockFlag, Value, ValueVec};
use std::{
    fmt,
    mem::ManuallyDrop,
    ops::{Deref, DerefMut},
};

/// The elements of an array. See the module docs.
#[repr(C)]
#[derive(Clone, Default)]
pub struct ArrayStore {
    items: Items,
    lock: LockFlag,
}

#[repr(C, u8)]
#[derive(Clone)]
enum Items {
    Ints(IntStorage) = 0,
    Values(ValueVec),
}

impl Default for Items {
    fn default() -> Self {
        Items::Ints(Vec::new().into())
    }
}

/// An owning Vec laid out as explicit words for generated code.
#[repr(C)]
struct IntStorage {
    ptr: *mut i64,
    len: usize,
    cap: usize,
}

impl From<Vec<i64>> for IntStorage {
    fn from(vec: Vec<i64>) -> Self {
        let mut vec = ManuallyDrop::new(vec);
        Self {
            ptr: vec.as_mut_ptr(),
            len: vec.len(),
            cap: vec.capacity(),
        }
    }
}

impl IntStorage {
    fn into_vec(self) -> Vec<i64> {
        let storage = ManuallyDrop::new(self);
        // The header owns the allocation and records its initialized prefix.
        unsafe { Vec::from_raw_parts(storage.ptr, storage.len, storage.cap) }
    }

    fn mutate<R>(&mut self, f: impl FnOnce(&mut Vec<i64>) -> R) -> R {
        // Restore the header even if the operation unwinds.
        struct Restore<'a> {
            dst: &'a mut IntStorage,
            vec: Vec<i64>,
        }
        impl Drop for Restore<'_> {
            fn drop(&mut self) {
                *self.dst = std::mem::take(&mut self.vec).into();
            }
        }
        let vec = std::mem::replace(self, Vec::new().into()).into_vec();
        let mut restore = Restore { dst: self, vec };
        f(&mut restore.vec)
    }
}

impl Drop for IntStorage {
    fn drop(&mut self) {
        // No live slice can outlast the owner.
        unsafe { drop(Vec::from_raw_parts(self.ptr, self.len, self.cap)) }
    }
}

impl Clone for IntStorage {
    fn clone(&self) -> Self {
        self.to_vec().into()
    }
}

impl Deref for IntStorage {
    type Target = [i64];

    fn deref(&self) -> &[i64] {
        unsafe { std::slice::from_raw_parts(self.ptr, self.len) }
    }
}

impl DerefMut for IntStorage {
    fn deref_mut(&mut self) -> &mut [i64] {
        unsafe { std::slice::from_raw_parts_mut(self.ptr, self.len) }
    }
}

// The integer variant's payload follows the u8 tag, padded to the union's
// alignment. Both payloads have the same alignment (ValueVec contains a Vec).
#[cfg(feature = "jit")]
impl ArrayStore {
    const INT_PAYLOAD: usize =
        std::mem::offset_of!(ArrayStore, items) + std::mem::align_of::<Items>();
    pub(crate) const INT_TAG: i64 = 0;
    pub(crate) const TAG_OFFSET: i32 = std::mem::offset_of!(ArrayStore, items) as i32;
    pub(crate) const LOCK_OFFSET: i32 = std::mem::offset_of!(ArrayStore, lock) as i32;
    pub(crate) const INT_PTR_OFFSET: i32 =
        (Self::INT_PAYLOAD + std::mem::offset_of!(IntStorage, ptr)) as i32;
    pub(crate) const INT_LEN_OFFSET: i32 =
        (Self::INT_PAYLOAD + std::mem::offset_of!(IntStorage, len)) as i32;
    pub(crate) const INT_CAP_OFFSET: i32 =
        (Self::INT_PAYLOAD + std::mem::offset_of!(IntStorage, cap)) as i32;
}

/// The integer in `v`, if it is one.
#[inline(always)]
fn int_of(v: &Value) -> Option<i64> {
    match v {
        Value::Integer(n) => Some(*n),
        _ => None,
    }
}

impl ArrayStore {
    /// An empty array.
    pub fn new() -> ArrayStore {
        ArrayStore::default()
    }

    /// An array of `ints`.
    pub fn from_ints(ints: Vec<i64>) -> ArrayStore {
        ArrayStore {
            items: Items::Ints(ints.into()),
            lock: LockFlag::default(),
        }
    }

    /// An array of `values`, stored as integers when every one is.
    pub fn from_values(values: Vec<Value>) -> ArrayStore {
        let items = if values.iter().all(|v| matches!(v, Value::Integer(_))) {
            Items::Ints(values.iter().filter_map(int_of).collect::<Vec<_>>().into())
        } else {
            Items::Values(values.into())
        };
        ArrayStore {
            items,
            lock: LockFlag::default(),
        }
    }

    /// The general storage, switching to it if the array holds integers.
    fn values_storage(&mut self) -> &mut Vec<Value> {
        if let Items::Ints(ints) = &mut self.items {
            let values: Vec<Value> = ints.iter().map(|&n| Value::Integer(n)).collect();
            self.items = Items::Values(values.into());
        }
        match &mut self.items {
            Items::Values(values) => &mut values.0,
            Items::Ints(_) => unreachable!("switched to values above"),
        }
    }

    /// The elements as a mutable `Vec<Value>`, switching to general storage.
    /// For changes no other method covers.
    pub fn values_mut(&mut self) -> &mut Vec<Value> {
        self.values_storage()
    }

    #[inline]
    pub fn len(&self) -> usize {
        match &self.items {
            Items::Ints(ints) => ints.len(),
            Items::Values(values) => values.len(),
        }
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Element `i`.
    #[inline]
    pub fn get(&self, i: usize) -> Option<Value> {
        match &self.items {
            Items::Ints(ints) => ints.get(i).map(|&n| Value::Integer(n)),
            Items::Values(values) => values.get(i).cloned(),
        }
    }

    /// Element `i` when it is an integer.
    #[inline]
    pub fn get_int(&self, i: usize) -> Option<i64> {
        match &self.items {
            Items::Ints(ints) => ints.get(i).copied(),
            Items::Values(values) => values.get(i).and_then(int_of),
        }
    }

    /// The first element.
    pub fn first(&self) -> Option<Value> {
        self.get(0)
    }

    /// The last element.
    pub fn last(&self) -> Option<Value> {
        self.len().checked_sub(1).and_then(|i| self.get(i))
    }

    /// The elements, when the array stores integers.
    pub fn as_ints(&self) -> Option<&[i64]> {
        match &self.items {
            Items::Ints(ints) => Some(ints),
            Items::Values(_) => None,
        }
    }

    /// The elements, when the array uses general storage.
    pub fn as_values(&self) -> Option<&[Value]> {
        match &self.items {
            Items::Ints(_) => None,
            Items::Values(values) => Some(values),
        }
    }

    /// The index of the first element equal to `target`.
    pub fn position(&self, target: &Value) -> Option<usize> {
        match &self.items {
            Items::Ints(ints) => match target {
                Value::Integer(n) => ints.iter().position(|x| x == n),
                _ => ints.iter().position(|&x| Value::Integer(x) == *target),
            },
            Items::Values(values) => values.iter().position(|v| v == target),
        }
    }

    /// Every element, in order.
    pub fn iter(&self) -> Iter<'_> {
        match &self.items {
            Items::Ints(ints) => Iter::Ints(ints.iter()),
            Items::Values(values) => Iter::Values(values.iter()),
        }
    }

    /// The elements as a new `Vec`.
    pub fn to_vec(&self) -> Vec<Value> {
        self.iter().collect()
    }

    /// The elements as a `Vec`, consuming the array.
    pub fn into_vec(self) -> Vec<Value> {
        match self.items {
            Items::Ints(ints) => ints.into_vec().into_iter().map(Value::Integer).collect(),
            Items::Values(values) => values.into_vec(),
        }
    }

    /// Elements `start..end` as a new, unlocked array.
    pub fn slice(&self, start: usize, end: usize) -> ArrayStore {
        match &self.items {
            Items::Ints(ints) => ArrayStore::from_ints(ints[start..end].to_vec()),
            Items::Values(values) => ArrayStore::from_values(values[start..end].to_vec()),
        }
    }

    /// Replaces element `i`. Panics when `i` is out of range, like slice indexing.
    pub fn set(&mut self, i: usize, value: Value) {
        if let (Items::Ints(ints), Some(n)) = (&mut self.items, int_of(&value)) {
            ints[i] = n;
            return;
        }
        self.values_storage()[i] = value;
    }

    pub fn push(&mut self, value: Value) {
        if let (Items::Ints(ints), Some(n)) = (&mut self.items, int_of(&value)) {
            ints.mutate(|ints| ints.push(n));
            return;
        }
        self.values_storage().push(value);
    }

    /// Inserts at `i`. Panics when `i > len`, like `Vec::insert`.
    pub fn insert(&mut self, i: usize, value: Value) {
        if let (Items::Ints(ints), Some(n)) = (&mut self.items, int_of(&value)) {
            ints.mutate(|ints| ints.insert(i, n));
            return;
        }
        self.values_storage().insert(i, value);
    }

    pub fn pop(&mut self) -> Option<Value> {
        match &mut self.items {
            Items::Ints(ints) => ints.mutate(Vec::pop).map(Value::Integer),
            Items::Values(values) => values.pop(),
        }
    }

    /// Removes element `i`. Panics when `i` is out of range, like `Vec::remove`.
    pub fn remove(&mut self, i: usize) -> Value {
        match &mut self.items {
            Items::Ints(ints) => Value::Integer(ints.mutate(|ints| ints.remove(i))),
            Items::Values(values) => values.remove(i),
        }
    }

    pub fn truncate(&mut self, len: usize) {
        match &mut self.items {
            Items::Ints(ints) => ints.mutate(|ints| ints.truncate(len)),
            Items::Values(values) => values.truncate(len),
        }
    }

    pub fn clear(&mut self) {
        self.truncate(0);
    }

    pub fn reverse(&mut self) {
        match &mut self.items {
            Items::Ints(ints) => ints.reverse(),
            Items::Values(values) => values.reverse(),
        }
    }

    pub fn swap(&mut self, a: usize, b: usize) {
        match &mut self.items {
            Items::Ints(ints) => ints.swap(a, b),
            Items::Values(values) => values.swap(a, b),
        }
    }

    /// The default language ordering sorts compact integers directly.
    pub(crate) fn sort_values(
        &mut self,
        compare: impl FnMut(&Value, &Value) -> std::cmp::Ordering,
    ) {
        match &mut self.items {
            Items::Ints(ints) => ints.sort_unstable(),
            Items::Values(values) => values.sort_by(compare),
        }
    }

    /// Sorts in place by `compare`, keeping equal elements in order.
    pub fn sort_by(&mut self, mut compare: impl FnMut(&Value, &Value) -> std::cmp::Ordering) {
        match &mut self.items {
            Items::Ints(ints) => {
                ints.sort_by(|a, b| compare(&Value::Integer(*a), &Value::Integer(*b)))
            }
            Items::Values(values) => values.sort_by(compare),
        }
    }

    /// Appends every value of `values`.
    pub fn extend(&mut self, values: impl IntoIterator<Item = Value>) {
        for v in values {
            self.push(v);
        }
    }

    /// Whether `lock` made this array read-only.
    #[inline]
    pub fn is_locked(&self) -> bool {
        self.lock.is_set()
    }

    /// Makes this array read-only.
    pub fn lock(&mut self) {
        self.lock.set();
    }

    /// Moves every element that may own other values onto `pending`,
    /// consuming the array. Integers own nothing and are dropped here.
    pub(crate) fn drain_into(self, pending: &mut Vec<Value>) {
        if let Items::Values(mut values) = self.items {
            pending.append(&mut values.0);
        }
    }
}

impl PartialEq for ArrayStore {
    fn eq(&self, other: &Self) -> bool {
        match (&self.items, &other.items) {
            (Items::Ints(a), Items::Ints(b)) => **a == **b,
            (Items::Values(a), Items::Values(b)) => a == b,
            _ => self.len() == other.len() && self.iter().eq(other.iter()),
        }
    }
}

impl fmt::Debug for ArrayStore {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

impl From<Vec<Value>> for ArrayStore {
    fn from(values: Vec<Value>) -> Self {
        ArrayStore::from_values(values)
    }
}

impl FromIterator<Value> for ArrayStore {
    fn from_iter<I: IntoIterator<Item = Value>>(iter: I) -> Self {
        ArrayStore::from_values(iter.into_iter().collect())
    }
}

/// The elements of an [`ArrayStore`], in order.
#[derive(Clone)]
pub enum Iter<'a> {
    Ints(std::slice::Iter<'a, i64>),
    Values(std::slice::Iter<'a, Value>),
}

impl Iterator for Iter<'_> {
    type Item = Value;

    #[inline]
    fn next(&mut self) -> Option<Value> {
        match self {
            Iter::Ints(it) => it.next().map(|&n| Value::Integer(n)),
            Iter::Values(it) => it.next().cloned(),
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        match self {
            Iter::Ints(it) => it.size_hint(),
            Iter::Values(it) => it.size_hint(),
        }
    }
}

impl DoubleEndedIterator for Iter<'_> {
    fn next_back(&mut self) -> Option<Value> {
        match self {
            Iter::Ints(it) => it.next_back().map(|&n| Value::Integer(n)),
            Iter::Values(it) => it.next_back().cloned(),
        }
    }
}

impl ExactSizeIterator for Iter<'_> {}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vm::value::OxStr;

    fn s(text: &str) -> Value {
        Value::String(OxStr::new(text))
    }

    #[test]
    fn integers_stay_compact_until_something_else_arrives() {
        let mut a = ArrayStore::new();
        a.push(Value::Integer(1));
        a.insert(0, Value::Integer(0));
        a.set(1, Value::Integer(5));
        assert_eq!(a.as_ints(), Some(&[0, 5][..]));
        a.push(s("x"));
        assert!(a.as_ints().is_none());
        assert_eq!(
            a.to_vec(),
            vec![Value::Integer(0), Value::Integer(5), s("x")]
        );
    }

    #[test]
    fn every_method_agrees_across_storages() {
        let ints = ArrayStore::from_values(vec![Value::Integer(3), Value::Integer(4)]);
        let mut general = ArrayStore::from_values(vec![Value::Integer(3), Value::Integer(4)]);
        general.values_mut();
        assert!(ints.as_ints().is_some() && general.as_ints().is_none());
        assert_eq!(ints, general);
        assert_eq!(ints.get(1), general.get(1));
        assert_eq!(ints.get_int(0), general.get_int(0));
        assert_eq!(ints.last(), general.last());
        assert_eq!(ints.to_vec(), general.to_vec());
        assert_eq!(ints.slice(1, 2), general.slice(1, 2));
        assert_eq!(
            ints.iter().rev().collect::<Vec<_>>(),
            general.iter().rev().collect::<Vec<_>>()
        );
        assert_eq!(format!("{ints:?}"), format!("{general:?}"));
    }

    #[test]
    fn position_agrees_across_storages() {
        let ints = ArrayStore::from_ints(vec![4, 7, 7]);
        let mut general = ints.clone();
        general.values_mut();
        for target in [
            Value::Integer(7),
            Value::Integer(9),
            Value::Float(7.0),
            s("7"),
        ] {
            assert_eq!(ints.position(&target), general.position(&target));
        }
        assert_eq!(ints.position(&Value::Integer(7)), Some(1));
    }

    #[test]
    fn mixed_contents_never_use_integer_storage() {
        let a = ArrayStore::from_values(vec![Value::Integer(1), Value::Float(1.0)]);
        assert!(a.as_ints().is_none());
        assert_eq!(a.get(1), Some(Value::Float(1.0)));
    }

    #[test]
    fn writes_of_other_kinds_switch_storage_in_place() {
        let mut a = ArrayStore::from_ints(vec![1, 2, 3]);
        a.set(1, s("two"));
        assert_eq!(
            a.to_vec(),
            vec![Value::Integer(1), s("two"), Value::Integer(3)]
        );
        let mut b = ArrayStore::from_ints(vec![1]);
        b.insert(0, Value::None);
        assert_eq!(b.to_vec(), vec![Value::None, Value::Integer(1)]);
    }

    #[test]
    fn copies_are_unlocked_and_locks_never_affect_equality() {
        let mut a = ArrayStore::from_ints(vec![1]);
        a.lock();
        let copy = a.clone();
        assert!(a.is_locked() && !copy.is_locked());
        assert_eq!(a, copy);
    }
}
