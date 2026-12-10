//! Ordered, hash-indexed Map/Set backing stores.
//!
//! Entries sit in insertion order in a slot vector. Removing an entry leaves
//! an empty slot, so removal is O(1); empty slots are reclaimed once they
//! outnumber live entries, or by `compact` before positional access. The hash
//! index holds slot numbers only and hashes keys where they are stored, so
//! each key exists once. Keys with no hashable form (an `Array`, `Map` or
//! `StructInstance`) are kept out of the index and found by a linear scan.

use std::hash::{BuildHasher, Hasher};
use std::sync::OnceLock;

use hashbrown::{DefaultHashBuilder, HashTable};

use super::value::{LockFlag, OxStr, Value};

/// The hasher every map and set shares, seeded once per process.
fn hash_builder() -> &'static DefaultHashBuilder {
    static BUILDER: OnceLock<DefaultHashBuilder> = OnceLock::new();
    BUILDER.get_or_init(DefaultHashBuilder::default)
}

/// Float bits as a key: `-0.0` folds to `+0.0` and every NaN to one pattern.
#[inline]
fn f64_key_bits(f: f64) -> u64 {
    if f == 0.0 {
        0
    } else if f.is_nan() {
        0x7ff8_0000_0000_0000
    } else {
        f.to_bits()
    }
}

/// Feeds `v` into `h`. Returns false when `v` has no hashable form.
fn hash_into<H: Hasher>(v: &Value, h: &mut H) -> bool {
    match v {
        Value::Integer(i) => {
            h.write_u8(0);
            h.write_i64(*i);
        }
        Value::Float(f) => {
            h.write_u8(1);
            h.write_u64(f64_key_bits(*f));
        }
        Value::Boolean(b) => {
            h.write_u8(2);
            h.write_u8(u8::from(*b));
        }
        Value::Char(c) => {
            h.write_u8(3);
            h.write_u32(u32::from(*c));
        }
        Value::Byte(b) => {
            h.write_u8(4);
            h.write_u8(*b);
        }
        Value::Uint(u) => {
            h.write_u8(5);
            h.write_u64(*u);
        }
        Value::String(s) => {
            h.write_u8(6);
            h.write_u64(string_hash(s));
        }
        Value::None => h.write_u8(7),
        Value::Tuple(t) => {
            h.write_u8(8);
            h.write_usize(t.len());
            return t.iter().all(|e| hash_into(e, h));
        }
        _ => return false,
    }
    true
}

#[inline]
fn string_hash(s: &OxStr) -> u64 {
    s.collection_hash(|text| hash_builder().hash_one(text))
}

/// The key's hash, or `None` when it has no hashable form.
#[inline]
fn hash_key(v: &Value) -> Option<u64> {
    if let Value::String(s) = v {
        return Some(string_hash(s));
    }
    let mut h = hash_builder().build_hasher();
    hash_into(v, &mut h).then(|| h.finish())
}

/// Key equality for hashable keys. Kinds never mix (`Integer(1)` is not
/// `Float(1.0)`), `-0.0` equals `0.0`, and NaN equals NaN.
fn key_eq(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Integer(x), Value::Integer(y)) => x == y,
        (Value::Float(x), Value::Float(y)) => f64_key_bits(*x) == f64_key_bits(*y),
        (Value::Boolean(x), Value::Boolean(y)) => x == y,
        (Value::Char(x), Value::Char(y)) => x == y,
        (Value::Byte(x), Value::Byte(y)) => x == y,
        (Value::Uint(x), Value::Uint(y)) => x == y,
        (Value::String(x), Value::String(y)) => x == y,
        (Value::None, Value::None) => true,
        (Value::Tuple(x), Value::Tuple(y)) => {
            x.len() == y.len() && x.iter().zip(y.iter()).all(|(a, b)| key_eq(a, b))
        }
        _ => false,
    }
}

impl Value {
    /// Whether this value can be a map key or set element: int, uint, float,
    /// bool, char, byte, str, `None`, or a tuple of those.
    pub fn is_hashable(&self) -> bool {
        match self {
            Value::Integer(_)
            | Value::Float(_)
            | Value::Boolean(_)
            | Value::Char(_)
            | Value::Byte(_)
            | Value::Uint(_)
            | Value::String(_)
            | Value::None => true,
            Value::Tuple(t) => t.iter().all(Value::is_hashable),
            _ => false,
        }
    }
}

/// A stored entry and the key it is found by.
trait Keyed {
    fn key(&self) -> &Value;
}

impl Keyed for (Value, Value) {
    #[inline]
    fn key(&self) -> &Value {
        &self.0
    }
}

impl Keyed for Value {
    #[inline]
    fn key(&self) -> &Value {
        self
    }
}

/// Insertion-ordered entries with a hash index of slot numbers.
#[derive(Debug, Clone)]
struct Slots<E> {
    slots: Vec<Option<E>>,
    index: HashTable<u32>,
    live: usize,
}

impl<E> Default for Slots<E> {
    fn default() -> Self {
        Slots {
            slots: Vec::new(),
            index: HashTable::new(),
            live: 0,
        }
    }
}

impl<E: Keyed> Slots<E> {
    #[inline]
    fn len(&self) -> usize {
        self.live
    }

    #[inline]
    fn iter(&self) -> impl DoubleEndedIterator<Item = &E> + Clone {
        self.slots.iter().flatten()
    }

    /// The slot holding `key`.
    #[inline]
    fn find(&self, key: &Value) -> Option<usize> {
        self.find_hashed(hash_key(key), key)
    }

    /// The slot holding `key`, whose hash is `hash`.
    fn find_hashed(&self, hash: Option<u64>, key: &Value) -> Option<usize> {
        match hash {
            Some(h) => {
                let slots = &self.slots;
                self.index
                    .find(h, |&i| {
                        slots[i as usize]
                            .as_ref()
                            .is_some_and(|e| key_eq(e.key(), key))
                    })
                    .map(|&i| i as usize)
            }
            None => self
                .slots
                .iter()
                .position(|e| e.as_ref().is_some_and(|e| e.key() == key)),
        }
    }

    #[inline]
    fn get(&self, key: &Value) -> Option<&E> {
        self.find(key).and_then(|i| self.slots[i].as_ref())
    }

    /// Appends an entry whose key, hashing to `hash`, is known to be absent.
    fn push_hashed(&mut self, hash: Option<u64>, entry: E) {
        let i = u32::try_from(self.slots.len()).expect("a map or set holds at most 2^32 entries");
        if let Some(h) = hash {
            let slots = &self.slots;
            self.index.insert_unique(h, i, |&j| {
                slots[j as usize]
                    .as_ref()
                    .and_then(|e| hash_key(e.key()))
                    .unwrap_or(0)
            });
        }
        self.slots.push(Some(entry));
        self.live += 1;
    }

    /// Removes and returns the entry for `key`.
    fn remove(&mut self, key: &Value) -> Option<E> {
        let slot = match hash_key(key) {
            Some(h) => {
                let slots = &self.slots;
                let found = self.index.find_entry(h, |&i| {
                    slots[i as usize]
                        .as_ref()
                        .is_some_and(|e| key_eq(e.key(), key))
                });
                found.ok()?.remove().0 as usize
            }
            None => self
                .slots
                .iter()
                .position(|e| e.as_ref().is_some_and(|e| e.key() == key))?,
        };
        let entry = self.slots[slot].take();
        self.live -= 1;
        self.trim();
        if self.slots.len() > 2 * self.live + 8 {
            self.compact();
        }
        entry
    }

    /// Removes and returns the newest entry.
    fn pop(&mut self) -> Option<E> {
        self.trim();
        let entry = self.slots.pop()??;
        if let Some(h) = hash_key(entry.key()) {
            let last = u32::try_from(self.slots.len()).expect("slot numbers fit in u32");
            if let Ok(found) = self.index.find_entry(h, |&i| i == last) {
                found.remove();
            }
        }
        self.live -= 1;
        self.trim();
        Some(entry)
    }

    /// Drops empty slots at the end.
    #[inline]
    fn trim(&mut self) {
        while matches!(self.slots.last(), Some(None)) {
            self.slots.pop();
        }
    }

    /// Closes every empty slot, so positions run `0..len()` with no gaps.
    fn compact(&mut self) {
        if self.slots.len() == self.live {
            return;
        }
        let mut moved = vec![0u32; self.slots.len()];
        let mut next = 0u32;
        for (old, slot) in self.slots.iter().enumerate() {
            if slot.is_some() {
                moved[old] = next;
                next += 1;
            }
        }
        for i in self.index.iter_mut() {
            *i = moved[*i as usize];
        }
        self.slots.retain(Option::is_some);
    }

    /// The entry at position `pos` in insertion order.
    fn get_index(&self, pos: usize) -> Option<&E> {
        if self.slots.len() == self.live {
            self.slots.get(pos).and_then(Option::as_ref)
        } else {
            self.iter().nth(pos)
        }
    }

    /// Moves every entry out, leaving the store empty.
    fn drain(&mut self) -> impl Iterator<Item = E> + '_ {
        self.index.clear();
        self.live = 0;
        self.slots.drain(..).flatten()
    }
}

/// Insertion-ordered map with O(1) average lookup, insert and remove for
/// hashable keys.
#[derive(Debug, Clone, Default)]
pub struct OxMap {
    store: Slots<(Value, Value)>,
    locked: LockFlag,
}

impl OxMap {
    pub fn new() -> Self {
        Self::default()
    }

    /// Whether `lock` made this map read-only.
    pub fn is_locked(&self) -> bool {
        self.locked.is_set()
    }

    pub fn lock(&mut self) {
        self.locked.set();
    }

    /// Move every key and value into `out`, leaving the map empty.
    pub(crate) fn drain_into(&mut self, out: &mut Vec<Value>) {
        for (k, v) in self.store.drain() {
            out.push(k);
            out.push(v);
        }
    }

    pub fn len(&self) -> usize {
        self.store.len()
    }

    pub fn is_empty(&self) -> bool {
        self.store.len() == 0
    }

    /// The entries in insertion order.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = &(Value, Value)> + Clone {
        self.store.iter()
    }

    /// The entry at position `pos` in insertion order.
    pub fn get_index(&self, pos: usize) -> Option<&(Value, Value)> {
        self.store.get_index(pos)
    }

    /// Closes the gaps removals left, making `get_index` O(1).
    pub fn compact(&mut self) {
        self.store.compact();
    }

    pub fn get(&self, key: &Value) -> Option<&Value> {
        self.store.get(key).map(|(_, v)| v)
    }

    pub fn contains_key(&self, key: &Value) -> bool {
        self.store.find(key).is_some()
    }

    /// Insert or overwrite, preserving insertion order on overwrite.
    pub fn insert(&mut self, key: Value, val: Value) {
        let hash = hash_key(&key);
        match self.store.find_hashed(hash, &key) {
            Some(i) => {
                if let Some(e) = self.store.slots[i].as_mut() {
                    e.1 = val;
                }
            }
            None => self.store.push_hashed(hash, (key, val)),
        }
    }

    /// Remove by key, preserving the order of the rest. Returns the removed
    /// value.
    pub fn remove(&mut self, key: &Value) -> Option<Value> {
        self.store.remove(key).map(|(_, v)| v)
    }

    pub fn keys(&self) -> impl DoubleEndedIterator<Item = &Value> + Clone {
        self.store.iter().map(|(k, _)| k)
    }

    pub fn values(&self) -> impl DoubleEndedIterator<Item = &Value> + Clone {
        self.store.iter().map(|(_, v)| v)
    }

    pub fn from_pairs(pairs: Vec<(Value, Value)>) -> Self {
        let mut m = Self::new();
        for (k, v) in pairs {
            m.insert(k, v);
        }
        m
    }
}

impl PartialEq for OxMap {
    fn eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().all(|(k, v)| other.get(k) == Some(v))
    }
}

impl Drop for OxMap {
    fn drop(&mut self) {
        if self
            .iter()
            .any(|(k, v)| k.may_own_values() || v.may_own_values())
        {
            let mut values = Vec::with_capacity(self.len() * 2);
            self.drain_into(&mut values);
            crate::vm::value::drop_nested(values);
        }
    }
}

/// Insertion-ordered set with O(1) average membership, insert and remove for
/// hashable elements.
#[derive(Debug, Clone, Default)]
pub struct OxSet {
    store: Slots<Value>,
    locked: LockFlag,
}

impl OxSet {
    pub fn new() -> Self {
        Self::default()
    }

    /// Whether `lock` made this set read-only.
    pub fn is_locked(&self) -> bool {
        self.locked.is_set()
    }

    pub fn lock(&mut self) {
        self.locked.set();
    }

    /// Move every element into `out`, leaving the set empty.
    pub(crate) fn drain_into(&mut self, out: &mut Vec<Value>) {
        out.extend(self.store.drain());
    }

    pub fn len(&self) -> usize {
        self.store.len()
    }

    pub fn is_empty(&self) -> bool {
        self.store.len() == 0
    }

    /// The elements in insertion order.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = &Value> + Clone {
        self.store.iter()
    }

    /// The element at position `pos` in insertion order.
    pub fn get_index(&self, pos: usize) -> Option<&Value> {
        self.store.get_index(pos)
    }

    /// Closes the gaps removals left, making `get_index` O(1).
    pub fn compact(&mut self) {
        self.store.compact();
    }

    pub fn contains(&self, v: &Value) -> bool {
        self.store.find(v).is_some()
    }

    /// Insert if absent. Returns true if newly inserted.
    pub fn insert(&mut self, v: Value) -> bool {
        let hash = hash_key(&v);
        if self.store.find_hashed(hash, &v).is_some() {
            return false;
        }
        self.store.push_hashed(hash, v);
        true
    }

    /// Remove a value, preserving the order of the rest. Returns true if it
    /// was present.
    pub fn remove(&mut self, v: &Value) -> bool {
        self.store.remove(v).is_some()
    }

    /// Remove and return the most recently inserted value.
    pub fn pop(&mut self) -> Option<Value> {
        self.store.pop()
    }

    pub fn from_iter_dedup(vals: impl IntoIterator<Item = Value>) -> Self {
        let mut s = Self::new();
        for v in vals {
            s.insert(v);
        }
        s
    }
}

impl PartialEq for OxSet {
    fn eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().all(|i| other.contains(i))
    }
}

impl Drop for OxSet {
    fn drop(&mut self) {
        if self.iter().any(Value::may_own_values) {
            let mut values = Vec::with_capacity(self.len());
            self.drain_into(&mut values);
            crate::vm::value::drop_nested(values);
        }
    }
}
