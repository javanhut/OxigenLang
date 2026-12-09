//! The global variables of one VM.
//!
//! Every name gets a slot the first time it is defined. A slot is its own heap
//! allocation, at a fixed address from creation until the table is dropped.
//! Slots are never removed or given to another name; undefining a name marks
//! its slot empty.
//!
//! Each table has a tag that no other table in the process ever has. A
//! [`GlobalSite`] (one per name constant of a chunk) records the tag and slot
//! a name resolved to. Its slot pointer is valid exactly when its tag equals
//! the tag of the table it is read against.
//!
//! Values change only through [`GlobalTable::assign`], [`GlobalTable::define`],
//! [`GlobalTable::define_typed`], [`GlobalTable::put`] and
//! [`GlobalTable::undefine`]. Each recomputes the bytes compiled code reads
//! (`defined`, `set_tag`) from the slot's rules.

use crate::vm::type_matches;
use crate::vm::value::{OxStr, Value};
use hashbrown::HashTable;
use std::cell::Cell;
use std::collections::HashMap;
use std::hash::BuildHasher;
use std::ptr::NonNull;
use std::sync::atomic::{AtomicU64, Ordering};

/// `GlobalSlot::set_tag` when the slot accepts any value without a check.
pub(crate) const SET_ANY: u8 = 0xFF;
/// `GlobalSlot::set_tag` when every store must go through [`GlobalTable::assign`].
pub(crate) const SET_CHECKED: u8 = 0xFE;

/// Source of table tags. 0 is never handed out, so a fresh site matches no table.
static NEXT_TAG: AtomicU64 = AtomicU64::new(1);

/// How a typed declaration binds its name.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Binding {
    /// `x <T> = v`: the name can't be reassigned.
    Immutable,
    /// `x <T> := v` or `x <T>`: the name can be reassigned with values of `T`.
    Mutable,
    /// `lock x <T> = v`: the name can never be reassigned or declared again.
    Locked,
}

impl Binding {
    /// The binding a `DefineGlobalTyped` mode operand stands for.
    pub(crate) fn from_mode(mode: u8) -> Binding {
        match mode {
            1 => Binding::Mutable,
            2 => Binding::Locked,
            _ => Binding::Immutable,
        }
    }
}

/// Why a write to a global was refused.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum GlobalError {
    /// The name has no value.
    Undefined,
    /// The name was declared with `lock`.
    Locked,
    /// The name was declared with `=` and a type.
    Immutable,
    /// The name is constrained to `expected` and the value is `actual`.
    Mismatch { expected: Box<str>, actual: String },
}

/// One global: its value, followed by the rules every write must obey.
///
/// The first three fields are read by compiled code at the `OFFSET_*` constants.
#[repr(C)]
pub(crate) struct GlobalSlot {
    value: Value,
    defined: bool,
    set_tag: u8,
    name: Box<str>,
    mutable: Option<bool>,
    locked: bool,
    constraint: Option<Box<str>>,
}

impl GlobalSlot {
    /// Byte offset of the value.
    #[cfg(feature = "jit")]
    pub(crate) const OFFSET_VALUE: i32 = std::mem::offset_of!(GlobalSlot, value) as i32;
    /// Byte offset of the `defined` byte: 1 when the slot holds a value.
    #[cfg(feature = "jit")]
    pub(crate) const OFFSET_DEFINED: i32 = std::mem::offset_of!(GlobalSlot, defined) as i32;
    /// Byte offset of `set_tag`: [`SET_ANY`], [`SET_CHECKED`], or the tag of
    /// the one kind of value that may be stored without a check.
    #[cfg(feature = "jit")]
    pub(crate) const OFFSET_SET_TAG: i32 = std::mem::offset_of!(GlobalSlot, set_tag) as i32;

    fn new(name: &str) -> GlobalSlot {
        GlobalSlot {
            value: Value::None,
            defined: false,
            set_tag: SET_CHECKED,
            name: name.into(),
            mutable: None,
            locked: false,
            constraint: None,
        }
    }

    /// Recomputes `set_tag` from the slot's rules.
    fn refresh(&mut self) {
        self.set_tag = if !self.defined || self.locked || self.mutable == Some(false) {
            SET_CHECKED
        } else {
            match &self.constraint {
                None => SET_ANY,
                Some(expected) => unchecked_tag(expected),
            }
        };
    }

    fn value(&self) -> Option<&Value> {
        self.defined.then_some(&self.value)
    }

    fn check_type(&self, value: &Value) -> Result<(), GlobalError> {
        let Some(expected) = &self.constraint else {
            return Ok(());
        };
        if self.set_tag == value.tag() {
            return Ok(());
        }
        let actual = value.effective_type_name();
        if type_matches(expected, &actual) {
            Ok(())
        } else {
            Err(GlobalError::Mismatch {
                expected: expected.clone(),
                actual,
            })
        }
    }

    fn store(&mut self, value: Value) {
        self.value = value;
        self.defined = true;
        self.refresh();
    }
}

/// The tag of a kind of value whose every member satisfies `expected`, so a
/// store of that kind needs no further check; [`SET_CHECKED`] if there is none.
///
/// Only kinds whose type name depends on nothing but the tag are considered.
fn unchecked_tag(expected: &str) -> u8 {
    let samples = [
        Value::Integer(0),
        Value::Float(0.0),
        Value::Char('a'),
        Value::Boolean(false),
        Value::Byte(0),
        Value::Uint(0),
        Value::None,
        Value::String(OxStr::default()),
    ];
    samples
        .iter()
        .find(|v| type_matches(expected, &v.effective_type_name()))
        .map_or(SET_CHECKED, Value::tag)
}

/// A name constant's cached resolution: which table it resolved in and to
/// which slot. Shared by the interpreter and compiled code, which reads it at
/// the `OFFSET_*` constants.
#[repr(C)]
#[derive(Debug)]
pub struct GlobalSite {
    tag: Cell<u64>,
    slot: Cell<*mut GlobalSlot>,
}

impl GlobalSite {
    /// Byte offset of the tag of the table the site resolved in; 0 when unresolved.
    #[cfg(feature = "jit")]
    pub(crate) const OFFSET_TAG: i32 = std::mem::offset_of!(GlobalSite, tag) as i32;
    /// Byte offset of the slot pointer, valid only while the tag matches.
    #[cfg(feature = "jit")]
    pub(crate) const OFFSET_SLOT: i32 = std::mem::offset_of!(GlobalSite, slot) as i32;
}

impl Default for GlobalSite {
    fn default() -> Self {
        GlobalSite {
            tag: Cell::new(0),
            slot: Cell::new(std::ptr::null_mut()),
        }
    }
}

impl Clone for GlobalSite {
    fn clone(&self) -> Self {
        GlobalSite {
            tag: Cell::new(self.tag.get()),
            slot: Cell::new(self.slot.get()),
        }
    }
}

/// The global variables of one VM. See the module docs.
pub(crate) struct GlobalTable {
    tag: u64,
    slots: Vec<NonNull<GlobalSlot>>,
    index: HashTable<u32>,
}

impl GlobalTable {
    /// Byte offset of the table's tag, compared against [`GlobalSite`] tags by compiled code.
    pub(crate) const OFFSET_TAG: usize = std::mem::offset_of!(GlobalTable, tag);

    pub(crate) fn new() -> GlobalTable {
        GlobalTable {
            tag: NEXT_TAG.fetch_add(1, Ordering::Relaxed),
            slots: Vec::new(),
            index: HashTable::new(),
        }
    }

    fn hash(name: &str) -> u64 {
        static STATE: std::sync::OnceLock<hashbrown::DefaultHashBuilder> =
            std::sync::OnceLock::new();
        STATE.get_or_init(Default::default).hash_one(name)
    }

    /// Slot `id`. Every pointer in `slots` comes from `Box::into_raw` in
    /// `slot_for` and is freed only by `Drop`.
    fn slot(&self, id: u32) -> &GlobalSlot {
        unsafe { self.slots[id as usize].as_ref() }
    }

    /// Slot `id`, uniquely borrowed through `&mut self`.
    fn slot_mut(&mut self, id: u32) -> &mut GlobalSlot {
        unsafe { self.slots[id as usize].as_mut() }
    }

    fn find(&self, name: &str) -> Option<u32> {
        self.index
            .find(Self::hash(name), |&id| &*self.slot(id).name == name)
            .copied()
    }

    /// The slot for `name`, made empty if the name has none yet.
    fn slot_for(&mut self, name: &str) -> u32 {
        if let Some(id) = self.find(name) {
            return id;
        }
        let id = u32::try_from(self.slots.len()).expect("fewer than 2^32 globals");
        let ptr = Box::into_raw(Box::new(GlobalSlot::new(name)));
        self.slots.push(unsafe { NonNull::new_unchecked(ptr) });
        let slots = &self.slots;
        self.index.insert_unique(Self::hash(name), id, |&i| {
            Self::hash(&unsafe { slots[i as usize].as_ref() }.name)
        });
        id
    }

    /// The slot `site` resolved to in this table, if it resolved here. Only
    /// `resolve` on this table stores this table's tag in a site.
    fn cached(&self, site: &GlobalSite) -> Option<&GlobalSlot> {
        if site.tag.get() != self.tag {
            return None;
        }
        Some(unsafe { &*site.slot.get() })
    }

    /// Mutable form of `cached`.
    fn cached_mut(&mut self, site: &GlobalSite) -> Option<&mut GlobalSlot> {
        if site.tag.get() != self.tag {
            return None;
        }
        Some(unsafe { &mut *site.slot.get() })
    }

    /// Points `site` at `name`'s slot, if the name was ever defined here.
    fn resolve(&self, site: &GlobalSite, name: &str) -> bool {
        match self.find(name) {
            Some(id) => {
                site.tag.set(self.tag);
                site.slot.set(self.slots[id as usize].as_ptr());
                true
            }
            None => false,
        }
    }

    /// The value at `site`, if the site already resolved in this table.
    /// `None` means "ask by name", not "undefined".
    #[inline]
    pub(crate) fn read_cached(&self, site: &GlobalSite) -> Option<&Value> {
        self.cached(site).and_then(GlobalSlot::value)
    }

    /// The value of `name`, pointing `site` at its slot on the way.
    pub(crate) fn read(&self, site: &GlobalSite, name: &str) -> Option<&Value> {
        if self.read_cached(site).is_none() && !self.resolve(site, name) {
            return None;
        }
        self.read_cached(site)
    }

    /// Reassigns an existing global (`x = v`). `name` is asked for only when
    /// `site` has not resolved in this table yet.
    #[inline]
    pub(crate) fn assign(
        &mut self,
        site: &GlobalSite,
        name: impl FnOnce() -> OxStr,
        value: Value,
    ) -> Result<(), GlobalError> {
        if site.tag.get() != self.tag && !self.resolve(site, &name()) {
            return Err(GlobalError::Undefined);
        }
        let slot = self.cached_mut(site).ok_or(GlobalError::Undefined)?;
        if slot.set_tag == SET_ANY {
            slot.value = value;
            return Ok(());
        }
        if !slot.defined {
            return Err(GlobalError::Undefined);
        }
        if slot.locked {
            return Err(GlobalError::Locked);
        }
        if slot.mutable == Some(false) {
            return Err(GlobalError::Immutable);
        }
        slot.check_type(&value)?;
        slot.value = value;
        Ok(())
    }

    /// Declares `name` without a type (`x := v`). A type set by an earlier
    /// typed declaration still applies.
    pub(crate) fn define(&mut self, name: &str, value: Value) -> Result<(), GlobalError> {
        let id = self.slot_for(name);
        let slot = self.slot_mut(id);
        if slot.locked {
            return Err(GlobalError::Locked);
        }
        slot.check_type(&value)?;
        slot.store(value);
        Ok(())
    }

    /// Declares `name` with a binding and, when given, a type constraint that
    /// replaces any earlier one.
    pub(crate) fn define_typed(
        &mut self,
        name: &str,
        value: Value,
        binding: Binding,
        constraint: Option<&str>,
    ) -> Result<(), GlobalError> {
        let id = self.slot_for(name);
        let slot = self.slot_mut(id);
        if slot.locked {
            return Err(GlobalError::Locked);
        }
        slot.mutable = Some(binding == Binding::Mutable);
        slot.locked = binding == Binding::Locked;
        if let Some(c) = constraint {
            slot.constraint = Some(c.into());
        }
        slot.store(value);
        Ok(())
    }

    /// Sets `name` to `value` on the host's behalf, bypassing the rules
    /// scripts are held to, which stay as they were.
    pub(crate) fn put(&mut self, name: &str, value: Value) {
        let id = self.slot_for(name);
        self.slot_mut(id).store(value);
    }

    /// Removes `name`'s value. Its slot stays reserved for it.
    pub(crate) fn undefine(&mut self, name: &str) {
        if let Some(id) = self.find(name) {
            let slot = self.slot_mut(id);
            slot.value = Value::None;
            slot.defined = false;
            slot.refresh();
        }
    }

    /// The value of `name`, if it has one.
    pub(crate) fn get(&self, name: &str) -> Option<&Value> {
        self.find(name).and_then(|id| self.slot(id).value())
    }

    /// Whether `name` may be reassigned: false only after `x <T> = v` or `lock`.
    pub(crate) fn is_mutable(&self, name: &str) -> bool {
        self.find(name)
            .and_then(|id| self.slot(id).mutable)
            .unwrap_or(true)
    }

    /// Whether `name` carries a type constraint.
    pub(crate) fn is_typed(&self, name: &str) -> bool {
        self.find(name)
            .is_some_and(|id| self.slot(id).constraint.is_some())
    }

    /// Every defined global, in the order the names were first defined.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (&str, &Value)> {
        (0..self.slots.len()).filter_map(|i| {
            let slot = self.slot(i as u32);
            slot.value().map(|v| (&*slot.name, v))
        })
    }

    /// The defined globals as a plain map, consuming the table.
    pub(crate) fn into_map(self) -> HashMap<String, Value> {
        self.iter()
            .map(|(name, v)| (name.to_string(), v.clone()))
            .collect()
    }
}

impl Default for GlobalTable {
    fn default() -> Self {
        Self::new()
    }
}

impl Drop for GlobalTable {
    fn drop(&mut self) {
        for ptr in self.slots.drain(..) {
            drop(unsafe { Box::from_raw(ptr.as_ptr()) });
        }
    }
}

impl std::fmt::Debug for GlobalTable {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_map().entries(self.iter()).finish()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn name(s: &'static str) -> impl FnOnce() -> OxStr {
        move || OxStr::new(s)
    }

    #[test]
    fn site_resolves_once_and_reads_after_redefinition() {
        let mut t = GlobalTable::new();
        t.define("x", Value::Integer(1)).unwrap();
        let site = GlobalSite::default();
        assert!(t.read_cached(&site).is_none());
        assert_eq!(t.read(&site, "x"), Some(&Value::Integer(1)));
        t.define("x", Value::Integer(2)).unwrap();
        assert_eq!(t.read_cached(&site), Some(&Value::Integer(2)));
    }

    #[test]
    fn a_site_resolved_in_one_table_is_ignored_by_another() {
        let mut a = GlobalTable::new();
        let mut b = GlobalTable::new();
        a.define("x", Value::Integer(1)).unwrap();
        b.define("x", Value::Integer(2)).unwrap();
        let site = GlobalSite::default();
        assert_eq!(a.read(&site, "x"), Some(&Value::Integer(1)));
        assert!(b.read_cached(&site).is_none());
        assert_eq!(b.read(&site, "x"), Some(&Value::Integer(2)));
        assert!(a.read_cached(&site).is_none());
    }

    #[test]
    fn a_site_outlives_its_table_safely() {
        let site = GlobalSite::default();
        {
            let mut a = GlobalTable::new();
            a.define("x", Value::Integer(1)).unwrap();
            assert!(a.read(&site, "x").is_some());
        }
        let b = GlobalTable::new();
        assert!(b.read_cached(&site).is_none());
    }

    #[test]
    fn slots_keep_their_address_as_the_table_grows() {
        let mut t = GlobalTable::new();
        t.define("first", Value::Integer(7)).unwrap();
        let site = GlobalSite::default();
        t.read(&site, "first");
        let before = site.slot.get();
        for i in 0..10_000 {
            t.define(&format!("g{i}"), Value::Integer(i)).unwrap();
        }
        assert_eq!(site.slot.get(), before);
        assert_eq!(t.read_cached(&site), Some(&Value::Integer(7)));
    }

    #[test]
    fn assign_obeys_every_rule() {
        let mut t = GlobalTable::new();
        let site = GlobalSite::default();
        assert_eq!(
            t.assign(&site, name("u"), Value::Integer(1)),
            Err(GlobalError::Undefined)
        );

        t.define_typed("i", Value::Integer(1), Binding::Immutable, Some("INTEGER"))
            .unwrap();
        let site = GlobalSite::default();
        assert_eq!(
            t.assign(&site, name("i"), Value::Integer(2)),
            Err(GlobalError::Immutable)
        );

        t.define_typed("l", Value::Integer(1), Binding::Locked, None)
            .unwrap();
        let site = GlobalSite::default();
        assert_eq!(
            t.assign(&site, name("l"), Value::Integer(2)),
            Err(GlobalError::Locked)
        );
        assert_eq!(t.define("l", Value::Integer(3)), Err(GlobalError::Locked));
        assert_eq!(
            t.define_typed("l", Value::Integer(3), Binding::Mutable, None),
            Err(GlobalError::Locked)
        );

        t.define_typed("m", Value::Integer(1), Binding::Mutable, Some("INTEGER"))
            .unwrap();
        let site = GlobalSite::default();
        assert_eq!(t.assign(&site, name("m"), Value::Integer(5)), Ok(()));
        assert!(matches!(
            t.assign(&site, name("m"), Value::Float(1.0)),
            Err(GlobalError::Mismatch { .. })
        ));
        assert_eq!(t.get("m"), Some(&Value::Integer(5)));
        assert!(matches!(
            t.define("m", Value::Boolean(true)),
            Err(GlobalError::Mismatch { .. })
        ));
    }

    #[test]
    fn undefine_keeps_the_slot_and_blocks_reads_and_writes() {
        let mut t = GlobalTable::new();
        t.define("x", Value::Integer(1)).unwrap();
        let site = GlobalSite::default();
        t.read(&site, "x");
        t.undefine("x");
        assert!(t.read_cached(&site).is_none());
        assert_eq!(
            t.assign(&site, name("x"), Value::Integer(2)),
            Err(GlobalError::Undefined)
        );
        t.put("x", Value::Integer(3));
        assert_eq!(t.read_cached(&site), Some(&Value::Integer(3)));
    }

    #[test]
    fn set_tag_is_derived_from_the_rules() {
        let mut t = GlobalTable::new();
        let tag_of = |t: &GlobalTable, n: &str| t.slot(t.find(n).unwrap()).set_tag;
        t.define("free", Value::Integer(1)).unwrap();
        assert_eq!(tag_of(&t, "free"), SET_ANY);
        t.define_typed("int", Value::Integer(1), Binding::Mutable, Some("INTEGER"))
            .unwrap();
        assert_eq!(tag_of(&t, "int"), Value::Integer(0).tag());
        t.define_typed("both", Value::Integer(1), Binding::Mutable, Some("Point"))
            .unwrap();
        assert_eq!(tag_of(&t, "both"), SET_CHECKED);
        t.define_typed("fixed", Value::Integer(1), Binding::Immutable, None)
            .unwrap();
        assert_eq!(tag_of(&t, "fixed"), SET_CHECKED);
        t.undefine("free");
        assert_eq!(tag_of(&t, "free"), SET_CHECKED);
    }

    #[test]
    fn every_unchecked_tag_admits_only_values_the_constraint_admits() {
        let names = [
            "INTEGER",
            "FLOAT",
            "CHAR",
            "BOOLEAN",
            "BYTE",
            "UINT",
            "NONE",
            "STRING",
            "GENERIC",
            "INTEGER || FLOAT",
            "Point",
            "ERROR",
        ];
        let values = [
            Value::Integer(3),
            Value::Float(1.5),
            Value::Char('z'),
            Value::Boolean(true),
            Value::Byte(9),
            Value::Uint(4),
            Value::None,
            Value::String(OxStr::new("s")),
        ];
        for expected in names {
            let tag = unchecked_tag(expected);
            for v in &values {
                if v.tag() == tag {
                    assert!(
                        type_matches(expected, &v.effective_type_name()),
                        "{expected} admits {v:?} unchecked but not by type_matches"
                    );
                }
            }
        }
    }
}
