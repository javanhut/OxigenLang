//! `OxStr`: the shared, immutable string behind `Value::String` and
//! `Value::Error`.
//!
//! One allocation holds a header (strong count, then byte length and an
//! ASCII flag, then a cached collection hash) followed by the UTF-8 bytes. The flag makes character length
//! and character indexing O(1) for ASCII text. The handle is a single pointer to that allocation, and the
//! strong count sits at offset 0 of it, where `Rc` keeps its count; JIT code
//! that bumps the count of any heap `Value` in place relies on both.

use std::alloc::{Layout, alloc, dealloc, handle_alloc_error};
use std::borrow::Borrow;
use std::cell::Cell;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::marker::PhantomData;
use std::ops::Deref;
use std::ptr::NonNull;

#[repr(C)]
struct Header {
    strong: Cell<usize>,
    /// Byte length, with `ASCII_BIT` set when every byte is ASCII.
    meta: usize,
    collection_hash: Cell<u64>,
}

const ASCII_BIT: usize = 1 << (usize::BITS - 1);

const DATA_OFFSET: usize = std::mem::size_of::<Header>();

/// A reference-counted, immutable UTF-8 string in a single allocation.
pub struct OxStr {
    ptr: NonNull<Header>,
    _owns: PhantomData<Header>,
}

impl OxStr {
    /// Byte offset, from the pointer an `OxStr` holds, of its reference count.
    #[cfg(feature = "jit")]
    pub(crate) const STRONG_OFFSET: i32 = std::mem::offset_of!(Header, strong) as i32;
    /// Byte offset, from the pointer an `OxStr` holds, of the word holding the
    /// byte length with [`OxStr::ASCII_FLAG`].
    #[cfg(feature = "jit")]
    pub(crate) const META_OFFSET: i32 = std::mem::offset_of!(Header, meta) as i32;
    /// The meta-word bit set when every byte is ASCII; the rest of the word is the byte length.
    #[cfg(feature = "jit")]
    pub(crate) const ASCII_FLAG: u64 = ASCII_BIT as u64;

    fn layout(len: usize) -> Layout {
        let size = DATA_OFFSET
            .checked_add(len)
            .expect("string length overflows the address space");
        Layout::from_size_align(size, std::mem::align_of::<Header>())
            .expect("string length overflows the address space")
    }

    /// Allocates a header and space for `len` bytes. The caller must fill
    /// those bytes with UTF-8 before exposing the string.
    fn allocate(len: usize, ascii: bool) -> Self {
        let layout = Self::layout(len);
        unsafe {
            let raw = alloc(layout).cast::<Header>();
            let Some(ptr) = NonNull::new(raw) else {
                handle_alloc_error(layout)
            };
            raw.write(Header {
                strong: Cell::new(1),
                collection_hash: Cell::new(0),
                meta: len | if ascii { ASCII_BIT } else { 0 },
            });
            OxStr {
                ptr,
                _owns: PhantomData,
            }
        }
    }

    fn data_ptr(&self) -> *mut u8 {
        unsafe { self.ptr.as_ptr().cast::<u8>().add(DATA_OFFSET) }
    }

    /// A new string holding a copy of `s`.
    pub fn new(s: &str) -> Self {
        let text = Self::allocate(s.len(), s.is_ascii());
        unsafe { std::ptr::copy_nonoverlapping(s.as_ptr(), text.data_ptr(), s.len()) };
        text
    }

    pub(crate) fn concat(&self, rhs: &Self) -> Self {
        if self.is_empty() {
            return rhs.clone();
        }
        if rhs.is_empty() {
            return self.clone();
        }
        let left_len = self.byte_len();
        let right_len = rhs.byte_len();
        let text = Self::allocate(left_len + right_len, self.is_ascii() && rhs.is_ascii());
        unsafe {
            let dst = text.data_ptr();
            std::ptr::copy_nonoverlapping(self.data_ptr(), dst, left_len);
            std::ptr::copy_nonoverlapping(rhs.data_ptr(), dst.add(left_len), right_len);
        }
        text
    }

    /// Joins borrowed strings with one allocation and no intermediate buffer.
    pub(crate) fn join<'a>(
        parts: impl Iterator<Item = &'a Self> + Clone,
        separator: &Self,
    ) -> Self {
        let mut first_pass = parts.clone();
        let Some(first) = first_pass.next() else {
            return Self::default();
        };
        let mut len = first.byte_len();
        let mut ascii = first.is_ascii();
        for part in first_pass {
            len = len
                .checked_add(separator.byte_len())
                .and_then(|n| n.checked_add(part.byte_len()))
                .expect("string length overflows the address space");
            ascii &= separator.is_ascii() && part.is_ascii();
        }
        let text = Self::allocate(len, ascii);
        let mut written = 0;
        for (i, part) in parts.enumerate() {
            let sep = if i == 0 { "" } else { separator.as_str() };
            for bytes in [sep.as_bytes(), part.as_bytes()] {
                assert!(bytes.len() <= len - written);
                unsafe {
                    std::ptr::copy_nonoverlapping(
                        bytes.as_ptr(),
                        text.data_ptr().add(written),
                        bytes.len(),
                    );
                }
                written += bytes.len();
            }
        }
        assert_eq!(written, len);
        text
    }

    /// A one-character string. ASCII characters come from a per-thread table,
    /// so they share an allocation instead of making one.
    pub fn from_char(c: char) -> Self {
        thread_local! {
            static ASCII: Vec<OxStr> = (0u8..128).map(|b| OxStr::new((b as char).encode_utf8(&mut [0; 4]))).collect();
        }
        if c.is_ascii() {
            ASCII.with(|t| t[c as usize].clone())
        } else {
            OxStr::new(c.encode_utf8(&mut [0; 4]))
        }
    }

    #[inline(always)]
    fn header(&self) -> &Header {
        unsafe { self.ptr.as_ref() }
    }

    #[inline(always)]
    fn byte_len(&self) -> usize {
        self.header().meta & !ASCII_BIT
    }

    /// Whether every character is ASCII, so characters and bytes line up.
    #[inline(always)]
    pub fn is_ascii(&self) -> bool {
        self.header().meta & ASCII_BIT != 0
    }

    /// The number of characters: O(1) for ASCII text, a scan otherwise.
    #[inline]
    pub fn char_len(&self) -> usize {
        if self.is_ascii() {
            self.byte_len()
        } else {
            self.as_str().chars().count()
        }
    }

    /// The character at position `idx`: O(1) for ASCII text, a scan otherwise.
    #[inline]
    pub fn char_at(&self, idx: usize) -> Option<char> {
        if self.is_ascii() {
            self.as_bytes().get(idx).map(|&b| b as char)
        } else {
            self.as_str().chars().nth(idx)
        }
    }

    /// Characters `start..end` (clamped to the string) as a new string.
    pub fn char_slice(&self, start: usize, end: usize) -> OxStr {
        if start >= end {
            return OxStr::new("");
        }
        if self.is_ascii() {
            let len = self.byte_len();
            return OxStr::new(&self.as_str()[start.min(len)..end.min(len)]);
        }
        let s = self.as_str();
        let mut bounds = s
            .char_indices()
            .map(|(i, _)| i)
            .chain(std::iter::once(s.len()));
        let from = bounds.nth(start).unwrap_or(s.len());
        let to = bounds.nth(end - start - 1).unwrap_or(s.len());
        OxStr::new(&s[from..to])
    }

    /// The string's contents.
    #[inline(always)]
    pub fn as_str(&self) -> &str {
        unsafe {
            let data = self.ptr.as_ptr().cast::<u8>().add(DATA_OFFSET);
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(data, self.byte_len()))
        }
    }

    /// The hash for the VM's shared map and set seed. The general `Hash`
    /// implementation still hashes bytes for compatibility with borrowed str.
    #[inline]
    pub(crate) fn collection_hash(&self, compute: impl FnOnce(&str) -> u64) -> u64 {
        let cache = &self.header().collection_hash;
        let hash = cache.get();
        if hash != 0 {
            return hash;
        }
        // Reserve zero for the uninitialized cache.
        let hash = compute(self.as_str()).max(1);
        cache.set(hash);
        hash
    }

    /// Whether `a` and `b` are handles to the same allocation.
    #[inline(always)]
    pub fn ptr_eq(a: &Self, b: &Self) -> bool {
        a.ptr == b.ptr
    }

    /// How many handles share this allocation.
    #[inline]
    pub fn strong_count(this: &Self) -> usize {
        this.header().strong.get()
    }
}

impl Clone for OxStr {
    #[inline(always)]
    fn clone(&self) -> Self {
        let strong = &self.header().strong;
        let n = strong.get().wrapping_add(1);
        if n == 0 {
            std::process::abort();
        }
        strong.set(n);
        OxStr {
            ptr: self.ptr,
            _owns: PhantomData,
        }
    }
}

impl Drop for OxStr {
    #[inline]
    fn drop(&mut self) {
        let header = self.header();
        let n = header.strong.get() - 1;
        if n != 0 {
            header.strong.set(n);
            return;
        }
        let layout = Self::layout(header.meta & !ASCII_BIT);
        unsafe { dealloc(self.ptr.as_ptr().cast::<u8>(), layout) }
    }
}

impl Deref for OxStr {
    type Target = str;

    #[inline(always)]
    fn deref(&self) -> &str {
        self.as_str()
    }
}

impl AsRef<str> for OxStr {
    #[inline(always)]
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl Borrow<str> for OxStr {
    #[inline(always)]
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

impl Default for OxStr {
    fn default() -> Self {
        OxStr::new("")
    }
}

impl PartialEq for OxStr {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        OxStr::ptr_eq(self, other) || self.as_str() == other.as_str()
    }
}

impl Eq for OxStr {}

impl PartialEq<str> for OxStr {
    fn eq(&self, other: &str) -> bool {
        self.as_str() == other
    }
}

impl PartialEq<&str> for OxStr {
    fn eq(&self, other: &&str) -> bool {
        self.as_str() == *other
    }
}

impl PartialEq<String> for OxStr {
    fn eq(&self, other: &String) -> bool {
        self.as_str() == other.as_str()
    }
}

impl PartialOrd for OxStr {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for OxStr {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.as_str().cmp(other.as_str())
    }
}

impl Hash for OxStr {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.as_str().hash(state);
    }
}

impl fmt::Display for OxStr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(self.as_str(), f)
    }
}

impl fmt::Debug for OxStr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_str(), f)
    }
}

impl From<&str> for OxStr {
    fn from(s: &str) -> Self {
        OxStr::new(s)
    }
}

impl From<String> for OxStr {
    fn from(s: String) -> Self {
        OxStr::new(&s)
    }
}

impl From<&String> for OxStr {
    fn from(s: &String) -> Self {
        OxStr::new(s)
    }
}

impl From<&OxStr> for String {
    fn from(s: &OxStr) -> Self {
        s.as_str().to_owned()
    }
}

impl From<OxStr> for String {
    fn from(s: OxStr) -> Self {
        s.as_str().to_owned()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn one_word_with_count_at_offset_zero() {
        assert_eq!(std::mem::size_of::<OxStr>(), 8);
        assert_eq!(std::mem::size_of::<Option<OxStr>>(), 8);
        assert_eq!(std::mem::offset_of!(Header, strong), 0);
    }

    #[test]
    fn clone_and_drop_track_the_count() {
        let a = OxStr::new("hello");
        let b = a.clone();
        assert_eq!(OxStr::strong_count(&a), 2);
        assert!(OxStr::ptr_eq(&a, &b));
        drop(b);
        assert_eq!(OxStr::strong_count(&a), 1);
        assert_eq!(&*a, "hello");
    }

    #[test]
    fn holds_empty_and_multibyte_text() {
        assert_eq!(OxStr::new("").as_str(), "");
        let s = OxStr::new("héllo → 世界");
        assert_eq!(s.as_str(), "héllo → 世界");
        assert_eq!(s.chars().count(), 10);
        assert!(!s.is_ascii());
        assert_eq!(s.char_len(), 10);
        assert_eq!(s.char_at(1), Some('é'));
        assert_eq!(s.char_at(10), None);
        assert_eq!(s.char_slice(1, 5).as_str(), "éllo");
        assert_eq!(s.char_slice(8, 99).as_str(), "世界");
    }

    #[test]
    fn ascii_text_indexes_by_byte() {
        let s = OxStr::new("hello");
        assert!(s.is_ascii());
        assert_eq!(s.char_len(), 5);
        assert_eq!(s.char_at(4), Some('o'));
        assert_eq!(s.char_at(5), None);
        assert_eq!(s.char_slice(1, 3).as_str(), "el");
        assert_eq!(s.char_slice(3, 1).as_str(), "");
    }

    #[test]
    fn ascii_chars_are_shared() {
        assert!(OxStr::ptr_eq(
            &OxStr::from_char('a'),
            &OxStr::from_char('a')
        ));
        assert_eq!(OxStr::from_char('é').as_str(), "é");
    }

    #[test]
    fn collection_hash_is_shared_by_clones() {
        let key = OxStr::new("éclair");
        let mut hashes = 0;
        let mut hash = |_: &str| {
            hashes += 1;
            123
        };
        assert_eq!(key.collection_hash(&mut hash), 123);
        assert_eq!(key.clone().collection_hash(&mut hash), 123);
        assert_eq!(hashes, 1);
    }

    #[test]
    fn equal_contents_compare_and_hash_equal() {
        use std::collections::hash_map::DefaultHasher;
        let a = OxStr::new("k");
        let b = OxStr::new("k");
        assert_eq!(a, b);
        let h = |s: &OxStr| {
            let mut h = DefaultHasher::new();
            s.hash(&mut h);
            h.finish()
        };
        assert_eq!(h(&a), h(&b));
    }
}
