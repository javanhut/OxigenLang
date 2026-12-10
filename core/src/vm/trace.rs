//! Opt-in execution tracing: one [`TraceStep`] immediately before each
//! statement of the entry script runs. See `docs/embedding.md#tracing`.
//!
//! Each step's `locals` show the state **before** the statement at
//! `line`/`column` executes.

use std::rc::Rc;

use crate::vm::value::{Value, ValueRepr};

/// Where a statement's code starts in its function's bytecode, and the names
/// it can see there. Recorded by the compiler in [`Function::stmts`](crate::vm::value::Function::stmts).
#[derive(Debug, Clone)]
pub struct StmtInfo {
    /// Offset of the statement's first instruction.
    pub ip: usize,
    pub line: u32,
    pub column: u32,
    /// Visible variables in declaration order, innermost binding per name:
    /// `Some(slot)` is a local stack slot, `None` a top-level (global) variable.
    pub vars: Rc<[(Rc<str>, Option<u16>)]>,
}

/// Limits for a traced run. Every field bounds work the tracer does, so a
/// runaway program cannot make the trace itself unbounded.
#[derive(Debug, Clone, Copy)]
pub struct TraceOptions {
    /// Steps delivered before the trace stops with one [`TraceEvent::Truncated`].
    /// The program keeps running.
    pub max_events: usize,
    /// How deep a compound value is followed before it becomes [`TraceValue::Elided`].
    /// Linked lists nest one level per node, so this is also the longest list shown in full.
    pub max_depth: usize,
    /// Values captured per step, across all locals. Collections stop early once it runs out.
    pub max_values: usize,
}

impl Default for TraceOptions {
    fn default() -> Self {
        TraceOptions {
            max_events: 10_000,
            max_depth: 64,
            max_values: 1_000,
        }
    }
}

/// What the trace sink receives.
#[derive(Debug, Clone, PartialEq)]
pub enum TraceEvent {
    Step(TraceStep),
    /// Sent once, after `max_events` steps. No further events follow.
    Truncated {
        max_events: usize,
    },
}

/// The state just before one statement runs.
#[derive(Debug, Clone, PartialEq)]
pub struct TraceStep {
    /// 1-based source line of the statement about to run.
    pub line: u32,
    /// 1-based column of the statement's first token (0 if unknown).
    pub column: u32,
    /// The running function's name; `None` for the top-level script or an anonymous function.
    pub function: Option<String>,
    /// Unique per invocation for the life of the trace: each recursive call gets a new one.
    pub frame_id: u64,
    /// Call depth: 0 for the frame the host started (`run`/`call_with_args`), +1 per nested call.
    pub depth: usize,
    /// Variables visible to the statement, in declaration order. In the top-level script
    /// these are its top-level variables (functions and type names left out).
    pub locals: Vec<(String, TraceValue)>,
}

/// A deep copy of a value taken when the step was recorded.
#[derive(Debug, Clone, PartialEq)]
pub enum TraceValue {
    None,
    Bool(bool),
    Int(i64),
    Uint(u64),
    Byte(u8),
    Float(f64),
    Char(char),
    /// At most `MAX_STR_CHARS` characters; longer strings end in `…`.
    Str(String),
    /// Array, tuple or set. `len` is the real length; `items` may be shorter when the budget ran out.
    List {
        id: usize,
        kind: ListKind,
        items: Vec<TraceValue>,
        len: usize,
    },
    Map {
        id: usize,
        entries: Vec<(TraceValue, TraceValue)>,
        len: usize,
    },
    /// `fields` may be shorter than the struct's when the budget ran out.
    Struct {
        id: usize,
        name: String,
        fields: Vec<(String, TraceValue)>,
    },
    Enum {
        id: usize,
        name: String,
        variant: String,
        values: Vec<TraceValue>,
    },
    /// A compound value already being captured further up: a cycle back to `id`.
    Ref(usize),
    /// Not followed: `max_depth` or `max_values` reached.
    Elided {
        id: usize,
        type_name: String,
    },
    /// Anything else (functions, modules, host values, error values), as the script would print it.
    Other(String),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ListKind {
    Array,
    Tuple,
    Set,
}

const MAX_STR_CHARS: usize = 256;

/// The receiver a host passes to `VM::set_trace`.
pub type TraceSink = Box<dyn FnMut(TraceEvent)>;

pub(crate) struct Tracer {
    pub(crate) options: TraceOptions,
    pub(crate) sink: TraceSink,
    pub(crate) emitted: usize,
    pub(crate) next_frame_id: u64,
    /// The trace id of each entry of `VM::frames`; 0 until it reports a step.
    pub(crate) frame_ids: Vec<u64>,
}

/// Snapshots one step's values within the step's budget.
pub(crate) struct Snapshot {
    max_depth: usize,
    budget: usize,
    /// Ids of the compound values on the path from the local to here.
    path: Vec<usize>,
}

impl Snapshot {
    pub(crate) fn new(options: &TraceOptions) -> Self {
        Snapshot {
            max_depth: options.max_depth,
            budget: options.max_values,
            path: Vec::new(),
        }
    }

    pub(crate) fn value(&mut self, v: &Value) -> TraceValue {
        self.budget = self.budget.saturating_sub(1);
        let id = match v.repr() {
            ValueRepr::None => return TraceValue::None,
            ValueRepr::Boolean(b) => return TraceValue::Bool(b),
            ValueRepr::Integer(n) => return TraceValue::Int(n),
            ValueRepr::Uint(n) => return TraceValue::Uint(n),
            ValueRepr::Byte(n) => return TraceValue::Byte(n),
            ValueRepr::Float(n) => return TraceValue::Float(n),
            ValueRepr::Char(c) => return TraceValue::Char(c),
            ValueRepr::String(s) => return TraceValue::Str(clip(s)),
            ValueRepr::Array(rc) => addr(rc),
            ValueRepr::Tuple(rc) => addr(rc),
            ValueRepr::Map(rc) => addr(rc),
            ValueRepr::Set(rc) => addr(rc),
            ValueRepr::StructInstance(rc) => addr(rc),
            ValueRepr::EnumInstance(rc) => addr(rc),
            _ => return TraceValue::Other(v.to_string()),
        };
        if self.path.contains(&id) {
            return TraceValue::Ref(id);
        }
        if self.path.len() >= self.max_depth || self.budget == 0 {
            return TraceValue::Elided {
                id,
                type_name: v.type_name().to_string(),
            };
        }
        self.path.push(id);
        let out = self.compound(v, id);
        self.path.pop();
        out
    }

    fn compound(&mut self, v: &Value, id: usize) -> TraceValue {
        match v.repr() {
            ValueRepr::Array(a) => match a.try_borrow() {
                Ok(a) => self.list(id, ListKind::Array, a.len(), a.iter()),
                Err(_) => TraceValue::Other("<array being modified>".into()),
            },
            ValueRepr::Tuple(t) => self.list(id, ListKind::Tuple, t.len(), t.iter().cloned()),
            ValueRepr::Set(s) => match s.try_borrow() {
                Ok(s) => self.list(id, ListKind::Set, s.len(), s.iter().cloned()),
                Err(_) => TraceValue::Other("<set being modified>".into()),
            },
            ValueRepr::Map(m) => match m.try_borrow() {
                Ok(m) => {
                    let mut entries = Vec::new();
                    for (k, val) in m.iter() {
                        if self.budget == 0 {
                            break;
                        }
                        entries.push((self.value(k), self.value(val)));
                    }
                    TraceValue::Map {
                        id,
                        entries,
                        len: m.len(),
                    }
                }
                Err(_) => TraceValue::Other("<map being modified>".into()),
            },
            ValueRepr::StructInstance(si) => {
                let mut fields = Vec::new();
                for (slot, val) in si.layout().slots.iter().zip(si.field_slice()) {
                    if self.budget == 0 {
                        break;
                    }
                    fields.push((slot.0.clone(), self.value(val)));
                }
                TraceValue::Struct {
                    id,
                    name: si.struct_name().to_string(),
                    fields,
                }
            }
            ValueRepr::EnumInstance(e) => {
                let mut values = Vec::new();
                for val in e.values() {
                    if self.budget == 0 {
                        break;
                    }
                    values.push(self.value(val));
                }
                TraceValue::Enum {
                    id,
                    name: e.enum_name().to_string(),
                    variant: e.variant_name().to_string(),
                    values,
                }
            }
            _ => unreachable!("only compound values reach `compound`"),
        }
    }

    fn list(
        &mut self,
        id: usize,
        kind: ListKind,
        len: usize,
        items: impl Iterator<Item = Value>,
    ) -> TraceValue {
        let mut out = Vec::new();
        for item in items {
            if self.budget == 0 {
                break;
            }
            out.push(self.value(&item));
        }
        TraceValue::List {
            id,
            kind,
            items: out,
            len,
        }
    }
}

/// Identity of a heap value: its address. Equal ids in one step are the same
/// object; a live object keeps its id across steps.
fn addr<T>(rc: &Rc<T>) -> usize {
    Rc::as_ptr(rc) as *const () as usize
}

fn clip(s: &str) -> String {
    match s.char_indices().nth(MAX_STR_CHARS) {
        Some((cut, _)) => format!("{}…", &s[..cut]),
        None => s.to_string(),
    }
}

/// Compact, script-like text: `Node{val: 1, next: None}`, `[1, 2, …]`, `<cycle>`.
impl std::fmt::Display for TraceValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        fn items(
            f: &mut std::fmt::Formatter<'_>,
            items: &[TraceValue],
            len: usize,
        ) -> std::fmt::Result {
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    f.write_str(", ")?;
                }
                write!(f, "{item}")?;
            }
            if items.len() < len {
                f.write_str(if items.is_empty() { "…" } else { ", …" })?;
            }
            Ok(())
        }
        match self {
            TraceValue::None => f.write_str("None"),
            TraceValue::Bool(b) => f.write_str(if *b { "True" } else { "False" }),
            TraceValue::Int(n) => write!(f, "{n}"),
            TraceValue::Uint(n) => write!(f, "{n}"),
            TraceValue::Byte(n) => write!(f, "{n}"),
            TraceValue::Float(n) => write!(f, "{n}"),
            TraceValue::Char(c) => write!(f, "`{c}`"),
            TraceValue::Str(s) => write!(f, "{s:?}"),
            TraceValue::List {
                kind,
                items: list,
                len,
                ..
            } => {
                let (open, close) = match kind {
                    ListKind::Array => ("[", "]"),
                    ListKind::Tuple => ("(", ")"),
                    ListKind::Set => ("set(", ")"),
                };
                f.write_str(open)?;
                items(f, list, *len)?;
                f.write_str(close)
            }
            TraceValue::Map { entries, len, .. } => {
                f.write_str("{")?;
                for (i, (k, v)) in entries.iter().enumerate() {
                    if i > 0 {
                        f.write_str(", ")?;
                    }
                    write!(f, "{k}: {v}")?;
                }
                if entries.len() < *len {
                    f.write_str(if entries.is_empty() { "…" } else { ", …" })?;
                }
                f.write_str("}")
            }
            TraceValue::Struct { name, fields, .. } => {
                write!(f, "{name}{{")?;
                for (i, (k, v)) in fields.iter().enumerate() {
                    if i > 0 {
                        f.write_str(", ")?;
                    }
                    write!(f, "{k}: {v}")?;
                }
                f.write_str("}")
            }
            TraceValue::Enum {
                name,
                variant,
                values,
                ..
            } => {
                write!(f, "{name}.{variant}")?;
                if !values.is_empty() {
                    f.write_str("(")?;
                    items(f, values, values.len())?;
                    f.write_str(")")?;
                }
                Ok(())
            }
            TraceValue::Ref(_) => f.write_str("<cycle>"),
            TraceValue::Elided { type_name, .. } => write!(f, "<{} …>", type_name.to_lowercase()),
            TraceValue::Other(s) => f.write_str(s),
        }
    }
}
