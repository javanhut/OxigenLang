# Embedding Oxigen

Oxigen can run inside a Rust program, such as a game engine running gameplay
scripts. The host compiles a script, runs it on a `VM`, and then calls the
script's functions whenever it needs to: once per frame, on an event, and so
on. This page covers what the host can do with the VM.

```rust
use oxigen_core::{compiler::Compiler, lexer::Lexer, parser::Parser};
use oxigen_core::vm::{value::Value, VM};

let source = std::fs::read_to_string("game.oxi")?;
let mut parser = Parser::new(Lexer::new(&source), &source);
let program = parser.parse_program();
let function = Compiler::new().compile(&program).expect("compiles");

let mut vm = VM::new();
vm.set_file("game.oxi".into()); // so `introduce .module` resolves
vm.run(function)?;               // defines the script's functions

let on_update = vm.get_global("on_update").expect("defined");
vm.call_with_args(on_update, vec![Value::Float(1.0 / 60.0)])?;
```

A failed `run` or `call_with_args` returns the error and leaves the VM ready
for the next call.

## Native functions

`register_native` makes a Rust closure callable from scripts. Unlike the
built-in functions, a native is a closure, so it can hold the host's state:

```rust
let score = Rc::new(RefCell::new(0));
let seen = Rc::clone(&score);
vm.register_native("add_score", move |args| match args {
    [Value::Integer(n)] => {
        *seen.borrow_mut() += n;
        Ok(Value::None)
    }
    _ => Err("add_score takes one int".to_string()),
});
```

The script calls it like any function: `add_score(10)`. An `Err` becomes a
runtime error in the script, which the script can catch with `<guard>`.
Modules the script imports can call natives too.

To return a collection, build it with `Value::array(vec![...])` or
`Value::tuple(vec![...])`. Their elements are held in a `ValueVec`, which
derefs to `Vec<Value>` (so `a.borrow().len()` and `a.borrow_mut().push(v)`
work as before), and which frees deeply nested values without overflowing
your thread's stack. A raw `Vec<Value>` converts with `.into()`.

## Host values

`Value::host` wraps any Rust value that implements `PartialEq`, such as an
entity handle, so it can pass through a script untouched:

```rust
#[derive(PartialEq)]
struct Entity(u32);

vm.register_native("spawn", |args| match args {
    [Value::Integer(id)] => Ok(Value::host("Entity", Entity(*id as u32))),
    _ => Err("spawn takes one int".to_string()),
});
vm.register_native("entity_id", |args| match args.first().and_then(|v| v.host_ref::<Entity>()) {
    Some(e) => Ok(Value::Integer(e.0 as i64)),
    None => Err("not an Entity".to_string()),
});
```

A script can store a host value in variables, collections and struct fields,
and compare two with `==`, which compares the Rust values. `type()` reports
the name given to `Value::host`. Only the host can look inside, with
`host_ref::<T>()`.

## Capabilities

A new VM can do everything the `oxigen` command can, including reading files,
opening sockets and running programs. A host that runs scripts it does not
trust, a game loading mods for example, restricts it:

```rust
use oxigen_core::vm::Capability;

vm.restrict(&[]);                         // nothing outside the VM
vm.restrict(&[Capability::FileSystem]);   // files, but nothing else
```

| Capability | What it allows |
|---|---|
| `FileSystem` | Reading and writing files and directories (`io`, most of `os`) |
| `Network` | Sockets and HTTP (`net`, `api`); `net.download`, `net.upload` and `net.send_file` touch local files, so they need `FileSystem` too |
| `Process` | Running programs (`os.exec`, `os.spawn`), signals (`os.signals`), environment variables, the working directory, exiting |
| `Stdin` | Reading from standard input, which blocks until the user types |
| `Threads` | `diverge`/`converge`, and `channel` |
| `Sleep` | `time.sleep`, which blocks the thread running the script |
| `Ffi` | Loading C libraries and calling them (`ffi`). C code can do anything the process can, so never grant it to a script you would not run natively |

A script that calls `os.spawn` or `os.signals` installs signal handlers for
SIGINT, SIGTERM and SIGHUP (and any signal it subscribes to) in the host
process, plus an `atexit` hook that stops the children it started. A host
that handles those signals itself should leave `Process` out.

A script with `Ffi` can call any C function in the process, including
everything the other capabilities guard, so allowing it amounts to allowing
everything. A host that wants scripts to reach a particular C library safely
should wrap that library in `register_native` functions instead, and leave
`Ffi` out. See [FFI architecture](FFI_ARCHITECTURE.md#safety-and-sandboxing).

The language, the pure built-ins and the stdlib modules built on them keep
working. A call that needs a missing capability fails with an error naming
it. Modules the script imports run under the same restriction, and so do the
tasks it spawns, when `Threads` is allowed.

## Limits

A script with an endless loop would freeze the host. Two limits stop one, and
neither can be caught by the script:

- `vm.set_loop_budget(Some(n))` allows `n` more loop iterations, across runs
  and calls, until it is set again. Running out is a `loop budget exhausted`
  error. A host calling a script every frame sets the budget before each
  call. `None` removes the limit.
- `vm.interrupt_handle()` returns a handle that can be sent to another thread.
  Calling `interrupt()` on it stops the running script with an `interrupted`
  error at its next loop iteration.

Both apply to code the JIT has compiled and to imported modules. Unbounded
recursion needs neither: it ends in a `stack overflow` error.

## Tracing

A host that steps through a program, a debugger or a teaching tool for
example, asks the VM for a trace. The VM then reports one step immediately
before each statement of the script runs. From the terminal,
`oxigen --trace file.oxi` prints the steps to stderr:

```text
[trace] line 11   <script> #1
[trace]   line 2    fact #2  n = 3
[trace]     line 2    fact #3  n = 2
```

From Rust:

```rust
use oxigen_core::vm::trace::{TraceEvent, TraceOptions};

let mut vm = VM::new_interpreter();
let events = Rc::new(RefCell::new(Vec::new()));
let into = Rc::clone(&events);
vm.set_trace(TraceOptions::default(), move |event| into.borrow_mut().push(event));
vm.run(function)?;

for event in events.borrow().iter() {
    match event {
        TraceEvent::Step(step) => println!(
            "line {} in {} (frame {}, depth {}): {:?}",
            step.line,
            step.function.as_deref().unwrap_or("<script>"),
            step.frame_id,
            step.depth,
            step.locals,
        ),
        TraceEvent::Truncated { max_events } => println!("stopped after {max_events} steps"),
    }
}
```

**Each step shows the state before its statement runs.** The step for
`x = x + 1` holds the old `x`. The new value appears in the next step.

A `TraceStep` has these fields:

| Field | Meaning |
|---|---|
| `line`, `column` | Where the statement starts in the script, 1-based (`column` is 0 if unknown) |
| `function` | The running function's name. `None` at the top level or in an anonymous function |
| `frame_id` | One id per call, unique for the whole trace. Every recursive call gets a new one, and a frame keeps its id after the calls it makes return |
| `depth` | 0 for the frame `run` or `call_with_args` started, plus 1 for each nested call |
| `locals` | `(name, TraceValue)` for each variable the statement can see, in declaration order: parameters and block locals in a function, and the script's variables at the top level. Functions and type names are left out. A variable appears only once its declaration has run |

`TraceValue` is a deep copy taken when the step is recorded, so later
mutations never change an earlier step. Scalars become `None`, `Bool`, `Int`,
`Uint`, `Byte`, `Float`, `Char` and `Str` (cut at 256 characters). Compound
values become `List` (arrays, tuples and sets), `Map`, `Struct` and `Enum`.
Each carries an `id`, which is the same for every view of the same object within a
step, and stays the same across steps while that object lives. Two variables
pointing at one linked-list node therefore show the same `id`. A compound
value that contains itself (a cycle) shows `Ref(id)` where it comes back
around. Anything else (functions, modules, host values) is `Other`, with its
printed text.

`TraceOptions` bounds the work the trace does:

| Option | Default | Effect |
|---|---|---|
| `max_events` | 10 000 | After this many steps the sink gets one `Truncated` and nothing more. The program runs on to its normal end |
| `max_depth` | 64 | Values nested deeper become `Elided`. A linked list nests one level per node |
| `max_values` | 1 000 | Values copied per step, across all locals. Collections stop early. `len` still gives the real length |

Steps go only to the sink, never to standard output. A traced run prints the
same output, returns the same result and fails with the same errors as an
untraced one. `clear_trace` stops tracing.

Only the interpreter can trace. `set_trace` turns the VM's JIT off for the
rest of its life, so set it on a fresh VM, ideally `VM::new_interpreter()`.
Functions the JIT compiled before then keep running natively and report no
steps. Untraced VMs keep their JIT.

Tracing costs nothing when it is off. The interpreter loop is compiled twice,
once with the tracing hook and once without. A run picks the traced copy only
while a trace is set, so an untraced run uses a loop with no tracing code in it. The trace covers the script the VM runs.
The code of imported modules and tasks started with `diverge` are not traced,
but a callback from them into the script is.

## Hot reload

Imported modules are cached: importing one again reuses it. When a module's
file changes, invalidate it and run the script again:

```rust
vm.invalidate_module(Path::new("scripts/enemy.oxi"));
vm.run(compile(&main_source))?;   // imports enemy.oxi afresh
```

`invalidate_module` also drops every cached module that imported the changed
file, directly or not, and returns how many it dropped. Look functions up
again with `get_global` after a reload, since the old values still run the
old code. Keep game state in the host (or in a module that is not reloaded),
and a reload has nothing to migrate.

## Threads

A `VM` belongs to the thread that made it: its values are reference counted
without atomics, so it cannot be sent to another thread. Use one VM per
thread. The interrupt handle is the exception and can be sent anywhere.

`diverge`/`converge` run tasks on a worker pool shared by the whole process.
Each task runs on a fresh VM built from the declarations of the program that
spawned it, so tell the pool which program that is before running it:
`oxigen_core::concurrent::register_program(&function, &program, source, file,
false)` (pass `true` to keep the previously registered program's declarations
too, as the REPL does line by line). The last program registered is the one
new tasks run against, process-wide, so register and run one program at a
time; functions from imported modules find their module on their own. `set_src` still works for a host with one program per process. Host
natives and host values are not available inside spawned tasks.
