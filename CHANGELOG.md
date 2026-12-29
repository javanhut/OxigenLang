# Changelog

## Unreleased

### Added: `oxigen check` looks at types, calls and members

`check` now reports calls with missing, extra, misnamed, swapped or wrongly
typed arguments, values that do not fit a declared variable, field or return
type, and members a module, struct or enum does not have. It reports only what
is certain to fail when the line runs, so untyped code stays quiet. An unknown
member of `self` is a warning, since a child struct may define it.

### Added: contracts

A function can state what it needs and what it promises:

```oxi
fun withdraw(balance <int>, amount <int>) <int>
    requires amount <= balance
    ensures result >= 0
{
    balance - amount
}
```

Both are checked on every call, under the interpreter and the JIT. A broken one
is error `E0042` and shows the arguments or the returned value. `requires` and
`ensures` are keywords only in this position.

In an `ensures`, `old(value)` is what `value` was when the function was called,
so a promise can compare before and after: `ensures balance == old(balance) +
amount`. Collections and structs are copied, so later changes do not show.

### Added: tooling

- `oxigen guide` prints the language on one page, and `oxigen guide <topic>`
  a full guide.
- `oxigen test --json` reports each test as JSON, and `-k text` runs only the
  tests whose name contains `text`. An unknown option is now an error.
- `oxigen check --fix` applies the fixes that are certain.
- Misspelled names get a "did you mean" in `check`, `doc`, and at runtime.

### Changed: more specific error codes

Type mismatches are `E0040`, unknown members `E0041` and undefined variables
`E0038` at runtime, where all of them used to be `E0031`.

### Fixed

- `oxigen explain --list`, which an error message recommends, now works.
- An error at `skip` or `stop` pointed at the wrong column.

## 0.2.4

### Fixed: return types no longer slow down the JIT

A declared return type made recursive and closure-called functions 3.5 to 5
times slower under the JIT: `fib(n <int>) <int>` took 199 ms where the
unannotated version took 55 ms. The check boxed the result out of its register
and called a runtime helper on every return, and a typed `fun(y) <int> { x + y }`
was no longer inlined at its call site. Now a result that is already an int or
float in a register skips the check entirely, a result in memory is checked
inline by its tag (the helper only runs for other types or a mismatch), and the
typed closure is inlined again. Typed and untyped code run at the same speed,
and every mismatch is still reported with the same message by the interpreter,
the tiered JIT and the eager JIT.

### Changed: the standard library and examples declare return types

Every standard library function and example function that produces a value
now declares its return type, including `None` and `Error` where it can return
one, and constant lookup tables use `lock`. Functions run only for their
effects, and functions that return a function, stay unannotated.

### Added: `lock`

`lock name = value` declares a variable that can never change, holding a value
that can never change:

```oxi
arr := [1, 2, 3]
lock static_arr = arr
push(arr, 4)          // fine: arr is [1, 2, 3, 4], static_arr is still [1, 2, 3]
push(static_arr, 4)   // error: push() cannot change a locked array
```

`lock` copies the value and locks the copy all the way down, so the original
stays changeable and nested arrays, maps, sets and structs are locked too. The
lock travels with the value: index and field writes and the in-place builtins
(`push`, `pop`, `insert`, `remove`, `extend`, `clear`) refuse it under any
name, including inside a function it was passed to or a `diverge` task it
was sent to (and a value locked in a task comes back locked). The variable itself
rejects `=`, `:=`, `++` and the compound operators at compile time. `copy()`
gives a changeable copy. `lock name <type> = value` takes a type. `lock` is
only a keyword in this position, so it still works as a variable name.

### Changed: writes to immutable top-level variables are compile errors

`x <int> = 1` followed by `x = 2`, `x++` or `x += 1` at the top level, or in a
function compiled after the declaration, is now reported at compile time with
the same message, source labels and help as inside a function. It used to be a
plainer runtime error. A function that runs only after `x <int> := ...` has
made the variable mutable again is not affected.

### Fixed: docs on `=` and `:=`

The variables and type system guides said `=` cannot reassign an untyped
variable and that `:=` is blocked on `x <type> = v`. Both work: `=` reassigns
an untyped variable (changing its type if needed), and `:=` replaces the value
of an immutable one, which stays immutable. The guides also now say that
immutability applies to the variable, not to a collection it holds.

### Added: compound assignment

`+=`, `-=`, `*=` and `/=` update a variable, an index or a field in place:

```oxi
total += price
counts[letter] += 1
player.health -= damage
```

`x += e` follows the same rules as `x = x + e`, so it is blocked on `<type> =`
bindings and keeps a typed variable's type. On an index or a field the
collection and index are evaluated once.

### Fixed: `++` and `--` on an index or a field

`counts[letter]++`, `grid[i][j]--`, `obj.count++` and a bare field name inside
a method (`n++`) used to fail with "postfix operator requires identifier". They
now work, and return the old value like `x++`. The collection and index are
evaluated once.

A missing map key is an error for `++`, `--` and the compound operators, since
there is no value to update: `key "x" not found in map`, with a hint to assign
it first. Reading a missing key with `m["x"]` still returns `None`.

## 0.2.3

### Added: return types on functions

A function can declare what it returns with the same angle form its
parameters use, written after the parameter list:

```oxi
fun area(width <int>, height <int>) <int> {
    width * height
}
```

It is optional. When it is there, every value the function returns, from its
last expression or a `give`, is checked strictly, without conversion. It works
on named and anonymous functions, struct methods and `#[indent]` blocks, and
takes the usual unions: `<User || None>`, `<int || Error<parse>>`. A
propagating `<fail>` passes through. The JIT skips the check where it can prove
an int return, so an annotated hot function runs as fast as an unannotated
one.

A plain `Error` member of a union now accepts tagged errors, as `<Error>` on
its own already did, so `<int || Error>` takes an `Error<parse>` too.

### Added: a full playground on oxigenlang.org

The playground now runs programs the way `oxigen main.oxi` does, with what a
browser can provide:

- **Standard input.** `input()` and `read_line()` pause the program until you
  type into the output pane (Ctrl+D ends input), or read lines given up front.
- **Files.** `io` and `os` work on a file system in memory. Files are tabs:
  add your own modules and data files, and files a program writes open as
  new tabs.
- **Threads.** `diverge` and `channel` run tasks on real threads, one Web
  Worker each.
- **Tests, arguments and the rest of `os`.** A Test button runs `<test>`
  blocks as `oxigen test` does; arguments for `os.args()`, the environment,
  the working directory and `os.exit` all behave as on the command line.
- **A new editor.** CodeMirror with standard or vim keys (`:w` formats,
  `:run`, `:test`), and completion and hovers from `oxigen-lsp`, which also
  runs in the browser.
- **New starts blank.** The playground opens on an empty program; examples,
  including new ones for input, files, threads and tests, are a menu away.

The network, running programs and C libraries are still unavailable in a
browser, and say so. The site, playground included, is rebuilt from `main` on
every push, and the playground shows the commit it was built from.

### Added: the `matrix` module

`matrix.Matrix(row_size, col_size)` holds a matrix's size, and its methods
build a new `Matrix` of that size each time, so calls chain: `init(value?)`,
`zeros_matrix`, `ones_matrix`, `zeros`, `ones`, `random_matrix(value)`,
`randomized_matrix("int" | "float")` and `rand_int`. `init(arr)` gives a
`Matrix` holding those values. Every `Matrix` has the transformations
`to_array`, `shape`, `transpose`, `flatten`, `reshape`, `scale`, `get_row`,
`get_col`, `diagonal`, `trace`, `determinant` and `inverse`, and the module
functions are `identity`, `add`, `subtract`, `multiply` (element by element)
and `dot_product` (the matrix product). `print_matrix` prints an array of
rows or a `Matrix`, one row per line.

### Changed

- A struct can be built through its module's namespace: after
  `introduce parse_args`, `parse_args.Parser()` works. It used to fail with
  *struct 'Parser' is not defined in this scope* unless the struct was also
  imported by name.
- The brace form works through a module too: `shapes.Pt { x: 1, y: 2 }`.
- A loop or `unless` with an empty body, `each x in items {}` or
  `repeat unless b.ok {}`, parses. The `{}` used to be read as an empty struct
  literal, which failed with *expected LBrace*.
- Type annotations can name a struct or enum through its module:
  `p <parse_args.Parser>`, `fun f(r <api.Res>)`. A declaration like
  `x <random.rand_int>` is refused with *random.rand_int is a function, not a
  struct*.
- `p <make>`, where `make` is a function, is an error: *make is a function,
  not a struct*. It used to call `make()` and bind the result. `l <Light>` on
  an enum now says *Light is an enum, not a struct* instead of *cannot call
  ENUM_DEF*.

## 0.2.2

### Added: adding, removing and searching in collections

Arrays, maps and sets now share one set of builtins, all of which change the
collection in place:

- `push(set, x)` adds to a set, as it already appended to an array.
- `insert(set, x)` takes two arguments, and `insert(arr, index, x)` puts an
  element at a position (negative indices count from the end).
- `remove(arr, x)` removes the first element equal to `x`.
- `pop` removes one entry and returns it: `pop(arr)` the last element,
  `pop(arr, index)` the one at `index`, `pop(map, key)` the key's value
  (`None` if absent), and `pop(set)` the most recently added value.
- `extend(arr|set, items)` adds every element of an array, tuple or set;
  `extend(map, other)` copies in another map's entries.
- `clear(collection)` empties an array, map or set.
- `copy(collection)` makes a separate (shallow) copy, since `b := a` shares
  one collection between two names.
- `has(str, sub)` finds a substring or character.
- `set(arr)` makes a set of the array's elements.

A new `sets` module does set algebra: `union`, `intersection`, `difference`,
`symmetric_difference`, `is_subset`, `is_superset`, `is_disjoint`,
`to_array`, `filter` and `map`.

### Changed

- `insert(set, value, extra)` is an error. It used to need the third argument
  and ignore it; write `insert(set, value)` or `push(set, value)`.
- The docs for `insert` and `remove` said they returned a new map. They have
  always changed the map in place, and the docs now say so.

## 0.2.1

### Added: background processes, signals and channels

- `os.spawn(prog, argv, capture)` starts a program and returns a handle at
  once. Talk to it with `os.write_stdin`, `os.close_stdin`,
  `os.read_output_line` and `os.read_output`; control it with `os.wait`
  (with an optional timeout), `os.kill`, `os.is_running` and
  `os.process_pid`. Children still running when the script ends, whether
  normally, through `os.exit`, or on Ctrl-C, SIGTERM or SIGHUP, are stopped.
- `os.signals(["INT", "TERM"])` delivers signals as messages on a channel.
  A subscribed signal no longer ends the program, so it can clean up first.
- `os.exec_argv(prog, argv, stdin)` sends text to the program's standard
  input, with no shell and no temporary file.
- A new `channel` module passes messages between `diverge` tasks in order:
  `new`, `send`, `recv` (with an optional timeout), `try_recv`, `close`,
  `len` and `is_closed`. Channels need the `threads` capability.

### Added: binary data

- `net.download` takes `method`, `headers` and `body`, so the response to a
  POST (audio from a text-to-speech API, say) streams to a file byte for
  byte. `net.post_to_file` is the POST shorthand.
- `io.read_bytes` and `io.write_bytes` read and write files as arrays of
  bytes.

### Added: tooling

- `oxigen check` now finds names nothing defines (`E0038`, an error) and
  logic that compiles but is almost certainly wrong (`E0039`, a warning):
  `x == "a" or "b"`, `("a" or "b")`, and `x != ("a" or "b")`. At a terminal it
  prints readable diagnostics; piped, or with `--json`, it prints JSON as
  before.
- `oxigen doc` shows the reference docs in the terminal: the module list,
  one module (`oxigen doc os`), one function (`oxigen doc os.exec_argv`, or
  just `oxigen doc exec_argv`), or `oxigen doc builtins`.
- Writing `return x`, `let x`, `def f`, `break`, `while` and other keywords
  from other languages now says what Oxigen calls them, instead of
  "expected a new line".
- `strings.index_of(s, sub, start)` searches from a start index.

### Added: calling C (`ffi`)

A new standard library module, `ffi`, calls C libraries from scripts. Declare
functions with their C signatures and call them like Oxigen functions:

```oxi
introduce ffi
libm := ffi.open("m", {"pow": "double(double x, double y)"})
libm.pow(2.0, 10.0)   // 1024
```

- Libraries by bare name (`"m"`, `"sqlite3"`), file name, path, or `None` for
  the C runtime.
- C type spellings in signatures (`const char *`, `size_t`, `unsigned long`,
  `enum X`, `T *`), plus short names (`i32`, `f64`, `ptr`).
- Variadic functions (`printf`, `snprintf`), structs by value
  (`ffi.cstruct`), arrays and maps passed to `T *` and copied back
  (out-parameters), and callbacks (`ffi.callback`) that can re-enter the VM.
- Memory helpers: `alloc`, `new`, `free`, `read`, `write`, `sizeof`, `string`
  and `cstring`.
- A new capability, `Capability::Ffi`. A host that calls `vm.restrict` must
  list it for scripts to use `ffi`.

Building from source now needs a C compiler and `make`, for the bundled
libffi. The prebuilt Linux binaries are statically linked against musl and
cannot load shared libraries, so `ffi.open` fails there; build from source to
use it on Linux. See [docs/stdlib/ffi.md](docs/stdlib/ffi.md) and
[docs/FFI_ARCHITECTURE.md](docs/FFI_ARCHITECTURE.md).

## 0.2.0

A correctness release. An adversarial review of the whole toolchain (front
end, compiler and VM, JIT, stdlib, concurrency, CLI, LSP and build scripts)
turned up about 100 confirmed defects, and this release fixes them. Every fix
comes with a regression test that was seen failing first.

Several fixes make OxigenLang reject code it used to accept, or change what a
stdlib function returns, so this is a minor release rather than a patch. Read
**Upgrading** before moving a project over.

### Upgrading

Code that ran on 0.1.4 can now stop with an error, or behave differently, in
these cases:

- **Two statements on one line need a separator.** `1.5e3` used to parse as
  `1.5` followed by a separate statement `e3`; it is now one number, `1500`.
- **Strings count characters, not bytes.** `len`, indexing and slicing agree
  with `each c in s`, so `len("héllo")` is `5`.
- **Mismatched unpacking is an error.** `a, b := 1, 2, 3`, `a, b, c := 1, 2`
  and `x, y := [1, 2, 3]` used to drop or pad values silently. `a, b = b, a`
  now swaps.
- **Types are enforced everywhere.** Struct field types, enum payload types,
  and writes through closures and multi-name assignment all check type locks
  and immutability. A lock belongs to the binding, so it can't be lost when
  scopes reuse a stack slot.
- **`range()` takes integers only**, in loops as well as the builtin. A float
  or string bound is an error, and an array built by `range()` is capped at
  100 million elements.
- **`uint(-1)` is an error.**
- **Circular and self imports raise `circular import`** instead of
  overflowing the stack. A module imported from several places runs once per
  program and shares its state.
- **`random.rand_int(min, max)` includes `max`.**
- **`api.serve` binds `127.0.0.1` by default.** Pass `host = "0.0.0.0"` to
  accept connections from other machines.
- **`api.file` and `static_dir` return a streamed file response**, so binary
  files and large files are served correctly.
- **The network builtins need `FileSystem` too.** In a restricted engine,
  `__net_download` and `__net_upload` require both the network and the
  `FileSystem` capability.

For hosts embedding `oxigen-core`:

- Call `concurrent::register_program` before running a compiled program that
  spawns tasks.
- Array and tuple contents are now `ValueVec`, which derefs to `Vec<Value>`.
  Build them with `Value::array(vec)`, `Value::tuple(vec)` or `vec.into()`.
- Release builds use `panic = "unwind"`. The test runner and the worker pool
  catch a panic and report it as a failed test or task instead of the process
  exiting.

### Fixed: crashes and miscompiles

- A plain script could segfault under the JIT. A named-argument call with
  surplus arguments misaligned the callee's frame, and the VM stack could be
  reallocated under a pointer the JIT held.
- JIT miscompiles:
  - string `out = out + w` raised `STRING * INTEGER`
  - comparisons returned `1` instead of `True`
  - shared upvalues went stale across closures
  - method caches used the wrong module's globals
  - the field-add fast path bypassed `hide`
  - typed parameters were unchecked, so a string could print as a heap address
- `diverge` inside a module could run the wrong function.
- Freeing a deeply nested value (`x = [x]` in a loop, a long struct linked
  list, an enum `Cons` chain) overflowed the stack. Drops past 64 levels now
  use a work list.
- `each i in range(...)` with a step past the largest integer wrapped around
  and looped practically forever. It now stops like the builtin does.
- Panics that killed the process:
  - slicing non-ASCII strings
  - sorting mixed types
  - a bad `datetime.format` pattern
  - an invalid `env_set` key
  - printing or comparing cyclic values
  - non-UTF-8 arguments
  - a few thousand nested `(`
- `oxigen fmt` could change what a program does or write a file that no
  longer parsed:
  - a single-statement `unless`/`when` block was folded into a postfix guard
  - a mid-line block expression in an `#[indent]` file swallowed the code
    after it
  - a NUL byte truncated the file
  - several other patterns

### Fixed: security and robustness

- `api` servers:
  - a JSON body of a few million `[` overflowed a worker and killed the server
  - `\r\n` in a query parameter could inject response headers
  - a client sending one byte at a time could hold a worker forever
  - chunked request bodies were mishandled
- Worker VMs are restricted before they run any module code, and network
  handle ids are no longer sequential.
- `restrict()` no longer leaves a module cached from before the restriction
  usable with its old builtins.

### Fixed: tools and runtime

- `oxigen test`: `os.exit(0)` inside a test no longer counts as a pass, and
  nested tests are no longer silently dropped.
- Concurrency:
  - each task runs on its own VM, so state no longer leaks between tasks
  - `cancel()` stops JIT-compiled loops and loops with no calls
  - deeply nested `diverge` no longer overflows the stack
  - `converge t within ms` remembers a failed task's error
- LSP: diagnostics are tracked per file, and `Content-Length` is bounded.
- The updater parses versions correctly and builds the new version before
  uninstalling the old one.
- Front end: `#[indent]` edge cases (comments, CRLF line endings, dedenting to
  an unknown level), float exponents, nested interpolation, a UTF-8 byte order
  mark, and a nesting-depth limit.
- JSON: surrogate pairs and malformed numbers.
- Smaller fixes in `parse_args`, the secrets file reader and `rand_int`.

### Other changes

- New website at [www.oxigenlang.org](https://www.oxigenlang.org) with a
  download page and a one-line installer
  (`curl -fsSL https://www.oxigenlang.org/install.sh | sh`).
- OxigenLang is dual-licensed under MIT or Apache-2.0.
- Releases are cut only from commits that pass the test suite, the install
  and uninstall scripts are safer, and the Docker image runs as a non-root
  user.

### Performance

The `example/bench_*` programs run within noise of 0.1.4. Under the JIT, a
range loop whose start is a variable (`range(a, b)`) is 12–15% slower, and a
microbenchmark that only allocates and drops nested containers is 4% slower.

### Known limitations

- Binary request bodies in `api` are still decoded as lossy UTF-8.
- End-of-file diagnostics still report column 0.
- Third-party CI actions are not yet pinned to commit SHAs.
