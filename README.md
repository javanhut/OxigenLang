# The Oxigen Language - A new Modern Scripting and Programming Language 

[![CI](https://github.com/javanhut/OxigenLang/actions/workflows/ci.yml/badge.svg)](https://github.com/javanhut/OxigenLang/actions/workflows/ci.yml)

**Website, documentation and a browser playground: [oxigenlang.org](https://www.oxigenlang.org)**

OxigenLang is a modern, lightweight programming language implemented in Rust. It runs on a bytecode virtual machine with a baseline Cranelift JIT, and features a clean, expressive syntax, pattern matching, enums, a two-tier error model, a built-in test runner, a module system with a standard library, and an optional indentation-based block syntax.

## Features

- **Module System**: Import standard library modules or local files with `introduce`/`intro`. Namespace imports, selective imports, and module caching.
- **Standard Library**: 24 modules — math, strings, array, sets (union, intersection, difference, subset tests), io, os (including background processes and signals), path, time, datetime, random, json, toml, encoding, hash, regex, net (HTTP/HTTPS client with streaming download/upload, plus TCP and UDP sockets), api (HTTP servers — routing, JSON/HTML/static-file responses, and a threaded server in one module), ansi (terminal colors), parse_args (CLI flag parsing), env (.env files), channel (message passing between tasks), ffi (calling C libraries), test (the `expect` matchers), and result (Error/Value helpers).
- **Flexible Block Styles**: Choose between traditional brace-based blocks or Python-style indentation blocks with the `#[indent]` directive.
- **Conditional Expressions**: Multi-arm `option` blocks, ternary shorthand, `unless` inverse conditionals, `unless ... then ...` fallback expressions, `when`/`unless` postfix guards, and short-circuit `and`/`or` logical operators.
- **Pattern Matching**: Define reusable patterns with the `pattern` keyword and match against them with `choose`.
- **Enums**: Rust-style enumerations with unit, tuple, and struct variants, explicit or auto-assigned discriminants, and field access by name or index.
- **Hybrid Type System**: Write untyped, Python-style code, or add type annotations and get static-style rules: a variable's type is locked, enforced by the bytecode VM, and changes only through explicit redeclaration. Four declaration forms give precise control over value and type mutability.
- **Data Types**: Integers, Floats, Strings (with escape sequences, interpolation, and triple-quoted multi-line literals), Characters, Booleans, Arrays, Bytes, Uints, Tuples, Maps, Sets, and `None`.
- **Structs**: Composite data types with typed fields, single-inheritance, methods via `includes` blocks, `self` access, hidden fields, and dot-chaining.
- **First-Class Functions**: Named and anonymous functions, closures, typed parameters, default values, optional parameters, and implicit/explicit returns.
- **Collections**: Arrays, maps and sets share one set of builtins for changing them in place — `push`, `insert`, `remove`, `pop`, `extend`, `clear`, `copy` and `has`.
- **Unpacking**: Destructure arrays and tuples into multiple variables with `a, b := [1, 2]`.
- **Index Assignment**: Set map keys and array elements directly with `m[key] = value` and `arr[i] = value`.
- **Built-in Functions**: Built-in functions for I/O, collection manipulation, type conversion, and introspection.
- **Two-Tier Error Model**: Propagating errors that halt execution alongside error *values* you can pass around — construct them with `<Error>`/`<Error<tag>>`, wrap success with `<Value>`, normalize fallible calls with `<type<Error || Value>>`, and inspect them with the `is_error`/`is_value` built-ins and the `result` module.
- **C Interop**: Call any C library from a script by pasting its signatures: `ffi.open("m", {"cos": "double(double)"})`, then `libm.cos(0.0)`. Variadic functions, structs by value, out-parameters and callbacks are supported.
- **Contracts**: `requires` and `ensures` clauses state what a function needs and promises, checked on every call.
- **Tooling**: `oxigen check` finds undefined names, type mismatches, wrong calls and suspicious logic without running anything, `oxigen guide` shows the language on one page, and `oxigen doc` shows the reference docs for any module or function in the terminal.
- **Testing**: A built-in test runner — write `<test>("name") { ... }` blocks with `expect(...)` matchers and run them with `oxigen test`. Exits non-zero on failure for CI.
- **REPL**: Interactive shell for quick experimentation with persistent state across lines.

## Installation

### Prebuilt (Linux / macOS, x86-64 and ARM64)

```bash
curl -fsSL https://www.oxigenlang.org/install.sh | sh
```

Detects your system, downloads the matching release build, verifies its SHA-256 and installs to `~/.local` (or `/usr/local` as root). Archives and checksums: [oxigenlang.org/download](https://www.oxigenlang.org/download/).

### From source

Requires [Rust](https://www.rust-lang.org/), a C compiler and `make` (the build
compiles the bundled libffi for the `ffi` module). On macOS the Xcode command
line tools provide both; on Debian or Ubuntu, `build-essential`.

```bash
git clone https://github.com/javanhut/OxigenLang.git
cd OxigenLang
./scripts/install.sh
```

This builds oxigen and installs it to `/usr/local/bin` (requires sudo):

```bash
sudo ./scripts/install.sh
```

Or install to a custom prefix:

```bash
PREFIX=~/.local ./scripts/install.sh
```

The build artifacts are cleaned up automatically after installation.

### Uninstall

```bash
sudo ./scripts/uninstall.sh
```

Removes the oxigen binary and stdlib from `/usr/local/`.

### Makefile

```bash
sudo make install                # JIT-enabled build to /usr/local/ (default)
sudo make install PREFIX=/opt    # custom prefix
sudo make install-no-jit         # interpreter-only build (no Cranelift)
sudo make uninstall              # removes it
```


### Imlazy

Imlazy is a task runner built by javanhut to replace makefile with toml and interactive runner command and simple task running. This repo has the lazy toml file.

* If not already installed install imlazy [Imlazy](https://github.com/javanhut/ImLazy)

#### Interactive
```bash
sudo imlazy -i
```

#### Install
```bash
sudo imlazy install
```

#### Uninstall
```bash
sudo imlazy uninstall
```


### Development

Run directly from the source tree without installing:

```bash
cargo build --release -p oxigen
cargo run -p oxigen -- path/to/script.oxi
cargo run -p oxigen -- path/to/script.oxi Alice --flag=value
cargo run -p oxigen --              # starts the REPL
cargo run -p oxigen -- --version    # print version
cargo run -p oxigen -- fmt file.oxi # format a file
cargo run -p oxigen -- check file.oxi # parse and report errors as JSON
cargo run -p oxigen -- test         # discover and run every *_test.oxi file
```

### JIT

OxigenLang ships with a baseline Cranelift-backed JIT that's **compiled
in and enabled by default** — a default build tiers hot functions up to
native code automatically (after ~50 calls). It's competitive with or
faster than CPython 3.14 across the benchmark suite, with the largest
wins on tight loops and arithmetic (see `benchmark_reports/` for the
latest numbers on your machine). It's still marked experimental pending
broader real-world hardening, so runtime flags let you control it:

```bash
./target/release/oxigen --jit path/to/script.oxi    # eager: compile on first call
./target/release/oxigen       path/to/script.oxi    # default: lazy tiering
./target/release/oxigen --no-jit path/to/script.oxi # disable: pure interpreter
```

To build a smaller binary without the JIT (and without the Cranelift
dependency tree), drop the default feature:

```bash
cargo build --release --no-default-features -p oxigen   # or: make build-no-jit
```

Full architecture, supported opcodes, safety invariants, and benchmark
methodology are in [docs/JIT_ARCHITECTURE.md](docs/JIT_ARCHITECTURE.md).

### Benchmarking

Build the release binary, then run the benchmark harness from the repo root:

```bash
cargo build --release -p oxigen
scripts/bench.sh
```

It runs every paired `example/bench_*.oxi` / `example/bench_*.py`
benchmark with a thermal-fair, interleaved A/B harness against CPython
(plus Bun and Node when installed) and writes per-benchmark JSON and a
consolidated Markdown report to `benchmark_reports/`. To run specific
benchmarks, tune sampling, or A/B two oxigen builds:

```bash
scripts/bench.sh bench_loop bench_fib
scripts/bench.sh --warmup=8 --runs=15
OXIGEN_BIN_B=/path/to/baseline/oxigen scripts/bench.sh
```

Imlazy Benchmarking
```bash
sudo imlazy bench
```


## Editor Support

OxigenLang ships with a language server (LSP) and Neovim integration. The LSP is written in Go and provides diagnostics, completion, hover, document symbols, and formatting.

### Build the LSP

Requires [Go](https://go.dev/) 1.22+:

```bash
make build-lsp
```

Or include it with the installer:

```bash
./scripts/install.sh --with-lsp
```

See [editors/neovim/README.md](editors/neovim/README.md) for Neovim setup instructions.

## Quick Example

```oxi
introduce math
introduce strings

struct Person {
    name <str>
    age <int>
}

Person includes {
    fun greet() { "Hello, {self.name}" }
    fun is_adult() { self.age >= 18 }
}

enum Role {
    Guest
    Member
    Admin
}

pattern is_even(n) when n % 2 == 0

fun connect(host <str>, port <int> = 8080, tls? <bool>) {
    println("host={host} port={port} tls={tls}")
}

main {
    p <Person> := Person("Alice", 30)
    println(p.greet())
    println(p.is_adult())

    // Enums
    role := Role.Admin
    println("{p.name} is {role.name}")

    each i in range(6) {
        choose i {
            is_even -> println("{i} is even"),
            else -> println("{i} is odd")
        }
    }

    status <str> := option {
        p.is_adult() -> "adult",
        "minor"
    }
    println("{p.name} is an {status}")

    // Default and named arguments
    connect("example.com", tls=True)

    // Unpacking
    x, y := [10, 20]
    key, val := strings.split("name=Alice", "=")

    // Index assignment
    config <map>
    config["debug"] = True
    config["version"] = "0.2.0"

    // Standard library
    println(math.sqrt(16))
    println(strings.upper("hello oxigen"))
    println(strings.strip("--heading--", "-"))
}
```

Use `main { ... }` for script-only execution. Definitions outside `main` remain importable, while the `main` block is skipped when the file is brought in with `introduce`. Top-level statements still run when a file is executed directly, but `main` is the recommended style for files that may also be imported.

## Script Args And Executable Files

Pass script arguments after the `.oxi` path:

```bash
oxigen example/script_args.oxi Alice --flag=value
```

Read them from Oxigen with `os.args()`:

```oxi
introduce os

main {
    println(os.args())
}
```

To run a script directly, add a real shebang as the first line and make the file executable:

```oxi
#!/usr/local/bin/oxigen
#[location=/usr/local/bin/oxigen]
introduce os

main {
    println(os.args())
}
```

```bash
chmod +x script.oxi
./script.oxi Alice
```

If Oxigen is on your `PATH`, `#!/usr/bin/env oxigen` also works.

Oxigen also accepts a top-of-file `#[location=/path/to/oxigen]` directive and preserves it during formatting. That directive is file metadata for tooling and should match the interpreter path you expect, but direct execution still depends on the real `#!` line because the OS only reads the shebang.

## Testing

Oxigen has a built-in test runner. Write `<test>("name") { ... }` blocks with
`expect(...)` matchers — `expect` is provided automatically, no import needed:

```oxi
fun add(a <int>, b <int>) { a + b }

<test>("addition works") {
    expect(add(2, 3)).eq(5)
    expect([1, 2, 3]).contains(2)
}
```

Run them with `oxigen test`, which discovers every `*_test.oxi` file recursively:

```bash
oxigen test                 # run every *_test.oxi under the cwd
oxigen test math_test.oxi   # run a single file
oxigen test ./tests         # run every *_test.oxi under a directory
```

A test passes when its body runs without error and fails at the first failing
matcher. `oxigen test` exits non-zero if any test fails, so it works in CI. See
[docs/testing.md](docs/testing.md) for the full matcher list.

## Calling C

The `ffi` module calls C libraries directly. Declare the functions you need
with their C signatures and call them like Oxigen functions:

```oxi
introduce ffi

libm := ffi.open("m", {"pow": "double(double x, double y)"})
println(libm.pow(2.0, 10.0))   // 1024

ffi.cstruct("div_t", "int quot; int rem")
libc := ffi.open(None, {"div": "div_t(int, int)"})
println(libc.div(7, 2))        // {quot: 3, rem: 1}
```

See [docs/stdlib/ffi.md](docs/stdlib/ffi.md) for types, pointers, structs and
callbacks, and [docs/FFI_ARCHITECTURE.md](docs/FFI_ARCHITECTURE.md) for how it
works inside the VM. The prebuilt Linux binaries are static and cannot load
shared libraries; build from source to use `ffi` on Linux.

## Documentation

For detailed information, see the [docs](docs/) directory:

| Guide | Description |
|-------|-------------|
| [Getting Started](docs/getting_started.md) | Installation, first program, REPL usage |
| [Conventions](docs/conventions.md) | Idiomatic OxigenLang style and best practices |
| [Syntax Quick Reference](docs/syntax.md) | Concise syntax overview with links |
| [Variables and Assignments](docs/variables.md) | Declaration forms, mutability, reassignment |
| [Data Types](docs/data_types.md) | All supported types and their operations |
| [Operators](docs/operators.md) | Arithmetic, comparison, logical, and postfix operators |
| [Control Flow](docs/control_flow.md) | Conditionals, loops, guards, and block styles |
| [Angle Forms](docs/angle_forms.md) | Unified guide for type annotations, constructors, normalization, and effects |
| [Functions](docs/functions.md) | Named/anonymous functions, closures, typed parameters |
| [Pattern Matching](docs/pattern_matching.md) | Patterns, choose expressions, inline patterns |
| [Structs](docs/structs.md) | Fields, methods, inheritance, hidden fields |
| [Enums](docs/enums.md) | Unit, tuple, and struct variants; discriminants; field access |
| [Type System](docs/type_system.md) | Type annotations, conversions, mutability control |
| [Imports and Modules](docs/imports.md) | The `introduce` keyword and module system |
| [Built-in Functions](docs/builtins.md) | Complete reference for all built-ins |
| [Standard Library](docs/stdlib/README.md) | One page per stdlib module, every function documented |
| [Testing](docs/testing.md) | The built-in test runner, `expect` matchers, `oxigen test` |
| [Embedding](docs/embedding.md) | Running Oxigen inside a Rust program: native functions, host values, sandboxing, limits, hot reload |
| [FFI Architecture](docs/FFI_ARCHITECTURE.md) | How the C FFI works: signatures, marshalling, structs, callbacks re-entering the VM, sandboxing |
| [JIT Architecture](docs/JIT_ARCHITECTURE.md) | **Experimental** — baseline Cranelift JIT: runtime flags, build options, supported opcodes, safety invariants, benchmark status vs CPython |

## License

Oxigen is licensed under either of the [Apache License, Version 2.0](LICENSE-APACHE)
or the [MIT License](LICENSE-MIT), at your option. Unless you state otherwise,
any contribution you submit for inclusion in Oxigen is licensed the same way,
without any additional terms or conditions.
