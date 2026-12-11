//! Multiple assignment to indexes and fields: `a[i], a[j] = a[j], a[i]`.
//! Every value is computed before any target is written, then the targets are
//! assigned left to right, so it swaps.

use std::cell::RefCell;
use std::rc::Rc;

use oxigen_core::compiler::Compiler;
use oxigen_core::formatter::Formatter;
use oxigen_core::lexer::Lexer;
use oxigen_core::output;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

/// Stdout of `source`, or its first parse/compile/runtime error.
fn run(vm: &mut VM, source: &str) -> Result<String, String> {
    let mut parser = Parser::new(Lexer::new(source), source);
    let program = parser.parse_program();
    if let Some(e) = parser.errors().first() {
        return Err(e.message.clone());
    }
    let function = Compiler::new()
        .compile(&program)
        .map_err(|errs| errs[0].message.clone())?;
    let out = Rc::new(RefCell::new(String::new()));
    let into = Rc::clone(&out);
    output::set_sink(Some(Box::new(move |t| into.borrow_mut().push_str(t))));
    let result = vm.run(function);
    output::set_sink(None);
    result.map(|_| out.take()).map_err(|e| e.message)
}

/// The same outcome from the interpreter, the eager JIT and the default tiered JIT.
fn everywhere(source: &str) -> Result<String, String> {
    let interpreted = run(&mut VM::new_interpreter(), source);
    for (name, mut vm) in [("eager jit", VM::new_eager_jit()), ("tiered", VM::new())] {
        assert_eq!(run(&mut vm, source), interpreted, "{name} differs");
    }
    interpreted
}

#[test]
fn swaps_array_elements() {
    let out = everywhere(
        "arr := [1, 2, 3]\nl := 0\nr := 2\narr[r], arr[l] = arr[l], arr[r]\nprintln(arr)\n",
    );
    assert_eq!(out.unwrap(), "[3, 2, 1]\n");
}

#[test]
fn walrus_on_indexes_means_assign() {
    // As `arr[i] := v` already does on its own.
    let out = everywhere("arr := [1, 2, 3]\narr[2], arr[0] := arr[0], arr[2]\nprintln(arr)\n");
    assert_eq!(out.unwrap(), "[3, 2, 1]\n");
}

#[test]
fn swaps_struct_fields() {
    let source = "\
struct P {
    x <int>
    y <int>
}

p := P(x=1, y=2)
p.x, p.y = p.y, p.x
println(p.x, p.y)
";
    assert_eq!(everywhere(source).unwrap(), "2 1\n");
}

#[test]
fn swaps_inside_a_hot_loop() {
    // Called often enough for the tiered JIT to compile it.
    let source = "\
fun reverse(a) {
    lo := 0
    hi := len(a) - 1
    repeat when lo < hi {
        a[lo], a[hi] = a[hi], a[lo]
        lo = lo + 1
        hi = hi - 1
    }
    a
}

last := []
each n in range(200) {
    last = reverse([1, 2, 3, 4, 5])
}
println(last)
";
    assert_eq!(everywhere(source).unwrap(), "[5, 4, 3, 2, 1]\n");
}

#[test]
fn values_come_first_then_targets_left_to_right() {
    // `i` is assigned before `arr[i]` is, so the index is the new `i` (as in Python).
    let out = everywhere("arr := [0, 0, 0]\ni := 0\ni, arr[i] = 2, 9\nprintln(i, arr)\n");
    assert_eq!(out.unwrap(), "2 [0, 0, 9]\n");
    // Both values are read before either write.
    let out = everywhere("a := [1, 2]\nb := [3, 4]\na[0], b[0] = b[0], a[0]\nprintln(a, b)\n");
    assert_eq!(out.unwrap(), "[3, 2] [1, 4]\n");
}

#[test]
fn one_value_unpacks_into_the_targets() {
    let out = everywhere("arr := [0, 0, 0]\npair := (7, 8)\narr[1], arr[2] = pair\nprintln(arr)\n");
    assert_eq!(out.unwrap(), "[0, 7, 8]\n");
    let err = everywhere("arr := [0, 0]\narr[0], arr[1] = [1, 2, 3]\n").unwrap_err();
    assert!(err.contains("expected 2 values, got 3"), "{err}");
}

#[test]
fn mistakes_are_reported() {
    let cases = [
        (
            "arr := [1, 2]\narr[0], arr[1] = 1, 2, 3\n",
            "expected 2 values, got 3",
        ),
        (
            "arr := [1, 2]\nx := 0\nx, arr[0] := 5, 6\n",
            "`:=` cannot declare `x`",
        ),
        (
            "arr := [1, 2]\narr[0], len(arr) = 1, 2\n",
            "can only assign to variables, indexes and fields",
        ),
        (
            "lock arr = [1, 2]\narr[0], arr[1] = arr[1], arr[0]\n",
            "locked",
        ),
        (
            "x <int> = 5\narr := [1, 2]\nx, arr[0] = 1, 2\n",
            "immutable",
        ),
        ("arr := [1, 2]\narr[0], arr[5] = 1, 2\n", "out of range"),
    ];
    for (source, want) in cases {
        let err = everywhere(source).unwrap_err();
        assert!(err.contains(want), "{source:?}: {err}");
    }
}

#[test]
fn the_formatter_writes_it_back() {
    let source = "arr := [3, 1]\narr[0],arr[1]:=arr[1],arr[0]\n";
    let mut parser = Parser::new(Lexer::new(source), source);
    let program = parser.parse_program();
    assert!(parser.errors().is_empty());
    let formatted = Formatter::format(&program);
    assert!(
        formatted.contains("arr[0], arr[1] = arr[1], arr[0]"),
        "{formatted}"
    );
    assert_eq!(everywhere(&formatted), everywhere(source));
}

#[test]
fn a_comma_that_ends_an_option_arm_is_not_an_assignment() {
    let source = "\
fun pick(n, arr) {
    option {
        n < 2 -> arr[0],
        arr[1]
    }
}
println(pick(1, [5, 6]), pick(3, [5, 6]))
";
    assert_eq!(everywhere(source).unwrap(), "5 6\n");
}
