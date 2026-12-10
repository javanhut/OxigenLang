//! Tests the compact value layouts and the operations that must not scale
//! quadratically: map and set removal, string length, indexing, slicing and
//! `each` over strings, and enum instances that keep their payload in
//! declaration order. Every program runs on the interpreter and the JIT.

#![cfg(feature = "jit")]

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

/// `jit_threshold == Some(1)` forces the JIT path; `None` keeps the interpreter.
fn run_vm(source: &str, jit_threshold: Option<u32>) -> Result<String, String> {
    let lexer = Lexer::new(source);
    let mut parser = Parser::new(lexer, source);
    let program = parser.parse_program();
    assert!(
        parser.errors().is_empty(),
        "parser errors:\n{}",
        parser.format_errors()
    );
    let function = Compiler::new()
        .compile(&program)
        .map_err(|errs| format!("{:?}", errs))?;
    let mut vm = match jit_threshold {
        Some(t) => {
            let mut vm = VM::new();
            vm.jit.set_threshold(t);
            vm
        }
        None => VM::new_interpreter(),
    };
    vm.run(function)
        .map(|v| format!("{}", v))
        .map_err(|e| e.message)
}

fn assert_parity(source: &str, expected: &str) {
    let interp = run_vm(source, None).expect("VM interp should succeed");
    let jit = run_vm(source, Some(1)).expect("VM JIT should succeed");
    assert_eq!(interp, expected, "VM interp mismatch for: {source}");
    assert_eq!(jit, expected, "VM JIT mismatch for: {source}");
}

fn assert_error_contains(source: &str, needle: &str) {
    for threshold in [None, Some(1)] {
        let err = run_vm(source, threshold).expect_err("program should fail");
        assert!(err.contains(needle), "expected '{needle}' in: {err}");
    }
}

const SHAPES: &str = r#"
enum Shape {
    Circle(r <int>)
    Rect { w <int>, h <int> }
    Dot
}
enum Light {
    Red: 7
    Green: 9
}
"#;

#[test]
fn struct_variant_fields_follow_declaration_order() {
    let src = format!(
        "{SHAPES}\nfun f() {{\n    a := Shape.Rect {{ h: 2, w: 5 }}\n    b := Shape.Rect {{ w: 5, h: 2 }}\n    [a, a == b, a.w, a.h]\n}}\nf()\n"
    );
    assert_parity(&src, "[Shape.Rect { w: 5, h: 2 }, True, 5, 2]");
}

#[test]
fn struct_variant_rejects_a_repeated_field() {
    let src = format!("{SHAPES}\nShape.Rect {{ w: 1, w: 2 }}\n");
    assert_error_contains(&src, "sets field 'w' twice");
}

#[test]
fn enum_fields_names_and_values_read_through_the_def() {
    let src = format!(
        "{SHAPES}\nfun f() {{\n    c := Shape.Circle(3)\n    [c, c.r, c.0, Shape.Dot, Shape.Dot.name, Light.Green.value, Light.Red == Light.Red, c == Shape.Circle(4)]\n}}\nf()\n"
    );
    assert_parity(
        &src,
        "[Shape.Circle(3), 3, 3, Shape.Dot, Dot, 9, True, False]",
    );
}

#[test]
fn same_named_enums_compare_by_discriminant_and_payload_shape() {
    let src = r#"
fun f() {
    enum E {
        A: 1
        T(x <int>)
        S { x <int> }
    }
    a := E.A
    t := E.T(1)
    s := E.S { x: 1 }
    enum E {
        A: 2
        T { x <int> }
        S { y <int> }
    }
    [a == E.A, t == E.T { x: 1 }, s == E.S { y: 1 }, a == a, E.A == E.A]
}
f()
"#;
    assert_parity(src, "[False, False, False, True, True]");
}

#[test]
fn each_over_non_ascii_string_yields_characters() {
    assert_parity(
        r#"
fun f(s) {
    out <array>
    each ch in s {
        push(out, ch)
    }
    out
}
f("héllo → 世界")
"#,
        "[h, é, l, l, o,  , →,  , 世, 界]",
    );
}

#[test]
fn string_len_index_and_slice_count_characters() {
    assert_parity(
        r#"
fun f() {
    u := "héllo wörld"
    a := "plain ascii"
    [len(u), u[1], u[1:5], u[-1], len(a), a[3], a[2:7], a[7:2]]
}
f()
"#,
        "[11, é, éllo, d, 11, i, ain a, ]",
    );
}

#[test]
fn map_and_set_removal_keep_order_for_iteration() {
    assert_parity(
        r#"
fun f() {
    m <map>
    i := 0
    repeat when i < 10 {
        m[i] = i * i
        i = i + 1
    }
    remove(m, 0)
    remove(m, 4)
    remove(m, 9)
    keys <array>
    each k, v in m {
        push(keys, k)
    }
    st := set(1, 2, 3, 4, 5)
    remove(st, 2)
    remove(st, 5)
    elems <array>
    each e in st {
        push(elems, e)
    }
    [keys, elems, m[5]]
}
f()
"#,
        "[[1, 2, 3, 5, 6, 7, 8], [1, 3, 4], 25]",
    );
}

#[test]
fn removing_during_each_shifts_like_a_list() {
    assert_parity(
        r#"
fun f() {
    m <map>
    m["a"] = 1
    m["b"] = 2
    m["c"] = 3
    m["d"] = 4
    seen <array>
    each k, v in m {
        option {
            k == "b" -> { remove(m, k) }
        }
        push(seen, k)
    }
    [seen, m]
}
f()
"#,
        "[[a, b, d], {a: 1, c: 3, d: 4}]",
    );
}

#[test]
fn draining_a_large_map_is_linear() {
    assert_parity(
        r#"
fun f(n) {
    m <map>
    i := 0
    repeat when i < n {
        m[i] = i
        i = i + 1
    }
    i = 0
    repeat when i < n {
        remove(m, i)
        i = i + 1
    }
    len(m)
}
f(200000)
"#,
        "0",
    );
}
