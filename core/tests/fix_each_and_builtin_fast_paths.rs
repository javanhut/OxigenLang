//! Tests that the fused `each` header, the inline `len` of a string, the
//! inline release of a popped value and the owned `push` give the same
//! results and errors as the general paths. Every program runs on the
//! interpreter, the tiered JIT and the eager JIT, at top level and inside a
//! function.

#![cfg(feature = "jit")]

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

fn run(mut vm: VM, source: &str) -> Result<String, String> {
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
        .map_err(|errs| format!("{errs:?}"))?;
    vm.set_source(source);
    vm.run(function)
        .map(|v| format!("{v}"))
        .map_err(|e| e.message)
}

fn vms() -> [(&'static str, VM); 3] {
    [
        ("interpreter", VM::new_interpreter()),
        ("tiered", VM::new()),
        ("eager", VM::new_eager_jit()),
    ]
}

/// `body` at top level, then wrapped in a function that is called often
/// enough to be compiled; it must leave its result in `out`.
fn assert_all(body: &str, expected: &str) {
    let wrapped = format!(
        "fun go() {{\n{body}\nout\n}}\nlast := None\nk := 0\nrepeat when k < 3 {{\n    last = go()\n    k = k + 1\n}}\nlast"
    );
    for source in [format!("{body}\nout"), wrapped] {
        for (mode, vm) in vms() {
            let out = run(vm, &source).unwrap_or_else(|e| panic!("{mode}: {e}\n{source}"));
            assert_eq!(out, expected, "{mode}:\n{source}");
        }
    }
}

fn assert_error(source: &str, needle: &str) {
    for (mode, vm) in vms() {
        let err = run(vm, source).expect_err(mode);
        assert!(
            err.contains(needle),
            "{mode}: expected '{needle}' in: {err}"
        );
    }
}

#[test]
fn each_over_every_kind_of_iterable() {
    assert_all(
        "out := 0\nxs := [3, 4, 5]\nr := 0\nrepeat when r < 200 {\n    each x in xs {\n        out = out + x\n    }\n    r = r + 1\n}",
        "2400",
    );
    assert_all(
        "out := \"\"\neach c in \"héllo\" {\n    out = c + out\n}",
        "olléh",
    );
    assert_all(
        "out := 0\neach x in (1, 2, 3) {\n    out = out * 10 + x\n}",
        "123",
    );
    assert_all(
        "out := []\nm := {\"a\": 1, \"b\": 2}\neach k, v in m {\n    push(out, k)\n    push(out, v)\n}",
        "[a, 1, b, 2]",
    );
    assert_all(
        "out := 0\neach x in set(10, 20) {\n    out = out + x\n}",
        "30",
    );
    assert_all(
        "out := []\neach i, x in [\"p\", \"q\"] {\n    push(out, i)\n    push(out, x)\n}",
        "[0, p, 1, q]",
    );
    assert_all("out := 0\neach x in [] {\n    out = 1\n}", "0");
}

#[test]
fn each_over_heap_values_keeps_them_alive() {
    assert_all(
        "words := []\ni := 0\nrepeat when i < 300 {\n    push(words, str(i))\n    i = i + 1\n}\nout := \"\"\neach w in words {\n    out = w\n}\nout = out + words[0] + words[299]",
        "2990299",
    );
}

#[test]
fn each_sees_elements_pushed_while_it_runs() {
    assert_all(
        "xs := [1]\nout := 0\neach x in xs {\n    out = out + x\n    option {\n        len(xs) < 50 -> {\n            push(xs, x + 1)\n        }\n    }\n}",
        "1275",
    );
}

#[test]
fn each_honours_skip_and_stop() {
    assert_all(
        "out := 0\neach x in [1, 2, 3, 4, 5, 6] {\n    option {\n        x == 2 -> {\n            skip\n        }\n        x == 5 -> {\n            stop\n        }\n    }\n    out = out + x\n}",
        "8",
    );
}

#[test]
fn nested_each_loops() {
    assert_all(
        "out := 0\neach a in [1, 2, 3] {\n    each b in [10, 20] {\n        out = out + a * b\n    }\n}",
        "180",
    );
}

#[test]
fn each_over_a_non_iterable_reports_it() {
    assert_error(
        "fun go(v) {\n    each x in v {\n        x\n    }\n}\ni := 0\nrepeat when i < 3 {\n    go([1])\n    i = i + 1\n}\ngo(5)",
        "cannot iterate over INTEGER",
    );
}

#[test]
fn len_of_strings_shared_and_temporary_ascii_and_not() {
    assert_all(
        "s := \"hello\"\nout := 0\ni := 0\nrepeat when i < 300 {\n    out = out + len(s)\n    i = i + 1\n}\nout = out + len(\"héllo\") + len(str(12345)) + len([1, 2]) + len({\"a\": 1})",
        "1513",
    );
}

#[test]
fn a_user_function_named_like_a_builtin_is_called() {
    assert_all(
        "fun size(x) { 99 }\nout := 0\neach w in [\"a\", \"bc\"] {\n    out = out + len(w) + size(w)\n}",
        "201",
    );
}

#[test]
fn len_still_reports_bad_arguments() {
    assert_error(
        "i := 0\nrepeat when i < 300 {\n    len(\"ok\")\n    i = i + 1\n}\nlen(5)",
        "len() not supported for INTEGER",
    );
}

#[test]
fn push_returns_its_target_and_reports_errors() {
    assert_all(
        "a := []\nb := push(a, 1)\npush(b, 2)\nout := [len(a), a == b]",
        "[2, True]",
    );
    assert_error(
        "lock fixed <array> = [1]\npush(fixed, 2)",
        "push() cannot change a locked array",
    );
    assert_error("s := set(1)\npush(s, [1])", "set element");
    assert_error("push(1, 2)", "push() requires an array or set");
}

#[test]
fn compact_array_index_and_iteration_observe_aliases_and_promotion() {
    assert_all(
        r#"xs := [10, 20, 30]
alias := xs
alias[-1] = 31
alias[0]++
out := []
each i, x in xs {
    push(out, i)
    push(out, x)
    option {
        i == 0 -> { alias[1] = "mixed" }
    }
}
push(out, xs[-1])
push(out, [7][0])"#,
        "[0, 11, 1, mixed, 2, 31, 31, 7]",
    );
    assert_error("fun go(a) { a[-2] }\ngo([1])", "index -2 out of range");
    assert_error(
        "fun go(a) { a[0] = 2 }\nlock a <array> = [1]\ngo(a)",
        "locked",
    );
}

#[test]
fn string_fast_paths_preserve_text_and_conversion() {
    assert_all(
        r#"s := "héllo"
out := [str(s), "" + s, s + "", s + s, str(-9223372036854775807 - 1)]"#,
        "[héllo, héllo, héllo, héllohéllo, -9223372036854775808]",
    );
}
