//! Tests that globals read and written through cached slots keep every rule
//! of the by-name lookup: typed, immutable and locked globals, redefinition,
//! names defined after first use, module scope, and closures called from a
//! second VM. Every program runs on the interpreter, the tiered JIT and the
//! eager JIT.

#![cfg(feature = "jit")]

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;
use oxigen_core::vm::value::{Function, Value};

fn compile(source: &str) -> Function {
    let lexer = Lexer::new(source);
    let mut parser = Parser::new(lexer, source);
    let program = parser.parse_program();
    assert!(
        parser.errors().is_empty(),
        "parser errors:\n{}",
        parser.format_errors()
    );
    Compiler::new()
        .compile(&program)
        .unwrap_or_else(|errs| panic!("compile errors: {errs:?}"))
}

fn vms() -> [(&'static str, VM); 3] {
    [
        ("interpreter", VM::new_interpreter()),
        ("tiered", VM::new()),
        ("eager", VM::new_eager_jit()),
    ]
}

fn run(vm: &mut VM, source: &str) -> Result<String, String> {
    vm.set_source(source);
    vm.run(compile(source))
        .map(|v| format!("{v}"))
        .map_err(|e| e.message)
}

fn assert_all(source: &str, expected: &str) {
    for (mode, mut vm) in vms() {
        let out = run(&mut vm, source).unwrap_or_else(|e| panic!("{mode}: {e}"));
        assert_eq!(out, expected, "{mode}");
    }
}

fn assert_error(source: &str, needle: &str) {
    for (mode, mut vm) in vms() {
        let err = run(&mut vm, source).expect_err(mode);
        assert!(
            err.contains(needle),
            "{mode}: expected '{needle}' in: {err}"
        );
    }
}

#[test]
fn top_level_loop_reads_and_writes_globals() {
    assert_all(
        "total := 0\ni := 0\nrepeat when i < 5000 {\n    total = total + i % 7\n    i = i + 1\n}\ntotal",
        "14995",
    );
}

#[test]
fn typed_global_rejects_a_mismatch_after_a_hot_loop() {
    assert_error(
        "x <int> := 0\ni := 0\nrepeat when i < 500 {\n    x = x + 1\n    i = i + 1\n}\nx = \"s\"",
        "type mismatch: expected INTEGER, got STRING",
    );
}

#[test]
fn typed_global_accepts_its_type_through_the_unchecked_path() {
    assert_all(
        "f <float> := 0.5\ni := 0\nrepeat when i < 500 {\n    f = f + 1.0\n    i = i + 1\n}\nf",
        "500.5",
    );
    assert_all(
        "s <str> := \"\"\ni := 0\nrepeat when i < 300 {\n    s = s + \"ab\"\n    i = i + 1\n}\nlen(s)",
        "600",
    );
}

#[test]
fn locked_global_rejects_a_write_from_a_function() {
    assert_error(
        "fun poke() { k = 9 }\nlock k <int> = 5\ni := 0\nrepeat when i < 300 {\n    i = i + k\n}\npoke()",
        "cannot change locked variable `k`",
    );
}

#[test]
fn immutable_global_rejects_a_write_from_a_function() {
    assert_error(
        "fun poke() { y = 4 }\ny <int> = 3\npoke()",
        "cannot assign to immutable variable `y`",
    );
}

#[test]
fn a_global_can_change_kind_inside_a_compiled_loop() {
    assert_all(
        "v := 1\nn := 0\nrepeat when n < 400 {\n    v = \"s\"\n    v = [n]\n    v = n\n    n = n + 1\n}\nv",
        "399",
    );
}

#[test]
fn functions_see_every_redefinition() {
    assert_all(
        "c := 1\nfun get_c() { c }\nacc := 0\ni := 0\nrepeat when i < 300 {\n    acc = acc + get_c()\n    i = i + 1\n}\nc := 10\nrepeat when i < 600 {\n    acc = acc + get_c()\n    i = i + 1\n}\nc <int> := 100\nrepeat when i < 900 {\n    acc = acc + get_c()\n    i = i + 1\n}\nacc",
        "33300",
    );
}

#[test]
fn a_name_defined_after_its_first_failed_read_is_found() {
    for (mode, mut vm) in vms() {
        let err = run(&mut vm, "fun read_later() { later }\nread_later()").expect_err(mode);
        assert!(err.contains("undefined variable: later"), "{mode}: {err}");
        let out =
            run(&mut vm, "later := 41\nread_later() + 1").unwrap_or_else(|e| panic!("{mode}: {e}"));
        assert_eq!(out, "42", "{mode}");
    }
}

#[test]
fn host_writes_are_seen_by_cached_reads() {
    for (mode, mut vm) in vms() {
        run(&mut vm, "fun read_g() { g }\ng := 1\nread_g()").unwrap();
        vm.define_global("g".to_string(), Value::Integer(7));
        let out = run(&mut vm, "read_g()").unwrap_or_else(|e| panic!("{mode}: {e}"));
        assert_eq!(out, "7", "{mode}");
    }
}

#[test]
fn a_closure_called_from_another_vm_reads_that_vms_globals() {
    for (mode, mut a) in vms() {
        run(&mut a, "g := 1\nfun read_g() { g }\ni := 0\nrepeat when i < 300 {\n    read_g()\n    i = i + 1\n}\nread_g()").unwrap();
        let read_g = a.get_global("read_g").expect("read_g is defined");
        let mut b = VM::new_eager_jit();
        run(&mut b, "g := 2").unwrap();
        let from_b = b.call_with_args(read_g.clone(), Vec::new()).unwrap();
        assert_eq!(from_b, Value::Integer(2), "{mode}");
        let from_a = a.call_with_args(read_g, Vec::new()).unwrap();
        assert_eq!(from_a, Value::Integer(1), "{mode}");
    }
}

#[test]
fn module_functions_read_their_own_module_after_main_defines_the_same_name() {
    let dir = std::env::temp_dir().join(format!("oxi_global_slots_{}", std::process::id()));
    std::fs::create_dir_all(&dir).expect("make temp dir");
    std::fs::write(
        dir.join("scope.oxi"),
        "x := \"module\"\nfun make() { fun() { x } }\nearly := make()\nfun read_x() { x }\n",
    )
    .expect("write module");
    let main = "introduce .scope\nx := \"main\"\nout := []\ni := 0\nrepeat when i < 300 {\n    push(out, scope.early())\n    push(out, scope.make()())\n    push(out, scope.read_x())\n    i = i + 1\n}\n[out[0], out[1], out[2], out[897], out[898], out[899], x]";
    for (mode, mut vm) in vms() {
        vm.set_file(dir.join("main.oxi"));
        let out = run(&mut vm, main).unwrap_or_else(|e| panic!("{mode}: {e}"));
        assert_eq!(
            out, "[module, module, module, module, module, module, main]",
            "{mode}"
        );
    }
    std::fs::remove_dir_all(&dir).expect("remove temp dir");
}
