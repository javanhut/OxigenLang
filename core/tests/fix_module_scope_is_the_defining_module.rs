//! Tests that a function or struct keeps the module that defined it when
//! another module imports it by name, and that a function a module creates
//! while loading gets that module wherever it is stored.

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

fn run(tag: &str, main: &str, modules: &[(&str, &str)]) -> String {
    let dir = std::env::temp_dir().join(format!("oxi_def_scope_{}_{tag}", std::process::id()));
    std::fs::create_dir_all(&dir).expect("mk tempdir");
    for (name, source) in modules {
        std::fs::write(dir.join(format!("{name}.oxi")), source).expect("write module");
    }
    let mut parser = Parser::new(Lexer::new(main), main);
    let program = parser.parse_program();
    assert!(parser.errors().is_empty(), "{}", parser.format_errors());
    let function = Compiler::new().compile(&program).expect("compiles");
    let mut vm = VM::new();
    vm.set_source(main);
    vm.set_file(dir.join("main.oxi"));
    let out = vm
        .run(function)
        .map_or_else(|e| format!("ERR: {}", e.message), |v| v.to_string());
    let _ = std::fs::remove_dir_all(&dir);
    out
}

const DEEP: &str = "\
X := 5\n\
struct Foo {\n    n <int>\n}\n\
Foo includes {\n    fun plus() { n + X }\n}\n\
fun helper() { X }\n\
fun make() { Foo(helper()).n }\n";

#[test]
fn a_function_imported_by_name_into_a_module_keeps_its_own_module() {
    let mid = "introduce {make} from .deep\nfun go() { make() }\n";
    let out = run(
        "fn",
        "introduce .mid\nmid.go()\n",
        &[("deep", DEEP), ("mid", mid)],
    );
    assert_eq!(out, "5");
}

#[test]
fn a_struct_imported_by_name_into_a_module_keeps_its_own_module() {
    let mid = "introduce {Foo} from .deep\nfun go() { Foo(1).plus() }\n";
    let out = run(
        "struct",
        "introduce .mid\nmid.go()\n",
        &[("deep", DEEP), ("mid", mid)],
    );
    assert_eq!(out, "6");
}

#[test]
fn importing_by_name_does_not_break_the_module_for_others() {
    let mid = "introduce {make} from .deep\n";
    let out = run(
        "others",
        "introduce .deep\nintroduce .mid\ndeep.make()\n",
        &[("deep", DEEP), ("mid", mid)],
    );
    assert_eq!(out, "5");
}

#[test]
fn functions_stored_in_collections_while_loading_see_their_module() {
    let lib = "\
X := 5\n\
fun build() { [fun() { X }] }\n\
struct Box {\n    f <generic>\n}\n\
LIST := [fun() { X }]\n\
MAP := {\"a\": [fun() { X }]}\n\
BUILT := build()\n\
BOX := Box(fun() { X })\n\
fun go() {\n\
    a := LIST[0]\n    b := MAP[\"a\"][0]\n    c := BUILT[0]\n    d := BOX.f\n\
    [a(), b(), c(), d()]\n}\n";
    let out = run("stored", "introduce .lib\nlib.go()\n", &[("lib", lib)]);
    assert_eq!(out, "[5, 5, 5, 5]");
}

#[test]
fn a_function_captured_by_another_while_loading_sees_its_module() {
    let lib = "X := 5\nfun wrap(f) { fun() { f() } }\nwrapped := wrap(fun() { X })\n";
    let out = run(
        "captured",
        "introduce .lib\nlib.wrapped()\n",
        &[("lib", lib)],
    );
    assert_eq!(out, "5");
}

#[test]
fn a_function_registered_with_another_module_sees_its_module() {
    let registry =
        "hooks := []\nfun add(f) { push(hooks, f) }\nfun fire() {\n    f := hooks[0]\n    f()\n}\n";
    let plugin = "introduce .registry\nX := 5\nregistry.add(fun() { X })\n";
    let out = run(
        "registry",
        "introduce .plugin\nintroduce .registry\nregistry.fire()\n",
        &[("registry", registry), ("plugin", plugin)],
    );
    assert_eq!(out, "5");
}
