//! Tests that a unit enum variant sent back through `converge` keeps the
//! discriminant it was built with when the receiving thread declares an enum
//! of the same name whose variant has a different discriminant.

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

const SOURCE: &str = r#"
enum E {
    A: 1
}
v := converge diverge {
    enum E {
        A: 2
    }
    E.A
}
[v, v.value, v == E.A]
"#;

#[test]
fn unit_variant_keeps_its_discriminant_when_the_local_def_differs() {
    let lexer = Lexer::new(SOURCE);
    let mut parser = Parser::new(lexer, SOURCE);
    let program = parser.parse_program();
    assert!(
        parser.errors().is_empty(),
        "parse errors:\n{}",
        parser.format_errors()
    );
    let function = Compiler::new()
        .compile(&program)
        .expect("compile should succeed");
    oxigen_core::concurrent::set_src(SOURCE.to_string());
    let mut vm = VM::new();
    let out = vm
        .run(function)
        .map(|v| format!("{}", v))
        .map_err(|e| e.message);
    assert_eq!(out.as_deref(), Ok("[E.A, 2, False]"));
}
