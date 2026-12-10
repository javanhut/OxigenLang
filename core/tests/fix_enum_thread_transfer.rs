//! Tests enum values that cross threads through `diverge`/`converge`: the
//! receiving side rebuilds them against its own def, so they print, compare
//! and expose fields the same as values built locally.

use oxigen_core::compiler::Compiler;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

const SOURCE: &str = r#"
enum Shape {
    Circle(r <int>)
    Rect { w <int>, h <int> }
    Dot
}
enum Light {
    Red: 7
    Green: 9
}
rects := diverge each n in [1, 2] {
    Shape.Rect { h: n, w: n * 10 }
}
c := converge diverge { Shape.Circle(5) }
l := converge diverge { Light.Green }
d := converge diverge { Shape.Dot }
[rects, rects[0] == Shape.Rect { w: 10, h: 1 }, c, c.r, c == Shape.Circle(5), l.value, l == Light.Green, d == Shape.Dot]
"#;

#[test]
fn enums_cross_threads_intact() {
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
    assert_eq!(
        out.as_deref(),
        Ok(
            "[[Shape.Rect { w: 10, h: 1 }, Shape.Rect { w: 20, h: 2 }], True, Shape.Circle(5), 5, True, 9, True, True]"
        )
    );
}
