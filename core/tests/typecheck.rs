//! `oxigen check` on types, calls and members. The checker must never report a
//! program the VM runs, so most of these run the program as well.

use oxigen_core::compiler::Compiler;
use oxigen_core::diagnostics::{Diagnostic, Help, Severity};
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

fn parse(src: &str) -> oxigen_core::ast::Program {
    let mut parser = Parser::new(Lexer::new(src), src);
    let program = parser.parse_program();
    assert!(
        parser.errors().is_empty(),
        "{src}\n{}",
        parser.format_errors()
    );
    program
}

fn check(src: &str) -> Vec<Diagnostic> {
    let mut builtins = std::collections::HashMap::new();
    oxigen_core::vm::builtins::register_builtins(&mut builtins);
    let load = |path: &str| {
        let root = concat!(env!("CARGO_MANIFEST_DIR"), "/../stdlib/");
        std::fs::read_to_string(format!("{root}{path}.oxi")).ok()
    };
    oxigen_core::typecheck::check(&parse(src), &builtins.into_keys().collect(), &load)
}

fn runs(src: &str) -> bool {
    match Compiler::new().compile(&parse(src)) {
        Ok(f) => VM::new().run(f).is_ok(),
        Err(_) => false,
    }
}

fn error_codes(src: &str) -> Vec<&'static str> {
    let found = check(src);
    let errors = found.iter().filter(|d| d.severity == Severity::Error);
    errors.map(|d| d.code.0).collect()
}

fn suggestion(d: &Diagnostic) -> Option<&str> {
    d.helps.iter().find_map(|h| match h {
        Help::Suggestion { message, .. } => Some(message.as_str()),
        Help::Text(_) => None,
    })
}

/// Every kind of literal against every annotation, everywhere one can be
/// written: the checker reports exactly the programs that fail.
#[test]
fn agrees_with_the_vm_on_every_literal_and_annotation() {
    let values = [
        "1",
        "300",
        "1.5",
        "\"hi\"",
        "\"42\"",
        "\"\"",
        "`a`",
        "True",
        "None",
        "[1]",
        "(1, 2)",
        "{\"a\": 1}",
        "P(1)",
        "P { x: 1 }",
    ];
    let types = [
        "int",
        "float",
        "str",
        "char",
        "bool",
        "array",
        "tuple",
        "map",
        "set",
        "generic",
        "None",
        "P",
        "Q",
        "Color",
        "Enum",
        "Value",
        "Error",
        "int || None",
        "str || float",
        "P || None",
    ];
    let contexts = [
        "x <@T> := @V\n",
        "x <@T> = @V\n",
        "lock x <@T> = @V\n",
        "fun f(a <@T>) { 1 }\nf(@V)\n",
        "fun f(a <@T>) { 1 }\nf(a=@V)\n",
        "fun f(a? <@T>) { 1 }\nf(@V)\n",
        "fun f() <@T> { @V }\nf()\n",
        "fun f() <@T> { give @V }\nf()\n",
        "struct S { a <@T> }\nS(@V)\n",
        "struct S { a <@T> }\nS { a: @V }\n",
        "struct S { a <@T> }\ns := S()\ns.a = @V\n",
    ];
    let prelude = "struct P { x <int> }\nstruct Q { x <int> }\nenum Color { Red }\n";
    // The checker leaves these to the runtime: the value, not its type, decides.
    let by_value = |ctx: &str, ty: &str, value: &str| {
        let declares = ctx.starts_with("x <") || ctx.starts_with("lock");
        declares && value.starts_with('"') && (ty == "char" || ty.contains("||"))
    };
    let mut wrong = Vec::new();
    let mut reported = 0;
    for ctx in contexts {
        for ty in types {
            for value in values {
                let src = prelude.to_string() + &ctx.replace("@T", ty).replace("@V", value);
                let flagged = !error_codes(&src).is_empty();
                let failed = !runs(&src);
                reported += usize::from(flagged);
                if flagged && !failed || failed && !flagged && !by_value(ctx, ty, value) {
                    wrong.push(format!(
                        "flagged={flagged} failed={failed} T={ty} V={value} in {ctx:?}"
                    ));
                }
            }
        }
    }
    assert!(reported > 1000, "only {reported} reported");
    assert!(
        wrong.is_empty(),
        "{} disagreements:\n{}",
        wrong.len(),
        wrong
            .iter()
            .take(40)
            .cloned()
            .collect::<Vec<_>>()
            .join("\n")
    );
}

#[test]
fn reports_each_kind_of_mistake_once() {
    for (src, code) in [
        ("fun add(a, b) { a + b }\nadd(1)\n", "E0032"),
        ("fun add(a, b) { a + b }\nadd(1, 2, 3)\n", "E0032"),
        ("fun add(a, b) { a + b }\nadd(1, c=2)\n", "E0032"),
        ("fun add(a, b) { a + b }\nadd(1, a=2)\n", "E0032"),
        ("introduce math\nmath.sqroot(4)\n", "E0041"),
        (
            "introduce {splt} from strings\nsplt(\"a\", \"b\")\n",
            "E0041",
        ),
        ("introduce strings\nstrings.upper(1)\n", "E0040"),
        ("introduce {split} from strings\nsplit(\"a\")\n", "E0032"),
        ("struct P { name <str> }\np := P(\"a\")\np.nme\n", "E0041"),
        (
            "struct P { name <str> }\np := P(\"a\")\np.nme = \"b\"\n",
            "E0041",
        ),
        ("struct P { name <str> }\nP { nme: \"a\" }\n", "E0041"),
        ("struct P { a <int> b <int> }\nP(1)\n", "E0033"),
        ("enum C { Red Green }\nC.Gren\n", "E0041"),
        ("x <int> := 1\nx = \"a\"\n", "E0040"),
        ("fun f(a <int>, b <str>) { a }\nf(\"x\", 1)\n", "E0040"),
        ("\"abc\".uper()\n", "E0041"),
        (
            "struct P { n <int> }\nP includes { fun add(k <int>) { n + k } }\np := P(1)\np.add()\n",
            "E0032",
        ),
    ] {
        assert_eq!(error_codes(src), vec![code], "{src}");
        assert!(!runs(src), "runs, so must not be reported:\n{src}");
    }
}

#[test]
fn stays_quiet_when_it_cannot_be_sure() {
    for src in [
        // Untyped, reassigned or shadowed.
        "fun id(x) { x }\nid(1)\nid(\"a\")\n",
        "x := 1\nx = \"a\"\nfun f(s <str>) { s }\nf(x)\n",
        "fun f(a) { a }\nf = fun(a, b) { a }\nf(1, 2)\n",
        "fun f(a) { a }\nfun g() { f := fun(a, b) { a }\nf(1, 2) }\ng()\n",
        "struct P { n <int> }\nfun f(P) { P(1, 2) }\nf(fun(a, b) { a })\n",
        // Omitted, optional and widened values.
        "fun f(a <int>, b? <int>, c <int> = 1) { a }\nf(1)\nf(1, None)\nf(1, c=2)\n",
        "struct P { w <float> }\nP(1)\nP()\n",
        // Inherited members.
        "struct A { n <int> }\nA includes { fun get() { n } }\nstruct B(A) { m <int> }\nb := B(1, 2)\nb.n + b.m\nb.get()\n",
        // A method's bare names are its struct's.
        "fun size(a) { a }\nstruct P { n <int> }\nP includes { fun size() { 1 } fun both() { self.size() } }\nP(1).both()\n",
        // Caught on purpose.
        "fun f(a <int>) { a }\nf(\"x\") guard e -> 0\n",
        "fun f(a <int>) { a }\n<type<Error || Value>>(f(\"x\"))\n",
        // A function called through a value.
        "\"abc\".upper()\n[3, 1].len()\n",
    ] {
        assert_eq!(check(src), vec![], "{src}");
        assert!(runs(src), "test program is broken:\n{src}");
    }
}

#[test]
fn suggests_the_closest_name() {
    for (src, want) in [
        ("introduce math\nmath.sqroot(4)\n", "sqrt"),
        ("introduce strings\nstrings.uper(\"a\")\n", "upper"),
        ("prinln(1)\n", "println"),
        ("total := 1\nprintln(totla)\n", "total"),
        ("struct P { name <str> }\nP(\"a\").nmae\n", "name"),
        ("enum Color { Red Green }\nColor.Gren\n", "Green"),
    ] {
        let found = check(src);
        let want = format!("did you mean `{want}`?");
        assert_eq!(suggestion(&found[0]), Some(want.as_str()), "{src}");
    }
}

/// `self` may be a child with more members, so an unknown one only warns.
#[test]
fn an_unknown_member_of_self_is_a_warning() {
    let found = check("struct P { name <str> }\nP includes { fun hi() { self.nmae } }\n");
    assert_eq!(found.len(), 1, "{found:?}");
    assert_eq!(found[0].severity, Severity::Warning);
    let parent = "struct A { n <int> }\nA includes { fun f() { self.m } }\nstruct B(A) { m <int> }\nB(1, 2).f()\n";
    assert_eq!(check(parent), vec![]);
}
