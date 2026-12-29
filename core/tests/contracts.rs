//! `requires` and `ensures`, under the interpreter and the eager JIT.

use oxigen_core::compiler::Compiler;
use oxigen_core::formatter::Formatter;
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use oxigen_core::vm::VM;

/// The program's last value, or its error, which both engines must agree on.
fn run(src: &str) -> Result<String, String> {
    let once = |eager: bool| {
        let mut parser = Parser::new(Lexer::new(src), src);
        let program = parser.parse_program();
        assert!(parser.errors().is_empty(), "{}", parser.format_errors());
        let function = Compiler::new().compile(&program).expect("compiles");
        let mut vm = VM::new();
        vm.set_source(src);
        if eager {
            vm.jit.set_threshold(1);
            vm.jit.set_loop_threshold(1);
        } else {
            vm.jit.disable();
        }
        vm.run(function)
            .map(|v| v.to_string())
            .map_err(|e| e.message)
    };
    let interpreted = once(false);
    assert_eq!(interpreted, once(true), "engines disagree on:\n{src}");
    interpreted
}

const WITHDRAW: &str = "fun withdraw(balance <int>, amount <int>) <int>\n    requires amount <= balance\n    ensures result >= 0\n{\n    balance - amount\n}\n";

#[test]
fn a_kept_contract_changes_nothing() {
    assert_eq!(run(&format!("{WITHDRAW}withdraw(10, 3)")).unwrap(), "7");
}

#[test]
fn a_broken_requires_names_the_arguments() {
    let e = run(&format!("{WITHDRAW}withdraw(10, 50)")).unwrap_err();
    assert!(
        e.contains("error[E0042]: `withdraw` requires amount <= balance"),
        "{e}"
    );
    assert!(e.contains("balance = 10, amount = 50"), "{e}");
}

#[test]
fn a_broken_ensures_names_the_result() {
    let e = run("fun f(x) ensures result > 0 { x }\nf(0 - 4)").unwrap_err();
    assert!(e.contains("`f` ensures result > 0"), "{e}");
    assert!(e.contains("`f` returned -4"), "{e}");
}

#[test]
fn ensures_covers_every_way_out() {
    let f = "fun f(xs) ensures result != 3 {\n    each x in xs {\n        y := x\n        option { y > 1 -> { give y } }\n    }\n    0\n}\n";
    assert_eq!(run(&format!("{f}f([1, 2, 3])")).unwrap(), "2");
    assert_eq!(run(&format!("{f}f([1])")).unwrap(), "0");
    assert!(run(&format!("{f}f([1, 3])")).is_err());
}

#[test]
fn contracts_see_defaults_fields_and_closures() {
    let d = "fun f(a, b = 5) requires b > 1 { a + b }\n";
    assert_eq!(run(&format!("{d}f(1)")).unwrap(), "6");
    assert!(
        run(&format!("{d}f(1, 0)"))
            .unwrap_err()
            .contains("a = 1, b = 0")
    );
    let m = "struct Acc { total <int> }\nAcc includes {\n    fun take(n <int>) <int> requires n <= total ensures result == total {\n        total = total - n\n        total\n    }\n}\na := Acc(5)\n";
    assert_eq!(run(&format!("{m}a.take(2)")).unwrap(), "3");
    assert!(run(&format!("{m}a.take(9)")).is_err());
    let c = "limit := 3\nmake := fun(k) { fun(x) requires x < limit * k ensures result > k { x + k } }\n";
    assert_eq!(run(&format!("{c}make(2)(5)")).unwrap(), "7");
    assert!(run(&format!("{c}make(2)(6)")).is_err());
}

#[test]
fn recursion_in_a_hot_function_keeps_checking() {
    let f = "fun down(n <int>) <int> requires n >= 0 ensures result == 0 { option { n == 0 -> 0, down(n - 1) } }\n";
    assert_eq!(
        run(&format!(
            "{f}t := 0\neach i in range(200) {{ t += down(i % 20) }}\nt"
        ))
        .unwrap(),
        "0"
    );
    assert!(run(&format!("{f}down(0 - 1)")).is_err());
}

#[test]
fn a_broken_contract_can_be_caught() {
    assert_eq!(
        run(&format!("{WITHDRAW}withdraw(1, 2) guard e -> 99")).unwrap(),
        "99"
    );
}

#[test]
fn the_words_are_still_names_elsewhere() {
    assert_eq!(
        run("requires := 1\nensures := 2\nresult := 3\nrequires + ensures + result").unwrap(),
        "6"
    );
}

#[test]
fn both_block_styles_format_stably() {
    let indented = "#[indent]\nfun f(a <int>) <int>\n    requires a > 0\n    ensures result > a:\n    a + 1\nf(1)\n";
    assert_eq!(run(indented).unwrap(), "2");
    let mut parser = Parser::new(Lexer::new(WITHDRAW), WITHDRAW);
    let program = parser.parse_program();
    assert_eq!(Formatter::format(&program), WITHDRAW);
}

#[test]
fn old_is_the_value_on_entry() {
    let f = "fun dec(n <int>) <int> ensures result == old(n) - 1 ensures n == result { n = n - 1\n n }\n";
    assert_eq!(run(&format!("{f}dec(5)")).unwrap(), "4");
    let f = "fun bad(n <int>) <int> ensures result < old(n) { n = n + 1\n n }\n";
    let e = run(&format!("{f}bad(5)")).unwrap_err();
    assert!(e.contains("`bad` ensures result < old(n)"), "{e}");
    let f = "fun f(n, by = 2) ensures old(n * by) == result { m := n * by\n n = 0\n by = 0\n m }\n";
    assert_eq!(run(&format!("{f}f(4)")).unwrap(), "8");
}

#[test]
fn old_keeps_collections_and_structs_as_they_were() {
    let f = "fun add(xs <array>, x) ensures len(xs) == len(old(xs)) + 1 ensures old(xs[0][0]) == old(xs)[0][0] ensures old(xs) == [[1]] { xs[0][0] = 9\n push(xs, x)\n xs }\n";
    assert_eq!(run(&format!("{f}add([[1]], 2)")).unwrap(), "[[9], 2]");
    let m = "struct Acc { total <int> }\nAcc includes {\n    fun put(n <int>) ensures total == old(total) + n ensures old(self).total == old(total) {\n        total += n\n        total\n    }\n    fun lose(n <int>) ensures total == old(total) + n { total }\n}\na := Acc(5)\n";
    assert_eq!(run(&format!("{m}a.put(2)\na.put(3)")).unwrap(), "10");
    assert!(run(&format!("{m}a.lose(2)")).is_err());
    let g = "seen := 0\nfun tick() ensures seen == old(seen) + 1 { seen = seen + 1\n seen }\n";
    assert_eq!(run(&format!("{g}tick()\ntick()")).unwrap(), "2");
}

#[test]
fn old_belongs_to_its_own_call_and_function() {
    let f = "fun down(n <int>) <int> ensures result == old(n) { m := n\n n = 0\n option { m == 0 -> 0, down(m - 1) + 1 } }\n";
    assert_eq!(
        run(&format!(
            "{f}t := 0\neach i in range(200) {{ t += down(i % 20) }}\nt"
        ))
        .unwrap(),
        "1900"
    );
    let f = "fun outer(a) ensures result == old(a) + 1 {\n    inner := fun(b) ensures result == old(b) + old(a) { c := b + a\n b = 0\n c }\n    r := inner(1)\n    a = 100\n    r\n}\n";
    assert_eq!(run(&format!("{f}outer(4)")).unwrap(), "5");
    let f = "fun f(n) ensures (fun(k) ensures result == old(k) + 4 ensures old(n) == 50 { k + old(n) })(1) == result { m := n\n n = 50\n m + 1 }\n";
    let nested = run(&format!("{f}f(4)"));
    assert_eq!(nested.unwrap(), "5");
    let f = "fun f(xs) ensures result != old(xs[0]) {\n    each x in xs {\n        y := x\n        xs[0] = 7\n        option { y > 1 -> { give y } }\n    }\n    0\n}\n";
    assert_eq!(run(&format!("{f}f([1, 2])")).unwrap(), "2");
    assert!(run(&format!("{f}f([3, 2])")).is_err());
}

#[test]
fn old_is_read_once_after_requires() {
    let f = "n := 0\nfun bump() { n = n + 1\n n }\nfun f(x) requires x > 0 ensures old(bump()) == n ensures result > 0 { x }\n";
    assert_eq!(run(&format!("{f}f(1)\nf(2)\nn")).unwrap(), "2");
    assert_eq!(run(&format!("{f}f(0) guard e -> 0\nn")).unwrap(), "0");
    let f = "fun f(n) ensures \"{old(n)}\" == \"4\" ensures old(option { n > 1 -> n, 0 }) == 4 { n = 1\n n }\n";
    assert_eq!(run(&format!("{f}f(4)")).unwrap(), "1");
}

#[test]
fn old_is_an_ordinary_name_elsewhere() {
    assert_eq!(
        run("fun old(x) { x + 1 }\nfun f(n) requires old(n) > 0 { old(n) }\nf(1)").unwrap(),
        "2"
    );
    assert_eq!(
        run("fun f(old) ensures old == 1 { old }\nf(1)").unwrap(),
        "1"
    );
}

#[test]
fn a_misused_old_is_an_error_before_running() {
    let error = |src: &str| {
        let mut parser = Parser::new(Lexer::new(src), src);
        let program = parser.parse_program();
        if !parser.errors().is_empty() {
            return parser.format_errors();
        }
        let Err(errors) = Compiler::new().compile(&program) else {
            panic!("compiles: {src}");
        };
        assert_eq!(errors.len(), 1, "{src}");
        errors[0].message.clone()
    };
    for (condition, want) in [
        ("old() == 1", "exactly one value"),
        ("old(n, n) == 1", "exactly one value"),
        ("old(x=n) == 1", "exactly one value"),
        ("old(old(n)) == 1", "inside another `old`"),
        ("old(result) == 1", "cannot read `result`"),
        ("(fun(k) { old(k) })(1) == 1", "cannot read `k`"),
    ] {
        let e = error(&format!(
            "fun f(n) ensures {condition} {{ give n when n > 1\n n }}\n"
        ));
        assert!(e.contains(want), "{condition}: {e}");
    }
}

#[test]
fn old_formats_as_written() {
    let src =
        "fun dec(n <int>) <int>\n    ensures result == old(n) - 1\n{\n    n = n - 1\n    n\n}\n";
    let mut parser = Parser::new(Lexer::new(src), src);
    let program = parser.parse_program();
    assert_eq!(Formatter::format(&program), src);
}
