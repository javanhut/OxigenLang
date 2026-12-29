//! What `oxigen check` prints, compared with a file: `ui/x.oxi` must produce
//! exactly `ui/x.stderr`. After an intended change, rewrite the files with
//! `OXIGEN_BLESS=1 cargo test -p oxigen-core --test ui` and review the diff.

use oxigen_core::diagnostics::{SourceFile, render};
use oxigen_core::lexer::Lexer;
use oxigen_core::parser::Parser;
use std::fs;
use std::path::Path;

#[test]
fn check_output_matches_the_expected_files() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let load = |path: &str| {
        fs::read_to_string(root.join("../stdlib").join(path).with_extension("oxi")).ok()
    };
    let mut builtins = std::collections::HashMap::new();
    oxigen_core::vm::builtins::register_builtins(&mut builtins);
    let known = builtins.into_keys().collect();
    let bless = std::env::var_os("OXIGEN_BLESS").is_some();
    let mut wrong = Vec::new();
    let mut seen = 0;
    for entry in fs::read_dir(root.join("tests/ui")).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_none_or(|e| e != "oxi") {
            continue;
        }
        seen += 1;
        let name = path.file_name().unwrap().to_str().unwrap();
        let src = fs::read_to_string(&path).unwrap();
        let mut parser = Parser::new(Lexer::new(&src), &src);
        let program = parser.parse_program();
        let source = SourceFile::named(name, src.as_str());
        let mut found = parser.errors().to_vec();
        if found.is_empty() {
            found = oxigen_core::typecheck::check(&program, &known, &load);
        }
        let got: Vec<String> = found
            .iter()
            .map(|d| render::render_human(d, &source))
            .collect();
        let got = got.join("\n");
        let expected = path.with_extension("stderr");
        if bless {
            fs::write(&expected, &got).unwrap();
        } else if fs::read_to_string(&expected).unwrap_or_default() != got {
            wrong.push(format!("{name}:\n{got}"));
        }
    }
    assert!(seen > 0);
    assert!(wrong.is_empty(), "output changed for {}", wrong.join("\n"));
}
