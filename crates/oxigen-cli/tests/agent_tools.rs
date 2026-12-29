//! `guide`, `test --json`, `test -k`, `check --fix` and `explain --list`.

use std::fs;
use std::path::PathBuf;
use std::process::{Command, Output};

fn oxigen(args: &[&str]) -> Output {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_oxigen"));
    // A development build finds the standard library from the repository root.
    cmd.current_dir(concat!(env!("CARGO_MANIFEST_DIR"), "/../.."));
    cmd.args(args).env("NO_COLOR", "1").output().unwrap()
}

fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}

fn file(name: &str, source: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("oxigen-agent-{}", std::process::id()));
    fs::create_dir_all(&dir).unwrap();
    let path = dir.join(name);
    fs::write(&path, source).unwrap();
    path
}

/// The guide is what a newcomer copies, so all of it has to work.
#[test]
fn every_example_in_the_guide_checks_and_runs() {
    let guide = stdout(&oxigen(&["guide"]));
    let blocks: Vec<&str> = guide
        .split("```oxi\n")
        .skip(1)
        .map(|b| b.split("```").next().unwrap())
        .collect();
    assert!(blocks.len() >= 3);
    for (i, block) in blocks.iter().enumerate() {
        let path = file(&format!("guide{i}_test.oxi"), block);
        let path = path.to_str().unwrap();
        assert_eq!(stdout(&oxigen(&["check", path])).trim(), "[]", "{block}");
        let run = oxigen(&[path]);
        assert!(
            run.status.success(),
            "{block}\n{}",
            String::from_utf8_lossy(&run.stderr)
        );
        assert!(oxigen(&["test", path]).status.success(), "{block}");
    }
}

const SUITE: &str =
    "<test>(\"adds\") { expect(1 + 1).eq(2) }\n<test>(\"breaks\") { expect(1).eq(2) }\n";

#[test]
fn test_json_lists_every_test() {
    let path = file("json_test.oxi", SUITE);
    let out = oxigen(&["test", "--json", path.to_str().unwrap()]);
    assert_eq!(out.status.code(), Some(1));
    let report: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(
        (report["passed"].as_u64(), report["failed"].as_u64()),
        (Some(1), Some(1))
    );
    assert_eq!(report["tests"][0]["name"], "adds");
    assert!(
        report["tests"][1]["message"]
            .as_str()
            .unwrap()
            .contains("expected 2")
    );
}

#[test]
fn test_k_picks_by_name_and_refuses_to_match_nothing() {
    let path = file("pick_test.oxi", SUITE);
    let path = path.to_str().unwrap();
    let out = oxigen(&["test", "-k", "add", path]);
    assert!(out.status.success());
    assert!(stdout(&out).contains("1 passed") && !stdout(&out).contains("breaks"));
    assert_eq!(
        oxigen(&["test", "-k", "nothing", path]).status.code(),
        Some(1)
    );
    assert_eq!(oxigen(&["test", "--jsn", path]).status.code(), Some(2));
}

#[test]
fn check_fix_applies_only_certain_fixes() {
    let path = file(
        "fix.oxi",
        "fun f(x) {\n    return x\n}\ntotal := f(1)\nprintln(totla)\n",
    );
    let out = oxigen(&["check", "--fix", path.to_str().unwrap()]);
    let fixed = fs::read_to_string(&path).unwrap();
    assert!(fixed.contains("    give x\n"), "{fixed}");
    // A misspelling is a guess: reported, not changed.
    assert!(fixed.contains("println(totla)"), "{fixed}");
    assert!(stdout(&out).contains("did you mean `total`?"));
    assert_eq!(out.status.code(), Some(1));
}

#[test]
fn explain_list_names_every_code() {
    let list = stdout(&oxigen(&["explain", "--list"]));
    assert!(list.contains("E0040  type mismatch") && list.contains("E0001"));
}
