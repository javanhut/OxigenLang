//! `oxigen doc`: the reference pages in docs/, built into the binary so they
//! match the version installed.
//!
//! ```text
//! oxigen doc                  every module, and the builtins
//! oxigen doc io               the io page
//! oxigen doc io.append_file   one function's section
//! oxigen doc exec_argv        every function with that name, anywhere
//! ```

use oxigen_core::diagnostics::suggest::nearest;

macro_rules! pages {
    ($($name:literal),* $(,)?) => {
        &[$(($name, include_str!(concat!("../../../docs/stdlib/", $name, ".md")))),*]
    };
}

const MODULES: &[(&str, &str)] = pages!(
    "ansi",
    "api",
    "array",
    "channel",
    "datetime",
    "encoding",
    "env",
    "ffi",
    "hash",
    "io",
    "json",
    "math",
    "matrix",
    "net",
    "os",
    "parse_args",
    "path",
    "random",
    "regex",
    "result",
    "sets",
    "strings",
    "test",
    "time",
    "toml",
);

/// The language guides, for `oxigen guide <topic>`.
const TOPICS: &[(&str, &str)] = &[
    ("syntax", include_str!("../../../docs/syntax.md")),
    ("variables", include_str!("../../../docs/variables.md")),
    ("data_types", include_str!("../../../docs/data_types.md")),
    ("type_system", include_str!("../../../docs/type_system.md")),
    ("functions", include_str!("../../../docs/functions.md")),
    (
        "control_flow",
        include_str!("../../../docs/control_flow.md"),
    ),
    (
        "pattern_matching",
        include_str!("../../../docs/pattern_matching.md"),
    ),
    ("structs", include_str!("../../../docs/structs.md")),
    ("enums", include_str!("../../../docs/enums.md")),
    ("operators", include_str!("../../../docs/operators.md")),
    ("angle_forms", include_str!("../../../docs/angle_forms.md")),
    ("imports", include_str!("../../../docs/imports.md")),
    ("concurrency", include_str!("../../../docs/concurrency.md")),
    ("testing", include_str!("../../../docs/testing.md")),
    ("conventions", include_str!("../../../docs/conventions.md")),
];

const GUIDE: &str = include_str!("../../../docs/guide.md");

/// " (did you mean `x`?)", or nothing when no candidate is close.
fn hint<'a>(wanted: &str, candidates: impl IntoIterator<Item = &'a str>) -> String {
    match nearest(wanted, candidates) {
        Some(name) => format!(" (did you mean `{name}`?)"),
        None => String::new(),
    }
}

/// The names a page's headings document: `split` from `` ### `split(s, delim)` ``.
fn documented(page: &str) -> impl Iterator<Item = &str> {
    page.lines()
        .filter(|l| heading_level(l).is_some_and(|n| n > 1))
        .flat_map(|l| l.split('`').skip(1).step_by(2))
        .map(|code| code.split('(').next().unwrap_or(code))
        .map(|name| name.rsplit('.').next().unwrap_or(name))
}

/// The text for `oxigen guide [topic]`: the one-page guide, or a topic's page.
pub fn guide(topic: Option<&str>) -> Result<String, String> {
    let names = || TOPICS.iter().map(|(n, _)| *n);
    let Some(topic) = topic else {
        let topics = names().collect::<Vec<_>>().join(", ");
        return Ok(format!("{GUIDE}\nTopics: {topics}"));
    };
    let wanted = topic.replace('-', "_");
    match TOPICS.iter().find(|(n, _)| *n == wanted) {
        Some((_, page)) => Ok(page.trim_end().to_string()),
        None => Err(format!(
            "no guide named `{topic}`{}; topics: {}",
            hint(&wanted, names()),
            names().collect::<Vec<_>>().join(", ")
        )),
    }
}

const BUILTINS: &str = include_str!("../../../docs/builtins.md");

/// The first paragraph after a page's title, as one line.
fn summary(page: &str) -> String {
    page.lines()
        .skip_while(|l| l.starts_with('#') || l.trim().is_empty())
        .take_while(|l| !l.trim().is_empty())
        .collect::<Vec<_>>()
        .join(" ")
}

fn heading_level(line: &str) -> Option<usize> {
    let n = line.chars().take_while(|&c| c == '#').count();
    (n > 0 && line[n..].starts_with(' ')).then_some(n)
}

/// Whether a heading documents `name`: `` ### `name(args)` `` or `` `name` ``.
fn documents(line: &str, name: &str) -> bool {
    line.split('`').skip(1).step_by(2).any(|code| {
        code == name || code.starts_with(&format!("{name}(")) || code.ends_with(&format!(".{name}"))
    })
}

/// Each section of `page` whose heading documents `name`, with its body.
fn sections(page: &str, name: &str) -> Vec<String> {
    let lines: Vec<&str> = page.lines().collect();
    let mut found = Vec::new();
    for (i, line) in lines.iter().enumerate() {
        let Some(level) = heading_level(line) else {
            continue;
        };
        if level < 2 || !documents(line, name) {
            continue;
        }
        let end = lines[i + 1..]
            .iter()
            .position(|l| heading_level(l).is_some_and(|n| n <= level))
            .map_or(lines.len(), |p| i + 1 + p);
        found.push(lines[i..end].join("\n").trim_end().to_string());
    }
    found
}

fn index() -> String {
    let mut out = String::from("Standard library (`oxigen doc <module>`):\n\n");
    let width = MODULES.iter().map(|(n, _)| n.len()).max().unwrap_or(0);
    for (name, page) in MODULES {
        let first = summary(page);
        let short = first
            .split(". ")
            .next()
            .unwrap_or(&first)
            .trim_end_matches('.');
        out.push_str(&format!("  {name:width$}  {short}\n"));
    }
    out.push_str("\nBuilt-in functions, available without an import: `oxigen doc builtins`\n");
    out.push_str("One function: `oxigen doc io.append_file`, or just `oxigen doc append_file`\n");
    out
}

/// The text for `oxigen doc <topic>`, or an error naming what was not found.
pub fn lookup(topic: Option<&str>) -> Result<String, String> {
    let Some(topic) = topic else {
        return Ok(index());
    };
    if topic == "builtins" {
        return Ok(BUILTINS.trim_end().to_string());
    }
    if let Some((_, page)) = MODULES.iter().find(|(n, _)| *n == topic) {
        return Ok(page.trim_end().to_string());
    }
    if let Some((module, name)) = topic.split_once('.') {
        let Some((_, page)) = MODULES.iter().find(|(n, _)| *n == module) else {
            return Err(format!(
                "no module named `{module}`{}; run `oxigen doc` for the list",
                hint(module, MODULES.iter().map(|(n, _)| *n))
            ));
        };
        let found = sections(page, name);
        if found.is_empty() {
            return Err(format!(
                "`{module}` has no `{name}`{}; run `oxigen doc {module}` for its functions",
                hint(name, documented(page))
            ));
        }
        return Ok(found.join("\n\n"));
    }
    let mut found: Vec<String> = sections(BUILTINS, topic)
        .into_iter()
        .map(|s| format!("[builtin]\n{s}"))
        .collect();
    for (module, page) in MODULES {
        found.extend(
            sections(page, topic)
                .into_iter()
                .map(|s| format!("[{module}]\n{s}")),
        );
    }
    if found.is_empty() {
        return Err(format!(
            "nothing named `{topic}`{}; run `oxigen doc` for the modules, or `oxigen guide` \
             for the language",
            hint(
                topic,
                MODULES
                    .iter()
                    .map(|(n, _)| *n)
                    .chain(documented(BUILTINS))
                    .chain(MODULES.iter().flat_map(|(_, page)| documented(page)))
            )
        ));
    }
    Ok(found.join("\n\n"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn finds_functions_by_module_and_by_name() {
        assert!(
            lookup(Some("io.append_file"))
                .unwrap()
                .contains("append_file(path, content)")
        );
        assert!(lookup(Some("exec_argv")).unwrap().starts_with("[os]"));
        assert!(lookup(Some("push")).unwrap().starts_with("[builtin]"));
        assert!(lookup(Some("io")).unwrap().starts_with("# io"));
        assert!(lookup(Some("io.nope")).is_err());
        assert!(lookup(None).unwrap().contains("channel"));
    }

    #[test]
    fn a_misspelled_name_gets_a_suggestion() {
        for (topic, want) in [
            ("strings.splt", "split"),
            ("strngs", "strings"),
            ("prinln", "println"),
        ] {
            let err = lookup(Some(topic)).unwrap_err();
            assert!(err.contains(&format!("did you mean `{want}`?")), "{err}");
        }
    }

    #[test]
    fn guides_are_found_by_topic() {
        assert!(guide(None).unwrap().contains("Oxigen in one page"));
        assert!(guide(Some("control_flow")).unwrap().contains("option"));
        assert!(guide(Some("pattern-matching")).is_ok());
        assert!(guide(Some("strcts")).unwrap_err().contains("`structs`"));
    }
}
