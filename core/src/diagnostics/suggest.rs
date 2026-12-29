//! "did you mean `x`?": the one known name closest to a misspelled one.

/// How many edits a name may be from what was meant. Names under four
/// characters are too short to guess at.
fn max_edits(len: usize) -> usize {
    match len {
        0..=3 => 0,
        4..=5 => 1,
        _ => 2,
    }
}

/// Edits (insert, delete, change, swap neighbours) from `a` to `b`.
fn distance(a: &[char], b: &[char]) -> usize {
    let mut before: Vec<usize> = Vec::new();
    let mut last: Vec<usize> = (0..=b.len()).collect();
    for i in 1..=a.len() {
        let mut row = vec![i; b.len() + 1];
        for j in 1..=b.len() {
            row[j] = (last[j - 1] + usize::from(a[i - 1] != b[j - 1]))
                .min(last[j] + 1)
                .min(row[j - 1] + 1);
            if i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1] {
                row[j] = row[j].min(before[j - 2] + 1);
            }
        }
        before = std::mem::replace(&mut last, row);
    }
    last[b.len()]
}

/// Lower case without underscores, so `readLine` and `read_line` agree.
fn folded(name: &str) -> Vec<char> {
    name.chars()
        .filter(|c| *c != '_')
        .flat_map(char::to_lowercase)
        .collect()
}

/// The candidate closest to `wanted`, or `None` when nothing is close or two
/// different names are equally close. Internal names (`__x`) are never offered.
pub fn nearest<'a>(wanted: &str, candidates: impl IntoIterator<Item = &'a str>) -> Option<&'a str> {
    let target = folded(wanted);
    let limit = max_edits(target.len());
    let mut best: Option<(usize, &str)> = None;
    let mut tied = false;
    for name in candidates {
        if name == wanted || name.starts_with("__") {
            continue;
        }
        let other = folded(name);
        if other.len().abs_diff(target.len()) > limit {
            continue;
        }
        let d = distance(&target, &other);
        if d > limit {
            continue;
        }
        match best {
            Some((b, _)) if d > b => {}
            Some((b, n)) if d == b => tied |= n != name,
            _ => {
                best = Some((d, name));
                tied = false;
            }
        }
    }
    best.filter(|_| !tied).map(|(_, name)| name)
}

#[cfg(test)]
mod tests {
    use super::nearest;

    #[test]
    fn finds_typos_and_case_differences() {
        let names = ["split", "join", "read_line", "println"];
        assert_eq!(nearest("splt", names), Some("split"));
        assert_eq!(nearest("readLine", names), Some("read_line"));
        assert_eq!(nearest("pritnln", names), Some("println"));
    }

    #[test]
    fn stays_quiet_when_unsure() {
        assert_eq!(nearest("foldx", ["foldr", "foldl"]), None);
        assert_eq!(nearest("not", ["no", "nor"]), None);
        assert_eq!(nearest("banana", ["split"]), None);
        assert_eq!(nearest("spawn_", ["__spawn"]), None);
    }
}
