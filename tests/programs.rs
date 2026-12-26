//! Reads and formats every program in `tests/programs`, as written and with its layout disturbed.

use std::fs;
use std::path::{Path, PathBuf};

fn programs() -> Vec<(PathBuf, String)> {
    let folder = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/programs");
    let mut found = Vec::new();
    for folder in [folder.clone(), folder.join("std")] {
        for entry in fs::read_dir(folder).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_some_and(|e| e == "fri") {
                let source = fs::read_to_string(&path).unwrap();
                found.push((path, source));
            }
        }
    }
    found.sort();
    assert_eq!(found.len(), 36);
    found
}

/// The tree without places in the source, which formatting changes.
fn tree(source: &str) -> String {
    let file = rostfri::parse(source).unwrap_or_else(|errors| panic!("{errors:?}\n{source}"));
    let text = format!("{file:?}");
    let mut parts = text.split("Span { ");
    let mut out = parts.next().unwrap().to_string();
    for part in parts {
        out.push_str(&part[part.find('}').unwrap()..]);
    }
    out
}

/// Formats, and checks everything that must hold for any program that can be read.
fn format(source: &str) -> String {
    let formatted = rostfri::format(source).unwrap();
    assert_eq!(
        tree(source),
        tree(&formatted),
        "formatting changed what this means:\n{source}\n--\n{formatted}"
    );
    let wrong = rostfri::check_layout(&formatted).unwrap();
    assert!(wrong.is_empty(), "{wrong:?}\n{source}\n--\n{formatted}");
    let again = rostfri::format(&formatted).unwrap();
    assert_eq!(formatted, again, "formatting twice gives something else:\n{source}");
    formatted
}

#[test]
fn programs_are_in_the_standard_layout() {
    for (path, source) in programs() {
        assert_eq!(format(&source), source, "{}", path.display());
    }
}

#[test]
fn indentation_is_put_right() {
    for (path, source) in programs() {
        for width in [1, 2, 7] {
            let lines = source.lines().map(|line| {
                let text = line.trim_start();
                let steps = (line.len() - text.len()) / 4;
                format!("{}{text}\n", " ".repeat(steps * width))
            });
            assert_eq!(format(&lines.collect::<String>()), source, "{}", path.display());
        }
    }
}

/// A small random number generator, so that every run is the same.
struct Random(u64);

impl Random {
    fn below(&mut self, limit: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 % limit as u64) as usize
    }
}

/// Changes spaces, line breaks and comments at random, and formats whatever can still be read.
#[test]
fn disturbed_programs_keep_their_meaning() {
    let mut random = Random(20261225);
    let mut read = 0;
    for (_, source) in programs() {
        for _ in 0..100 {
            let mut changed = source.clone();
            for _ in 0..1 + random.below(4) {
                let spaces: Vec<usize> = changed.match_indices(' ').map(|(at, _)| at).collect();
                let breaks: Vec<usize> = changed.match_indices('\n').map(|(at, _)| at).collect();
                match random.below(5) {
                    0 | 1 => {
                        let at = spaces[random.below(spaces.len())];
                        changed.replace_range(at..=at, &format!("\n{}", " ".repeat(8 + random.below(40))));
                    }
                    2 => {
                        let at = breaks[random.below(breaks.len())];
                        let end = at + changed[at..].len() - changed[at..].trim_start().len();
                        changed.replace_range(at..end, " ");
                    }
                    3 => {
                        let at = breaks[random.below(breaks.len())];
                        changed.insert_str(at, " // a remark");
                    }
                    _ => {
                        let at = breaks[random.below(breaks.len())];
                        changed.insert_str(at, "\n    // a remark");
                    }
                }
            }
            if rostfri::parse(&changed).is_ok() {
                read += 1;
                let formatted = format(&changed);
                assert_eq!(changed.matches("// a remark").count(), formatted.matches("// a remark").count());
            }
        }
    }
    assert!(read > 1000, "only {read} of the changed programs could be read");
}
