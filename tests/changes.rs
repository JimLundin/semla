//! Changes one word at a time in the programs in `tests/programs`, and compares the type checker with
//! what happens when the changed program runs. A change that the checker accepts, but that goes wrong
//! when it runs, is a hole in the rules or in the checker.
//!
//! This takes a while, and what it finds has to be read by a person, so it only runs when asked:
//!
//! ```text
//! SEED=1 COUNT=2000 cargo test --release --test changes -- --ignored --nocapture
//! ```

mod world;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Mutex, mpsc};
use std::time::Duration;
use std::{env, fs, thread};

use rostfri::lexer::{Kind, lex};
use rostfri::program::{Program, load};
use rostfri::{checker, interpreter};
use world::MadeUp;

struct Random(u64);

impl Random {
    fn below(&mut self, end: usize) -> usize {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        (self.0 % end as u64) as usize
    }
}

/// Words that can take each other's place. The marks `?` and `!` are taken away instead.
fn group(kind: Kind) -> Option<u8> {
    match kind {
        Kind::Name | Kind::TypeName | Kind::Number | Kind::Text => Some(0),
        Kind::Plus | Kind::Minus | Kind::Star | Kind::Less | Kind::Greater | Kind::Equal => Some(1),
        Kind::Question | Kind::Bang => Some(2),
        _ => None,
    }
}

fn folder() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/programs")
}

/// What the checker says and what happens when it runs, or nothing if it isn't a program any more.
fn compare(name: &str, text: &str) -> Option<(Vec<String>, Option<String>)> {
    let path = folder().join(format!("{name}.fri"));
    let changed = text.to_string();
    let sources = load(&path, &mut |asked| {
        if asked == path { Ok(changed.clone()) } else { fs::read_to_string(asked).map_err(|e| e.to_string()) }
    })
    .ok()?;
    let program = Program::new(&sources).ok()?;
    // Without `main` there is nothing to run.
    program.modules.last()?.values.iter().find(|value| value.name.name == "main")?;
    let found = checker::check(&program).problems.iter().map(|problem| problem.render()).collect();
    let mut wrong = interpreter::run(&program, &mut MadeUp::new()).err().map(|problem| problem.render());
    if wrong.is_none() {
        let tests = interpreter::test(&program, &mut MadeUp::new()).ok()?;
        wrong = tests.into_iter().find_map(|(_, problem)| problem).map(|problem| problem.render());
    }
    Some((found, wrong))
}

#[test]
#[ignore = "takes long, and a person has to read what it finds"]
fn changing_one_word() {
    let number =
        |name: &str, otherwise| env::var(name).ok().and_then(|n| n.parse().ok()).unwrap_or(otherwise);
    let (seed, count) = (number("SEED", 1), number("COUNT", 1000));
    let show_strict = env::var("STRICT").is_ok();
    let mut programs: Vec<(String, String)> = fs::read_dir(folder())
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|e| e == "fri"))
        .map(|path| {
            let name = path.file_stem().unwrap().to_string_lossy().into_owned();
            (name, fs::read_to_string(path).unwrap())
        })
        .collect();
    programs.sort();

    let mut random = Random(seed as u64 * 0x9E37_79B9 + 1);
    let mut changes = Vec::new();
    while changes.len() < count {
        let (name, text) = &programs[random.below(programs.len())];
        let words: Vec<_> = lex(text)
            .unwrap()
            .tokens
            .into_iter()
            .filter_map(|token| Some((group(token.kind)?, token.span)))
            .collect();
        let (kind, span) = words[random.below(words.len())];
        let old = &text[span.start..span.end];
        let new = if kind == 2 {
            ""
        } else {
            let others: Vec<_> = words
                .iter()
                .filter(|(other, at)| *other == kind && &text[at.start..at.end] != old)
                .map(|(_, at)| &text[at.start..at.end])
                .collect();
            if others.is_empty() {
                continue;
            }
            others[random.below(others.len())]
        };
        let line = text[..span.start].lines().count().max(1);
        let changed = format!("{}{new}{}", &text[..span.start], &text[span.end..]);
        changes.push((name.clone(), line, format!("{old} -> {new}"), changed));
    }

    let next = AtomicUsize::new(0);
    let counts = Mutex::new(BTreeMap::new());
    thread::scope(|scope| {
        for _ in 0..4 {
            scope.spawn(|| {
                while let Some((name, line, change, text)) = changes.get(next.fetch_add(1, Ordering::Relaxed))
                {
                    if let Ok(folder) = env::var("KEEP") {
                        // The files that are left are the ones that a crash happened in.
                        fs::write(format!("{folder}/{name}-{line}-{}.fri", text.len()), text).unwrap();
                    }
                    let (send, receive) = mpsc::channel();
                    let (of, changed) = (name.clone(), text.clone());
                    thread::spawn(move || send.send(compare(&of, &changed)));
                    let (kind, shown) = match receive.recv_timeout(Duration::from_secs(4)) {
                        Err(mpsc::RecvTimeoutError::Timeout) => ("no end", Some(String::new())),
                        Err(mpsc::RecvTimeoutError::Disconnected) => ("CRASH", Some(String::new())),
                        Ok(None) => ("not a program", None),
                        Ok(Some((found, None))) if found.is_empty() => ("accepted, runs", None),
                        Ok(Some((found, Some(wrong)))) if found.is_empty() => {
                            ("ACCEPTED, GOES WRONG", Some(wrong))
                        }
                        Ok(Some((found, None))) => ("found, runs", show_strict.then(|| found[0].clone())),
                        Ok(Some(_)) => ("found, goes wrong", None),
                    };
                    if let (Ok(folder), true) = (env::var("KEEP"), kind != "no end") {
                        let _ = fs::remove_file(format!("{folder}/{name}-{line}-{}.fri", text.len()));
                    }
                    *counts.lock().unwrap().entry(kind).or_insert(0) += 1;
                    if let Some(shown) = shown {
                        println!("== {kind}: {name}:{line}  {change}\n{shown}");
                    }
                }
            });
        }
    });
    println!("{:?}", counts.lock().unwrap());
}
