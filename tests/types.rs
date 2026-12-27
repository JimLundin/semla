//! What the type checker finds: mistakes, and the types that it shows inside a program.

use std::path::{Path, PathBuf};
use std::{env, fs};

use rostfri::checker::{Checked, check, show_types};
use rostfri::program::{Problem, Program, load};

fn folder(name: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests").join(name)
}

fn all(problems: &[Problem]) -> String {
    problems.iter().map(Problem::render).collect()
}

/// Checks a file, with this text instead of what is in it.
fn check_file(path: &Path, text: &str) -> Result<Checked, Vec<Problem>> {
    let sources = load(path, &mut |asked| {
        if asked == path {
            Ok(text.to_string())
        } else {
            fs::read_to_string(asked).map_err(|e| e.to_string())
        }
    })?;
    Ok(check(&Program::new(&sources)?))
}

/// The last file of a program with all types in it.
fn with_types(path: &Path) -> String {
    let text = fs::read_to_string(path).unwrap();
    let checked = check_file(path, &text).unwrap_or_else(|problems| panic!("{}", all(&problems)));
    show_types(&text, &checked.types, false) + &all(&checked.problems)
}

/// Compares with what is in a file, or writes it there.
#[track_caller]
fn same_as_file(path: &Path, now: &str) {
    if env::var("UPDATE").is_ok() {
        fs::write(path, now).unwrap();
        return;
    }
    let before = fs::read_to_string(path).unwrap_or_default();
    let different = now.lines().zip(before.lines()).enumerate().find(|(_, (now, before))| now != before);
    if let Some((at, (now, before))) = different {
        panic!("{}:{}\n  now     {now}\n  before  {before}", path.display(), at + 1);
    }
    assert_eq!(now.lines().count(), before.lines().count(), "{}", path.display());
}

fn line(text: &str, at: usize) -> usize {
    text[..at].matches('\n').count() + 1
}

#[test]
fn the_programs_have_no_mistakes() {
    let mut count = 0;
    for entry in fs::read_dir(folder("programs")).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_some_and(|extension| extension == "fri") {
            let text = fs::read_to_string(&path).unwrap();
            let checked = check_file(&path, &text).unwrap_or_else(|problems| panic!("{}", all(&problems)));
            assert!(checked.problems.is_empty(), "{}", all(&checked.problems));
            count += 1;
        }
    }
    assert_eq!(count, 35);
}

#[test]
fn mistakes_are_found_where_they_are_made() {
    let file = folder("mistakes.txt");
    let text = fs::read_to_string(&file).unwrap();
    let mut parts = text.split("\n--- ");
    let mut now = parts.next().unwrap().to_string();
    for part in parts {
        let (name, rest) = part.split_once('\n').unwrap();
        let (program, _) = rest.split_once("\n>>>").unwrap();
        let program = format!("{program}\n");
        // At the end, so that the lines keep their numbers.
        let import = if program.contains("terminal.") { "import terminal\n" } else { "" };
        now.push_str(&format!("\n--- {name}\n{program}>>>\n"));
        // In the folder with the programs, so that it can import them.
        let problems = match check_file(&folder("programs/a.fri"), &format!("{program}{import}")) {
            Ok(checked) => checked.problems,
            Err(problems) => problems,
        };
        for problem in &problems {
            let at = line(&problem.text, problem.diagnostic.span.start);
            now.push_str(&format!("{at}: {}\n", problem.diagnostic.message));
            for note in &problem.notes {
                now.push_str(&format!("   {}: {}\n", line(&note.text, note.span.start), note.message));
            }
        }
    }
    same_as_file(&file, &now);
}

#[test]
fn types_are_shown_inside_a_program() {
    for (program, shown) in [
        ("types/shop.fri", "types/shop.txt"),
        ("types/unknown.fri", "types/unknown.txt"),
        ("programs/reasons.fri", "types/reasons.txt"),
        ("programs/patterns.fri", "types/patterns.txt"),
        ("programs/order.fri", "types/order.txt"),
        ("programs/loops.fri", "types/loops.txt"),
        ("programs/funcs.fri", "types/funcs.txt"),
        ("programs/notes.fri", "types/notes.txt"),
    ] {
        same_as_file(&folder(shown), &with_types(&folder(program)));
    }
}
