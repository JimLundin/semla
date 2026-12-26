//! Runs the programs in `tests/programs`, and compares what they print with `tests/output`. That
//! output comes from the trial runs, which translated the programs to Python. `patterns` and `reasons` are
//! newer, and their output was checked by hand.

mod world;

use std::fs;
use std::path::{Path, PathBuf};

use rostfri::program::{Problem, Program, Source, load};
use rostfri::{interpreter, world::World};
use world::MadeUp;

fn folder(name: &str) -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests").join(name)
}

fn load_program(name: &str) -> Vec<Source> {
    let path = folder("programs").join(format!("{name}.fri"));
    load(&path, &mut |path| fs::read_to_string(path).map_err(|e| e.to_string()))
        .unwrap_or_else(|e| panic!("{}", all(&e)))
}

fn all(problems: &[Problem]) -> String {
    problems.iter().map(Problem::render).collect()
}

#[test]
fn programs_print_the_same_as_in_the_trials() {
    let mut names: Vec<String> = fs::read_dir(folder("output"))
        .unwrap()
        .map(|entry| entry.unwrap().path().file_stem().unwrap().to_string_lossy().into_owned())
        .collect();
    names.sort();
    assert_eq!(names.len(), 31);
    let mut wrong = String::new();
    for name in names {
        let sources = load_program(&name);
        let program = Program::new(&sources).unwrap_or_else(|e| panic!("{}", all(&e)));
        let mut world = MadeUp::new();
        if let Err(problem) = interpreter::run(&program, &mut world) {
            world.print(&problem.render());
        }
        let expected = fs::read_to_string(folder("output").join(format!("{name}.txt"))).unwrap();
        for (number, (a, b)) in world.output.lines().zip(expected.lines()).enumerate() {
            if a != b {
                wrong.push_str(&format!("{name}:{}\n  is      {a}\n  was     {b}\n", number + 1));
            }
        }
        if world.output.lines().count() != expected.lines().count() {
            wrong.push_str(&format!("{name}: another number of lines\n{}\n", world.output));
        }
        for (test, problem) in interpreter::test(&program, &mut MadeUp::new()).unwrap() {
            if let Some(problem) = problem {
                wrong.push_str(&format!("{name}: {test}\n{}\n", problem.render()));
            }
        }
    }
    assert!(wrong.is_empty(), "{wrong}");
}
