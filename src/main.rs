mod outside;

use std::fs;
use std::path::Path;
use std::process::ExitCode;

use outside::Outside;
use rostfri::interpreter;
use rostfri::program::{Problem, Program, Source, load};

const USAGE: &str = "\
How to use rostfri:
    rostfri run FILE                run a program
    rostfri test FILES              run the functions whose name starts with `test_`
    rostfri check FILES             say what is wrong, as far as it shows without running
    rostfri format [--check] FILES  put files in the standard layout, or only name those that aren't
    rostfri tree FILES              show the syntax tree";

fn main() -> ExitCode {
    let mut arguments: Vec<String> = std::env::args().skip(1).collect();
    if arguments.is_empty() {
        eprintln!("{USAGE}");
        return ExitCode::from(2);
    }
    let command = arguments.remove(0);
    let only_check = command == "format" && arguments.first().is_some_and(|a| a == "--check");
    if only_check {
        arguments.remove(0);
    }
    let act: fn(&str) -> Outcome = match command.as_str() {
        "run" => run,
        "test" => test,
        "check" => check,
        "format" if only_check => check_format,
        "format" => write_format,
        "tree" => tree,
        _ => {
            eprintln!("{USAGE}");
            return ExitCode::from(2);
        }
    };
    if arguments.is_empty() || command == "run" && arguments.len() > 1 {
        eprintln!("{USAGE}");
        return ExitCode::from(2);
    }

    let mut good = true;
    for file in &arguments {
        match act(file) {
            Ok(fine) => good &= fine,
            Err(problems) => {
                eprint!("{}", rendered(&problems));
                good = false;
            }
        }
    }
    if good { ExitCode::SUCCESS } else { ExitCode::FAILURE }
}

/// Whether all is as it should be, or what is wrong.
type Outcome = Result<bool, Vec<Problem>>;

fn rendered(problems: &[Problem]) -> String {
    problems.iter().map(Problem::render).collect::<Vec<_>>().join("\n")
}

fn sources(file: &str) -> Result<Vec<Source>, Vec<Problem>> {
    load(Path::new(file), &mut |path| fs::read_to_string(path).map_err(|error| error.to_string()))
}

fn run(file: &str) -> Outcome {
    let sources = sources(file)?;
    let program = Program::new(&sources)?;
    interpreter::run(&program, &mut Outside::new()).map_err(|problem| vec![problem])?;
    Ok(true)
}

fn test(file: &str) -> Outcome {
    let sources = sources(file)?;
    let program = Program::new(&sources)?;
    let results = interpreter::test(&program, &mut Outside::new()).map_err(|problem| vec![problem])?;
    let mut good = true;
    for (name, problem) in results {
        println!("{file} {name}: {}", if problem.is_none() { "ok" } else { "failed" });
        if let Some(problem) = problem {
            print!("{}", problem.render());
            good = false;
        }
    }
    Ok(good)
}

fn check(file: &str) -> Outcome {
    Program::new(&sources(file)?).map(|_| true)
}

fn check_format(file: &str) -> Outcome {
    let source = read(file)?;
    let same = rostfri::format(&source).map_err(|errors| in_file(file, &source, errors))? == source;
    if !same {
        println!("{file}");
    }
    Ok(same)
}

fn write_format(file: &str) -> Outcome {
    let source = read(file)?;
    let formatted = rostfri::format(&source).map_err(|errors| in_file(file, &source, errors))?;
    if formatted != source {
        if let Err(error) = fs::write(file, formatted) {
            eprintln!("error: can't write {file}: {error}");
            return Ok(false);
        }
        println!("{file}");
    }
    Ok(true)
}

fn tree(file: &str) -> Outcome {
    let source = read(file)?;
    println!("{:#?}", rostfri::parse(&source).map_err(|errors| in_file(file, &source, errors))?);
    Ok(true)
}

fn read(file: &str) -> Result<String, Vec<Problem>> {
    fs::read_to_string(file).map_err(|error| {
        let error =
            rostfri::Diagnostic::new(rostfri::Span::new(0, 0), format!("this file can't be read: {error}"));
        in_file(file, "", vec![error])
    })
}

fn in_file(file: &str, source: &str, errors: Vec<rostfri::Diagnostic>) -> Vec<Problem> {
    let problem = |diagnostic| Problem { path: file.to_string(), text: source.to_string(), diagnostic };
    errors.into_iter().map(problem).collect()
}
