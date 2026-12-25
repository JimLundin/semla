use std::fs;
use std::process::ExitCode;

use rostfri::Diagnostic;

const USAGE: &str = "\
How to use rostfri:
    rostfri check FILES             say what is wrong, also with the layout of loops and conditions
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
    let run: fn(&str, &str) -> Outcome = match command.as_str() {
        "check" => check,
        "format" if only_check => check_format,
        "format" => write_format,
        "tree" => tree,
        _ => {
            eprintln!("{USAGE}");
            return ExitCode::from(2);
        }
    };
    if arguments.is_empty() {
        eprintln!("Which files?\n\n{USAGE}");
        return ExitCode::from(2);
    }

    let mut good = true;
    for file in &arguments {
        let outcome = match fs::read_to_string(file) {
            Ok(source) => run(file, &source).map_err(|errors| {
                errors.iter().map(|e| e.render(file, &source)).collect::<Vec<_>>().join("\n")
            }),
            Err(error) => Err(format!("error: can't read {file}: {error}\n")),
        };
        match outcome {
            Ok(fine) => good &= fine,
            Err(errors) => {
                eprintln!("{errors}");
                good = false;
            }
        }
    }
    if good { ExitCode::SUCCESS } else { ExitCode::FAILURE }
}

/// Whether the file is as it should be, or its errors.
type Outcome = Result<bool, Vec<Diagnostic>>;

fn check(_file: &str, source: &str) -> Outcome {
    let errors = rostfri::check_layout(source)?;
    if errors.is_empty() { Ok(true) } else { Err(errors) }
}

fn check_format(file: &str, source: &str) -> Outcome {
    let same = rostfri::format(source)? == source;
    if !same {
        println!("{file}");
    }
    Ok(same)
}

fn write_format(file: &str, source: &str) -> Outcome {
    let formatted = rostfri::format(source)?;
    if formatted != source {
        if let Err(error) = fs::write(file, formatted) {
            eprintln!("error: can't write {file}: {error}");
            return Ok(false);
        }
        println!("{file}");
    }
    Ok(true)
}

fn tree(_file: &str, source: &str) -> Outcome {
    let file = rostfri::parse(source)?;
    println!("{file:#?}");
    Ok(true)
}
