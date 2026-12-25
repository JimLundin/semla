//! What small programs print, and which mistakes they are stopped for.

mod world;

use std::path::Path;

use rostfri::interpreter;
use rostfri::program::{Problem, Program, load};
use world::MadeUp;

/// What a program prints, or the message of what is wrong with it and the line it is on.
fn run_files(files: &[(&str, &str)]) -> Result<String, String> {
    let shown = |problems: Vec<Problem>| {
        let show = |p: &Problem| {
            let line = p.text[..p.diagnostic.span.start].matches('\n').count() + 1;
            format!("{} {line}: {}", p.path, p.diagnostic.message)
        };
        problems.iter().map(show).collect::<Vec<_>>().join("\n")
    };
    let mut read = |path: &Path| {
        let file = files.iter().find(|(name, _)| Path::new(name) == path);
        file.map(|(_, text)| text.to_string()).ok_or("no such file".to_string())
    };
    let sources = load(Path::new(files[0].0), &mut read).map_err(shown)?;
    let program = Program::new(&sources).map_err(shown)?;
    let mut world = MadeUp::new();
    interpreter::run(&program, &mut world).map_err(|problem| shown(vec![problem]))?;
    Ok(world.output)
}

fn run(source: &str) -> Result<String, String> {
    run_files(&[("a.fri", source)])
}

/// What an expression gives, written as data.
fn value(expression: &str) -> String {
    let source = format!(
        "import list\nimport math\nexport main = () =>\n    x = {expression}\n    print!(\"{{x:?}}\")\n"
    );
    match run(&source) {
        Ok(output) => output.trim_end().to_string(),
        Err(error) => error,
    }
}

#[track_caller]
fn stops(source: &str, message: &str) {
    match run(source) {
        Ok(output) => panic!("it ran, and printed:\n{output}"),
        Err(error) => assert!(error.contains(message), "{error}"),
    }
}

#[test]
fn numbers_are_exact() {
    for (expression, expected) in [
        ("1 / 4", "0.25"),
        ("1 / 3", "1/3"),
        ("0.1 + 0.2", "0.3"),
        ("4 / 2", "2"),
        ("-7 % 3", "2"),
        ("7 % 3", "1"),
        ("1 / 3 * 3", "1"),
        ("9223372036854775807 + 1", "9223372036854775808"),
        ("9223372036854775807 * 9223372036854775807", "85070591730234615847396907784232501249"),
        ("2 - 3 - 4", "-5"),
        ("(5 / 2).round()", "3"),
        ("(-5 / 2).round()", "-3"),
    ] {
        assert_eq!(value(expression), expected, "{expression}");
    }
}

#[test]
fn data_is_equal_and_printed_as_written() {
    for (expression, expected) in [
        ("()", "[]"),
        ("(b = 1, a = \"x\")", "(a = \"x\", b = 1)"),
        ("(a = 1) == (a = 1) |> { else => \"same\", ? => \"other\" }", "\"same\""),
        ("([0] = 5, [1] = 6) == [5, 6] |> { else => \"same\", ? => \"other\" }", "\"same\""),
        ("[1, 2] == [2, 1] |> { else => \"same\", ? => \"other\" }", "\"other\""),
        ("([1] = 5)", "([1] = 5)"),
        ("\"say \\\"hi\\\"\"", "\"say \\\"hi\\\"\""),
    ] {
        assert_eq!(value(expression), expected, "{expression}");
    }
}

#[test]
fn loops_and_conditions() {
    for (expression, expected) in [
        ("for n in 0..6 and n % 2 == 0 then n * n", "[0, 4, 16]"),
        ("for a in 1..3 and b in 0..a then a * 10 + b", "[10, 20, 21]"),
        ("for [i] = word in [\"a\", \"b\"] then \"{i}{word}\"", "[\"0a\", \"1b\"]"),
        ("for w in [\"a\", \"b\"] then [w] = 1", "([\"a\"] = 1, [\"b\"] = 1)"),
        ("if 2 > 1 and not 1 > 2 then \"yes\" else \"no\"", "\"yes\""),
        ("[1, 2][5] or 7", "7"),
        ("[1, 2][-1] or 7", "7"),
        ("[[1, 2], [3]][0][1]  or 7", "2"),
    ] {
        let expression = expression.replace("  ", " ");
        assert_eq!(value(&expression), expected, "{expression}");
    }
}

#[test]
fn a_failure_goes_out_until_something_takes_it() {
    let output = run("
half = (n) =>
    if n % 2 == 0 then n / 2 else \"{n} is odd\"?

quarter = (n) => half(half(n)?)?

export main = () =>
    print!(quarter(8) |> { n => \"{n}\", reason? => reason })
    print!(quarter(6) |> { n => \"{n}\", reason? => reason })
    print!(\"{quarter(5) or 0}\")
");
    assert_eq!(output.unwrap(), "2\n3 is odd\n0\n");
}

#[test]
fn failures_that_nothing_takes_care_of() {
    let half = "half = (n) => if n % 2 == 0 then n / 2 else \"odd\"?\n\n";
    stops(
        &format!("{half}export main = () =>\n    x = half(3)\n    print!(\"{{x}}\")\n"),
        "a.fri 4: this failed with \"odd\"",
    );
    stops(&format!("{half}export main = () =>\n    half(3)\n"), "a.fri 4: this failed with \"odd\"");
    stops(&format!("{half}export main = () =>\n    half(3)?\n"), "`main` failed with \"odd\"");
    stops(
        &format!("{half}export main = () =>\n    if half(3) > 1 then print!(\"x\")\n"),
        "a test only takes a plain",
    );
    stops("export main = () =>\n    x = [1][4]\n    print!(\"{x}\")\n", "a.fri 2: this failed, and nothing");
    // A failure on the last line, passed on through functions that don't mark it.
    stops(
        &format!("{half}middle = (n) => half(n)\n\nexport main = () => print!(\"{{middle(3) or 0}}\")\n"),
        "a.fri 3: this failed with \"odd\"",
    );
}

#[test]
fn a_question_mark_leaves_the_function() {
    // Nothing in the same function takes it, also not an `or` around it.
    stops(
        "f = () =>\n    x = ([1][4]?) or 2\n    x\n\nexport main = () =>\n    x = f()\n    print!(\"{x}\")\n",
        "a.fri 6: this failed",
    );
}

#[test]
fn mistakes_that_a_type_checker_would_find() {
    let main = |line: &str| format!("export main = () =>\n    {line}\n");
    stops(&main("print!(1 + \"a\")"), "a.fri 2: a number is needed here, but this is");
    stops(&main("print!([1])"), "a text or a number is needed here");
    stops(&main("if 1 < \"a\" then print!(\"x\")"), "have no order");
    stops(&main("print(\"x\")"), "this reaches outside the program");
    stops(&main("\"a\".len!()"), "this doesn't reach outside the program");
    stops(&main("print!((a = 1).b)"), "has no field `b`");
    stops(&main("print!(\"a\".shout())"), "has no method `shout`");
    stops(&main("print!(3 |> { 1 => \"one\" })"), "no arm fits 3");
    stops(&main("print!(3 |> { n: int => \"a\", 3 => \"b\" })"), "two arms fit 3");
    stops(&main("print!(\"{for n in 3 then n:?}\")"), "a list or a map is needed here");
    stops(
        "f = (a, b) => a\n\nexport main = () => print!(f(1))\n",
        "this function takes 2 values, but gets 1 value",
    );
    stops(&main("assert(1 == 2)"), "this isn't so");
}

#[test]
fn mistakes_that_show_before_anything_runs() {
    let main = |line: &str| format!("export main = () =>\n    print!(\"started\")\n    {line}\n");
    stops(&main("print!(name)"), "a.fri 3: there is nothing called `name` here");
    stops(&main("print!(\"{1 / 0}\")"), "a.fri 3: ");
    stops("a = 1\na = 2\n\nexport main = () => print!(\"{a}\")\n", "a.fri 2: ");
    stops("P: (x: int)\n\nexport main = () => print!(\"{P(y = 1):?}\")\n", "a.fri 3: ");
    stops("import other\n\nexport main = () => print!(other.f())\n", "other.fri can't be read");
    let circle = [("a.fri", "import b\nexport x = b.y\n"), ("b.fri", "import a\nexport y = a.x\n")];
    assert!(run_files(&circle).unwrap_err().contains("b.fri 1: these files import each other in a circle"));
    let hidden = [("a.fri", "import b\nexport main = () => print!(\"{b.y}\")\n"), ("b.fri", "y = 1\n")];
    assert!(run_files(&hidden).unwrap_err().starts_with("a.fri 2: "));
}

#[test]
fn calls_on_the_last_line_can_go_on() {
    let source = "
count = (n, sum) => if n == 0 then sum else count(n - 1, sum + n)

even = (n) => n |> {
    0 => \"even\"
    else => odd(n - 1)
}

odd = (n) => n |> {
    0 => \"odd\"
    else => even(n - 1)
}

export main = () =>
    print!(\"{count(1000000, 0)}\")
    print!(even(300001))
";
    assert_eq!(run(source).unwrap(), "500000500000\nodd\n");
}

#[test]
fn calls_that_wait_for_each_other_come_to_an_end() {
    stops(
        "deep = (n) => 1 + deep(n + 1)\n\nexport main = () => print!(\"{deep(0)}\")\n",
        "too many calls are waiting",
    );
    let source = "deep = (n) => if n == 0 then 0 else 1 + deep(n - 1)\n\nexport main = () => print!(\"{deep(50000)}\")\n";
    assert_eq!(run(source).unwrap(), "50000\n");
}

#[test]
fn a_file_without_main() {
    stops("x = 1\n", "this file has no `main`");
}
