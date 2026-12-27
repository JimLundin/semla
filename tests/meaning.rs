//! What small programs print, and which mistakes they are stopped for.

mod world;

use std::path::Path;

use rostfri::checker::check;
use rostfri::interpreter;
use rostfri::program::{Problem, Program, load};
use world::MadeUp;

/// What a program prints, or the message of what is wrong with it and the line it is on. The types are
/// not checked.
fn run_files(files: &[(&str, &str)]) -> Result<String, String> {
    run_with(files, |_| Vec::new())
}

/// As `run_files`, but only if the checker finds nothing.
fn check_and_run(files: &[(&str, &str)]) -> Result<String, String> {
    run_with(files, |program| check(program).problems)
}

fn run_with(files: &[(&str, &str)], check: impl Fn(&Program) -> Vec<Problem>) -> Result<String, String> {
    let shown = |problems: Vec<Problem>| {
        let show = |p: &Problem| {
            let line = p.text[..p.diagnostic.span.start].matches('\n').count() + 1;
            format!("{} {line}: {}", p.path, p.diagnostic.message)
        };
        problems.iter().map(show).collect::<Vec<_>>().join("\n")
    };
    let mut read = |path: &Path| {
        let file = files.iter().find(|(name, _)| Path::new(name) == path);
        // At the end, so that the lines keep their numbers.
        let import = |text: &str| if text.contains("terminal.") { "\nimport terminal\n" } else { "" };
        file.map(|(_, text)| format!("{text}{}", import(text))).ok_or("no such file".to_string())
    };
    let sources = load(Path::new(files[0].0), &mut read).map_err(shown)?;
    let program = Program::new(&sources).map_err(shown)?;
    let problems = check(&program);
    if !problems.is_empty() {
        return Err(shown(problems));
    }
    let mut world = MadeUp::new();
    interpreter::run(&program, &mut world).map_err(|problem| shown(vec![problem]))?;
    Ok(world.output)
}

fn run(source: &str) -> Result<String, String> {
    run_files(&[("a.fri", source)])
}

/// What an expression gives, written as data.
fn value(expression: &str) -> String {
    let source = format!("export main = () =>\n    x = {expression}\n    terminal.print!(\"{{x:?}}\")\n");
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
        ("(b -> 1, a -> \"x\")", "(a -> \"x\", b -> 1)"),
        ("if (a -> 1) == (a -> 1) then \"same\" else \"other\"", "\"same\""),
        ("if (0 -> 5, 1 -> 6) == [5, 6] then \"same\" else \"other\"", "\"same\""),
        ("if [1, 2] == [2, 1] then \"same\" else \"other\"", "\"other\""),
        ("(1 -> 5)", "(1 -> 5)"),
        ("([1 / 3] -> 5, [[1]] -> 6, \"a\" -> 7)", "([1/3] -> 5, \"a\" -> 7, [[1]] -> 6)"),
        ("\"say \\\"hi\\\"\"", "\"say \\\"hi\\\"\""),
    ] {
        assert_eq!(value(expression), expected, "{expression}");
    }
}

#[test]
fn loops_and_conditions() {
    for (expression, expected) in [
        ("for [i] -> n in 0..6 and n % 2 == 0 then [i] -> n * n", "(0 -> 0, 2 -> 4, 4 -> 16)"),
        ("[for [i] -> n in 0..6 and n % 2 == 0 then [i] -> n * n]", "[0, 4, 16]"),
        ("for _ -> n in 3..6 and n != 4", "(0 -> 3, 2 -> 5)"),
        (
            "for [i] -> a in 1..3 and [j] -> b in 0..a then [[i, j]] -> a + b",
            "([[0, 0]] -> 1, [[1, 0]] -> 2, [[1, 1]] -> 3)",
        ),
        ("for [i] -> word in [\"a\", \"b\"] then [i] -> \"{i}{word}\"", "[\"0a\", \"1b\"]"),
        ("for _ -> w in [\"a\", \"b\"] then [w] -> 1", "(\"a\" -> 1, \"b\" -> 1)"),
        ("(for [i] -> n in 1..3 then [i] -> n, 5 -> 9, ...[7, 8, 9])", "(0 -> 1, 1 -> 2, 2 -> 9, 5 -> 9)"),
        ("(for [i] -> n in 1..4 and n > 1 then [i] -> \"{n}\").join(\"-\")", "\"2-3\""),
        ("10 - [1, 2][5] or 7", "3"),
        ("\"a=b=c\".cut(\"=\") or 0", "(after -> \"b=c\", before -> \"a\")"),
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
half = n =>
    if n % 2 == 0 then n / 2 else \"{n} is odd\"?

quarter = n => half(half(n)?)?

export main = () =>
    for _ -> n in [8, 6] then
        quarter(n) |>
            part    => terminal.print!(\"{part}\")
            reason? => terminal.print!(reason)
    terminal.print!(\"{quarter(5) or 0}\")
");
    assert_eq!(output.unwrap(), "2\n3 is odd\n0\n");
}

#[test]
fn failures_that_nothing_takes_care_of() {
    let half = "half = n => if n % 2 == 0 then n / 2 else \"odd\"?\n\n";
    stops(
        &format!("{half}export main = () =>\n    x = half(3)\n    terminal.print!(\"{{x}}\")\n"),
        "a.fri 4: this failed with \"odd\"",
    );
    stops(&format!("{half}export main = () =>\n    half(3)\n"), "a.fri 4: this failed with \"odd\"");
    stops(&format!("{half}export main = () =>\n    half(3)?\n"), "`main` failed with \"odd\"");
    stops(
        "export main = () =>\n    x = [1][4]\n    terminal.print!(\"{x}\")\n",
        "a.fri 2: this failed, and nothing",
    );
    // A failure on the last line, passed on through functions that don't mark it.
    stops(
        &format!(
            "{half}middle = n => half(n)\n\nexport main = () => terminal.print!(\"{{middle(3) or 0}}\")\n"
        ),
        "a.fri 3: this failed with \"odd\"",
    );
}

#[test]
fn a_reason_can_be_left_alone_or_taken() {
    let output = run("
Problem <-
    Down
    Status -> Int

load = n =>
    n != 0 or Down?
    n != 2 or Status -> 500?
    n

name = n => load(n) or
    Down           => \"down\"
    Status -> code => \"status {code}\"

wrapped = n => load(n) or why => (n -> n, why -> why)?

pages = ns => for [i] -> n in ns then [i] -> load(n) or why => why

numbers = words => for _ -> word in words then [word] -> word.to_int() or 0

codes = ns =>
    for _ -> n in ns then
        load(n) |>
            page            => [n] -> page
            Down?           => [n] -> -1
            Status -> code? => [n] -> code

big = rows =>
    for [i] -> row in rows and [j] -> n in row then
        [[i, j]] -> if n > 1 then n else 0 - n

export main = () =>
    ns = [0, 1, 2]
    names = for [i] -> n in ns then [i] -> name(n)
    skipped = [for [i] -> n in ns and page = load(n) then [i] -> page]
    not_there = for _ -> n in ns and not load(n)
    last = load(0) or load(2) or why => why
    half = load(0) or
        Down => 4
        else => 5
    twice = half * 2
    outer = wrapped(0) or why => why
    empty = 1 > 2 |>
        _ => \"yes\"
        ? => \"no\"
    terminal.print!(\"{names:?} {skipped:?} {not_there:?} {last:?} {twice} {outer:?} {empty}\")
    all = pages(ns)
    found = numbers([\"1\", \"x\"])
    each = codes(ns)
    large = big([[1, 2], [3]])
    terminal.print!(\"{all:?} {found:?} {each:?} {large:?}\")
");
    let expected =
        "[\"down\", 1, \"status 500\"] [1] (0 -> 0, 2 -> 2) Status -> 500 8 (n -> 0, why -> Down) no
[Down, 1, Status -> 500] (\"1\" -> 1, \"x\" -> 0) [-1, 1, 500] ([[0, 0]] -> -1, [[0, 1]] -> 2, [[1, 0]] -> 3)
";
    assert_eq!(output.unwrap(), expected);
}

#[test]
fn arms_take_a_value_apart() {
    for (value, arms, expected) in [
        ("[1, 2]", &["[a, ...rest] => rest", "else => [0]"][..], "[2]"),
        ("[1]", &["[a, b] => b", "else => 0"], "0"),
        ("[\"x\"][0]", &["\"x\" => 1", "else => 2", "? => 3"], "1"),
        ("[1][3]", &["a => a", "? => 5"], "5"),
        ("3", &["1 | 3 => \"odd\"", "else => \"other\""], "\"odd\""),
        ("[1][3] or 4", &["n => n * 2"], "8"),
    ] {
        let source = format!(
            "export main = () =>\n    x = {value} |>\n        {}\n    terminal.print!(\"{{x:?}}\")\n",
            arms.join("\n        ")
        );
        assert_eq!(run(&source).unwrap(), format!("{expected}\n"), "{source}");
    }
}

#[test]
fn an_or_belongs_to_the_value_before_it() {
    for (expression, expected) in [
        ("[for _ -> n in [0, 1] and [5][n] or 7 > 6]", "[1]"),
        ("if 1 > 2 or 2 > 1 and 3 > 4 then 1 else 2", "2"),
        ("[for _ -> x in [[1]][3] or [8, 9]]", "[8, 9]"),
        ("if 1 > 2 and 1 > 2 or 2 > 1 then 1 else 2", "2"),
    ] {
        assert_eq!(value(expression), expected, "{expression}");
    }
}

#[test]
fn a_test_can_reach_outside() {
    let source = "
load = n =>
    terminal.print!(\"loading {n}\")
    if n > 1 then n else \"{n} is too small\"?

export main = () =>
    both = () =>
        a = load!(2)?
        b = load!(1)?
        a + b
    both!() |>
        sum  => terminal.print!(\"{sum}\")
        why? => terminal.print!(why)
    if load!(3) and load!(0) then terminal.print!(\"both\") else terminal.print!(\"not both\")
";
    assert_eq!(
        run(source).unwrap(),
        "loading 2\nloading 1\n1 is too small\nloading 3\nloading 0\nnot both\n"
    );
}

#[test]
fn a_question_mark_leaves_the_function() {
    // Nothing in the same function takes it, also not an `or` around it.
    stops(
        "f = () =>\n    x = ([1][4]?) or 2\n    x\n\nexport main = () =>\n    x = f()\n    terminal.print!(\"{x}\")\n",
        "a.fri 6: this failed",
    );
}

#[test]
fn mistakes_that_a_type_checker_would_find() {
    let main = |line: &str| format!("export main = () =>\n    {line}\n");
    stops(&main("terminal.print!(1 + \"a\")"), "a.fri 2: a number is needed here, but this is");
    stops(&main("terminal.print!([1])"), "a text or a number is needed here");
    stops(&main("if 1 < \"a\" then terminal.print!(\"x\")"), "have no order");
    stops(&main("terminal.print(\"x\")"), "this reaches outside the program");
    stops(&main("\"a\".len!()"), "this doesn't reach outside the program");
    stops(&main("terminal.print!((a -> 1).b)"), "has no field `b`");
    stops(&main("terminal.print!(\"a\".shout())"), "has no method `shout`");
    stops(&main("x = 3 |>\n        1 => \"one\"\n    terminal.print!(x)"), "no arm fits 3");
    stops(
        &main("x = 3 |>\n        n: Int => \"a\"\n        3 => \"b\"\n    terminal.print!(x)"),
        "two arms fit 3",
    );
    stops(&main("terminal.print!(\"{for _ -> n in 3:?}\")"), "a list or a map is needed here");
    stops(
        "f = (a, b) => a\n\nexport main = () => terminal.print!(f(1))\n",
        "this function takes 2 values, but gets 1 value",
    );
    stops(&main("assert(1 == 2)"), "this isn't so");
}

#[test]
fn mistakes_that_show_before_anything_runs() {
    let main = |line: &str| format!("export main = () =>\n    terminal.print!(\"started\")\n    {line}\n");
    stops(&main("terminal.print!(name)"), "a.fri 3: there is nothing called `name` here");
    stops(&main("terminal.print!(\"{1 / 0}\")"), "a.fri 3: ");
    stops("a = 1\na = 2\n\nexport main = () => terminal.print!(\"{a}\")\n", "a.fri 2: ");
    stops("P -> (x -> Int)\n\nexport main = () => terminal.print!(\"{P -> (y -> 1):?}\")\n", "a.fri 3: ");
    stops("import other\n\nexport main = () => terminal.print!(other.f())\n", "other.fri can't be read");
    let circle = [("a.fri", "import b\nexport x = b.y\n"), ("b.fri", "import a\nexport y = a.x\n")];
    assert!(run_files(&circle).unwrap_err().contains("b.fri 1: these files import each other in a circle"));
    let hidden =
        [("a.fri", "import b\nexport main = () => terminal.print!(\"{b.y}\")\n"), ("b.fri", "y = 1\n")];
    assert!(run_files(&hidden).unwrap_err().starts_with("a.fri 2: "));
}

#[test]
fn calls_on_the_last_line_can_go_on() {
    let source = "
count = (n, sum) => if n == 0 then sum else count(n - 1, sum + n)

even = n => n |>
    0    => \"even\"
    else => odd(n - 1)

odd =
    0      => \"odd\"
    else n => even(n - 1)

export main = () =>
    terminal.print!(\"{count(1000000, 0)}\")
    terminal.print!(even(300001))
";
    assert_eq!(run(source).unwrap(), "500000500000\nodd\n");
}

#[test]
fn calls_that_wait_for_each_other_come_to_an_end() {
    stops(
        "deep = n => 1 + deep(n + 1)\n\nexport main = () => terminal.print!(\"{deep(0)}\")\n",
        "too many calls are waiting",
    );
    let source = "deep = n => if n == 0 then 0 else 1 + deep(n - 1)\n\nexport main = () => terminal.print!(\"{deep(50000)}\")\n";
    assert_eq!(run(source).unwrap(), "50000\n");
}

#[test]
fn a_file_without_main() {
    stops("x = 1\n", "this file has no `main`");
}

/// Writes data as text, for its own types and for those of others.
const SHOW: (&str, &str) = (
    "show.fri",
    r#"import stock

export text: This => String

String.text = word => "'{word}'"
Number.text = n => "{n}"
stock.Item.text = item => "{item.count} {item.name}"
[].text =
    [...items] =>
        all = for [at] -> item in items then [at] -> item.text()
        inside = all.join(", ")
        "[{inside}]"
    else map =>
        all = for [key] -> value in map then [key] -> "{key.text()}: {value.text()}"
        all.join(", ")

export write = thing => thing.text()
"#,
);
const STOCK: (&str, &str) = (
    "stock.fri",
    "export Item -> (name -> String, count -> Int)\n\nexport Shelf -> [Item]\n\nexport Room -> Shelf\n",
);

#[test]
fn a_trait_covers_types_that_exist_already() {
    let main = r#"import show
import stock

Cell <-
    Free
    Cross

Cell.show.text =
    Free  => "."
    Cross => "x"

export main = () =>
    nut = stock.Item -> (name -> "nut", count -> 3)
    terminal.print!(show.write([Free, "a", 2.5, nut, [1, 2], stock.Room -> stock.Shelf -> [nut]]))
    terminal.print!(show.write(("a" -> [Cross], "b" -> [])))
    terminal.print!(nut.text())
"#;
    let expected = "[., 'a', 2.5, 3 nut, [1, 2], [3 nut]]\n'a': [x], 'b': []\n3 nut\n";
    assert_eq!(check_and_run(&[("a.fri", main), SHOW, STOCK]).unwrap(), expected);
}

#[test]
fn a_type_has_the_methods_of_what_it_is_made_from() {
    let source = "Box -> [Int]\nBox.top = box => box[0] or 0\nShelf -> Box\n\
        Shelf.all = shelf => shelf.top() + shelf.len()\n\
        export main = () => terminal.print!((Shelf -> Box -> [3, 4]).all())\n";
    assert_eq!(check_and_run(&[("a.fri", source)]).unwrap(), "5\n");
}

#[test]
fn a_method_stands_with_its_type_or_its_trait() {
    let main = |lines: &str, call: &str| {
        let source =
            format!("import show\nimport stock\n{lines}\nexport main = () => terminal.print!({call})\n");
        let other = ("log.fri", "export text: This => String\nString.text = word => word\n");
        let twice = ("twice.fri", "export twice = x => x.text()\n");
        let own = ("own.fri", "export Own -> (a -> Int)\nOwn.text = own => \"own\"\n");
        check_and_run(&[("a.fri", &source), SHOW, STOCK, other, twice, own])
    };
    for (lines, call, message) in [
        (
            "String.shout = word => word",
            "1",
            "a.fri 3: this type isn't from this file, and `shout` is no trait in it",
        ),
        (
            "stock.Item.show.text = item => item.name",
            "1",
            "a.fri 3: neither the type nor the trait `text` is from this file",
        ),
        ("Cell.text = cell => 1", "1", "a.fri 3: there is no type `Cell` here"),
        ("Cell <-\n    Free\nFree.text = cell => 1", "1", "a.fri 5: `Free` is a choice, not a type"),
        ("Cell <-\n    Free", "show.write(Free)", "show.fri 17: `Cell` doesn't keep the trait `text`"),
        ("import log", "\"a\".text()", "a.fri 4: `text` can mean the one in `show` or `log`"),
        (
            "import twice",
            "twice.twice(\"a\")",
            "twice.fri 1: `text` is a trait of `show`, which isn't imported here",
        ),
        (
            "import own\nown.Own.show.text = own => \"a\"",
            "1",
            "a.fri 4: neither the type nor the trait `text` is from this file",
        ),
        (
            "Cell -> (a -> Int)\nCell.text = cell => \"own\"\nCell.show.text = cell => \"trait\"",
            "(Cell -> (a -> 1)).text()",
            "a.fri 6: `text` can mean the one in `a` or `show`",
        ),
        (
            "Cell -> (a -> Int)\nCell.show.text = cell => 1",
            "1",
            "a.fri 4: what the trait `text` gives has to be `String`, but this is `Int`",
        ),
        (
            "size: This => Int\n[].size =\n    [...items] => 1",
            "1",
            "a.fri 5: no arm takes `[anything] -> anything` that is no list",
        ),
    ] {
        assert_eq!(main(lines, call).unwrap_err(), message, "{lines}");
    }
}
