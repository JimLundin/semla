//! The shape of the tree, and what is said about programs that are wrong.

use rostfri::ast::{ExprKind, ItemKind, TypeKind};

/// An expression with brackets around every part, to show how it was read.
fn shape(source: &str) -> String {
    let file =
        rostfri::parse(&format!("x = {source}\n")).unwrap_or_else(|errors| panic!("{source}: {errors:?}"));
    let ItemKind::Value { value, .. } = &file.items[0].kind else { panic!("not a value") };
    show(&value.kind)
}

fn show(kind: &ExprKind) -> String {
    match kind {
        ExprKind::Number(text) | ExprKind::Name(text) | ExprKind::Constructor(text) => text.clone(),
        ExprKind::Negate(value) => format!("-{}", show(&value.kind)),
        ExprKind::Binary { operator, left, right } => {
            format!("({} {operator:?} {})", show(&left.kind), show(&right.kind))
        }
        ExprKind::Not(value) => format!("(not {})", show(&value.kind)),
        ExprKind::And(left, right) => format!("({} and {})", show(&left.kind), show(&right.kind)),
        ExprKind::Or(left, right) => format!("({} or {})", show(&left.kind), show(&right.kind)),
        ExprKind::Question(value) => format!("{}?", show(&value.kind)),
        ExprKind::Pipe { value, .. } => format!("({} into arms)", show(&value.kind)),
        ExprKind::OrReason { value, .. } => format!("({} or arms)", show(&value.kind)),
        ExprKind::Record(parts) => format!("record of {}", parts.len()),
        ExprKind::Lookup { .. } => "..".to_string(),
        other => panic!("{other:?}"),
    }
}

#[test]
fn operators_are_read_in_order() {
    assert_eq!(shape("a + b * -c - d"), "((a Add (b Multiply -c)) Subtract d)");
    assert_eq!(shape("(a + b) * c"), "((a Add b) Multiply c)");
    assert_eq!(shape("not a == b and c or d"), "((not (a Equal b)) and (c or d))");
    assert_eq!(shape("0..n + 1"), "(0 Range (n Add 1))");
    assert_eq!(shape("a or b or c"), "((a or b) or c)");
}

#[test]
fn a_question_mark_covers_the_last_attempt() {
    assert_eq!(shape("n > 0?"), "(n Greater 0)?");
    assert_eq!(shape("a and b?"), "(a and b?)");
    assert_eq!(shape("a or b?"), "(a or b?)");
    assert_eq!(shape("a or b or c and d?"), "(((a or b) or c) and d?)");
    assert_eq!(shape("(a or b)?"), "(a or b)?");
    assert_eq!(shape("()?"), "record of 0?");
}

#[test]
fn arms_take_one_step() {
    assert_eq!(shape("a or b |>\n    c => c"), "((a or b) into arms)");
    assert_eq!(shape("a and b |>\n    c => c"), "(a and (b into arms))");
    assert_eq!(shape("a and b or c => c and d"), "(a and (b or arms))");
    assert_eq!(shape("a or b or\n    c => c"), "((a or b) or arms)");
    assert_eq!(shape("a |> b => b |>\n    c => c"), "(a into arms)");
}

fn steps(source: &str) -> usize {
    let file = rostfri::parse(&format!("x = {source}\n")).unwrap();
    let ItemKind::Value { value, .. } = &file.items[0].kind else { panic!("not a value") };
    match &value.kind {
        ExprKind::If { tests, .. } => tests.len(),
        ExprKind::For { steps, .. } => steps.len(),
        other => panic!("{other:?}"),
    }
}

#[test]
fn heads_are_split_into_steps() {
    assert_eq!(steps("if a and b then 1 else 2"), 2);
    assert_eq!(steps("if a or b then 1 else 2"), 1);
    assert_eq!(steps("if a and b or c then 1 else 2"), 2);
    assert_eq!(steps("if a and b? then 1 else 2"), 2);
    assert_eq!(steps("for _ -> x in xs[n] or [] and p = f(x) or 3 and p > 1 then [x] -> p"), 3);
    assert_eq!(steps("for [k] -> Free in board and Sent -> p = f(k)? and p > 1 then [k] -> p"), 3);
}

/// The place and the text of the first error.
fn wrong(source: &str) -> String {
    let errors = rostfri::parse(source).expect_err(source);
    let (line, column) = rostfri::diagnostic::position(source, errors[0].span.start);
    format!("{line}:{column} {}", errors[0].message)
}

#[test]
fn errors_say_what_is_wrong() {
    let cases = [
        ("x = 1;", "1:6 `;` means nothing in Rostfri"),
        ("x = \"abc", "1:5 this text is never closed"),
        ("x = \"a } b\"", "1:8 this `}` closes nothing"),
        ("x = \"a {b?} c\"", "1:10 `?` can't stand in the braces of a text"),
        ("x = \"a {b + }\"", "1:13 expected a value, but there is `}`"),
        ("x = (1, 2)", "1:6 every part in `( )` needs a name or a key"),
        ("x = [1, 2,]", "1:10 nothing stands after this comma"),
        ("x = a => a, b", "1:11 a comma can only stand inside brackets"),
        ("x = a < b < c", "1:11 a comparison has two sides"),
        ("x = a? + b", "1:8 expected a new line, but there is `+`"),
        ("x = if a then b else if c then d else e", "1:22 there is no `else if`"),
        ("x = if a then if b then c else d", "1:15 an `if` can't stand after a `then` on the same line"),
        ("x = if name in names then 1 else 2", "1:13 expected `and` or `then`, but there is `in`"),
        ("x = if Some -> n = y then n else 2", "1:8 an `if` only asks something, so it gives nothing a name"),
        ("x = if a and n = y then n else 2", "1:14 an `if` only asks something, so it gives nothing a name"),
        ("x = for [k] -> Some(n) in y", "1:20 expected `->`, but there is `(`"),
        ("x = for [i] -> a in b then [i] -> c else d", "1:37 a `for` has no `else`"),
        ("x =\n    for _ -> a in b then\n        c!()\n    else\n        d", "4:5 a `for` has no `else`"),
        ("x = a or b then c", "1:12 expected a new line, but there is `then`"),
        ("x = if a then b else c => d", "1:22 the `else` of an `if` takes no reason"),
        (
            "x =\n    if a then\n        b\n    else\n        c => d",
            "5:9 the `else` of an `if` takes no reason",
        ),
        ("x = if a then b else c then d", "1:22 the `else` of an `if` takes no reason"),
        ("x = a or b? => c", "1:13 expected a new line, but there is `=>`"),
        ("x = a or\n    b? => c", "2:5 these arms take only the reason, so they need no `?`"),
        ("x = a or\n    (b, c) => c", "2:5 there is only one reason to take"),
        (
            "x = if a or b => c then d else e",
            "1:10 arms can't stand between an `if` or a `for` and its `then`",
        ),
        (
            "x =\n    for _ -> a in b |>\n            c => d\n    then a",
            "2:21 arms can't stand between an `if` or a `for` and its `then`",
        ),
        (
            "x = a |> { b => c }",
            "1:10 expected arms on the next lines, or a function such as `x => ..`, but there is `{`",
        ),
        (
            "x = a |> b + c",
            "1:10 expected arms on the next lines, or a function such as `x => ..`, but there is `b`",
        ),
        ("x = (a) => b", "1:5 one parameter needs no brackets"),
        ("x: (This) => Int", "1:4 one parameter needs no brackets"),
        ("x = a + b => c", "1:11 expected a new line, but there is `=>`"),
        ("X -> (a -> (Int))", "1:13 expected a field, such as `count -> Int`, but there is `Int`"),
        ("x = { b => c }", "1:5 expected a value, but there is `{`"),
        (
            "x = (a |>\n        b => c\n    and d)",
            "3:5 expected a comma, a new line or `)`, but there is `and`",
        ),
        ("x = a |>\nb => c", "2:1 something is missing after `|>`"),
        ("X -> { A, B }", "1:6 expected a type, but there is `{`"),
        ("X <-\n    A\n    b", "3:5 expected a choice, which starts with a capital, but there is `b`"),
        ("X <-\n    A, B", "2:6 a comma can only stand inside brackets"),
        (
            "X <-\n    A\n    & (b -> 1)",
            "3:5 expected a choice, which starts with a capital, but there is `&`",
        ),
        ("X -> (a -> Int) & (\n    b = 1\n)", "1:19 expected a type, but there is `(`"),
        ("X <-\n    a = 1\n    B", "2:5 expected a choice, but there is `a`"),
        ("X -> [Int]\n    a = 1", "2:5 expected a new line, but there is `a`"),
        ("X -> (a -> Int)\n    private a = 1", "2:5 expected a new line, but there is `private`"),
        ("Int.a = 1", "1:1 an `Int` has the methods of `Number`"),
        ("foo.bar = 1", "1:1 expected a type, but there is `foo`"),
        ("[int].a = 1", "1:1 expected a type, a value or an import, but there is `[`"),
        ("export X.a = 1", "1:1 expected a method, but there is `export`"),
        ("X.a.b.c = 1", "1:6 expected `=` after the name of the method, but there is `.`"),
        ("x = 1\n    y = 2", "2:5 expected a new line, but there is `y`"),
        ("X <-\n    A\n| Int", "3:1 expected a type, a value or an import, but there is `|`"),
        ("X <-\nA", "2:1 something is missing after `<-`"),
        ("x = if a then b else [c] -> d", "1:26 expected a new line, but there is `->`"),
        ("x = for _ -> a in b and for _ -> c in d", "1:25 one `for` is enough"),
        ("x = for a > 3 then a", "1:11 expected `in`, but there is `>`"),
        ("x = a => Some -> b = a", "1:10 a step with a name can't stand on the same line as `=>`"),
        (
            "x = a =>\n    Some -> b.c = a\n    b",
            "2:15 expected a name that starts with a capital, but there is `c`",
        ),
        ("x =\n    (a) => a", "2:5 brackets in an arm hold two patterns or more"),
        ("x = a => y = a", "1:10 a step with a name can't stand on the same line as `=>`"),
        ("x = a =>\ny = 2", "2:1 something is missing after `=>`"),
        ("x = a =>\n    b = a\n  b", "3:3 this line doesn't line up with any line above it"),
        ("x = if a then\n    b\n    c\nelse d", "3:5 only one expression can stand after `then` or `else`"),
        ("x = f(a\ny = 2", "1:6 this `(` isn't closed before line 2"),
        ("x = [a)", "1:7 `)` can't close `[` from line 1"),
        ("Size =\n    Small", "1:1 only a type starts with a capital"),
        ("x: Int", "1:4 a trait needs the type of a function"),
        ("\tx = 1", "1:1 a tab can't be used here"),
        ("x = _", "1:5 `_` has no value"),
        ("X: Int", "1:2 `:` only says what type something has"),
        ("X -> (a: Int)", "1:8 `:` only says what type something has"),
        ("X -> name -> Int", "1:6 expected a type, but there is `name`"),
        ("X ->\n    a -> Int\n    B", "3:5 after `X ->` stand fields and keys, and this is neither"),
        ("X ->\n    a", "2:6 expected `->` or `<-` after `a`, but the line ends"),
        ("X <-\n    A\n    b -> Int", "3:5 after `X <-` stand choices, and this is a field or a key"),
        ("X <-\n    Int", "2:5 a choice is a new name, and this is a type"),
        ("X -> int", "1:6 expected a type, but there is `int`"),
        ("X -> (Int -> Int)", "1:7 a type that is the key of a map stands in `[ ]`"),
        ("x = for a in b then a", "1:9 a loop names a key and a value"),
        ("x = for a -> b in c", "1:9 the key of a loop stands in `[ ]`"),
        ("x = for [i] -> a in b then _ -> a", "1:28 the key is always written out here"),
        ("x = for [i] -> a in b then i -> a", "1:28 a key that comes from a value stands in `[ ]`"),
        ("x = Cash(5)", "1:9 `Cash` is no function"),
        ("x = [Cash(5)]", "1:10 `Cash` is no function"),
        ("x = Cash -> 5 -> 6", "1:15 expected a new line, but there is `->`"),
        ("x = (name -> 1, [a] -> 2, \"b\" -> 3, 4 -> 5, c = 6)", "1:47 expected `->`, but there is `=`"),
        ("x = f(a -> 5)", "1:7 a function takes its values in order, without names"),
        ("x = X ->\n    1\n    2", "3:5 a `->` has one value, or fields and keys"),
        ("x = a == f(b) or c == d", "1:20 a comparison has two sides"),
        ("x = a < f(b) or c < d", "1:19 a comparison has two sides"),
        ("y =\n    Cash(x) => x", "2:9 expected `->`, but there is `(`"),
        ("x = if a then X -> 1 else X -> for [i] -> a in b", "1:32 expected a value, but there is `for`"),
        ("x = -> 5", "1:5 expected a value, but there is `->`"),
        ("X -> Int -> Int", "1:6 a type that is the key of a map stands in `[ ]`"),
        ("x = for [i] -> a in b and [j] -> c in d", "1:40 expected `then`, but the file ends"),
    ];
    for (source, message) in cases {
        assert_eq!(wrong(source), message, "{source}");
    }
}

#[test]
fn each_part_of_a_file_has_its_own_error() {
    let source = "a = 1 +\nb = 2\nc = * 3\n";
    let errors = rostfri::parse(source).unwrap_err();
    assert_eq!(errors.len(), 2, "{errors:?}");
}

#[test]
fn the_layout_of_loops_is_checked() {
    let source = "x = for [i] -> a in b and a > 1 and a < 3 then [i] -> a\n";
    assert_eq!(rostfri::check_layout(source).unwrap().len(), 1);
    let formatted = "x =\n    for [i] -> a in b\n        and a > 1\n        and a < 3\n    then [i] -> a\n";
    assert_eq!(rostfri::format(source).unwrap(), formatted);
    assert!(rostfri::check_layout(formatted).unwrap().is_empty());
}

/// Formats, and checks that this is how it stays.
#[track_caller]
fn formats(source: &str, expected: &str) {
    let expected = if expected.is_empty() { source } else { expected };
    assert_eq!(rostfri::format(source).unwrap(), expected);
    assert!(rostfri::check_layout(expected).unwrap().is_empty(), "{expected}");
    assert_eq!(rostfri::format(expected).unwrap(), expected);
}

#[test]
fn arms_and_choices_have_a_line_each() {
    formats(
        "X <-\n  A   // first\n  // a comment between\n  Long -> Int\n  // the last\n\nX.b =\n  A => 1 // one\n  // two\n  Long -> n => n\n  // after\n",
        "X <-\n    A   // first\n    // a comment between\n    Long -> Int\n    // the last\n\nX.b =\n    A         => 1 // one\n    // two\n    Long -> n => n\n    // after\n",
    );
    formats(
        "X ->\n  a <-\n   B\n   C -> Int\n  d -> Int\n  [String] -> X\n\ny = 1\n",
        "X ->\n    a <-\n        B\n        C -> Int\n    d -> Int\n    [String] -> X\n\ny = 1\n",
    );
    formats(
        "x = a or\n  Down => 1\n  else c => 2\ny = a or b => c\n",
        "x = a or\n    Down   => 1\n    else c => 2\ny = a or b => c\n",
    );
    formats(
        "x = a => a |>\n  // first\n  b => 1\n\n  c => 2\n// after\ny = 1\n",
        "x = a => a |>\n    // first\n    b => 1\n\n    c => 2\n// after\ny = 1\n",
    );
}

#[test]
fn a_value_on_lines_has_an_empty_line_after_it() {
    let source = "x = () =>
  a = Shelf ->
    \"tea\" -> Item ->
      count -> 5
      price -> 20
    \"milk\" -> 1
  // about b
  b = Shelf -> (\"tea\" -> 1)
  c = Shelf ->
    // about a loop
    for [i] -> n in b
    // the end
  f(c) |>
    n => Shelf ->
      n -> 1
    ? => Shelf ->
      n -> 2
y = Item ->
  count -> 1
z = 1
";
    let expected = "x = () =>
    a = Shelf ->
        \"tea\" -> Item ->
            count -> 5
            price -> 20
        \"milk\" -> 1

    // about b
    b = Shelf -> (\"tea\" -> 1)
    c = Shelf ->
        // about a loop
        for [i] -> n in b
        // the end

    f(c) |>
        n => Shelf ->
            n -> 1
        ? => Shelf ->
            n -> 2

y = Item ->
    count -> 1

z = 1
";
    formats(source, expected);
    // A row of a loop with one value has no parts.
    formats(
        "x = () =>\n    a = for [i] -> n in b then\n        [i] ->\n            if n > 1 then\n                2\n            else\n                3\n    a\n",
        "",
    );
    // Without the empty line it means the same.
    assert!(rostfri::parse(source).is_ok());
}

#[test]
fn the_parts_of_a_value_are_lined_up() {
    formats(
        "x = Shelf ->\n  \"tea\" -> Item -> (count -> 5)\n  \"coffee\" -> 1\n  [name] -> 2\n  for [i] -> n in b\n  ...old\n",
        "x = Shelf ->\n    \"tea\"    -> Item -> (count -> 5)\n    \"coffee\" -> 1\n    [name]   -> 2\n    for [i] -> n in b\n    ...old\n",
    );
    // Not when a part takes several lines, and not in a type.
    formats("x = Shelf ->\n    \"tea\" -> 1\n    \"coffee\" -> Item ->\n        count -> 5\n", "");
    formats("X ->\n    name -> String\n    n -> Int\n", "");
}

#[test]
fn values_and_keys_are_written_with_an_arrow() {
    for source in [
        "x = Cash -> 5 + n\n",
        "x = f(Cash -> 5, (Cash -> 5).show(), [Cash -> 5, ...rest])\n",
        "x = Short -> n?\n",
        "x = Item -> (count -> 5, [name] -> 3, \"tea\" -> 4, 7 -> 8, ...nut)\n",
        "x = Shelf -> if a then b else c\n",
        "x = Sent -> Item -> (count -> 5) == y\n",
        "x = (for [name] -> count in shelf, \"tea\" -> 5)\n",
        "x = [for _ -> n in numbers and n > 2, 5]\n",
        "X -> [String] -> [Int]\n",
        "X -> [[Int]] -> Int | String\n",
        "X -> (size -> Size = Small, private run -> (Int => Int), [Int] -> String)\n",
        "X <-\n    A\n    B -> [String] -> Int\n    C ->\n        a -> Int\n        b <-\n            D\n            E\n",
    ] {
        formats(source, "");
    }
}

#[test]
fn an_or_belongs_to_the_call_before_it() {
    assert_eq!(shape("n - f or 0"), "((n Subtract f) or 0)");
    assert_eq!(shape("n - xs[a] or 0"), "(n Subtract (.. or 0))");
    assert_eq!(shape("n - xs[a] or 0 * 2 > 5"), "((n Subtract ((.. or 0) Multiply 2)) Greater 5)");
    assert_eq!(shape("n > xs[a] or b"), "(n Greater (.. or b))");
    assert_eq!(shape("n > 0 or b"), "((n Greater 0) or b)");
}

#[test]
fn one_parameter_has_no_brackets() {
    for source in [
        "price: This => Number ? String ! file\n",
        "change: (This, Int => Int) => This\n",
        "made: () => Int | String\n",
        "deep: (Int => Int) => Int => Int\n",
        "pick: Int | (Int => Int) => Int\n",
        "size: [String] -> Int => Int\n",
        "x = a => b => f(c => c, -1 => 2, [d, ...e] => d)\n",
        "x = a |> b => b |> c: Int => c\n",
        "x =\n    m: [String] -> Int => m\n    n: A | B           => n\n",
        "x = () => (a, b) => a\n",
        "x = if a then b => c else (c => d)\n",
    ] {
        formats(source, "");
    }
}

#[test]
fn methods_stand_on_lines_of_their_own() {
    formats(
        "X.sum = x => x.a\n// first\nprivate b.X.p.b = x =>\n   y = x.a\n   y\nString.c = 1\n[].long =\n  a => 1\nNumber . d = 2\n",
        "X.sum = x => x.a\n// first\nprivate b.X.p.b = x =>\n    y = x.a\n    y\nString.c = 1\n[].long =\n    a => 1\nNumber.d = 2\n",
    );
}

#[test]
fn arms_in_an_if_or_a_loop_have_a_place() {
    // An `else` can't go on after the arms, so it has a line of its own.
    formats(
        "x =\n    if a then b |>\n        c => d\n    else e\n",
        "x =\n    if a then\n        b |>\n            c => d\n    else\n        e\n",
    );
    formats("x = if a then b else c |>\n    d => e\n", "");
    formats("x = for [i] -> a in b then a |>\n    c => [i] -> d\n    e => [i] -> f\n", "");
    formats(
        "x = for _ -> a in b and _ -> c in a and c > 1 then a |>\n    c => d\n",
        "x =\n    for _ -> a in b\n        and _ -> c in a\n        and c > 1\n    then a |>\n        c => d\n",
    );
    let long = "a".repeat(60);
    formats(
        &format!("x = if {long} then {long} else c\n"),
        &format!("x =\n    if {long} then\n        {long}\n    else\n        c\n"),
    );
}

#[test]
fn a_type_can_be_one_of_several_types() {
    let source = "X -> A | Int | [X]\n";
    formats(source, "");
    let file = rostfri::parse(source).unwrap();
    let ItemKind::Type { definition, .. } = &file.items[0].kind else { panic!("not a type") };
    let TypeKind::Either(parts) = &definition.kind else { panic!("{definition:?}") };
    assert_eq!(parts.len(), 3);
}

#[test]
fn deep_nesting_is_an_error_and_not_a_crash() {
    for (open, close) in [("(", ")"), ("[", "]"), ("a => ", ""), ("f(", ")")] {
        let deep = format!("x = {}1{}", open.repeat(5000), close.repeat(5000));
        assert!(wrong(&deep).ends_with("this is nested too deeply"));
        let fine = format!("x = {}1{}", open.repeat(60), close.repeat(60));
        assert!(rostfri::parse(&fine).is_ok());
    }
    let types = format!("X -> {}Int{}", "[".repeat(5000), "]".repeat(5000));
    assert!(wrong(&types).ends_with("this is nested too deeply"));
}

#[test]
fn odd_files_can_be_read() {
    for source in ["", "\n\n", "// only a remark\n", "x = 1", "x = 1\r\ny = 2\r\n"] {
        assert!(rostfri::parse(source).is_ok(), "{source:?}");
        rostfri::format(source).unwrap();
    }
    assert_eq!(rostfri::format("x = 1\r\n\r\n\r\ny = \"å\" // ö").unwrap(), "x = 1\n\ny = \"å\" // ö\n");
}
