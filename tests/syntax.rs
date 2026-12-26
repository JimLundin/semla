//! The shape of the tree, and what is said about programs that are wrong.

use rostfri::ast::{ExprKind, ItemKind};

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
        ExprKind::Record(parts) => format!("record of {}", parts.len()),
        other => panic!("{other:?}"),
    }
}

#[test]
fn operators_are_read_in_order() {
    assert_eq!(shape("a + b * -c - d"), "((a Add (b Multiply -c)) Subtract d)");
    assert_eq!(shape("(a + b) * c"), "((a Add b) Multiply c)");
    assert_eq!(shape("not a == b and c or d"), "(((not (a Equal b)) and c) or d)");
    assert_eq!(shape("0..n + 1"), "(0 Range (n Add 1))");
    assert_eq!(shape("a or b or c"), "((a or b) or c)");
}

#[test]
fn a_question_mark_covers_the_last_attempt() {
    assert_eq!(shape("n > 0?"), "(n Greater 0)?");
    assert_eq!(shape("a and b?"), "(a and b)?");
    assert_eq!(shape("a or b?"), "(a or b?)");
    assert_eq!(shape("a or b or c and d?"), "((a or b) or (c and d)?)");
    assert_eq!(shape("(a or b)?"), "(a or b)?");
    assert_eq!(shape("()?"), "record of 0?");
}

#[test]
fn arms_take_the_whole_operation() {
    assert_eq!(shape("a or b |> { c => c }"), "((a or b) into arms)");
}

fn steps(source: &str) -> usize {
    let file = rostfri::parse(&format!("x = {source}\n")).unwrap();
    let ItemKind::Value { value, .. } = &file.items[0].kind else { panic!("not a value") };
    match &value.kind {
        ExprKind::If { test, .. } => test.len(),
        ExprKind::For { steps, .. } => steps.len(),
        other => panic!("{other:?}"),
    }
}

#[test]
fn heads_are_split_into_steps() {
    assert_eq!(steps("if a and b then 1 else 2"), 2);
    assert_eq!(steps("if p = prices[name] and p > 3 then p else 0"), 2);
    assert_eq!(steps("if Sent(p) = f(k) and [a, ...] = p then a else 0"), 2);
    // In a head, the `then` belongs to the `if`.
    assert_eq!(steps("if a or b then 1 else 2"), 1);
    // The `or` and the `?` make it one expression.
    assert_eq!(steps("if a and b or c then 1 else 2"), 1);
    assert_eq!(steps("if a and b? then 1 else 2"), 1);
    assert_eq!(steps("for [k] = Free in board and Sent(p) = f(k)? and p > 1 then p"), 3);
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
        ("x = (a) => a, b", "1:13 a comma can only stand inside brackets"),
        ("x = a < b < c", "1:11 a comparison has two sides"),
        ("x = a? + b", "1:8 expected a new line, but there is `+`"),
        ("x = if a then b else if c then d else e", "1:22 there is no `else if`"),
        ("x = if a then if b then c else d", "1:15 an `if` can't stand after a `then` on the same line"),
        ("x = if name in names then 1 else 2", "1:13 expected `and` or `then`, but there is `in`"),
        ("x = if Some(n, m) = y then n else 2", "1:8 a variant holds one value"),
        ("x = for a in b then c else d", "1:23 this loop has no test, so its `else` is never used"),
        (
            "x = for a in b and c and d in a then c else d",
            "1:31 in a loop with an `else`, the tests come last",
        ),
        ("x = a or b => c", "1:10 a reason has a `then` after it, and no `=>`"),
        ("x = if a then b else c => d", "1:22 a reason has a `then` after it, and no `=>`"),
        ("x = a or { b? => c }", "1:12 these arms take only the reason, so they need no `?`"),
        ("x = a or { (b, c) => c }", "1:12 there is only one reason to take"),
        ("x = a or { b => c }?", "1:20 a `?` can't stand after these arms"),
        ("x = if a then b else [c] = d", "1:26 expected a new line, but there is `=`"),
        ("x = for a in b and for c in d then c", "1:20 one `for` is enough"),
        ("x = for a > 3 then a", "1:11 expected `in`, but there is `>`"),
        ("x = (a) => Some(b) = a", "1:12 a step with a name can't stand on the same line as `=>`"),
        (
            "x = (a) =>\n    Some(b.c) = a\n    b",
            "2:12 expected a name that starts with a capital, but there is `c`",
        ),
        ("x = { (a) => a }", "1:7 brackets in an arm hold two patterns or more"),
        ("x = (a) => y = a", "1:12 a step with a name can't stand on the same line as `=>`"),
        ("x = (a) =>\ny = 2", "2:1 something is missing after `=>`"),
        ("x = (a) =>\n    b = a\n  b", "3:3 this line doesn't line up with any line above it"),
        ("x = if a then\n    b\n    c\nelse d", "3:5 only one expression can stand after `then` or `else`"),
        ("x = f(a\ny = 2", "1:6 this `(` isn't closed before line 2"),
        ("x = [a)", "1:7 `)` can't close `[` from line 1"),
        ("Size = { Small }", "1:1 only a type starts with a capital"),
        ("x: int", "1:4 a trait needs the type of a function"),
        ("\tx = 1", "1:1 a tab can't be used here"),
        ("x = _", "1:5 `_` has no value"),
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
    let source = "x = for a in b and a > 1 and a < 3 then a\n";
    assert_eq!(rostfri::check_layout(source).unwrap().len(), 1);
    let formatted = "x =\n    for a in b\n        and a > 1\n        and a < 3\n    then a\n";
    assert_eq!(rostfri::format(source).unwrap(), formatted);
    assert!(rostfri::check_layout(formatted).unwrap().is_empty());
}

#[test]
fn an_or_that_takes_a_reason_ends_before_the_next() {
    let whole = |source: &str| rostfri::parse(source).unwrap().items.len();
    assert_eq!(whole("x = a or Down then b or Status(c) then c? or why then d |> { e => e }"), 1);
    // The `?` in the middle belongs to `c`, and a plain one ends the line.
    assert_eq!(wrong("x = a or b? or c"), "1:13 expected a new line, but there is `or`");
}

#[test]
fn an_else_that_takes_the_reason_has_the_same_layout() {
    let long = "a".repeat(60);
    for (source, formatted) in [
        ("x = if a then b\nelse why then c\n", "x = if a then b else why then c\n"),
        (
            "x = for a in b and c then\n    a\nelse why then d\n",
            "x =\n    for a in b and c then\n        a\n    else why then\n        d\n",
        ),
        ("x =\n    if a then\n        b\n    else {\n        C    => d\n        else => e\n    }\n", ""),
        ("x = if a then b else {\n    C    => d\n    else => e\n}\n", ""),
        ("x = a or why then\n    b\n", ""),
        (
            &format!("x = if {long} then {long} else why then c\n"),
            &format!("x =\n    if {long} then\n        {long}\n    else why then\n        c\n"),
        ),
    ] {
        let expected = if formatted.is_empty() { source } else { formatted };
        assert_eq!(rostfri::format(source).unwrap(), expected);
        assert!(rostfri::check_layout(expected).unwrap().is_empty(), "{expected}");
    }
}

#[test]
fn deep_nesting_is_an_error_and_not_a_crash() {
    for (open, close) in [("(", ")"), ("[", "]"), ("(a) => ", ""), ("f(", ")")] {
        let deep = format!("x = {}1{}", open.repeat(5000), close.repeat(5000));
        assert!(wrong(&deep).ends_with("this is nested too deeply"));
        let fine = format!("x = {}1{}", open.repeat(60), close.repeat(60));
        assert!(rostfri::parse(&fine).is_ok());
    }
    let types = format!("X: {}int{}", "[".repeat(5000), "]".repeat(5000));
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
