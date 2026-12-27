//! The colors of a program in the terminal.

use rostfri::Span;
use rostfri::color::{Color, colors, paint};

/// The pieces of one color.
fn pieces(source: &str, wanted: Color) -> Vec<&str> {
    colors(source)
        .into_iter()
        .filter(|(_, color)| *color == wanted)
        .map(|(s, _)| &source[s.start..s.end])
        .collect()
}

#[test]
fn values_inside_a_text_are_code() {
    let source = r#"x = "a {n.len()} {{b}} {c:?}\"" + r"{n}""#;
    assert_eq!(pieces(source, Color::Text), ["\"a ", " {{b}} ", "\\\"\"", "r\"{n}\""]);
    assert_eq!(pieces(source, Color::Function), ["len"]);
}

#[test]
fn a_name_that_looks_like_a_type_is_a_name() {
    let source = "Row -> (number -> Int, name -> String = \"\")\nnext = (int, n: Number) => int + n";
    assert_eq!(pieces(source, Color::Type), ["Row", "Int", "String", "Number"]);
}

#[test]
fn functions_are_colored_where_they_are_named_and_called() {
    let source = "a = (x, y) => b!(x.c())\nd =\n    0 => 1\ne = (f = a)\nprice: This => Int ! file & net\nx = Sent -> (y -> z)\nw = v\n(u)";
    assert_eq!(pieces(source, Color::Function), ["a", "b", "c", "d", "price", "file", "net"]);
}

#[test]
fn places_are_in_order_and_a_line_keeps_its_text() {
    let source = "// å\nname = \"hej {namn} då\" // slut\n";
    let found = colors(source);
    assert!(found.windows(2).all(|pair| pair[0].0.end <= pair[1].0.start));
    let start = source.find("name").unwrap();
    let line = paint(source, Span::new(start, source.len() - 1), &found);
    assert_eq!(line, "name = \x1b[31m\"hej \x1b[39m{namn}\x1b[31m då\"\x1b[39m \x1b[32m// slut\x1b[39m");
}

#[test]
fn a_file_that_is_not_rostfri_has_no_colors() {
    assert_eq!(colors("a = \"never closed"), []);
}

#[test]
fn a_method_has_the_colors_of_its_type_and_a_function() {
    let source = "X.b =\n    x: Int => int\nNumber.p.c = x => string.d\n[].string = x => x";
    assert_eq!(pieces(source, Color::Type), ["X", "Int", "Number"]);
    assert_eq!(pieces(source, Color::Function), ["b", "c", "string"]);
}

#[test]
fn an_arrow_stands_in_a_type_or_before_a_value() {
    let source = "export p: (This, Int => Int) => Int\na = Cash -> n: Int => n\nb =\n    c: Int => c\nX -> (d -> Int)\nY <-\n    Z -> [String] -> Int";
    assert_eq!(
        pieces(source, Color::Type),
        ["This", "Int", "Int", "Int", "Cash", "Int", "Int", "X", "Int", "Y", "Z", "String", "Int"]
    );
    assert_eq!(pieces(source, Color::Function), ["p", "a", "b"]);
}
