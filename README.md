# Rostfri

The front end of the Rostfri language, in Rust and without dependencies: a parser and a formatter. The interpreter and the type checker will use the same syntax tree.

The specification is the document [Rostfri, the whole language](https://claude.ai/artifact/MHKBNarM2FSoJVQ1R1sLxo).

```text
rostfri check FILES             say what is wrong, also with the layout of loops and conditions
rostfri format [--check] FILES  put files in the standard layout, or only name those that aren't
rostfri tree FILES              show the syntax tree
```

Run it with `cargo run -- check FILES`, and the tests with `cargo test`.

## How it is built

| File | What it does |
| --- | --- |
| `src/lexer.rs` | cuts the text into tokens and comments |
| `src/layout.rs` | turns new lines and indentation into tokens |
| `src/parser.rs` | builds the tree, one function for each rule of the grammar |
| `src/ast.rs` | the tree |
| `src/format.rs` | the standard layout, and the check of `for` and `if` |
| `src/diagnostic.rs` | errors, and how they are shown |

Every expression in the tree has a number, a `NodeId`. Later stages can keep what they find out, such as types, in tables next to the tree.

## What the formatter does

It decides spaces, indentation, columns, and the lines of every `for` and `if`. It leaves other line breaks, comments and single empty lines where they are, and takes away commas at the end of a line that a new line makes unnecessary. It doesn't look inside texts.

## What the parser leaves to later stages

These rules need names or types, so nothing checks them yet: a name with two values, an `else` arm with nothing left to take, a pattern in a loop that always fits, a `!` in a test, an `if` without `else` where a value is needed, and a body that ends without a value.

## Easy to change

- Open types, `Pair<T>`: `Parser::angled`, and the two fields called `open` in the tree.
- `"{x:?}"`: `Parser::hole`, and `as_data` in the tree.
- The longest line for a `for` or an `if`: `WIDTH` in `src/format.rs`.
