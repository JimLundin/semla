# Rostfri

The Rostfri language, in Rust: a parser, a formatter and an interpreter. The type checker comes later, and will use the same syntax tree.

The specification is the document [Rostfri, the whole language](https://claude.ai/artifact/MHKBNarM2FSoJVQ1R1sLxo).

```text
rostfri run FILE                run a program
rostfri test FILES              run the functions whose name starts with `test_`
rostfri check FILES             say what is wrong, as far as it shows without running
rostfri format [--check] FILES  put files in the standard layout, or only name those that aren't
rostfri tree FILES              show the syntax tree
```

Run it with `cargo run --release -- run FILE`, and the tests with `cargo test`. A server that a program starts can only be reached from the same computer.

## How it is built

| File | What it does |
| --- | --- |
| `src/lexer.rs` | cuts the text into tokens and comments |
| `src/layout.rs` | turns new lines and indentation into tokens |
| `src/parser.rs` | builds the tree, one function for each rule of the grammar |
| `src/ast.rs` | the tree |
| `src/format.rs` | the standard layout, and the check of `for` and `if` |
| `src/program.rs` | reads the imported files, and finds what every name means |
| `src/interpreter.rs` | runs the program |
| `src/number.rs` | exact numbers of any size |
| `src/value.rs` | what a program works with, and how data is written as text |
| `src/library/` | the parts of the library that are written in Rostfri |
| `src/world.rs` | all that a program can reach with `!` |
| `src/outside.rs` | the same, with the real terminal, files and network |
| `src/diagnostic.rs` | errors, and how they are shown |

`tests/output` holds what the trial runs printed, with one change: a quote inside a text is written `\"` by `{x:?}`.

Every expression in the tree has a number, a `NodeId`. Later stages can keep what they find out, such as types, in tables next to the tree.

## What the formatter does

It decides spaces, indentation, columns, and the lines of every `for` and `if`. It leaves other line breaks, comments and single empty lines where they are, and takes away commas at the end of a line that a new line makes unnecessary. It doesn't look inside texts.

## When a mistake shows

Before anything runs: unknown and reused names, unknown, missing and repeated fields when a value is made, names of another file that aren't exported, files that import each other in a circle, `/` and `%` without a written number, and a `!` in a test.

Only when the program gets there: the wrong kind of value for an operator or a built-in function, a wrong number of arguments, a field or a method that a value doesn't have, no arm that fits, two arms that fit, a failure that nothing takes care of, and a missing or needless `!` on a built-in function.

Never, until there is a type checker: a field that gets the wrong type, a value that isn't what a signature says, a missing or needless `!` on the program's own functions, an `else` arm with nothing left to take, a pattern in a loop that always fits, a test that always succeeds, and an `if` without `else` that gives a value (it gives `()`).

## Answers that the interpreter needed

These are suggestions from the last chapter of the specification, not decisions.

| Answer | Where |
| --- | --- |
| `main` can't fail. A failure that reaches it stops the program with an error. | `Interpreter::ended` |
| A call on the last line takes no memory, so it can go on forever. Other calls end with an error at 1 GB. | `Interpreter::call`, `STACK` |
| Values at the top of a file are worked out once, before `main`. | `Interpreter::start` |
| Files can't import each other in a circle. | `Loader::source` |
| A number is printed as `0.25` if it ends, otherwise as `1/3`. | `Display` in `src/number.rs` |
| `-7 % 3` is 2. | `Number::remainder` |
| `<` compares numbers and texts, `==` any data. | `Interpreter::binary` |

These were not in the specification:

| Answer | Where |
| --- | --- |
| The same key twice in one loop is an error. | `Interpreter::repeat` |
| `{x:?}` writes fields in alphabetical order, and `()` as `[]`. | `Value::written` |
| Half is rounded away from 0. | `Number::round` |

## Easy to change

- Open types, `Pair<T>`: `Parser::angled`, and the two fields called `open` in the tree.
- `"{x:?}"`: `Parser::hole`, and `as_data` in the tree.
- The longest line for a `for` or an `if`: `WIDTH` in `src/format.rs`.
