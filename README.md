# Rostfri

The Rostfri language, in Rust: a parser, a formatter, a type checker and an interpreter.

The specification is the document [Rostfri, the whole language](https://claude.ai/artifact/MHKBNarM2FSoJVQ1R1sLxo). The rules for types are in [Rostfri, how types are worked out](https://claude.ai/artifact/Y5iPGpeHGRAR5DHtHPzSXc).

```text
rostfri run FILE                run a program
rostfri test FILES              run the functions whose name starts with `test_`
rostfri check FILES             say what is wrong, without running anything
rostfri types FILES             show a file with all types that were worked out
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
| `src/checker.rs` | works out all types: the table, the rounds, and what is worked out at all |
| `src/checker/types.rs` | what a type, a failure and an effect are |
| `src/checker/fit.rs` | what fits where, what several types give together, and unknown types |
| `src/checker/expressions.rs` | the rule for each expression, calls, and the built-in functions |
| `src/checker/arms.rs` | patterns, and whether arms take every value once |
| `src/checker/report.rs` | which errors are shown, and where |
| `src/checker/origin.rs` | goes back to where a value of the wrong type was made |
| `src/checker/show.rs` | types as text, and the types inside a program |
| `src/interpreter.rs` | runs the program |
| `src/number.rs` | exact numbers of any size |
| `src/value.rs` | what a program works with, and how data is written as text |
| `src/library/` | the parts of the library that are written in Rostfri |
| `src/world.rs` | all that a program can reach with `!` |
| `src/outside.rs` | the same, with the real terminal, files and network |
| `src/diagnostic.rs` | errors, and how they are shown |
| `src/color.rs` | the colors of a program in the terminal, the same as in VS Code |

`tests/output` holds what the trial runs printed, with one change: a quote inside a text is written `\"` by `{x:?}`.

Every expression in the tree has a number, a `NodeId`, so that later stages can keep what they find out in tables next to the tree.

`tests/mistakes.txt` has small programs with all errors that they give, and `tests/types` has programs with their types. `UPDATE=1 cargo test --test types` writes both again after a change on purpose. `tests/changes.rs` changes one word at a time in the programs, and compares the checker with what happens when they run. It only runs when asked, because a person has to read what it finds.

## How types are shown

`rostfri types FILE` shows the file with a type after each name, call and field. In a terminal the program has colors and the types are dim, and elsewhere they stand in `«»`. Under each function is its whole type, worked out without looking at who calls it:

```text
cheap = (items«: [A]») => for item«: A» in items and item.price«: number» < 50 then item
«cheap: ([A]) => [A]»
«  where A has price: number»
```

`A`, `B` and so on are types that the caller decides, `K` is a key, and `E` is what something unknown fails with. `string ? NetError ! net` is written the same everywhere: what comes, how it can fail, and what it does outside. `? ()` is a failure without a reason. `..` in a type stands for what the checker didn't follow. `! ..` means that it depends on the function that is sent in. A long record is shown inside a line with only the names of its fields.

## What the formatter does

It decides spaces, indentation, columns, and the lines of every `for` and `if`. It leaves other line breaks, comments and single empty lines where they are, and takes away commas at the end of a line that a new line makes unnecessary. It doesn't look inside texts.

## When a mistake shows

Before anything runs, `run`, `test` and `check` find all mistakes in names, types, arms, failures and effects. A program with such a mistake doesn't start.

An error is shown in the function that is called, together with the call that led there. If that function works for other calls, or belongs to the library, the error is shown at the call instead. When the value was made in another place, that is shown too.

Only when the program runs: the same key twice in a map, a text that is split at nothing, calls without end, and everything about which value something has.

## Failures

`if`, `for`, `or`, `not` and `assert` catch every failure, whatever the reason. `else` and `or` can leave the reason alone or take it:

```
load(n) or 0                                    // leaves it alone
load(n) or why then "{why:?}"                   // gives it a name
load(n) or Down then 0 or why then 1            // takes one reason, and the next `or` gets the rest
load(n) or { Down => 0, Status(code) => code }  // takes it apart, and must cover every reason
```

After an `or`, a reason that doesn't fit the pattern stays a failure. It keeps its whole type: after `or Down then ..` the checker still counts with every `Problem`. So the last `or` takes a name, leaves the reason alone or has arms.

`else` has the same forms, after an `if` and after a `for`, but there the pattern has to take every reason. A `for` with an `else` has its tests after the last `in`. In the tree, a pattern with a `then` is the same as one arm, in `OrReason` and `Otherwise::Takes`. An `else` or `or` where nothing can fail is an error, and so is a name for a reason that is always empty.

## Patterns

A pattern can stand wherever a name is given, except at the top of a file, and patterns can stand inside each other:

| Place | A value that doesn't fit |
| --- | --- |
| `Sent(parcel) = order.delivery`, in the head of an `if` or a `for` | is a failure without a reason |
| `for [Red] = Good(n) in ..` | is left out, also if there is an `else` |
| `[a, b] = line.split(",") or Shape(line)?`, in a line of a body | goes on to the next `or`, or leaves the function with `?` |
| `or Down then ..` | stays a failure |

In a line of a body, the parser puts an `ExprKind::Fits` around each attempt, so the checker and the interpreter need no other rule for it. On the last line of a body, `[key] = value` is a key and a value for a loop, and before that a list pattern.

## Choices in the type checker

The rules start with a list of open choices. The checker follows the suggestions there. This is where each can be changed:

| Choice | Where |
| --- | --- |
| A function is worked out again for every call | `Checker::work_out` |
| Different types may mix in a list, an `if` and arms | `Checker::join` |
| A `?`, `or`, `else` or `!` is only needless if no call needs it | the end of `Checker::problems` |
| `n: int` takes a whole number that was worked out as a `number` | `Checker::kinds` |
| A method that only one type in the program has decides an unknown type, such as `split` for texts. Lists and maps count as one here. | `Checker::known_by_methods` |
| 10 different types when a function calls itself, and results 10 deep | `DIFFERENT_CALLS`, `DEEPEST_RESULT` |

These were not in the rules:

| Answer | Where |
| --- | --- |
| A function that is made in a function and called there needs its `!`. Only what was sent in needs none. | `Checker::call` |
| When a function that is worked out alone calls itself with other unknown types, up to 4 of those are followed. After that anything can come out, shown as `..`, so that there is no error where there is no mistake. | `DIFFERENT_OPEN_CALLS` |
| Methods can't be added to one part of a joined type. In `Json: { Null } \| number & (..)` they would belong to `number`, where nothing finds them. | `ty` in `src/program.rs` |
| Open types, `Pair<T>`, are not followed: they fit everywhere. | `Checker::inside` |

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
| In a `for` that makes a map, `else [key] = value` and `else why then [key] = value` can stand too. | `Parser::alternative` |
| After a `then` on the same line, a `for` leaves an `else` to what is around it. | `Parser::repeat` |
| In the head of an `if`, `a or why then` ends the head, so `why` is a value there. | `Parser::ending` |
| The same key twice in one loop is an error. | `Interpreter::repeat` |
| `{x:?}` writes fields in alphabetical order, and `()` as `[]`. | `Value::written` |
| Half is rounded away from 0. | `Number::round` |

## Easy to change

- Open types, `Pair<T>`: `Parser::angled`, and the two fields called `open` in the tree.
- `"{x:?}"`: `Parser::hole`, and `as_data` in the tree.
- The longest line for a `for` or an `if`: `WIDTH` in `src/format.rs`.
