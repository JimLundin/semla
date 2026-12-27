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
| `src/layout.rs` | turns new lines and indentation into tokens, and says where arms start |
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

`tests/output` holds what the trial runs printed, except for how `{x:?}` writes data: a quote inside a text is `\"`, and values, keys and choices have the arrow of the language, as in `Item -> (count -> 5)`.

Every expression in the tree has a number, a `NodeId`, so that later stages can keep what they find out in tables next to the tree.

`tests/mistakes.txt` has small programs with all errors that they give, and `tests/types` has programs with their types. `UPDATE=1 cargo test --test types` writes both again after a change on purpose. `tests/changes.rs` changes one word at a time in the programs, and compares the checker with what happens when they run. It only runs when asked, because a person has to read what it finds.

## How types are shown

`rostfri types FILE` shows the file with a type after each name, call and field. In a terminal the program has colors and the types are dim, and elsewhere they stand in `«»`. Under each function is its whole type, worked out without looking at who calls it:

```text
cheap = items«: [K] -> A» => for _ -> item«: A» in items and item.price«: Number» < 50
«cheap: [K] -> A => [K] -> A»
«  where A has price -> Number»
```

`A`, `B` and so on are types that the caller decides, `K` is a key, and `E` is what something unknown fails with. `String ? NetError ! net` is written the same everywhere: what comes, how it can fail, and what it does outside. `? ()` is a failure without a reason. `..` in a type stands for what the checker didn't follow. `! ..` means that it depends on the function that is sent in. A long record is shown inside a line with only the names of its fields.

## What the formatter does

It decides spaces, indentation, the columns of short arms and of the parts of a value, such as `"tea" -> 5`, and the lines of every `for` and `if`. It leaves other line breaks, comments and single empty lines where they are, and takes away commas at the end of a line that a new line makes unnecessary. It doesn't look inside texts.

After a value that has its parts on lines further in, it puts an empty line before the next statement. Leaving that out is no error. It doesn't do this between the parts of one value, between arms, or after the last statement of a body.

## When a mistake shows

Before anything runs, `run`, `test` and `check` find all mistakes in names, types, arms, failures and effects. A program with such a mistake doesn't start.

An error is shown in the function that is called, together with the call that led there. If that function works for other calls, or belongs to the library, the error is shown at the call instead. When the value was made in another place, that is shown too.

Only when the program runs: the same key twice in a map, a text that is split at nothing, calls without end, and everything about which value something has.

## Lines and brackets

`->` stands between a name and what it holds, `<-` after a type that is one of the lines under it, and `:` only says what type something has:

```
Item ->                       // all of these
    count -> Int
    size -> Size = Small

Payment <-                    // one of these
    Unpaid
    Cash -> Int

Shelf -> [String] -> Item     // any number of keys, each with an item

paid = Cash -> 5
nut = Item -> (count -> 5)
shelf = Shelf ->
    "tea" -> nut
    [name] -> nut

show = payment => payment |>
    Unpaid      => "not paid"
    Cash -> sum => "{sum} kr"
```

- After `->` every line is a field or a key, and after `<-` every line is a choice with a new name. The lines of a field stand further in under it, or in `( )`.
- In a type, `|` binds tightest, then `->`, then `=>`. The type of a key stands in `[ ]`.
- In a value, a name before `->` is a field, and a text or a number is a key. A key that comes from a value stands in `[ ]`.
- What follows `->` in a value is a whole calculation, up to a comparison, `and`, `..`, `|>` or `?`. So `Short -> n?` fails with all of it, and a method needs brackets: `(Cash -> 5).show()`.
- Arms stand under `value |>`, `name =` or `value or`. After them, more needs a name first.
- Braces only stand in texts. Anywhere else they give an error that says what to write.

## Loops

A `for` goes through keys and values, and gives a map:

```
for [name] -> count in shelf then [name] -> count * 2
for _ -> count in shelf and count < 3        // without `then`: the rows that pass, as they were
for [name] -> count in shelf then terminal.print!("{name}: {count}")
```

- After `then` stands a key and a value, or something that gives nothing. The key is always written out, so `_` can't stand there.
- Two loops, `for .. and [j] -> b in ..`, need a `then`, because each has a key of its own.
- In `( )`, or after a type's name and `->`, a loop puts its rows there. They count as written out, so they win over `...`, and the same key twice is an error. In `[ ]` it gives a list of its values.
- A loop over a list that leaves nothing out, and gives each row the key it had, is still a list for the type checker.

A function with one parameter has no brackets, `item => item.cost`, and neither has its type, `This => Number`. With several or none they are `(a, b) => ..` and `() => ..`. In a pattern, `=>` ends the type, so `n: Number => ..` is an arm. The type of a function stands in brackets next to a `|`, in a pattern, or as the only parameter: `(Int => Int) => Int`.

`or` belongs to the call or the lookup right before it, as in `count - order[name] or 0`. After anything else it belongs to the whole comparison, as in `text != "" or Empty?`. `and` stands between steps, so `a and b or c` is `a and (b or c)`, also outside an `if`.

## Imports

Lists, maps, texts and numbers have methods, so `list`, `text` and `math` are not imported. The parts of the library that reach outside the program are: `terminal`, `file`, `input`, `net` and `server`. So a program that prints starts with `import terminal`, and only `assert` is there without an import. The names stand in `LIBRARY` in `src/program.rs`.

## Methods and traits

A method has a line of its own, `Type.name = ..`:

```
// json.fri
export text: This => String

String.text = word => "'{word}'"
[].text =
    [...items] => "a list"
    else map   => "a map"

// another file
import json

Cell <-
    Free
    Cross

Cell.sign =
    Free  => "."
    Cross => "x"

Cell.json.text = cell => cell.sign()
```

- It stands in the file of its type. If it keeps a trait, it can also stand in the file of the trait, for a type from anywhere. Two files can't both do that for one type, because they would have to import each other.
- `String`, `Number` and `[]` can have methods that keep a trait. `[]` is every list and every map. An `Int` has the methods of `Number`.
- A type without a method of its own has those of what it is made from, as `Board -> [Cell]` has those of `[]`.
- A file has to import a trait to call it. In the file of the trait, its name always means the trait. Anywhere else, two methods with the same name on one type are an error where one is called.

`Program::method` checks where a method stands, and `Program::find_method` finds what a name means. The checker and the interpreter both use it.

## Failures

`if`, `for`, `or`, `not` and `assert` catch every failure, whatever the reason. `or` can leave the reason alone or take it:

```
load(n) or 0                   // leaves it alone
load(n) or why => "{why:?}"    // gives it a name

load(n) or                     // takes it apart, and must cover every reason
    Down           => 0
    Status -> code => code
```

An `if` only asks something, so it names nothing, and its `else` takes no reason. A `for` has no `else`. To take a value and a failure apart, there are arms under `|>`. Arms can't stand between an `if` or a `for` and its `then`.

An `or` where nothing can fail is an error, and so is a name for a reason that is always empty. In the tree, `or` with arms is an `OrReason`, whose choices are all failures.

## Patterns

A pattern can stand wherever a name is given, except at the top of a file, and patterns can stand inside each other:

| Place | A value that doesn't fit |
| --- | --- |
| `for [Red] -> Good -> n in ..`, or `and Sent -> parcel = order.delivery` after it | is left out |
| `[a, b] = line.split(",") or Shape -> line?`, in a line of a body | goes on to the next `or`, or leaves the function with `?` |
| an arm | goes to another arm, and the arms must cover everything |

In a line of a body, the parser puts an `ExprKind::Fits` around each attempt, so the checker and the interpreter need no other rule for it. On the last line of a body, `[key] -> value` is a key and a value for a loop.

## Choices in the type checker

The rules start with a list of open choices. The checker follows the suggestions there. This is where each can be changed:

| Choice | Where |
| --- | --- |
| A function is worked out again for every call | `Checker::work_out` |
| Different types may mix in a list, an `if` and arms | `Checker::join` |
| A `?`, `or`, `else` or `!` is only needless if no call needs it | the end of `Checker::problems` |
| `n: Int` takes a whole number that was worked out as a `Number` | `Checker::kinds` |
| A method that only one type in the program has decides an unknown type, such as `split` for texts. Lists and maps count as one here. | `Checker::known_by_methods` |
| 10 different types when a function calls itself, and results 10 deep | `DIFFERENT_CALLS`, `DEEPEST_RESULT` |

These were not in the rules:

| Answer | Where |
| --- | --- |
| A function that is made in a function and called there needs its `!`. Only what was sent in needs none. | `Checker::call` |
| When a function that is worked out alone calls itself with other unknown types, up to 4 of those are followed. After that anything can come out, shown as `..`, so that there is no error where there is no mistake. | `DIFFERENT_OPEN_CALLS` |
| A type that joins other types can't have methods. In `Json -> Word | Number`, a `5` doesn't know that it is a `Json`, so nothing would find them. | `Program::method` |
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
| After a `then` on the same line, a `for` leaves an `else` to what is around it. | `Parser::repeat` |
| A function on several lines can't stand between an `if` or a `for` and its `then` either, unless it is in brackets. | `Parser::not_in_head` |
| After `=` and `or`, a line further in is an arm if a `=>` follows its pattern. Otherwise it goes on with the line above. | `opens_body` in `src/layout.rs` |
| One value may also stand on the line after a `->`. | `Parser::held_in_lines` |
| The same key twice in one loop is an error. | `Interpreter::repeat` |
| `{x:?}` writes fields in alphabetical order, and `()` as `[]`. | `Value::written` |
| Half is rounded away from 0. | `Number::round` |

## Easy to change

- The marks `->` and `<-`: `Kind::Holds` and `Kind::OneOf` in `src/lexer.rs`.
- What a `for` without `then` gives: `Outcome::Same`.
- That a loop over a list can stay a list: `keeps_keys` in `src/checker/expressions.rs`.
- The empty line after a value on several lines: `after_value` in `src/format.rs`.
- Open types, `Pair<T>`: `Parser::angled`, and the two fields called `open` in the tree.
- Where methods stand: `Parser::at_method`, `Parser::owner` and `Program::method`.
- `"{x:?}"`: `Parser::hole`, and `as_data` in the tree.
- The longest line for a `for` or an `if`: `WIDTH` in `src/format.rs`.
