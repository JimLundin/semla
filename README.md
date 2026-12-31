# Semla

Semla is short for semantic language, and was called Rostfri until December 2026. It has a [self-hosted compiler](#the-compiler-in-semla) that turns programs into WebAssembly. The [initial graph checkpoint](compiler/bootstrap.md#start-from-the-initial-save) can build the compiler without OCaml. The OCaml tools still provide document formatting, checking and interpretation and the historical bootstrap.

In the self-hosted compiler, the empty sum `{}` has no values and the empty product `()` has one. See [rows in the definition graph](compiler/core.md) and [a type edit in SQLite](compiler/graph.md#follow-a-type-edit-in-sqlite).

The self-hosted compiler and the OCaml tools read the same language, except that only the self-hosted compiler takes [alternatives inside a choice](compiler/core.md#nested-alternatives), as in `Drink{ Medium, Large }`, and [operators on your own types, `This` and types as patterns](#operators-on-your-own-types). See [its syntax](compiler/arms.md#agreed-syntax-direction) and [narrowing to part of a union](compiler/arms.md#narrowing-to-part-of-a-union) for a field pattern that passes the same input to a map or a function.

This is version 1 of the language. The specification is [the baseline](https://claude.ai/artifact/9CEQFPZY6PtVXGjaTYuS54). What it doesn't say follows the older documents, [Semla, the whole language](https://claude.ai/artifact/MHKBNarM2FSoJVQ1R1sLxo) and [how types are worked out](https://claude.ai/artifact/Y5iPGpeHGRAR5DHtHPzSXc). Older forms are refused, with a word about what to write instead.

```text
from terminal import Print!

# What the café sells
Size: { Small, Large }

Drink: (
    .name -> String
    .size -> Size = Small

    .price = .size |> {
        Small -> 20
        Large -> 27.5
    }
)

export main = () -> [
    tea = Drink(.name = "tea")
    Print!("{tea.name}: {tea.price} kr")
]
```

Every function takes one input. Several values have labels, in the head of the function and in the call. `f()` sends the empty product, `()`. Functions in the library and effects follow the same rule.

```text
sum = (.first = a, .second = b) -> a + b
five = sum(.first = 2, .second = 3)
total = prices.fold(.start = 0, .step = (.so_far = so_far, .value = price, ...) -> so_far + price)
```

Try `(cd examples && ../host/project run examples/cafe)` with the shared editor. The program reads its input files from that directory. The following commands are for the standalone document tools.

```text
semla run FILE                run a program
semla test FILES              run the functions whose name starts with `test_`
semla check FILES             say what is wrong, without running anything
semla types FILES             show a file with all types that were worked out
semla format [--check] FILES  put files in the standard layout, or only name those that aren't
semla tree FILES              show how a file is read
semla wasm FILE               make a wasm file of a program, and say what is in it
```

## A program in a database

The [shared editor](compiler/program.md#join-the-shared-project) holds the compiler, libraries, examples and tests in one graph. Everyone edits the same definitions. Each save preserves the previous graph and records what changed. Use the editor with Node on the editor host or through an authorized SSH tunnel.

```sh
host/project history
host/project show compiler/compile.main
host/project users compiler/compile.main
host/project run test/wasm/fib
```

Use `host/project show MODULE` to read any module named below. A checkout carries a [reviewed graph checkpoint](compiler/program.md#publish-a-checkpoint) for CI and offline builds. Document tools generate temporary views from it. To test a newer editor save, [generate a view](compiler/program.md#generate-a-document-view) of that save. A [recovery backup](compiler/bootstrap.md#back-up-and-recover-a-shared-program) includes the private history.

## Testing a stored field

A type says what can be stored. A pattern can ask for a smaller set of those values. Write `|>` and the arms after the expression they inspect.

```text
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.value -> { Price, Note }, .fee = 1)

measure = item -> item |> {
    Item(.value -> Price) -> item.value.twice + item.fee
    Item(.value -> Note)  -> item.value.text.len + item.fee
}
```

The first arm keeps the whole `Item` and knows that `item.value` is a `Price`. Its computed label `.twice` is available there. The second arm can read `.text`. In a construction, `Item(.value = v)` puts `v` into the item. In a pattern it binds the stored value to `v`. The formatter writes a named field test with `->`, including when it reads the older `.value = Price` spelling.

For a single field, `item.value |> { Price -> item.value.twice, Note -> item.value.text.len }` is shorter. Field type tests currently accept declared types and choices. Primitive names such as `Int` are unavailable as patterns. For several fields, a product pattern states all the requirements together. See [examples and limitations](compiler/arms.md) and the runnable program (`test/programs/narrowing`).

Braces group alternatives, as in `{ Small, Medium } -> 20` or `{ Down, Full }? -> 0`. Parentheses put requirements together. Every ordinary pattern must be disjoint, including alternatives sharing a body. Swapping arms preserves the result. A bare `->` accepts any answer and ignores it. A bare constructor such as `Price` ignores its payload.

## Collecting and spreading with `...`

In a pattern, `...name` collects what remains. When building a value, `...name` spreads those entries back out.

```text
change = words -> words |> {
    (0 = "say", ...rest) -> (0 = "tell", ...rest)
    ...other             -> other
}
```

For `"say tea now".split(" ")`, the first pattern takes key `0`. It collects keys `1` and `2` in `rest`, then spreads them beside the new key `0`. The result joins to `"tell tea now"`. For `"keep this".split(" ")`, the first pattern takes nothing. The remainder arm receives the entire original map as `other`.

What is written out wins over what comes from `...`, wherever it stands:

```semla
dearer = (...drink, .price = 40)
```

Two values after `...` can't share a label or a key, also not when it is written out too, since their order means nothing. The checker says so where the types show it. Two maps whose keys aren't known before stop the program if they share one, as `build` does. To let one map win over another, go through it with `fold` and `put`.

A remainder arm covers the complement of all ordinary value patterns, wherever it appears. The input is evaluated once. The name is local to that arm. Use bare `...` to discard the remainder. An ordinary `name ->` accepts every input, so it overlaps any specific arm. Failures still have their own arms.

The checker can narrow the binding. If `size` is `Small` or `Large`, then in `size |> { Small -> 20, ...other -> large_price(other) }`, only `Large` reaches `large_price`. See the runnable examples (`test/wasm/remainder`).

## Operators on your own types

The label that a type fills in can be a sign: `+`, `-`, `*`, `/`, `//`, `%` or `<`. `a + b` asks `a` for its `.+` and gives it `b`. The arms say which types it takes, and each arm gives its own type.

```text
Date: (
    .day -> Int

    .+ = (Int(days)) -> Date(.day = .day + days)

    .- = {
        Int(days)          -> Date(.day = .day - days)
        Date(.day = start) -> .day - start
    }
)
```

`party - today` is an `Int` and `party - 3` is a `Date`. A value without an arm is an error at the call, and so is `2 * tea`, since a number has no `.*` for `tea`. `a > b` asks `b < a`, `a <= b` is `not (b < a)` and `a >= b` is `not (a < b)`. So `.<` has to be able to fail, without a reason. `==` is the same for all values. An operator can't have an effect.

`Int(n)`, `Number(x)`, `String(s)` and `Bytes(b)` are patterns for any value of that type, everywhere a pattern can stand. `Int` alone gives it no name.

In the rows of a type, `This` is the type that a row ends up in. A type that takes the row in gets its own.

```text
Ranked: (
    .< -> This -> Int ?

    .larger = other -> if this < other then other else this
)

Money: (
    ...Ranked
    .kr -> Int

    .< = (Money(.kr = limit)) -> .kr < limit?
)
```

`This(...this, .kr = 5)` makes a value of that type. These examples run in `test/selfhost/operators`, `test/selfhost/this_type` and `test/selfhost/plain_patterns`. The definition store supports these forms. The formatter and interpreter still lack them. Whether a row fits what a taken-in type promises, such as `.< -> This -> Int ?`, only shows where the row is used.

## Answering an effect

Write `Ask!()` to perform a request that sends nothing. In an arm, parentheses hold the pattern for what was sent. To ignore it, write `Ask! ->`.

```text
Ask!: () -> Int
work = () -> Ask!() + 1

run = () -> work!() |> {
    result -> result * 2
    Ask!   -> 10
}
```

`run()` gives `22`. The arm supplies `10`, `work` resumes and returns `11`, and the result arm doubles it. An effect with an input takes a pattern, as in `Tell!(msg) -> Print!(msg)` or `Write!(.path = path, .text = text) -> Print!(text)`.

## Building it

For a [graph build](compiler/bootstrap.md#start-from-the-initial-save), install Node 27, npm, `xz` and `sha256sum`. The legacy document tools use OCaml 5.7 or 5.5, [opam](https://opam.ocaml.org) and GMP. Their Dune build uses Node with `node:sqlite`, `xz` and `sha256sum` to render the required library and test modules under `_build`.

```text
opam switch create semla ocaml-variants.5.7.0+trunk
opam install . --deps-only
dune build
dune test
dune exec semla -- run FILE
```

`dune install` puts `semla` where opam keeps its programs. A program that uses `net.Get!` also needs `curl`. A server that a program starts can only be reached from the same computer.

## The page

`web/` is a page where programs can be written and run, with this code compiled to wasm. It isn't a part of `dune build`, since it needs more:

- `js_of_ocaml` and `wasm_of_ocaml-compiler` 6.5 from opam
- OCaml 5.6 at the newest (`5.6.0~alpha1` works), since `ppxlib`, which `js_of_ocaml` needs, doesn't take 5.7 yet
- [Binaryen](https://github.com/WebAssembly/binaryen/releases). Version 133 works, 123 is too old for native effects
- `zarith_stubs_js` from [its repository](https://github.com/janestreet/zarith_stubs_js), since version 0.17 has nothing for wasm yet: `opam pin add zarith_stubs_js.v0.18.0 https://github.com/janestreet/zarith_stubs_js.git`

`dune build @web` then puts everything in `_build/default/web/`. A server has to send it, a file that is opened from the disk can't load wasm.

There are two builds. `native` uses stack switching in wasm, which Chrome only has when `chrome://flags/#enable-experimental-webassembly-stack-switching` is on. `cps` is for all others: Chrome 119, Firefox 122, Safari 18.2 and later. The page takes `native` where it can.

| File in `web/` | What it does |
| --- | --- |
| `web.ml` | what the page can ask for. Waiting for a line is an effect, so a program can stop there until the line comes |
| `worker.js` | runs that beside the page, so that a program without end can be stopped |
| `page.js`, `page.css`, `index.html` | the page |
| `pack.ml` | puts the examples from `test/` in one file |

A page has no network, no server and only the files that it shows. A call that others wait for gets a new stack every 200 calls, and at 30,000 (`native`) or 200,000 (`cps`) of them the program is stopped.

## Programs as wasm

`semla wasm FILE` turns a program into a wasm file that holds nothing but the program. It leaves as much as it can to wasm:

| In Semla | In wasm |
| --- | --- |
| a failure that leaves a function | an exception. Inside a function it is only a jump |
| an expression with effect arms | the call runs on a stack of its own, and waits there for each answer |
| an effect that the program doesn't answer | an import, such as `Print` from `terminal` |
| a call on the last line | a tail call, so it takes no room |
| choices and products | structs, which the garbage collector of the engine takes care of |
| maps | a balanced tree of structs, one for each row. `put`, `remove` and the like are written in Semla, in `lib/in_wasm/map`, and a program gets those that it uses |
| texts | the engine's own texts, `stringref`, with its instructions for them |
| what a type fills in | a function that gets the value first. One that several types take in is made once for each of them |
| a place from `New!` | a struct with one field that can change |
| `Bytes` | an array of bytes. A program that gives them to an effect also exports `bytes.len` and `bytes.at`, to read them |
| `Int` | 64 bits. Where that isn't enough the program stops, it never goes on with a wrong number |
| a number that isn't whole | two whole numbers, above and below the line, only in programs that have `/`, `to_number` or such a number |
| `{x:?}` | one text function for everything the program shows that way |

Not yet, and said with its place in the program: larger numbers, comparing maps, labels and keys in one value, a label of something deeper in a change, one label of values that have different types, and an effect as a function. The OCaml Wasm backend also lacks numbers that aren't whole, `/`, `to_number` and `{x:?}`, which the self-hosted compiler has. In the OCaml Wasm backend, a call handled by both effect and failure arms cannot contain a `?` that leaves the enclosing function. This backend also has limits on testing nominal unions and collecting the remaining fields of a product. The self-hosted compiler supports both in the narrowing program (`test/programs/narrowing`).

What a program needs is said when it is made. Two parts are still experiments:

- Texts need `stringref`, a proposal that only V8 has, behind `--wasm-stringref`. That is the engine of Chrome and Node.
- Stack switching is only needed for an expression with effect arms, and is behind `--wasm-wasmfx`.

Chrome 159 runs everything with `--js-flags="--wasm-wasmfx --wasm-stringref"`, and so do the first versions of Node 27 with both settings. Node 26 calls the first one `--experimental-wasm-stringref`, but stops with an error of its own when a program switches stacks.

`host/run.mjs` runs such a file in Node, and shows all that a program needs from outside. `host/check.sh` runs the programs in `test/wasm/`, the café (with whole prices) and others in Chrome, and compares what they print with what `semla run` prints.

### The compiler in Semla

The self-hosted compiler is where new language behavior and diagnostics are developed. The [codebase design](compiler/graph.md) gives the database ownership of definitions and revision history, with source text as an editable view. The [editor](compiler/program.md#build-a-saved-graph) checks and builds any save directly from its graph in Turso. The [standalone SQLite store](compiler/graph.md#try-a-stored-definition) can import a document or export a snapshot from an editor save. It can [rebuild the compiler and graph reader](compiler/bootstrap.md#rebuild-from-the-graph) from resolved definitions and pinned library graphs after the original documents have been removed. Stored builds [reuse checked calls](compiler/graph.md#reusing-a-checked-call) when their dependencies still agree. Append `--clean` to a stored build to force a fresh check. The source and stored paths share two kinds of edges. The checker asks which calls are valid for the given inputs. The linker asks which symbols an executable needs. The definition reader (`compiler/definitions`) handles all modules in the project checkpoint.

1. Load (`compiler/program`) parses the source, resolves imports and builds name tables. Check (`compiler/checked`) validates names and type declarations, then requires `main` and each `test_` entry point to take the empty product.
2. Type checking (`compiler/whole`) starts from those roots and works out result types, failures and effects. The same definition can be checked many times for different inputs. A type error stops compilation before any Wasm is written.
3. Link (`compiler/link`) starts from the checked `main`. Emit (`compiler/emit`) produces symbolic pieces one definition at a time. The linker assigns numbers and the writer (`compiler/write`) produces the Wasm module. Values share a representation, so a whole number is boxed in a struct.

#### Bootstrapping

A seed is a working version of the compiler. With one available, the following builds and checks the current compiler using Node 27, the host dependencies, `xz` and `sha256sum`. Set `NODE` if the executable has a different name. CI uses `27.0.0-alpha.0.5.0`.

```sh
npm ci --prefix host --ignore-scripts
host/itself.sh _build/bootstrap /path/to/semla.wasm
host/checking.sh _build/bootstrap
```

For later builds, `host/itself.sh _build/bootstrap` reuses the working compiler in that directory. An explicit seed takes precedence. Run `host/checking.sh _build/bootstrap --programs-only` for the diagnostic and runtime tests without rebuilding the tools. Add test modules under `test/selfhost` through the editor, then reference them from the suite.

For an empty directory without a seed, follow the [recovery guide](compiler/bootstrap.md#recover-a-seed). Local recovery and [CI](.github/workflows/test.yml) build the seed from the same pinned revisions. The resulting Wasm compiler reads today's sources.

The seed builds `semla.wasm`, which compiles the compiler again. Both new generations must produce a program that computes `fib(20) = 6765` and reject a type error without writing Wasm. The compiler can change instruction selection, layout and metadata freely. A failed rebuild leaves the previous compiler in place.

`host/checking.sh` exercises the error cases and builds the checker, graph viewer, linter, identity tool and codebase tool with the new compiler. `host/programs.sh _build/bootstrap/semla.wasm` runs the programs in Node and compares their output with [the recorded expectations](test/wasm-output.txt).

#### Formatting and linting Semla

- The OCaml formatter normalizes field tests, ignored payloads, spare parentheses around labels and effect arms that ignore their input. CI checks the compiler sources with it. A self-hosted formatter is still needed.
- The self-hosted linter (`compiler/lint`) checks for unnecessary `!`, `?`, fallbacks, tests and arms. It reports a rule once per occurrence, only if no checked use needs that code. The bootstrap suite runs it for the compiler and each tool. Lint findings fail that suite and leave the language's type rules unchanged.
- The self-hosted checker follows reachable calls from the selected entry points. Lint skips library internals. OCaml's `semla check` also tries to infer functions without a caller, which can produce different diagnostics. Its `wasm` command checks from `main`.

#### Inspecting the checked calls

Generate a temporary view of the published checkpoint so the tools can read its library. Give the path without `.semla` on one line. Only the last command needs Graphviz.

```sh
root=$PWD
out=$root/_build/bootstrap
work=$(mktemp -d)
host/documents.sh "$work/view"
cd "$work/view/compiler"
run_tool() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$out/$1.wasm"
}
echo compile | run_tool check
echo compile | run_tool lint
printf '../test/wasm/fib\nfib\n' | run_tool identity
echo ../test/wasm/effects | run_tool graph > "$out/effects.dot"
dot -Tsvg "$out/effects.dot" -o "$out/effects.svg"
cd "$root"
rm -r "$work"
```

Boxes mark the entry points. Each arrow is a call the checker followed. In this example, `deep(3)` leads to `deep(Int)`, which calls itself. Each node shows what comes back, how it can fail and which effects still need answers.

An open research question is [how a host could call exported Semla functions with typed arguments](compiler/embedding.md) while keeping `main()` as the standalone default.

[Functions with several arms](compiler/arms.md) explains the current syntax and compares it with the experiments in standalone arm functions and reverse application.

## How the OCaml tools are built

The OCaml implementation in `lib/` has these parts.

| File | What it does |
| --- | --- |
| `lexer.ml` | cuts the text into tokens and comments |
| `layout.ml` | finds the new lines that say the same as a comma, and brackets that aren't closed |
| `parser.ml` | builds the tree, one function for each rule of the grammar |
| `syntax.ml` | the tree. Every expression has a number, so later stages can keep what they find out in tables |
| `program.ml` | reads the imported files, and finds what every name means |
| `checker.ml` | works out all types, with the rule for each expression |
| `interpreter.ml` | runs the program |
| `to_wasm.ml` | turns a program into a wasm module instead |
| `wasm_text.ml` | everything about texts in wasm, the only file to change for an engine with other texts |
| `wasm_parts.ml`, `lib/in_wasm/map` | what wasm has no instruction for, such as `put` for a map. Only what a program uses gets in |
| `wasm.ml` | writes such a module as bytes |

| Beside them | |
| --- | --- |
| `format.ml` | the standard layout |
| `types.ml`, `state.ml` | what a type, a failure and an effect are, and what the checker has found so far |
| `fit.ml` | what fits where, what several types give together, and unknown types |
| `patterns.ml`, `cover.ml` | what patterns say about a value, and whether arms take every value once |
| `report.ml`, `origin.ml` | which errors are shown and where, and where a value of the wrong type was made |
| `show.ml`, `shown.ml` | types as text, and the types inside a program |
| `value.ml`, `number.ml` | what a program works with, and exact numbers of any size |
| `built_in.ml`, `library` modules | the functions that come with the language, in OCaml and in Semla |
| `world.ml`, `http.ml` | all that a program can reach with `!`. `bin/outside.ml` is the real terminal, files and network |
| `must.ml` | values that are always there, and the reason |
| `diagnostic.ml`, `color.ml` | errors as they are shown, and the colors in a terminal, the same as in VS Code |
| `tree.ml` | the tree as text |

A failure in a program is an exception in OCaml, and what it does outside is an OCaml effect. The interpreter handles values, failures and effects in separate groups of arms.

## The tests

Most tests are small programs in a text file, with what comes out under each of them. After a change on purpose, `dune promote` writes the files again. Read the changes: an error that got lost looks like any other line.

| File in `test/` | What it shows |
| --- | --- |
| `mistakes.txt` | the errors in small programs |
| `small.txt` | what small programs print |
| `wasm.txt` | how large some programs are as wasm, and what can't be made yet |
| `trees.txt`, `layout.txt`, `colors.txt` | how a program is read, formatted and colored |
| `types.txt` | whole programs with their types |
| `output.txt` | what the programs in `programs/` and the examples from the specification, `document/`, print in a made-up world |

`formatting.ml` changes spaces, line breaks and comments at random, and checks that the formatter keeps what a program means. `changes.ml` changes one word at a time, and compares the checker with what happens when the program runs. It only runs when asked, because a person has to read what it finds.

## The rules for the OCaml code

GitHub checks all of these on every push. The first three also stop `dune build` and `dune test`.

| Rule | Where |
| --- | --- |
| Every warning of the compiler is an error, besides a few that say nothing about a mistake | `dune` |
| Functions that can stop the program or do something else than it seems, such as `List.hd`, `Option.get`, `Hashtbl.find`, `failwith` and `==`, can't be used. `Must` takes a value that is always there, and says why | `strict/strict.mli`, `lib/must.mli` |
| Every file has an interface, besides four that are mostly types | `test/interfaces.ml` |
| The code is in the layout of `ocamlformat` | `.ocamlformat` |
| Nothing is exported that nothing uses, and [Zanuda](https://github.com/Kakadu/zanuda) finds nothing. The rules of Zanuda that are off are listed with the reason | `lint.sh` |

`dune fmt` puts everything in the right layout. The linters don't know the development version of OCaml yet, so they and `ocamlformat` get a compiler of their own:

```text
opam switch create semla-lint 5.5.2
opam install . --deps-only
opam install ocamlformat.0.30.0 zanuda dead_code_analyzer
opam exec -- dune fmt
opam exec -- ./lint.sh
```

The compiler on GitHub is built from OCaml's newest code once a day. So a check can fail because OCaml changed, and not this code.

## How types are shown

`semla types FILE` shows the file with a type after each name, call and field. In a terminal the program has colors and the types are dim, and elsewhere they stand in `«»`. Under each function is its whole type, worked out without looking at who calls it:

```text
Item: (.price -> Number)

cheap = items«: K -> A ?» -> items.pick((.value = item«: A», ...) -> item.price«: Number» < 50?)«: K -> A ?»
«cheap: (K -> A ?) -> K -> A ?»
«  where A has .price -> Number»
```

`A`, `B` and so on are types that the caller decides, `K` is a key, and `E` is what something unknown fails with. `String ? NetError ! net.Get` is written the same everywhere: what comes, how it can fail, and what it does outside. A `?` with nothing after it is a failure without a reason. A map that is written out has only its own keys, `{ "pie", "tea" } -> Int`, so asking for one of them can't fail. `..` in a type stands for what the checker didn't follow, and `! ..` depends on the function that is sent in.

## What the formatter does

It decides spaces and indentation, four spaces for each step in. What stands in `{ }` or `[ ]` is on one line or has a line for each part, and so do the `then` and `else` of an `if`, one step in. The `if` itself stays on the line of its `->` or `=`. In rows of one line next to each other in the same block, the same sign stands in a column. A row over several lines has an empty line around it. Brackets around one plain input go, `(line) -> ..`, and so do spare ones around labels, `f((.a = 1))`. Other line breaks, comments and single empty lines stay where they are.

A line that is longer than 60 signs is broken, first at the outermost place: `then` and `else`, after `->` or `=`, before `and` or `or`, between the parts in a bracket, or before the dot of a call. Texts and comments are never broken, so a line with a long text can still be longer. Both numbers are one line each in `format.ml`, `widest` and `step`.

## When a mistake shows

Before anything runs, `run`, `test` and `check` find all mistakes in names, types, arms, failures and effects. A program with such a mistake doesn't start.

The self-hosted compiler points to the opening brace of an arm group that covers only part of a declared type. If a call supplies a specific value outside the function’s domain, it points to that call. See [the missing case example](compiler/graph.md#where-a-missing-case-belongs).

The older OCaml tools can report a missing case at each call instead. They also show where an argument was made when that information is available.

Only when the program runs: an `assert` that isn't so, the same key twice in a map, a text that is split at nothing, calls without end, and a port or a status that is no such number.

## Not in the specification

| Answer | Where |
| --- | --- |
| An expression has at most one value remainder arm, named or bare | `checker.ml` |
| At most 4,096 combinations from independent unions within one product or effect pattern | `parser.ml`, `compiler/parser` |
| When a function that is worked out alone calls itself with other unknown types, up to 4 of those are followed | `different_open_calls` in `checker.ml` |
| Calls that wait for each other end with an error when they fill 80 MB. A call on the last line takes no memory | `start` in `interpreter.ml` |
| `{x:?}` writes the fields in alphabetical order | `write` in `value.ml` |

Not built: more than one open row in a type, as in `(...String -> Int ?, ...Int -> Int ?)`, and a type after `...` in a pattern. Both are refused, and the error says so.

Ranges such as `1..4`, raw text such as `r"C:\new"` and first-row patterns such as `(_ = x, ...rest)` remain on pause. General overlapping patterns such as `...Status(code) ->` and named failure remainders such as `...why? ->` remain experimental.
