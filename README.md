# Rostfri

The Rostfri language, in OCaml: a parser, a formatter, a type checker and an interpreter.

This is version 1 of the language. The specification is [the baseline](https://claude.ai/artifact/9CEQFPZY6PtVXGjaTYuS54). What it doesn't say follows the older documents, [Rostfri, the whole language](https://claude.ai/artifact/MHKBNarM2FSoJVQ1R1sLxo) and [how types are worked out](https://claude.ai/artifact/Y5iPGpeHGRAR5DHtHPzSXc). Older forms are refused, with a word about what to write instead.

```text
from terminal import Print!

# What the café sells
Size: { Small, Large }

Drink: (
    .name -> String
    .size -> Size = Small

    .price = match .size {
        Small -> 20
        Large -> 27.5
    }
)

export main = () -> {
    tea = Drink(.name = "tea")
    Print!("{tea.name}: {tea.price} kr")
}
```

More are in `examples/`. Start with `rostfri run cafe.fri` in that folder, since it reads the text files there.

```text
rostfri run FILE                run a program
rostfri test FILES              run the functions whose name starts with `test_`
rostfri check FILES             say what is wrong, without running anything
rostfri types FILES             show a file with all types that were worked out
rostfri format [--check] FILES  put files in the standard layout, or only name those that aren't
rostfri tree FILES              show how a file is read
rostfri wasm FILE               make a wasm file of a program, and say what is in it
```

## Building it

It is written with the development version of OCaml, 5.7, and also works with 5.5. It needs [opam](https://opam.ocaml.org), and GMP for the exact numbers:

```text
opam switch create rostfri ocaml-variants.5.7.0+trunk
opam install . --deps-only
dune build
dune test
dune exec rostfri -- run FILE
```

`dune install` puts `rostfri` where opam keeps its programs. A program that uses `net.Get!` also needs `curl`. A server that a program starts can only be reached from the same computer.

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

`rostfri wasm FILE` turns a program into a wasm file that holds nothing but the program. It leaves as much as it can to wasm:

| In Rostfri | In wasm |
| --- | --- |
| a failure that leaves a function | an exception. Inside a function it is only a jump |
| `match` with arms for effects | the call runs on a stack of its own, and waits there for each answer |
| an effect that the program doesn't answer | an import, such as `Print` from `terminal` |
| a call on the last line | a tail call, so it takes no room |
| choices and products | structs, which the garbage collector of the engine takes care of |
| maps | a balanced tree of structs, one for each row. `put`, `remove` and the like are written in Rostfri, in `lib/in_wasm/map.fri`, and a program gets those that it uses |
| texts | the engine's own texts, `stringref`, with its instructions for them |
| what a type fills in | a function that gets the value first. One that several types take in is made once for each of them |
| a place from `New!` | a struct with one field that can change |
| `Bytes` | an array of bytes. A program that gives them to an effect also exports `bytes.len` and `bytes.at`, to read them |
| `Int` | 64 bits. Where that isn't enough the program stops, it never goes on with a wrong number |

Not yet, and said with its place in the program: numbers that aren't whole, larger numbers, `/`, `to_number`, `{x:?}`, comparing maps, labels and keys in one value, a label of something deeper in a change, one label of values that have different types, and an effect as a function. A `?` can only stand inside the call that a `match` answers effects for if the `match` has no arms for failures.

What a program needs is said when it is made. Two parts are still experiments:

- Texts need `stringref`, a proposal that only V8 has, behind `--wasm-stringref`. That is the engine of Chrome and Node.
- Stack switching is only needed for a `match` that answers effects, and is behind `--wasm-wasmfx`.

Chrome 159 runs everything with `--js-flags="--wasm-wasmfx --wasm-stringref"`, and so do the first versions of Node 27 with both settings. Node 26 calls the first one `--experimental-wasm-stringref`, but stops with an error of its own when a program switches stacks.

`host/run.mjs` runs such a file in Node, and shows all that a program needs from outside. `host/check.sh` runs the programs in `test/wasm/`, the café (with whole prices) and others in Chrome, and compares what they print with what `rostfri run` prints.

### The compiler in Rostfri

`compiler/` is the same compiler again, written in Rostfri: it reads a program and writes its wasm file. It compiles itself, and what comes out compiles itself to the same bytes. The one in OCaml is only needed to start with.

- It takes one definition at a time, and only that definition and the types and effects it names decide what comes out: `emit.fri` needs no worked out types and no numbers from the rest of the program. `link.fri` finds what `main` needs and gives out the numbers at the end. So what comes out for a definition could be kept until one of those changes.
- Every value has the same form in wasm, whatever its type, so a whole number is a struct of its own.
- No program becomes wasm without its check, the compiler itself included. `names.fri` and `rows.fri` check names and the rows of types. Then `whole.fri` works out the types, failures and effects from `main` and the tests. Write these entry points as functions with no inputs, as in `export main = () -> ..`.
- `checked.fri` gives the linker the checked program and its graph of calls. The linker starts at the checked `main`. The tests are checked too, but only what the program needs goes into its wasm file.
- It doesn't look at functions that nobody calls, and doesn't say yet when a `?` or an `or` isn't needed. `rostfri check` does.

#### Bootstrapping

After installing the OCaml dependencies, run these from the project root with Node 27 on the path. Set `NODE` to the executable if it has another name. CI uses `27.0.0-alpha.0.5.0`.

```sh
opam exec -- host/itself.sh _build/bootstrap
host/checking.sh _build/bootstrap
host/programs.sh _build/bootstrap/rostfri.wasm
```

The first command uses OCaml to make `by-ocaml.wasm`. That compiler makes `rostfri.wasm`, which compiles the same sources again. The last two files must agree byte for byte. The second command checks that both compilers refuse bad programs without writing wasm, then builds `check.wasm` and `graph.wasm` with `rostfri.wasm`. The third compares what the compiled programs print with what `rostfri run` prints.

#### Inspecting the checked calls

Run the tools from `compiler/` so they can read `library/`. Give the path without `.fri` on one line. The graph is in Graphviz's DOT format. Only the last command needs Graphviz.

```sh
cd compiler
out=../_build/bootstrap
run_tool() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref ../host/run.mjs "$out/$1.wasm"
}
echo compile | run_tool check
echo ../test/wasm/effects | run_tool graph > "$out/effects.dot"
dot -Tsvg "$out/effects.dot" -o "$out/effects.svg"
```

Boxes mark the entry points. Each arrow is a call the checker followed. In this example, `deep(3)` leads to `deep(Int)`, which calls itself. Each node shows what comes back, how it can fail and which effects still need answers. See [the graph and definition identity](compiler/graph.md) for what can be reused across builds.

An open research question is [how a host could call exported Rostfri functions with typed arguments](compiler/embedding.md) while keeping `main()` as the standalone default.

## How it is built

A program goes through these files in `lib/`, from top to bottom:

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
| `wasm_parts.ml`, `in_wasm/map.fri` | what wasm has no instruction for, such as `put` for a map. Only what a program uses gets in |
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
| `built_in.ml`, `library/*.fri` | the functions that come with the language, in OCaml and in Rostfri |
| `world.ml`, `http.ml` | all that a program can reach with `!`. `bin/outside.ml` is the real terminal, files and network |
| `must.ml` | values that are always there, and the reason |
| `diagnostic.ml`, `color.ml` | errors as they are shown, and the colors in a terminal, the same as in VS Code |
| `tree.ml` | the tree as text |

A failure in a program is an exception in OCaml, and what it does outside is an OCaml effect. So a `match` with arms for values, failures and effects is one `match` in `interpreter.ml`.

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
opam switch create rostfri-lint 5.5.2
opam install . --deps-only
opam install ocamlformat.0.30.0 zanuda dead_code_analyzer
opam exec -- dune fmt
opam exec -- ./lint.sh
```

The compiler on GitHub is built from OCaml's newest code once a day. So a check can fail because OCaml changed, and not this code.

## How types are shown

`rostfri types FILE` shows the file with a type after each name, call and field. In a terminal the program has colors and the types are dim, and elsewhere they stand in `«»`. Under each function is its whole type, worked out without looking at who calls it:

```text
Item: (.price -> Number)

cheap = items«: K -> A ?» -> items.pick((_, item«: A») -> item.price«: Number» < 50?)«: K -> A ?»
«cheap: (K -> A ?) -> K -> A ?»
«  where A has .price -> Number»
```

`A`, `B` and so on are types that the caller decides, `K` is a key, and `E` is what something unknown fails with. `String ? NetError ! net.Get` is written the same everywhere: what comes, how it can fail, and what it does outside. A `?` with nothing after it is a failure without a reason. A map that is written out has only its own keys, `{ "pie", "tea" } -> Int`, so asking for one of them can't fail. `..` in a type stands for what the checker didn't follow, and `! ..` depends on the function that is sent in.

## What the formatter does

It decides spaces and indentation, four spaces for each step in. What stands in `{ }` is on one line or has a line for each part, and so do the `then` and `else` of an `if`, one step in. The `if` itself stays on the line of its `->` or `=`. In rows of one line next to each other in the same block, the same sign stands in a column. A row over several lines has an empty line around it. Brackets around one plain input go, `(line) -> ..`. Other line breaks, comments and single empty lines stay where they are.

A line that is longer than 60 signs is broken, first at the outermost place: `then` and `else`, after `->` or `=`, before `and` or `or`, between the parts in a bracket, or before the dot of a call. Texts and comments are never broken, so a line with a long text can still be longer. Both numbers are one line each in `format.ml`, `widest` and `step`.

## When a mistake shows

Before anything runs, `run`, `test` and `check` find all mistakes in names, types, arms, failures and effects. A program with such a mistake doesn't start.

An error is shown in the function that is called, together with the call that led there. If a function has no arm for what it gets, the error is at the call. If that function works for other calls, or belongs to the library, the error is shown at the call instead. When the value was made in another place, that is shown too.

Only when the program runs: an `assert` that isn't so, the same key twice in a map, a text that is split at nothing, calls without end, and a port or a status that is no such number.

## Not in the specification

| Answer | Where |
| --- | --- |
| Two arms with `...` that can take the same value are an error | `cover.ml` |
| When a function that is worked out alone calls itself with other unknown types, up to 4 of those are followed | `different_open_calls` in `checker.ml` |
| Calls that wait for each other end with an error when they fill 80 MB. A call on the last line takes no memory | `start` in `interpreter.ml` |
| `{x:?}` writes the fields in alphabetical order | `write` in `value.ml` |

Not built: more than one open row in a type, as in `(...String -> Int ?, ...Int -> Int ?)`, and a type after `...` in a pattern. Both are refused, and the error says so.

On pause, and refused with a word about what to write instead: ranges, `1..4`; texts where `\` and `{` are plain, `r"C:\new"`; the first row in a pattern, `(_ = x, ...rest) ->`; and arms that may overlap others, `...x ->`. They worked, and one commit took them out, "Four forms on pause", so that they are easy to bring back.
