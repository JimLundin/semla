# Bootstrapping Semla

The normal build runs in Node 27. CI uses `27.0.0-alpha.0.5.0`. This version provides the Wasm stack switching and stringref flags used by the compiler. Set `NODE` if the executable is named something other than `node`. Run these commands from the project root.

```sh
host/itself.sh _build/bootstrap /path/to/semla.wasm
npm ci --prefix host --ignore-scripts
host/checking.sh _build/bootstrap
host/programs.sh _build/bootstrap/semla.wasm
host/programs.sh --graph _build/bootstrap/codebase.wasm
```

Run `host/itself.sh _build/bootstrap` again to use the compiler in that directory as its own seed. An explicit seed takes precedence. The seed builds the compiler, which then builds itself. Both new compilers must produce a program that prints `6765` for `fib(20)` and refuse a type error without writing Wasm. The first of the two becomes `_build/bootstrap/semla.wasm` after both pass. A failed rebuild leaves the previous compiler in place.

`host/checking.sh` tests diagnostics and builds and exercises the checker, graph viewer, linter, definition identity tool and [SQLite codebase tool](graph.md#try-a-stored-definition). Add new syntax cases to this suite. `host/programs.sh` runs the Wasm programs and checks what they print. With `--graph` it imports each program into SQLite and runs the same checks on a build from the stored nodes. [CI](../.github/workflows/test.yml) runs both paths. When the agreed runtime behavior changes, update [the expected output](../test/wasm-output.txt).

## Rebuild from the graph

After `host/checking.sh` has produced `codebase.wasm`, run the following from the project root. Use a fresh output directory for the generated database and tools.

```sh
out=$(mktemp -d "$PWD/_build/graph.XXXXXX")
host/graph-bootstrap.sh "$out" _build/bootstrap/codebase.wasm
SEMLA_CODEBASE="$out/graph-codebase.wasm" host/codebase "$out/graph-bootstrap.db" list
```

The [script](../host/graph-bootstrap.sh) copies the documents to a temporary directory and imports the compiler, the graph reader, Fibonacci and an ill-typed program. It deletes those copies, including the runtime and standard library. The seed reader builds a new reader from SQLite. That reader checks and builds revision 1 of the compiler and builds Fibonacci. The test checks the result and the location of the type error. It then exercises the resulting compiler's document frontend separately.

Keep `graph-bootstrap.db` and `graph-codebase.wasm` together to rebuild without the documents. A compatible Node host is still required. The normal document bootstrap remains available for recovering a seed and importing changes.

## Recover a seed

A clean checkout can recover a seed from pinned Git revisions. `host/seed.sh` builds the OCaml compiler of the first revision, which compiles the Semla sources of that revision. The compiler this gives then builds the compiler of the next revision in the list `steps`, and so on. The last one reads the sources of today. The script fetches a commit if it is missing in a shallow clone, and needs Node 27 as well as OCaml.

```sh
opam switch create semla-recovery 5.5.2
opam install --switch=semla-recovery dune.3.24.2 zarith.1.14
opam exec --switch=semla-recovery -- host/seed.sh _build/seed/semla.wasm
host/itself.sh _build/bootstrap _build/seed/semla.wasm
```

If the output directory is empty and no seed was supplied, `host/itself.sh` uses the same recovery script. Run it in the opam switch in that case. CI caches the recovered seed and installs the recovery tools on a cache miss.

Before the compiler's source adopts new syntax, commit a revision that the last compiler in the list can build and that accepts the new syntax. Add that revision to `steps`. Remove the old syntax in a later commit. A fresh checkout can then still reach the current compiler. Commit `b4d8cf7` is such a step: it passes one input everywhere and reads both the older sources and those of today. Commit `b1e4ac6` is the next one: its own sources still end in `.fri`, the ending from when the language was called Rostfri, and it reads files that end in `.semla`.

## Inspect source

The compiler can build token and tree inspection tools. They print their view of a file named `source.txt` in the current directory. To inspect `test/wasm/fib.semla` in a scratch directory under the build output, run these commands from the project root.

```sh
root=$PWD
work=$(mktemp -d "$root/_build/bootstrap/inspect.XXXXXX")
(
    cd "$work"
    ln -s "$root/compiler/library" library
    cp "$root/test/wasm/fib.semla" source.txt
    run() {
        "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
    }
    for tool in tokens tree; do
        printf '%s\n' "$root/compiler/$tool" | run "$root/_build/bootstrap/semla.wasm"
        run "$tool.wasm"
    done
)
rm -rf "$work"
```

## Remaining OCaml callers

- The CLI and web worker use the OCaml formatter. A self-hosted formatter needs to preserve program meaning and comments, produce stable layout on repeated runs, and support the new syntax. CI checks that the compiler sources are in the layout of the OCaml formatter.
- The CLI interpreter provides exact rational arithmetic, runs named tests, and supports input, files, HTTP clients and servers. The Wasm runner covers a subset of those operations today. Replace the interpreter and its tests once the supported commands and world operations have equivalent behavior.
- The OCaml checker infers functions that have no concrete caller. Its diagnostics, colored source and type display are used by the CLI and web worker. The self-hosted checker describes reachable calls, and the codebase tool also shows [structural contracts](graph.md#inspect-a-structural-contract) for eligible definitions without callers. Remove the OCaml checker when those users have an equivalent way to inspect their programs.
- The OCaml Wasm command, its snapshots and `host/check.sh` cover the legacy backend. Keep them while the published CLI uses that backend. A self-hosted replacement needs a CLI contract for output files and diagnostics, with runtime checks for the supported targets.
- The page builds both native-effects and CPS workers with `wasm_of_ocaml`. The workers provide diagnostics, highlighting, formatting, interactive input and virtual files. Replace them when those behaviors and the supported browser range have a working replacement. The web build also needs a replacement for the example packer in `web/pack.ml`.
- The standard library sources in `lib/library/` are shared with the self-hosted compiler through links in `compiler/library/`. Keep the sources available when removing the OCaml library.
- A cache miss still needs the pinned OCaml recovery toolchain. Retire that toolchain from the build once CI can bootstrap an empty checkout from a versioned, verified seed without it.
