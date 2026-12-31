# Bootstrapping Semla

The compiler runs in Node 27. CI uses `27.0.0-alpha.0.5.0`. This version provides the Wasm stack switching and stringref flags used by the compiler. Set `NODE` if the executable is named something other than `node`. Run these commands from the project root.

## Start from the initial save

To join an existing program, use [its address](program.md#one-program-that-everybody-works-on). To recover later saves, use a backup of that program. The [bundled checkpoint](../host/initial/CHECKSUMS) is a [reviewed publication](program.md#publish-a-checkpoint) from the editor. Its only save is numbered 1. Use `host/project history` to see the shared history.

```sh
export NODE=node27
npm ci --prefix host --ignore-scripts
host/start.sh "$HOME/semla-initial"
export SEMLA_TOOLS="$HOME/semla-initial/tools"
db="$HOME/semla-initial/program.semla"
host/semla show "$db" compiler/compile.main
host/semla run "$db" test/wasm/fib
```

On Linux with `xz` and `sha256sum`, this verifies the compressed database and the Wasm reader, then restores a new program. The reader builds its successor from the graph. That successor builds the compiler, checker, linter, graph, identity, places, tree and token tools. They all use the same save, including its pinned libraries. Each build checks the complete projection with no cached answers before linking. The file `tools/save` appears only after every tool builds. The last command prints `6765`. This path works without a Semla source tree, Git history or OCaml.

## Back up and recover a shared program

From a working installation, choose a new directory. The backup command prints the SHA-256 digest of its manifest. Record that digest separately and keep an independent copy of the backup on another disk.

```sh
host/backup.sh http://127.0.0.1:4040 "$SEMLA_TOOLS/codebase.wasm" backup
```

A closed database path works in place of the address. The directory contains the database with every save, the matching reader seed, the host, Node and its native database binding. Use a machine with a compatible OS and architecture. Keep the entire directory private. To recover from a trusted backup, set `digest` to the recorded value and run

```sh
backup/host/recover.sh "$digest" restored
export NODE="$PWD/backup/node"
export SEMLA_TOOLS="$PWD/restored/tools"
backup/host/semla run restored/program.semla test/wasm/fib
```

Supply an earlier save as the final argument to `recover.sh` if the latest compiler is broken. Recovery appends a [restore](program.md#restore-an-earlier-save) in the new copy. The original backup remains intact. Use the restored tools only after the command succeeds.

To test a project backup on Linux, install Bubblewrap and run

```sh
host/rehearse.sh backup "$digest" scratch
```

The host sees only the read-only backup, system binaries and libraries, and scratch space. It has no network, checkout, installed Semla library or home directory. After recovery it edits the compiler in a disposable copy, builds it, runs Fibonacci with both compiler versions, tests that each refuses a type error without writing Wasm, and restores the original body while preserving both earlier saves. It also builds and runs every program in the saved runtime suite and compares the results with the saved output. The edit probe depends on the current entry point in `compiler/compile.main`.

## Test the document frontend

The document build exercises parsing and the historical seed chain. These commands use a temporary rendering of the verified checkpoint. To test a particular shared save, run them in a [generated view](program.md#generate-a-document-view) and supply an explicit seed.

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

Keep `graph-bootstrap.db` and `graph-codebase.wasm` together to rebuild without the documents. A compatible Node host is still required. This standalone export tests one graph at a time. Use the shared program backup above to preserve editor history and the whole project.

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
    "$root/host/documents.sh" view
    ln -s "$work/view/compiler/library" library
    cp view/test/wasm/fib.semla source.txt
    run() {
        "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
    }
    for tool in tokens tree; do
        printf '%s\n' "$work/view/compiler/$tool" | run "$root/_build/bootstrap/semla.wasm"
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
- Dune uses a temporary presentation of the library from the checkpoint. The editor stores the library modules once.
- CI still tests the historical seed chain on a cache miss. CI independently rebuilds the toolchain from the graph and tests recovery without OCaml.
