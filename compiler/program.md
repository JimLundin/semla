# A program is a database

A `.semla` file is a [Turso](https://github.com/tursodatabase/turso) database with a whole program. Turso is SQLite written anew, runs inside `host/semla` and needs no account. One save holds the resolved definitions, their names and the text you edit. Checking and building use the [semantic graph](graph.md) in this same database. A text edit, a rename and a removal each use the same history.

The [initial save](bootstrap.md#start-from-the-initial-save) contains all the Semla modules of this project. It is a fixed copy, and later changes to the files aren't in it. Until everybody works on one shared program, change the text files in this repository. After that, work on the shared program through its address. A change to a file in a checkout never updates a running program.

## Connect to a shared editor

The tracked Semla files are authoritative until every agent can reach the same program. The editor is available for collaborative work now. Its saves and the files in a checkout do not update one another. Bring any project changes made in the editor back to the tracked files for review and run the usual checks there.

`host/project` always talks to a running editor. On the editor host the default address is `http://127.0.0.1:4040`. For an authorized connection elsewhere, set `SEMLA_EDITOR` to the editor address, for example a local SSH port forward. If you cannot connect, continue working on the tracked files and coordinate any outstanding editor changes.

```sh
host/project history
host/project show compiler/compile.main
host/project users compiler/compile.main
host/project run test/wasm/fib
```

Remote reads, saves and server-side checks need Node alone. Running Wasm locally needs [Node 27](bootstrap.md). A lost connection never creates a local program. After an interrupted save, check history before retrying.

To edit, keep the original `--- MODULE @SAVE` header from `show`. Send related definitions together through `host/project set --who NAME --why "reason"` on standard input. If another writer changed the same definition, reconcile the draft with a fresh `show`. A Git branch does not isolate editor saves.

## Work on a program

[Build the compiler](bootstrap.md), then its tools with `host/tools.sh`. Set `NODE` to Node 27. `npm ci --prefix host --ignore-scripts` gets Turso.

```sh
host/semla new shop.semla
host/semla set shop.semla --who ann <<'EOF'
--- prices
export Size: { Small, Large }

# in kronor
export price = { Small -> 20, Large -> 27 }

--- shop
import prices
from prices import Large
from terminal import Print!

export main = () -> Print!("{prices.price(Large)} kr")
EOF
host/semla run shop.semla shop
host/semla show shop.semla prices.price
```

The last command prints this, with the save that it was read at.

```text
--- prices @1
# in kronor
export price = { Small -> 20, Large -> 27 }
```

Change the text and give it to `set` with that first line. A text can hold definitions of several modules, and they are saved together or not at all. `host/semla` without anything after it lists the other commands.

## What a save does

- **It is refused if a definition in it has changed since it was read.** The answer names the save that came between, and shows the definition as it reads now. Definitions that aren't in the text don't matter, so two writers only meet when they change the same one.
- If something that it uses has changed since, the save goes in and says so.
- Each name has to mean something, also in the modules that use what is saved. A choice that others name can't disappear.
- A save that would give an unchanged definition another meaning is refused.
- New imports are added to those that are there. An import that nothing uses goes away.
- The compiler returns the editor links and the resolved bodies from the same parse. The host commits both together, including the libraries the compiler read. A missing body or a failed write rolls back the save.
- Types aren't checked by a save. `check` does that, for all programs that have changed since they last passed, and nothing runs without it.

## Say something about a definition

```sh
host/semla comment shop.semla prices.price 'Is VAT in it?' --who ann
host/semla show shop.semla prices.price
host/semla answer shop.semla 1 'Yes, since the last save.' --who ben --settled
```

`show` puts open comments above the definition, each on a line that begins with `>> `, and `set` skips those lines. So whoever reads a definition to change it sees what others say about it. A comment follows its definition when it gets another name. `host/semla comments shop.semla` lists all open ones.

## One program that everybody works on

Only one process can have the file open. For several to work on it at once, start one that lets them:

```sh
host/semla serve shop.semla --copies ~/copies
# prints http://localhost:4040
host/semla show http://localhost:4040 prices.price
```

- The address goes where the file's name would be, and all commands work the same.
- Open the address in a browser to read the program and comment on it. Tap a name to go to what it stands for.
- A save is worked out while others read and save. It goes in only if nobody saved in between, all or nothing. If somebody did, it is worked out again from what is there now. That goes by itself, unless they changed the same definition.
- The compiler runs in processes of its own, and `run` runs the program where the command was given.
- With `--copies` it keeps copies of the whole program in a folder: at most one every ten minutes, when something is new. It keeps the newest 50, and the last of each day. Turso isn't at version 1.0 yet, so have them on another disk.
- It can only be reached from the same machine. To let others in, start it with a `SEMLA_TOKEN` of 20 characters or more. They need the same token, and it isn't encrypted on the way, so use it inside a private network only.

`host/semla copy` puts all of it with its history in a new file, also from an address. Use that and not `cp` while somebody works on it, since what is newest is in a second file next to it, `shop.semla-wal`. A copy is a program like any other. To go back to one, give it a name that isn't used yet.

## Restore an earlier save

Read the history first. To bring back save 3 when the latest is 8, run

```sh
host/semla history shop.semla
host/semla restore shop.semla 3 8 --who ann --why "return to the last working compiler"
```

This adds save 9. All eight older saves and the comments remain. The operation restores the whole program, including removed definitions, renames, references, presentation and library versions. It copies the changed versions and reuses their stored bodies. It needs no working compiler. If someone saved after 8, the operation fails without changing anything. To bring back the intervening edits, use `host/semla restore shop.semla 8 9`.

Take a [recovery backup](bootstrap.md#back-up-and-recover-a-shared-program) before replacing a shared program. Recover into a new directory and test the result there.

## Build a saved graph

The first save in the example above is enough to run these commands.

```sh
host/semla graph shop.semla prices.price@1
host/semla check shop.semla shop@1
host/semla calls shop.semla shop@1
host/semla contracts shop.semla prices.price@1
host/semla build shop.semla shop@1 shop.wasm
host/semla run shop.semla shop@1
```

The last command prints `27 kr`. Omit `@1` for the latest save. All of these commands also take the address of a running editor. The server keeps the database open and passes the selected nodes to a compiler worker. No command here adds a save.

`graph` shows the graph ID and the numbered definitions reachable from the selected root. `contracts` shows the [structural contracts](graph.md#inspect-a-structural-contract) the compiler can infer without callers. `calls` shows concrete signatures after a successful check or build. Checking a module covers `main`, its `test_` functions and the type declarations in the modules it imports. Tests are never run as part of the build. They can block a build even if the graph rooted at `main` has stayed the same.

## What is stored

The [editor tables](../host/program.sql), [resolved bodies](../host/authored.sql), [graph](../host/codebase.sql) and [inferred contracts](../host/contracts.sql) share one Turso connection.

- `handle` gives a definition its stable number. `version` gives the name, module, export status and editable presentation from one save until the next change to that handle. `link` connects ranges in that presentation to handles and modules. `comment` follows its handle through a rename.
- `authored` points from each non-import version to a shared expression. `authored_target` gives the stable handle for each reference in that body. Following a handle selects the version active at the requested save. Changing a helper therefore needs no new version of its callers. The digest of a body and its handles is local to the program.
- `saved_library` pins the library graphs for each save. `library_import` marks explicit dependencies. The compiler also names the runtime modules every program needs. `graph_save` records the manifest digest.
- `saved_root` indexes the canonical graph derived for a selected handle at a save. Its graph ID covers all reachable bodies, the relationships between them and the pinned libraries. It is independent of editor numbers. The compiler can reuse the same graph after a rename. Type facts and checked calls refer to that graph. A build validates dependencies before [reusing a call](graph.md#reusing-a-checked-call).
- `saved_type` maps a graph slot to the handle that supplies a type name in the chosen view. The editor can display a new name while keeping the same graph ID.
- `checked` records the last successful check of each module. A full repository import also records the runtime cases, external inputs and expected output in `runtime_suite`. Those expectations describe the migration baseline. They stay fixed across edits.

The checked calls, occurrences, reads, queries, contracts and their applications can be derived again. So can `checked`, `saved_type` and `saved_root`. Invalidate the associated roots with their derived records so that contracts and names are recomputed. Keep the expression and operand tables and the graphs reachable from every saved library. They can be shared by checks **and** authored definitions. There is no garbage collector yet. `copy` includes the entire history and its caches.

For example, find the body of each definition as it was at save 1, together with the handles it calls or otherwise refers to.

```sql
SELECT m.name, v.name, v.definition, a.body, t.ordinal, t.target
FROM version v JOIN module m ON m.id = v.module
JOIN authored a ON a.definition = v.definition AND a.save = v.save
LEFT JOIN authored_target t ON t.definition = a.definition AND t.save = a.save
WHERE v.save <= 1 AND (v.until IS NULL OR v.until > 1)
ORDER BY v.definition, t.ordinal;
```

The editor requires format 2. It refuses a format 1 trial file without upgrading it. Open such a file with its original editor to export its definitions. That format did not record the library versions it used.

## What is missing

- Text and range links still preserve layout, local names and comments for editing. After rejection the compiler can check the presentation at the same save for a diagnostic with names, line and column. No result from that second check can authorize a build.
- Labels are text and have no links yet. Renaming a label, choice or module is still unsupported.
- A definition isn't put in the standard layout when saved. The formatter is still in OCaml.
- For programs missing a library module, new edits can still read the installed library. The project database includes its own libraries. Historical graph builds have no such dependency.

## Generate a document view

For tools that expect a directory tree, take a closed copy and present one save in a new directory. Omit the save number to read the latest version in that copy.

```sh
host/semla copy http://127.0.0.1:4040 snapshot.semla
"$NODE" host/present.mjs snapshot.semla view 1
```

This uses the saved spelling, spacing, comments and links. It recreates the shared library links for the legacy tools. For edits, use `show` and `set` against the shared address so a concurrent change can be detected.

To run the document tests, `host/view.sh` combines all the Semla modules from one save with the other tracked files from the current working tree. It accepts an address or closed database and an optional save number. Run it in a Git checkout. Choose a new directory outside the checkout.

```sh
host/project view ../semla-view 1
cd ../semla-view
dune build @fmt @runtest web/examples.json
```

The view is disposable. It carries no save history and has no connection back to the editor. To transfer a change, compare views of the saves immediately before and after your edit. For example, from the checkout root, run

```sh
host/project view ../before 1
host/project view ../after 2
diff -ru ../before/compiler ../after/compiler
```

Review the changed definitions and apply them to the current tracked files. Preserve changes others made in the checkout. An editor save can also move helpers or remove unused imports.

## Export a single save

`host/project checkpoint SAVE NEW_DIRECTORY` exports an explicitly selected save for inspection or a separate [graph build](bootstrap.md#start-from-the-initial-save). Install the host dependencies with `npm ci --prefix host --ignore-scripts` first. This reads a closed copy and builds a fresh database with one save, using the original definition handles, references and pinned library. The output directory contains the compressed database, a copy of the bundled reader seed and checksums. It leaves the checkout and the editor unchanged.

The export excludes prior versions, author names, save messages, editor discussions and cached checks. It includes **every active module**, source comments and any saved runtime fixtures. Keep it private until reviewed. For a complete history use a [backup](bootstrap.md#back-up-and-recover-a-shared-program).

## How the initial save was made

The one-time importer reads a checkout from its root, with the tools in `SEMLA_TOOLS`. Use a destination outside the checkout.

```sh
"$NODE" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/move-in.mjs /path/to/new/program.semla
```

It accounts for every tracked Semla path, including the library links, and refuses unexpected untracked sources. A failed parse, unresolved name, missing body, changed inventory or changed presentation prevents publication. The original presentations must survive that transfer exactly. Compiler verification checks behavior, including type errors and their locations. Wasm bytes can differ.

Save 1 contains 194 modules, 3,316 definitions, 528 imports, ten pinned libraries and 84 runtime cases. Nine library links account for the difference between 194 modules and 203 paths. The initial checkpoint contains only this public import. Keep later saves, comments, copies and offline backups outside the repository.
