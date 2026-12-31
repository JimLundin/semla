# A program is a database

A `.semla` file is a [Turso](https://github.com/tursodatabase/turso) database with a whole program. Turso is SQLite written anew, runs inside `host/semla` and needs no account. The database holds definitions that point to each other, with every version they have had. Text is how you read and write a definition. It isn't kept in files.

Until the sources in this repository have moved, `.semla` is also the ending of the text files that they are in.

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

## What is stored

[The schema](../host/program.sql) has six tables that matter.

- `definition` is a number that stays the same when the definition changes or gets another name.
- `version` is what a definition was from one save to another: its module, name and text, with comments. Nothing is overwritten, so `show shop.semla prices.price@1` gives the first version.
- `link` says what a name in the text stands for: a definition, a choice of one, or a module. A definition is read with the names of today, so `rename` saves one definition and all others follow.
- `save` has a time, who and why.
- `comment` has what was said about a definition, and at which save it was read.
- `checked` remembers which programs have passed the type checker, and can be thrown away.

[The compiler](places.semla) finds the definitions and the links. [The host](../host/program.mjs) keeps them, since a program in Semla can't reach SQLite. The compiler reads a module from the database where it otherwise reads a file, so it takes the whole language.

## Build a saved graph

After `host/checking.sh _build/bootstrap`, the example above can be built from a [resolved graph](graph.md).

```sh
host/codebase shop.db import-program shop shop.semla shop@1
host/codebase shop.db import-program price shop.semla prices.price
host/codebase shop.db show price
host/codebase shop.db build shop shop.wasm
host/codebase shop.db calls shop
```

The two databases have independent histories. `shop@1` means the `main` of module `shop` at editor save 1. A stamp from `show` such as `shop@1-3f9a01` also checks the save key. Omit the suffix for the latest save. `prices.price` selects one definition. Each import publishes a graph revision and prints its number, name and snapshot ID.

The importer opens a local program read-only and reads the definitions and links in a single transaction. It renders the requested modules in memory using the names at that save. It uses library modules in the program first and takes any missing library modules from the installed compiler. The resolved graph includes those libraries. Historical builds work after the editor database and the installed library are removed. Keep the editor database to continue editing.

## What is missing

- Labels are text and not links, since only the types say whose `.size` it is. So a label can't be renamed, and neither can a choice or a module.
- The editor still stores text with links. Publishing a graph is explicit, and changes to the graph do not flow back into the editor.
- `check` starts from the beginning for each program. The compiler takes about a minute.
- A definition isn't put in the standard layout when it is saved. The formatter is still in OCaml.
- The library that comes with the compiler is read from its files, unless the database has modules of its own in `library/`.

## Moving in

`host/move-in.mjs` puts the text files of this repository into one new database, and refuses if one of them doesn't come back byte for byte. It is there for the move and goes away after it.

```sh
"$NODE" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/move-in.mjs semla.semla
```
