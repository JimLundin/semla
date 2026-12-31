# A program is a database

A `.semla` file is a [Turso](https://github.com/tursodatabase/turso) database with a whole program. Turso is SQLite written anew, runs inside `host/semla` and needs no account. One save holds the resolved definitions, their names and the text you edit. Checking and building use the [semantic graph](graph.md) in this same database. A text edit, a rename and a removal each use the same history.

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
- `checked` remembers the last successful check of each module. It can be dropped and rebuilt.

For example, find the body of each definition as it was at save 1, together with the handles it calls or otherwise refers to.

```sql
SELECT m.name, v.name, v.definition, a.body, t.ordinal, t.target
FROM version v JOIN module m ON m.id = v.module
JOIN authored a ON a.definition = v.definition AND a.save = v.save
LEFT JOIN authored_target t ON t.definition = a.definition AND t.save = a.save
WHERE v.save <= 1 AND (v.until IS NULL OR v.until > 1)
ORDER BY v.definition, t.ordinal;
```

Format 1 editor databases upgrade to format 2 when opened. The old saves keep their numbers, comments and version intervals. Their first graph operation resolves the old presentation and captures the libraries available then. Old saves never recorded which installed libraries they used. Keep a copy before upgrading if you need the old editor. A damaged format 2 graph fails validation.

## What is missing

- Text and range links still preserve layout, local names and comments for editing. A rejected graph can ask the text checker for a matching diagnostic with a line and column. No result from that second check can authorize a build.
- Labels are text and have no links yet. Renaming a label, choice or module is still unsupported.
- A definition isn't put in the standard layout when saved. The formatter is still in OCaml.
- New edits still read the installed library where the program supplies no library module of its own. Historical graph builds have no such dependency.

## Moving in

`host/move-in.mjs` puts the text files of this repository into one new database, and refuses if one of them doesn't come back byte for byte. It is there for the move and goes away after it.

```sh
"$NODE" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/move-in.mjs semla.semla
```
