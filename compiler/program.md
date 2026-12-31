# A program is a database

A `.semla` file is a SQLite database with a whole program. The same tables can be in one database at [Turso](https://turso.tech), which is SQLite far away, so that everybody works on the same program. It holds definitions that point to each other, with every version they have had. Text is how you read and write a definition. It isn't kept in files.

Until the sources in this repository have moved, `.semla` is also the ending of the text files that they are in.

## Work on a program

[Build the compiler](bootstrap.md), then its tools with `host/tools.sh`. Set `NODE` to Node 27.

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

Write the address of a database at Turso where the file's name would be, and put a token for it in `SEMLA_TOKEN`. `SEMLA_WHO` can hold the name to save with.

```sh
export SEMLA_TOKEN=...
host/semla new libsql://shop-ann.turso.io
host/semla show libsql://shop-ann.turso.io prices.price
```

- There is only one program, and no copies to join. Each command first fetches what was saved since the last one, into a copy for reading in `~/.cache/semla`. It can be thrown away.
- A save is worked out here and goes in only if nobody saved in between, all or nothing. If somebody did, it is worked out again from what is there now. That goes by itself, unless they changed the same definition.
- If the answer to a save gets lost, the command looks whether it went in, so nothing is saved twice.
- `host/semla copy libsql://shop-ann.turso.io safe.semla` keeps the whole program with its history in a file, and `copy safe.semla libsql://..` puts it in an empty database. Turso itself only goes back one day on its free plan, so make a copy regularly.
- The token is never printed or stored. It is only sent over HTTPS.

`host/turso-test.sh` tries this with a stand-in for Turso on this machine.

## What is stored

[The schema](../host/program.sql) has six tables that matter.

- `definition` is a number that stays the same when the definition changes or gets another name.
- `version` is what a definition was from one save to another: its module, name and text, with comments. Nothing is overwritten, so `show shop.semla prices.price@1` gives the first version.
- `link` says what a name in the text stands for: a definition, a choice of one, or a module. A definition is read with the names of today, so `rename` saves one definition and all others follow.
- `save` has a time, who and why.
- `comment` has what was said about a definition, and at which save it was read.
- `checked` remembers which programs have passed the type checker, and can be thrown away.

[The compiler](places.semla) finds the definitions and the links. [The host](../host/program.mjs) keeps them, since a program in Semla can't reach SQLite. The compiler reads a module from the database where it otherwise reads a file, so it takes the whole language.

## What is missing

- Labels are text and not links, since only the types say whose `.size` it is. So a label can't be renamed, and neither can a choice or a module.
- The body of a definition is text with links. The [store of graphs](graph.md) keeps the body as a graph, and reuses checks between builds, but only for a part of the language and from text files. It should read its definitions from here.
- `check` starts from the beginning for each program. The compiler takes about a minute.
- A definition isn't put in the standard layout when it is saved. The formatter is still in OCaml.
- The library that comes with the compiler is read from its files, unless the database has modules of its own in `library/`.

## Moving in

`host/move-in.mjs` puts the text files of this repository into one new database, and refuses if one of them doesn't come back byte for byte. It is there for the move and goes away after it.

```sh
"$NODE" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/move-in.mjs semla.semla
```
