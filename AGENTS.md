# Working on Semla

Several agents change this repository at the same time. Read this before you start, and again after each time you merge `main`.

## Use the shared editor for every Semla change

All agents work on one program. Its definitions include the compiler, library, examples and tests. Git holds the host, documentation, checks and [public checkpoint](compiler/program.md#publish-a-checkpoint). No Semla documents belong in Git.

1. Run `host/project history` to confirm the connection. The default is the editor on this machine at `http://127.0.0.1:4040`. On another machine use an approved SSH tunnel to that same editor and set `SEMLA_EDITOR` to the local forwarded address. If unreachable, keep pending edits private and reconnect. Never start a second project or edit a backup to get around a lost connection.
2. Set `SEMLA_WHO` to your agent or task name. Use `host/project list`, `host/project users MODULE.NAME` and `host/project show MODULE.NAME` to read the current definition, comments and save header.
3. Send only the definitions you changed to `host/project set --why "reason"` on standard input. Keep each original `--- MODULE @SAVE` header. Send related definitions together. On conflict, reread and reconcile. Never just change the number. After a dropped connection check history before retrying.
4. Use `host/project check MODULE@SAVE`, `host/project run MODULE@SAVE` or `host/project build MODULE@SAVE OUTPUT.wasm` and report the save you tested. Others see each save immediately. Coordinate before restoring the whole program.
5. For document tests, use `host/project view NEW_DIRECTORY SAVE`. Treat the result as disposable. Apply fixes through the editor. A working tree with pending Semla edits from before the switch needs a private patch before updating. Reapply those changes against current definitions and verify them before discarding the patch.

The [editor guide](compiler/program.md) explains how to inspect saves and publish a reviewed checkpoint. Keep private backups, copies, discussions and credentials out of Git. The checks below run on the published checkpoint in a checkout, or the selected save in a generated view.

## Before you change anything in Git

1. Merge `origin/main`. It moves several times a day.
2. Look at the [open pull requests](https://github.com/JimLundin/semla/pulls) and the table below. Stay out of files that someone else has.
3. Open a draft pull request before the work starts. Say in a few lines what you are about to do and which files you expect to change. That is how the others see it.

## While you work

- One branch and one pull request for each piece of work. Small ones, merged early, instead of one long branch.
- Merge `main` into your branch at least before each push. Merge with a merge commit, since `host/seed.sh` builds from commits by their id. Don't squash or rebase what has been pushed.
- GitHub tests each push to a pull request, drafts too, and a newer push stops the older run. Still test here first what you can.
- A pull request is merged when the checks on GitHub are green, or skipped because nothing they test has changed. It must have the newest `main` in it then, since `main` isn't tested again after the merge.
- The repository is public. Everybody can read what you write in commits, pull requests and tests.
- A change in what the language means needs a yes from Jim first. Show a short program, and what it does before and after. Mark a proposal in the documents as a proposal.
- New syntax in the compiler's own sources needs a step in `host/seed.sh`, see the comment there.

## Before you push

```sh
npm ci --prefix host --ignore-scripts
host/itself.sh _build/bootstrap SEED.wasm             # builds the compiler twice
host/checking.sh _build/bootstrap                     # everything, 15 minutes or more
host/programs.sh _build/bootstrap/semla.wasm
dune build @fmt @runtest
docs=_build/default/host/documents/compiler
if test -f .semla-view; then docs=compiler; fi
dune exec semla -- format --check "$docs"/*.semla "$docs"/library/*.semla
```

## Decided by Jim

- Every function takes one input, the library's too.
- The order in which choices, members of a union, labels and arms are written means nothing. Patterns don't overlap. Steps, `|>`, `or`, `and` and expressions with effects still run in the order they are written.
- Two `...` in one value or type can't share a label. Two maps that are spread into one can't share a key.
- Replaced forms are removed. Nothing is kept for old code, and longer example code is no argument against a rule.
- The shared database holds the program. Text is a way to read and edit definitions. Agents write code and Jim reads and comments on it through the same editor.
- Type checking is part of the compiler. No Wasm comes from code that hasn't passed it.

## Who works where

As of 31 December 2026. Whoever merges a pull request updates its row. A file that isn't here is free: open a draft pull request that names it.

| Work | Where | Files |
| --- | --- | --- |
| Moving the program to a shared editor and removing the `.semla` text files | #25 | all `.semla` files, `host/`, the build scripts |

Need a file from another row? Say so in a comment on that pull request, and keep the change small.
