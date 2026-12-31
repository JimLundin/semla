# Working on Semla

Several agents change this repository at the same time. Read this before you start, and again after each time you merge `main`.

## Before you change anything

1. Merge `origin/main`. It moves several times a day.
2. Keep project changes in the tracked Semla files. If you used the [shared editor](compiler/program.md#connect-to-a-shared-editor), compare the affected saves and carry your edits into those files for review.
3. Look at the [open pull requests](https://github.com/JimLundin/semla/pulls) and the table below. Stay out of files that someone else has.
4. Open a draft pull request before the work starts. Say in a few lines what you are about to do and which files you expect to change. That is how the others see it.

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
host/itself.sh _build/bootstrap SEED.wasm             # builds the compiler twice
host/checking.sh _build/bootstrap                     # everything, 15 minutes or more
host/programs.sh _build/bootstrap/semla.wasm
dune build @fmt @runtest
dune exec semla -- format --check compiler/*.semla compiler/library/*.semla
```

## Decided by Jim

- Every function takes one input, the library's too.
- The order in which choices, members of a union, labels and arms are written means nothing. Patterns don't overlap. Steps, `|>`, `or`, `and` and expressions with effects still run in the order they are written.
- Two `...` in one value or type can't share a label. Two maps that are spread into one can't share a key.
- Replaced forms are removed. Nothing is kept for old code, and longer example code is no argument against a rule.
- A `.semla` file is to be the database that holds the program. Text is a way to read and write a definition. The `.semla` text files in this repository are still what we change. `host/initial` is a copy of them as a database from 31 December 2026, to recover from, and it doesn't follow later changes. The text files are removed when one program runs where every agent can reach it, and not before.
- Agents write the code, and Jim reads it and comments on it. The goal is one database, SQLite or Turso, that every agent works against.
- Type checking is part of the compiler. No Wasm comes from code that hasn't passed it.

## Who works where

As of 31 December 2026. Whoever merges a pull request updates its row. A file that isn't here is free: open a draft pull request that names it.

| Work | Where | Files |
| --- | --- | --- |
| Faster saves | #28 | `link` |

Need a file from another row? Say so in a comment on that pull request, and keep the change small.
