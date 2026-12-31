#!/bin/sh
# Says which parts of the tests a pull request needs, from the files that differ from main.
#
#     .github/changes.sh pull_request
#
# GitHub has merged the branch into main, and that merge is checked out. All else than a pull request needs everything.
set -eu
if [ "$1" = pull_request ]; then files=$(git diff --name-only HEAD^1 HEAD); else files=.github/; fi
needs() {
  if printf '%s\n' "$files" | grep -v '\.md$' | grep -Eq "$2"; then echo "$1=yes"; else echo "$1=no"; fi
}
needs semla '^(\.github|compiler|host|test/(wasm|selfhost)/|test/wasm-output)'
needs layout '^(\.github|compiler/.*\.semla$)'
# What isn't known to be only for the compiler written in Semla counts as OCaml.
if printf '%s\n' "$files" | grep -v '\.md$' | grep -Evq '^(compiler|host)/'; then echo ocaml=yes; else echo ocaml=no; fi
