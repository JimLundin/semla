#!/bin/sh
# Says which parts of the tests a pull request needs, from the files that differ from main.
#
#     .github/changes.sh pull_request
#
# GitHub has merged the branch into main, and that merge is checked out. All else than a pull request needs everything.
set -eu
tracked=$(git ls-files -- '*.semla' '*.semla-wal' '*.semla-shm' '*.semla-journal')
if [ -n "$tracked" ]; then
  echo "Use host/project to save definitions. Remove these files from Git:" >&2
  echo "$tracked" >&2
  exit 1
fi
if [ "$1" = pull_request ]; then files=$(git diff --name-only HEAD^1 HEAD); else files=.github/; fi
needs() {
  if printf '%s\n' "$files" | grep -v '\.md$' | grep -Eq "$2"; then echo "$1=yes"; else echo "$1=no"; fi
}
needs semla '^(\.github|compiler|host|test/(wasm|selfhost)/|test/wasm-output)'
# Document consumers also depend on the checkpoint and its reader.
documents='^(host/(initial/|documents.sh|dune|.*[.]mjs$|.*[.]sql$)|lib/documents.inc|test/documents.inc)'
needs layout "^(\.github|compiler/)|$documents"
# What isn't known to be only for the compiler written in Semla counts as OCaml.
if printf '%s\n' "$files" | grep -Eq "$documents" ||
   printf '%s\n' "$files" | grep -v '\.md$' | grep -Evq '^(compiler|host)/'; then echo ocaml=yes; else echo ocaml=no; fi
