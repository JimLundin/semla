#!/bin/sh
# Looks for what the compiler doesn't see, with two linters. It fails if either of them finds something.
#
#     ./lint.sh
#
# Both read what the compiler writes down about the code, so they need a released compiler: OCaml 5.5, with dune 3.24.

set -eu
cd "$(dirname "$0")"

# In a folder of its own, since the everyday build comes from another compiler. Zanuda only looks in `_build`.
# The page in web/ is left out, since it needs more tools than the rest.
copy=$(mktemp -d)
trap 'rm -rf "$copy"' EXIT
git ls-files -z --cached --others --exclude-standard -- . ':!web' |
  xargs -0 sh -c 'for path do [ ! -e "$path" ] || printf "%s\0" "$path"; done' sh |
  xargs -0 cp --parents -t "$copy"
cd "$copy"
dune build --root . @check

found=0

echo "Dead code: what is exported, but never used from outside, and fields and choices that nothing uses"
# `strict/` names what is banned, so nothing uses that. Left out are optional arguments, since it does not see all of
# their uses, and unit patterns, since it takes `exception` for one.
if dead_code_analyzer --nothing -E all -T all -S +bind+opt+seq --references _build/default/strict _build/default/bin \
  _build/default/lib _build/default/test | grep '^/workspace_root/'; then
  found=1
fi

echo "Zanuda: code that can be simpler or safer"
# Off are the rules that don't fit this code:
#   mutability_check                  the checker and the parser keep what they have found so far in tables
#   top_file_license                  the code is private
#   check-filesystem                  test/interfaces.ml says which files need an interface
#   exc_failwith, physical_equality   Strict bans these already
#   use_match_instead_of_equality     `all = []` is clear, and says no more than it means
#   mutually_rec_types                the tree is written from the whole to its parts
# and those that ask for something wrong:
#   record_punning                    takes records of different types for the same one
#   tuple_matching                    wants `let` for a `match` that also takes exceptions or has several arms
#   format_module_usage               `%S` changes every letter that isn't ASCII
report=$(zanuda -dir . -no-mutability_check -no-top_file_license -no-check-filesystem -no-exc_failwith \
  -no-physical_equality -no-use_match_instead_of_equality -no-mutually_rec_types -no-record_punning \
  -no-tuple_matching -no-format_module_usage 2>&1) || found=1
if [ -n "$report" ]; then
  echo "$report"
  found=1
fi

if [ "$found" = 0 ]; then echo "Nothing found."; fi
exit "$found"
