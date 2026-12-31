#!/bin/sh
# A disposable checkout for the document tools, from one saved view and
# the host and test harness in this working tree.
set -eu
if [ "$#" -lt 2 ] || [ "$#" -gt 3 ]; then
  echo "usage: $0 DATABASE_OR_URL NEW_DIRECTORY [SAVE]" >&2
  exit 2
fi
umask 077
root=$(cd "$(dirname "$0")/.." && pwd)
out=$(realpath "$2")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
"$root/host/semla" copy "$1" "$work/program.semla"
"${NODE:-node}" "$root/host/present.mjs" "$work/program.semla" "$out" "${3:-}"
cd "$root"
git ls-files -z -- ':!*.semla' >"$work/files"
tar -cf "$work/host.tar" --null -T "$work/files"
tar -xf "$work/host.tar" -C "$out" --keep-old-files
# Dune in this view must only see the selected save. In particular, a
# removed module must never reappear from the bundled checkpoint.
: >"$out/lib/documents.inc"
: >"$out/test/documents.inc"
: >"$out/host/dune"
: >"$out/.semla-view"
