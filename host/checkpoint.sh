#!/bin/sh
# Export for review. The caller chooses whether to publish the result.
set -eu
if [ "$#" -ne 3 ]; then echo "usage: $0 URL SAVE NEW_DIRECTORY" >&2; exit 2; fi
umask 077
root=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
(cd "$root/initial" && sha256sum --quiet -c CHECKSUMS)
"$root/semla" copy "$1" "$work/copy"
"${NODE:-node}" "$root/checkpoint.mjs" "$work/copy" "$2" "$work/program.semla"
test ! -s "$work/program.semla-wal"
mkdir "$3"
xz -c "$work/program.semla" >"$3/program.semla.xz"
cp "$root/initial/seed.wasm" "$3/"
(cd "$3" && sha256sum program.semla.xz seed.wasm >CHECKSUMS)
