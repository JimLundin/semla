#!/bin/sh
# Render the verified public checkpoint for tools that still read documents.
set -eu
if [ "$#" -ne 1 ]; then echo "usage: $0 NEW_DIRECTORY" >&2; exit 2; fi
umask 077
root=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
(cd "$root/initial" && sha256sum --quiet -c CHECKSUMS)
xz -dc "$root/initial/program.semla.xz" >"$work/program.semla"
"${NODE:-node}" "$root/present.mjs" "$work/program.semla" "$1" >&2
