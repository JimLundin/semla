#!/bin/sh
# Restore the initial Semla graph from a checkout. Later saves belong to the
# shared program. Use host/recover.sh from a backup to get those back.
set -eu
if [ "$#" -ne 1 ]; then echo "usage: $0 NEW_DIRECTORY" >&2; exit 2; fi
umask 077
out=$(realpath "$1")
cd "$(dirname "$0")/initial"
sha256sum -c CHECKSUMS
mkdir "$out"
xz -dc program.semla.xz >"$out/program.semla"
mkdir "$out/tools"
unset SEMLA_TOOLS SEMLA_CODEBASE
"${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref ../rebuild.mjs "$out"
echo "Restored $out/program.semla and tools"
