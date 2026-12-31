#!/bin/sh
# Builds the tools that host/semla runs, with the compiler that host/itself.sh made.
#
#     NODE=node host/tools.sh [DIRECTORY]
#
set -eu
cd "$(dirname "$0")/.."
root=$PWD
out=$(realpath "${1:-_build/bootstrap}")
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
cp "$docs"/compiler/*.semla "$work"
cp -RL "$docs/compiler/library" "$work/library"
cd "$work"
for tool in places check codebase; do
  echo "$tool" |
    "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$out/semla.wasm" &
done
wait
for tool in places check codebase; do test -s "$tool.wasm"; done
mv places.wasm check.wasm codebase.wasm "$out/"
