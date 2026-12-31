#!/bin/sh
# Run from a verified backup directory. Nothing in it is opened for writing.
set -eu
if [ "$#" -lt 2 ] || [ "$#" -gt 3 ]; then
  echo "usage: $0 CHECKSUMS_DIGEST NEW_DIRECTORY [SAVE]" >&2
  exit 2
fi
umask 077
out=$(realpath "$2")
cd "$(dirname "$0")/.."
test "${#1}" = 64 && test "${1##*[!0-9a-f]*}" = "$1" || exit 2
printf '%s  CHECKSUMS\n' "$1" | sha256sum -c -
sha256sum --quiet -c CHECKSUMS
mkdir "$out"
mkdir "$out/tools"
cp backup.semla "$out/program.semla"
unset SEMLA_TOOLS SEMLA_CODEBASE
./node --stack-size=30000 --wasm-wasmfx --wasm-stringref host/rebuild.mjs "$out" "${3:-}"
echo "Restored $out/program.semla and tools"
