#!/bin/sh
# Build the graph reader from SQLite, then use that reader to build
# the compiler. Neither stage can read a Semla document.
#     NODE=node27 host/graph-bootstrap.sh OUT [CODEBASE.wasm]
set -eu
if [ "$#" -lt 1 ] || [ "$#" -gt 2 ]; then
  echo "usage: $0 OUT [CODEBASE.wasm]" >&2
  exit 2
fi
mkdir -p "$1"
out=$(realpath "$1")
for file in graph-bootstrap.db graph-codebase.wasm graph-semla.wasm; do
  if [ -e "$out/$file" ] || [ -L "$out/$file" ]; then
    echo "Choose a fresh output directory. $out/$file already exists." >&2
    exit 1
  fi
done
seed=$(realpath -e "${2:-$out/codebase.wasm}")
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d "$out/.graph.XXXXXX")
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
mkdir "$work/host" "$work/source"
cp host/codebase host/*.mjs host/*.sql "$work/host/"
cp "$docs"/compiler/*.semla "$work/source/"
cp -RL "$docs/compiler/library" "$work/source/library"
cp "$docs/test/wasm/fib.semla" "$work/source/"
cd "$work"
unset SEMLA_DOCUMENTS
export SEMLA_CODEBASE="$seed"

# Keep the seed outside the source tree. Each command opens the
# database anew. Imports alone are allowed to consult documents.
mkdir compiler
cp -R source/library compiler/
echo 'export main = () -> "tea" + 1' >source/wrong.semla
db() {
  host/codebase semla.db "$@"
}
db import compiler source/compile.semla
db import reader source/codebase.semla
db import fib source/fib.semla
db import wrong source/wrong.semla
rm -r source compiler
db build reader reader.wasm --clean
export SEMLA_CODEBASE="$PWD/reader.wasm"
db build compiler semla.wasm 1 --clean
db build fib stored.wasm
if db build wrong wrong.wasm >message 2>&1 || [ -e wrong.wasm ] || ! grep -q -- '--> graph node' message; then
  cat message >&2
  exit 1
fi

run() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/run.mjs "$1"
}
test "$(run stored.wasm </dev/null)" = 6765
# Exercise the document frontend of the resulting compiler separately.
ln -s "$docs/compiler/library" library
echo "$docs/test/wasm/fib" | run semla.wasm
test "$(run fib.wasm </dev/null)" = 6765
echo 'export main = () -> "tea" + 1' >wrong.semla
echo wrong | run semla.wasm >message
test ! -e wrong.wasm
grep -q '^error:' message
ln reader.wasm "$out/graph-codebase.wasm"
ln semla.wasm "$out/graph-semla.wasm"
ln semla.db "$out/graph-bootstrap.db"
echo "SQLite rebuilt the reader and compiler. Both paths ran fib and rejected a type error."
