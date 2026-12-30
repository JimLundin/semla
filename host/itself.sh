#!/bin/sh
# Lets the compiler in `compiler/` compile itself, and checks that what comes out compiles itself to the same bytes.
#
#     NODE=node host/itself.sh [DIRECTORY]
#
# It needs a Node with stack switching and stringref, such as 27. The compiler is left in the directory.

set -eu
out=${1:-$(mktemp -d)}
mkdir -p "$out"
out=$(realpath "$out")
cd "$(dirname "$0")/.."
dune build bin
rostfri=$PWD/_build/default/bin/main.exe
host=$PWD/host/run.mjs
compile() {
  echo compile | "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$host" "$1"
  test -s compile.wasm
}

# Each stage has to write a fresh file. Keep any previous compiler until the comparison succeeds.
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp compiler/*.fri "$work"
ln -s "$PWD/compiler/library" "$work/library"
cd "$work"
"$rostfri" wasm compile.fri >/dev/null
mv compile.wasm by-ocaml.wasm
compile by-ocaml.wasm
mv compile.wasm rostfri.wasm
compile rostfri.wasm
cmp compile.wasm rostfri.wasm
mv by-ocaml.wasm rostfri.wasm "$out/"
echo "The compiler compiles itself to the same file: $out/rostfri.wasm"
