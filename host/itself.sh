#!/bin/sh
# Build two generations of the compiler and exercise each one.
#
#     NODE=node host/itself.sh [DIRECTORY [SEED.wasm]]
#
# Reuse the last working compiler unless given another seed. Only a cold build needs OCaml.

set -eu
if [ "$#" -gt 2 ]; then echo "usage: $0 [DIRECTORY [SEED.wasm]]" >&2; exit 2; fi
out=${1:-$(mktemp -d)}
mkdir -p "$out"
out=$(realpath "$out")
if [ "$#" -eq 2 ]; then
  seed=$(realpath -e "$2")
elif [ -s "$out/rostfri.wasm" ]; then
  seed="$out/rostfri.wasm"
else
  seed=
fi
cd "$(dirname "$0")/.."
root=$PWD

run() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
}

compile() {
  echo "$2" | run "$1"
  test -s "$2.wasm"
}

# Check behavior independently of the seed and the compiler's choice of Wasm instructions.
exercise() {
  compile "$1" fib
  answer=$(run fib.wasm </dev/null)
  if [ "$answer" != 6765 ]; then
    echo "$1 produced a program that gave '$answer' for fib(20), expected 6765" >&2
    exit 1
  fi
  rm fib.wasm
  echo wrong | run "$1" >message
  if [ -e wrong.wasm ] || ! grep -q '^error:' message; then
    echo "$1 should have rejected a type error without writing Wasm" >&2
    cat message >&2
    exit 1
  fi
}

# Each stage has to write a fresh file. Publish only after both generations work.
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp compiler/*.fri test/wasm/fib.fri "$work"
ln -s "$root/compiler/library" "$work/library"
if [ -z "$seed" ]; then
  dune build bin
  (cd "$work" && "$root/_build/default/bin/main.exe" wasm compile.fri >/dev/null)
  seed=$work/by-ocaml.wasm
  mv "$work/compile.wasm" "$seed"
fi
cd "$work"
echo 'export main = () -> "tea" + 1' >wrong.fri
compile "$seed" compile
mv compile.wasm rostfri.wasm
exercise rostfri.wasm
compile rostfri.wasm compile
exercise compile.wasm
if [ -f by-ocaml.wasm ]; then mv by-ocaml.wasm "$out/"; fi
mv rostfri.wasm "$out/"
echo "Both generations ran fib and rejected a type error. Compiler: $out/rostfri.wasm"
