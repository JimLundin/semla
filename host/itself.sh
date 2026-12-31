#!/bin/sh
# Build two generations of the compiler and exercise each one.
#
#     NODE=node host/itself.sh [DIRECTORY [SEED.wasm]]
#
set -eu
if [ "$#" -gt 2 ]; then echo "usage: $0 [DIRECTORY [SEED.wasm]]" >&2; exit 2; fi
out=${1:-$(mktemp -d)}
mkdir -p "$out"
out=$(realpath "$out")
if [ "$#" -eq 2 ]; then
  seed=$(realpath -e "$2")
elif [ -s "$out/semla.wasm" ]; then
  seed="$out/semla.wasm"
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
work=$(mktemp -d "$out/.bootstrap.XXXXXX")
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
cp "$docs"/compiler/*.semla "$docs/test/wasm/fib.semla" "$work"
cp -RL "$docs/compiler/library" "$work/library"
if [ -z "$seed" ]; then
  seed=$work/by-ocaml.wasm
  "$root/host/seed.sh" "$seed"
fi
cd "$work"
echo 'export main = () -> "tea" + 1' >wrong.semla
compile "$seed" compile
mv compile.wasm semla.wasm
exercise semla.wasm
compile semla.wasm compile
exercise compile.wasm
if [ -f by-ocaml.wasm ]; then mv by-ocaml.wasm "$out/"; fi
mv semla.wasm "$out/"
echo "Both generations ran fib and rejected a type error. Compiler: $out/semla.wasm"
