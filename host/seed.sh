#!/bin/sh
# Builds a compiler that reads the sources of today, from OCaml alone.
#
#     host/seed.sh SEED.wasm
#
# The OCaml compiler of the first revision builds the compiler of that revision. Each compiler then builds the one of the
# next revision in `steps`. Add a revision there before the sources use something that the last of them can't read.
set -eu
if [ "$#" -ne 1 ]; then
  echo "usage: $0 SEED.wasm" >&2
  exit 2
fi

output_dir=$(dirname "$1")
mkdir -p "$output_dir"
seed=$(realpath "$output_dir")/$(basename "$1")
cd "$(dirname "$0")/.."
root=$PWD
first=f5344b8b421e38c10885330f015ea94256a5578f
# b4d8cf7 passes one input everywhere, and reads both the older sources and those of today.
# b1e4ac6 reads files that end in .semla. The sources of all these revisions end in .fri, the ending from before.
steps="b4d8cf7afd28dcb56d0e53d8358a40aa67afb2fd b1e4ac696faf2d5157f157b2f21b98255193662a"

work=$(mktemp -d "$(dirname "$seed")/.seed.XXXXXX")
trap 'rm -rf "$work"' EXIT

# Puts the files of a revision in a folder with its name.
sources() {
  if ! git -C "$root" cat-file -e "$1^{commit}" 2>/dev/null; then
    git -C "$root" fetch --no-tags origin "$1"
  fi
  mkdir "$work/$1"
  git -C "$root" archive --output="$work/source.tar" "$1"
  tar -xf "$work/source.tar" -C "$work/$1"
}

sources "$first"
cd "$work/$first"
dune build --root . bin/main.exe
_build/default/bin/main.exe wasm compiler/compile.fri
made=$PWD/compiler/compile.wasm
test -s "$made"

for step in $steps; do
  sources "$step"
  cd "$work/$step/compiler"
  echo compile |
    "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$made"
  made=$PWD/compile.wasm
  test -s "$made"
done
mv "$made" "$seed"
