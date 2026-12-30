#!/bin/sh
set -eu
if [ "$#" -ne 1 ]; then
  echo "usage: $0 SEED.wasm" >&2
  exit 2
fi

output_dir=$(dirname "$1")
mkdir -p "$output_dir"
seed=$(realpath "$output_dir")/$(basename "$1")
cd "$(dirname "$0")/.."
revision=f5344b8b421e38c10885330f015ea94256a5578f
if ! git cat-file -e "$revision^{commit}" 2>/dev/null; then
  git fetch --no-tags origin "$revision"
fi

work=$(mktemp -d "$(dirname "$seed")/.seed.XXXXXX")
trap 'rm -rf "$work"' EXIT
git archive --output="$work/source.tar" "$revision"
tar -xf "$work/source.tar" -C "$work"
cd "$work"
dune build --root . bin/main.exe
_build/default/bin/main.exe wasm compiler/compile.fri
test -s compiler/compile.wasm
mv compiler/compile.wasm "$seed"
