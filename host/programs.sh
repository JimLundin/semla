#!/bin/sh
set -eu
if { [ "$#" -ne 1 ] || [ "$1" = --graph ]; } && { [ "$#" -ne 2 ] || [ "$1" != --graph ]; }; then
  echo "usage: $0 COMPILER.wasm | --graph CODEBASE.wasm" >&2
  exit 2
fi
export LC_ALL=C
if [ "$1" = --graph ]; then
  SEMLA_CODEBASE=$(realpath -e "$2")
  export SEMLA_CODEBASE
  compile() {
    "$root/host/codebase" programs.db import "$1" "$1.semla" &&
      "$root/host/codebase" programs.db build "$1" "$1.wasm"
  }
else
  compiler=$(realpath -e "$1")
  compile() {
    printf '%s\n' "$1" | run "$compiler"
  }
fi
cd "$(dirname "$0")/.."
root=$PWD
run() {
  timeout 60 "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
}
work=$(mktemp -d)
cp test/wasm/*.semla examples/priced.semla examples/*.txt "$work"
for name in calc lits main narrowing ors points sides solve sticks stock tasks words; do
  cp "test/programs/$name.semla" "$work"
done
for name in any_loud any_nested any_pick cell change close func load loud queue ranked remember same sell shape total \
  tree ways; do
  cp "test/document/$name.semla" "$work"
done
# There are no fractions yet.
sed 's/27\.5/28/' examples/cafe.semla >"$work/cafe.semla"
cp test/wasm/lexer.semla "$work/source.txt"
ln -s "$root/compiler/library" "$work/library"
cd "$work" || exit 1
right=0
wrong=0
for file in *.semla; do
  grep -q "^export main" "$file" || continue
  name=${file%.semla}
  if compile "$name" >"$name.made" 2>&1 &&
    test -s "$name.wasm" &&
    run "$name.wasm" </dev/null >"$name.got" 2>&1; then
    if [ "$right" -gt 0 ]; then printf '\n'; fi
    printf '%s\n' "--- $file"
    cat "$name.got"
    right=$((right + 1))
  else
    wrong=$((wrong + 1))
    echo "$file failed to compile or run. See $work." >&2
  fi
done >output
if ! diff -u "$root/test/wasm-output.txt" output || [ "$right" -eq 0 ] || [ "$wrong" -ne 0 ]; then
  echo "Program checks failed. See $work." >&2
  exit 1
fi
echo "$right programs matched their expected output"
rm -rf "$work"
