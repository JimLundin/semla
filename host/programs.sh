#!/bin/sh
# Compiles the test programs with the compiler that is written in Rostfri, and compares what they print with
# `rostfri run`.
#
#     NODE=node host/programs.sh COMPILER.wasm
#
# `host/itself.sh` makes the compiler. It needs the same Node.

set -eu
compiler=$(realpath "$1")
cd "$(dirname "$0")/.."
root=$PWD
run() {
  timeout 60 "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
}
work=$(mktemp -d)
cp test/wasm/*.fri examples/priced.fri examples/*.txt "$work"
for name in calc lits main narrowing ors points sides solve sticks stock tasks words; do
  cp "test/programs/$name.fri" "$work"
done
for name in any_loud any_nested any_pick cell change close func load loud queue ranked remember same sell shape total \
  tree ways; do
  cp "test/document/$name.fri" "$work"
done
# There are no fractions yet.
sed 's/27\.5/28/' examples/cafe.fri >"$work/cafe.fri"
cp test/wasm/lexer.fri "$work/source.txt"
ln -s "$root/compiler/library" "$work/library"
cd "$work" || exit 1
right=0
wrong=0
for file in *.fri; do
  grep -q "^export main" "$file" || continue
  name=${file%.fri}
  if "$root/_build/default/bin/main.exe" run "$file" >"$name.want" 2>&1 &&
    echo "$name" | run "$compiler" >"$name.made" 2>&1 &&
    test -s "$name.wasm" &&
    run "$name.wasm" >"$name.got" 2>&1 &&
    diff -u "$name.want" "$name.got"; then
    right=$((right + 1))
  else
    wrong=$((wrong + 1))
    echo "$name failed or differs, see $work"
  fi
done
echo "$right the same, $wrong not"
test "$right" -gt 0 && test "$wrong" = 0 || exit 1
rm -rf "$work"
