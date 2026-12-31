#!/bin/sh
set -eu
expected=1
if [ "${1:-}" = --graph ]; then expected=2; fi
if [ "$#" -ne "$expected" ]; then
  echo "usage: $0 COMPILER.wasm | --graph CODEBASE.wasm | --list" >&2
  exit 2
fi
export LC_ALL=C
# The same module names and aliases go into the recovery checks.
files() {
  for file in test/wasm/*.semla; do
    name=${file##*/}
    echo "${name%.semla} ${file%.semla}"
  done
  for name in bills calc crosses drawing funcs lists lits loops main narrowing order ors patterns points reasons sides solve sticks stock tasks words; do
    echo "$name test/programs/$name"
  done
  for name in andor any_fields any_loud any_nested any_pick any_shelf boxes c_change c_effect c_map c_order c_type cell change channels close codes data div fail fold \
    func kingdom kiosk lay load loud meth mix passed people queue ranked remember same product replaced sell shape small sold total tree ways; do
    echo "$name test/document/$name"
  done
  echo "priced examples/priced"
  echo "cafe examples/cafe"
  echo "paid test/document/order"
}
root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
if [ "$1" = --list ]; then cd "$docs"; files; exit; fi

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
run() {
  timeout 60 "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1"
}
cd "$docs"
files | while read -r name module; do
  cp "$module.semla" "$work/$name.semla"
done
cp "$root"/examples/*.txt "$work"
cp test/wasm/lexer.semla "$work/source.txt"
ln -s "$docs/compiler/library" "$work/library"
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
  trap - EXIT
  echo "Program checks failed. See $work." >&2
  exit 1
fi
echo "$right programs matched their expected output"
