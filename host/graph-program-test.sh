#!/bin/sh
# A save in the editor and a revision in the resolved graph have independent histories.
set -eu
SEMLA_TOOLS=$(realpath "$1")
SEMLA_CODEBASE="${SEMLA_CODEBASE:-$SEMLA_TOOLS/codebase.wasm}"
export SEMLA_TOOLS SEMLA_CODEBASE
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/host" "$work/compiler"
cp host/codebase host/*.mjs host/*.sql "$work/host/"
cp -RL compiler/library "$work/compiler/"
cd "$work"

editor() { operation=$1; shift; "$root/host/semla" "$operation" shop.semla "$@"; }
graph() { host/codebase store.db "$@"; }
run() { "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/run.mjs "$1" </dev/null; }
editor new
editor set <<'SOURCE'
--- cafe/prices
export price = n -> n + 1
--- cafe/shop
from prices import price
from terminal import Print!
export main = () -> Print!(price(41))
SOURCE
editor show cafe/shop | sed -n '1s/.*@//p' >stamp
editor rename cafe/prices.price cost
editor show cafe/prices.cost | sed '2,$s/+ 1/+ 2/' | editor set
graph import-program shop shop.semla cafe/shop@"$(cat stamp)" >first
graph import-program shop shop.semla cafe/shop.main@2 >renamed
graph import-program shop shop.semla cafe/shop >latest
test "$(cut -d' ' -f3 first)" = "$(cut -d' ' -f3 renamed)"
test "$(cut -d' ' -f3 first)" != "$(cut -d' ' -f3 latest)"
graph import-program increment shop.semla cafe/prices.price@1
# A changed library affects the snapshot, even when the user definition is unchanged.
echo 'export Print!: Number -> ()' >compiler/library/terminal.semla
graph import-program changed shop.semla cafe/shop >changed
test "$(cut -d' ' -f3 changed)" != "$(cut -d' ' -f3 latest)"
graph list >before
echo 'export main = () -> ()' >unrelated.semla
for entry in cafe/shop@99 cafe/shop@1-invalid cafe/prices.price unrelated; do
  if graph import-program shop shop.semla "$entry" >message 2>&1; then
    echo "should have refused $entry" >&2
    exit 1
  fi
done
graph list | diff -u before -
rm -r shop.semla compiler
graph show increment | grep -Fq '(fn $ (+ $0 1))'
graph build shop first.wasm 1
graph build shop latest.wasm
test "$(run first.wasm)" = 42
test "$(run latest.wasm)" = 43
# The manifest is covered by the snapshot ID. Even a valid module graph
# cannot be substituted for the one in that revision.
"${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
const graph = name => db.prepare("SELECT graph FROM binding WHERE name = ? ORDER BY revision DESC LIMIT 1").get(name).graph;
const swap = db.prepare(`
  UPDATE graph_library SET target = (SELECT target FROM graph_library WHERE graph = ? AND module = 'library/terminal')
  WHERE graph = ? AND module = 'library/terminal'
`);
if (swap.run(graph("changed"), graph("shop")).changes !== 1) throw Error("missing pinned terminal module");
db.close();
JS
if graph build shop swapped.wasm >message 2>&1; then exit 1; fi
test ! -e swapped.wasm
grep -Fq 'graph identity mismatch' message
echo "Historical and renamed program saves rebuilt without the editor or installed library"
