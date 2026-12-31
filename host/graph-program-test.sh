#!/bin/sh
# Edits, checks, builds, old saves and copies use the same resolved definitions.
set -eu
SEMLA_TOOLS=$(realpath "$1")
SEMLA_CODEBASE="${SEMLA_CODEBASE:-$SEMLA_TOOLS/codebase.wasm}"
export SEMLA_TOOLS SEMLA_CODEBASE
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/host" "$work/compiler"
cp host/semla host/codebase host/*.mjs host/*.sql host/reader.html "$work/host/"
ln -s "$root/host/node_modules" "$work/host/node_modules"
cp -RL compiler/library "$work/compiler/"
cd "$work"

editor() { operation=$1; shift; host/semla "$operation" shop.semla "$@"; }
graph() { host/codebase store.db "$@"; }
run() { "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/run.mjs "$1" </dev/null; }
inspect() { "${NODE:-node}" --input-type=module; }
# Exercise a failure after the store has written the presentation, before
# committing its graph. No handle, save or graph can leak out of the transaction.
editor new
inspect <<'JS'
import assert from "node:assert/strict";
import { editGraph } from "./host/graph-edit.mjs";
import { Program, tablesOf } from "./host/program.mjs";
import { Store } from "./host/store.mjs";
const store = new Store("shop.semla");
const program = new Program(new Map([[1, "shop"]]), new Map([[1, {
  definition: 1, module: 1, place: 1, name: "price", kind: "value", exported: 0, gap: "", text: "price = 42", links: [],
}]]), 0);
assert.throws(() => store.save(0, { who: "", why: "" }, tablesOf(program, [1]), editGraph(program)), /missing resolved body/);
for (const table of ["save", "handle", "version", "graph_save"]) {
  assert.equal(store.db.prepare("SELECT count(*) AS n FROM " + table).get().n, 0);
}
store.close();
JS
editor set <<'SOURCE'
--- cafe/prices
export price = n -> n + 1
size_of = item -> item.size
--- cafe/shop
from prices import price
from terminal import Print!
export main = () -> Print!(price(41))
SOURCE
# Compare with a document import. The presentation, local handles and
# unrelated definitions must stay out of the rooted identity.
echo 'export price = n -> n + 1' >prices.semla
cat >shop-source.semla <<'SOURCE'
from prices import price
from terminal import Print!
export main = () -> Print!(price(41))
SOURCE
host/codebase source.db import direct shop-source.semla >direct
rm prices.semla shop-source.semla
editor rename cafe/prices.price cost
editor show cafe/prices.cost | sed '2,$s/+ 1/+ 2/' | editor set
editor check cafe/shop
editor calls cafe/shop | grep -Fxq '@1: 41 -> Int'
editor contracts cafe/prices.size_of | grep -Fxq 'size_of: (.size -> T, ...) -> T'
test "$(editor run cafe/shop)" = 43
editor graph cafe/shop >current
editor copy copy.semla
# Use the original editor names for a small format 1 history. Old saves get a
# graph on demand in either order. Opening one must never renumber the other.
inspect <<'JS'
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
const { Database } = createRequire(new URL("./host/store.mjs", import.meta.url))("@tursodatabase/database/compat");
const db = new Database("old.semla");
db.exec(readFileSync("host/program.sql", "utf8").replaceAll("handle", "definition").replace("VALUES (2)", "VALUES (1)"));
db.exec(`INSERT INTO save VALUES (1,'then','a','first'), (2,'later','b','second');
  INSERT INTO module VALUES (1,'app');
  INSERT INTO definition VALUES (1),(2);
  INSERT INTO version VALUES (1,1,NULL,1,1,'import','',0,'','from terminal import Print!\n'),
    (2,1,2,1,2,'value','main',1,'','export main = () -> Print!(10)\n'),
    (2,2,NULL,1,2,'value','main',1,'','export main = () -> Print!(12)\n');
  INSERT INTO link VALUES (2,1,7,11,'definition',2,NULL),(2,2,7,11,'definition',2,NULL);
  INSERT INTO comment VALUES (1,2,1,NULL,0,'then','jim','still here');`);
db.close();
JS
test "$(host/semla run old.semla app)" = 12
test "$(host/semla run old.semla app@1)" = 10
host/semla show old.semla app.main | grep -Fq "still here"
test "$(host/semla history old.semla | wc -l)" = 2
# A union reorder needs no new resolved identity, even for a different
# presentation of the function which consumes it.
host/semla new orders.semla
host/semla set orders.semla <<'SOURCE'
--- sizes
from terminal import Print!
Size: { Small, Large }
cost = { Small -> 20, Large -> 27 }
export main = () -> Print!(cost(Large))
SOURCE
host/semla graph orders.semla sizes >sizes
host/semla set orders.semla <<'SOURCE'
--- sizes @1
Size: { Large, Small }
cost = { Large -> 27, Small -> 20 }
SOURCE
host/semla graph orders.semla sizes >reordered
test "$(head -1 sizes | cut -d' ' -f2)" = "$(head -1 reordered | cut -d' ' -f2)"
test "$(host/semla run orders.semla sizes)" = 27
# The same graph can have two presentations, even in the same namespace.
# A product's printed name comes from its binding at the selected save.
host/semla new display.semla
cat >point.semla <<'SOURCE'
from terminal import Print!
Point: (.x -> Int)
export main = () -> [
    p = Point(.x = 4)
    Print!("{p:?}")
]
SOURCE
(echo '--- points'; cat point.semla) | host/semla set display.semla
host/codebase names.db import first point.semla >first_name
rm point.semla
host/semla rename display.semla points.Point Position
inspect <<'JS'
import { Store } from "./host/store.mjs";
const store = new Store("display.semla");
store.db.exec("UPDATE version SET text = 'unparseable ('");
store.close();
JS
test "$(host/semla run display.semla points)" = 'Position(.x = 4)'
test "$(host/semla run display.semla points@1)" = 'Point(.x = 4)'
test "$(host/semla run display.semla points)" = 'Position(.x = 4)'
host/codebase names.db import-program second display.semla points >second_name
test "$(cut -d' ' -f3 first_name)" = "$(cut -d' ' -f3 second_name)"
rm display.semla
host/codebase names.db rename first renamed
host/codebase names.db build second second.wasm
host/codebase names.db build renamed renamed.wasm
host/codebase names.db build first original.wasm 1
test "$(run second.wasm)" = 'Position(.x = 4)'
test "$(run renamed.wasm)" = 'Point(.x = 4)'
test "$(run original.wasm)" = 'Point(.x = 4)'
# Folding a pipe through a named function depends on the selected
# version of that function. An unchanged caller must follow a new value.
host/semla new pipe.semla
host/semla set pipe.semla <<'SOURCE'
--- math
from terminal import Print!
f = x -> x + 1
make = n -> x -> x + n
export main = () -> 40 |> f |> Print!
SOURCE
host/semla set pipe.semla <<'SOURCE'
--- math @1
f = make(2)
SOURCE
host/semla show pipe.semla math | tail -n +2 >math.semla
host/codebase names.db import doc math.semla >doc
host/semla graph pipe.semla math >updated
test "$(cut -d' ' -f3 doc)" = "$(head -1 updated | cut -d' ' -f2)"
test "$(host/semla run pipe.semla math@1)" = 41
test "$(host/semla run pipe.semla math)" = 42
# A stored but ill-typed test outside main still blocks the build.
editor set <<'SOURCE'
--- cafe/shop
test_bad = () -> "tea" + 1
SOURCE
for action in check run build; do
  set -- cafe/shop
  if [ "$action" = build ]; then set -- "$@" wrong.wasm; fi
  if editor "$action" "$@" >message 2>&1; then exit 1; fi
  grep -Fq 'each side of `+`' message
  test ! -e wrong.wasm
done
editor remove cafe/shop.test_bad
# Private access is relative to the defining module. A distinct module
# with a private label of its own still cannot read this one.
editor set <<'SOURCE'
--- items
export Item: (private .secret -> Int, .open = .secret)
export item = Item(.secret = 40)
--- app
import items
from terminal import Print!
Other: (private .secret -> Int)
export main = () -> Print!(items.item.secret)
SOURCE
if editor run app >message 2>&1; then exit 1; fi
grep -Fq 'is private' message
editor show app.main | sed 's/item.secret/item.open/' | editor set
test "$(editor run app)" = 40

# A real library edit changes the graph. Changing installed files later cannot.
editor set <<'SOURCE'
--- library/terminal
export Print!: { Number, String } -> ()
export Note!: () -> ()
SOURCE
editor graph cafe/shop >changed
test "$(head -1 changed | cut -d' ' -f2)" != "$(head -1 current | cut -d' ' -f2)"
inspect <<'JS'
import assert from "node:assert/strict";
import { Store } from "./host/store.mjs";
const store = new Store("shop.semla"), { db } = store;
const one = sql => db.prepare(sql).get();
assert.equal(one("SELECT count(*) AS n FROM save").n, 8);
assert.equal(one("SELECT count(*) AS n FROM graph_save").n, 8);
assert.equal(one("SELECT count(*) AS n FROM sqlite_schema WHERE name = 'revision'").n, 0);
assert.deepEqual(db.prepare("PRAGMA foreign_key_check").all(), []);
assert.equal(one("SELECT count(*) AS n FROM version WHERE name = 'main' AND module = (SELECT id FROM module WHERE name = 'cafe/shop')").n, 1);
assert.equal(one(`SELECT count(DISTINCT body) AS n FROM authored JOIN version USING (definition, save)
  WHERE name IN ('price', 'cost')`).n, 2);
assert.equal(one("SELECT count(*) AS n FROM checked_call WHERE reused = 1").n > 0, true);
assert.equal(one(`SELECT count(*) AS n FROM version v LEFT JOIN authored a USING (definition, save)
  WHERE v.kind <> 'import' AND a.body IS NULL`).n, 0);
// No graph was ever requested at saves 1 and 2. Destroy only the
// presentation in this disposable test to force a cold graph build.
assert.equal(one("SELECT count(*) AS n FROM saved_root WHERE save < 3").n, 0);
db.exec("UPDATE version SET text = 'unparseable ('");
store.close();
JS
rm -r compiler
test "$(editor run cafe/shop@1)" = 42
test "$(editor run cafe/shop@2)" = 42
test "$(editor run cafe/shop@3)" = 43
test "$(host/semla run copy.semla cafe/shop@1)" = 42
editor build cafe/shop old.wasm
test "$(run old.wasm)" = 43
editor check cafe/shop@1
editor graph cafe/shop@1 >old
editor graph cafe/shop@2 >renamed
test "$(head -1 old | cut -d' ' -f2)" = "$(head -1 renamed | cut -d' ' -f2)"
test "$(head -1 old | cut -d' ' -f2)" != "$(head -1 current | cut -d' ' -f2)"
test "$(editor history | wc -l)" = 8

# The optional standalone export uses exactly the same graph and pins.
graph import-program shop shop.semla cafe/shop@1 >first
graph import-program shop shop.semla cafe/shop.main@3 >latest
graph import-program increment shop.semla cafe/prices.price@1
graph import-program changed shop.semla cafe/shop >other
test "$(cut -d' ' -f3 first)" = "$(head -1 old | cut -d' ' -f2)"
test "$(cut -d' ' -f3 first)" = "$(cut -d' ' -f3 direct)"
test "$(cut -d' ' -f3 latest)" = "$(head -1 current | cut -d' ' -f2)"
test "$(cut -d' ' -f3 other)" = "$(head -1 changed | cut -d' ' -f2)"
graph list >before
for entry in cafe/shop@99 cafe/shop@1-invalid cafe/prices.price unrelated; do
  if graph import-program shop shop.semla "$entry" >message 2>&1; then exit 1; fi
done
graph list | diff -u before -
inspect <<'JS'
import { Store } from "./host/store.mjs";
const store = new Store("shop.semla");
store.db.exec("UPDATE authored_target SET target = definition WHERE save = 1");
store.close();
JS
if editor build cafe/shop@1 invalid.wasm >message 2>&1; then exit 1; fi
test ! -e invalid.wasm
grep -Fq 'authored definition identity mismatch' message
rm shop.semla
graph show increment | grep -Fq '(fn $ (+ $0 1))'
graph build shop first.wasm 1
graph build shop latest.wasm
test "$(run first.wasm)" = 42
test "$(run latest.wasm)" = 43
inspect <<'JS'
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
echo "Editor saves, copies and exports rebuilt from one graph without text or installed libraries"
