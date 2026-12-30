#!/bin/sh
# Import, close the database, discard the source, and build by name.
set -eu
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"

codebase() {
  "$root/host/codebase" store.db "$@"
}

run() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1" </dev/null
}

echo 'export add = x -> x + 1' >maths.fri
# A database belonging to another application may also be at version 1.
"${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("unrelated.db");
db.exec("PRAGMA user_version = 1");
db.close();
JS
if "$root/host/codebase" unrelated.db import maths maths.fri add >message 2>&1; then exit 1; fi
grep -Fq 'not a Rostfri codebase' message

cat >first.fri <<'SOURCE'
from terminal import Print!
from maths import add
export main = () -> 41 |> add |> Print!
SOURCE
codebase import demo first.fri >initial
codebase rename demo answer >renamed
codebase list 1 | diff -u initial -
codebase list | diff -u renamed -
test "$(cut -d' ' -f3 initial)" = "$(cut -d' ' -f3 renamed)"

# Module names, unused definitions, comments and local names can change.
cat >second.fri <<'SOURCE'
import terminal
unused = 100
# A new view
increment = number -> number + 1
export main = () -> increment(41) |> terminal.Print!
SOURCE
codebase import alias second.fri >alias
test "$(cut -d' ' -f3 initial)" = "$(cut -d' ' -f3 alias)"
sed -i 's/+ 1/+ 2/' maths.fri
codebase import answer first.fri >changed
test "$(cut -d' ' -f3 initial)" != "$(cut -d' ' -f3 changed)"
rm first.fri second.fri maths.fri
codebase show demo 1 >view
codebase show alias | diff -u view -
grep -Fq '@1 = (fn 1 (+ $0 1))' view
codebase show answer | grep -Fq '@1 = (fn 1 (+ $0 2))'
codebase build demo original.wasm 1
codebase build alias alias.wasm
codebase build answer changed.wasm
test "$(run original.wasm)" = 42
test "$(run alias.wasm)" = 42
test "$(run changed.wasm)" = 43
codebase calls demo 1 >calls
grep -Fx 'demo: () -> () ! Print' calls
grep -Fx '@1: 41 -> Int' calls

# A failed update cannot replace a binding or create a revision.
codebase list >before
if codebase rename answer alias >message 2>&1; then exit 1; fi
echo 'export main = () -> (.value = 1)' >unsupported.fri
if codebase import answer unsupported.fri >message 2>&1; then exit 1; fi
grep -Fq 'no definition identity yet' message
codebase list | diff -u before -

# A graph can be named before it type checks. It must still go
# through the normal checker before any output is written.
echo 'export main = () -> "tea" + 1' >wrong.fri
codebase import broken wrong.fri
rm wrong.fri
if codebase build broken wrong.wasm >message 2>&1; then exit 1; fi
test ! -e wrong.wasm
grep -Fq 'each side of `+` has to be `Number`' message
grep -Fq -- '--> graph node ' message

# A function, its closure, a finite map and two outcome channels.
cat >values.fri <<'SOURCE'
from terminal import Print!
names = (200 = "ok", 201 = "créé\n世界")
describe = { 200 -> "ok", 201 -> "créé\n世界" }
apply = (code, f) -> code |> f
label = f -> 200 |> f
make = n -> x -> x + n
stop = n -> if n == 0 then "stopped"? else n
raise = x -> x + 1
divide = n -> 10 // n |> raise |> { v -> v, ? -> 0 }
show = n -> [
    add = 3 |> make
    n |> stop |> add |> {
        4 -> "four" |> Print!
        ...value -> value |> Print!
        why? -> why |> Print!
    }
]
export main = () -> [
    (201, names) |> apply |> Print!
    (201, describe) |> apply |> Print!
    names |> label |> Print!
    0 |> show!
    1 |> show!
    2 |> show!
    0 |> divide |> Print!
    2 |> divide |> Print!
]
SOURCE
codebase import values values.fri
rm values.fri
codebase build values values.wasm
run values.wasm >actual
diff -u - actual <<'EXPECTED'
créé
世界
créé
世界
ok
stopped
four
5
0
6
EXPECTED
codebase calls values >calls
grep -Fq '? String' calls
grep -Fq ': ({ 200, 201 } -> String) -> String' calls

# Cycles are member references. No unrolling is needed.
codebase import fib "$root/test/wasm/fib.fri"
codebase build fib fib.wasm
test "$(run fib.wasm)" = 6765
"${NODE:-node}" --input-type=module <<'JS'
import assert from "node:assert/strict";
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
assert.deepEqual(db.prepare("PRAGMA foreign_key_check").all(), []);
const count = table => db.prepare("SELECT count(*) AS n FROM " + table).get().n;
assert.equal(count("revision"), 7);
assert.equal(count("graph"), 5);
assert.ok(count("call_edge WHERE caller = callee"));
assert.ok(count("term WHERE kind = 'ref' AND target = 1"));
assert.ok(count("checked_call WHERE root AND effects = 'Print'"));
db.exec("DELETE FROM checked_call");
assert.equal(count("call_edge"), 0);
db.close();
JS
codebase build fib rebuilt.wasm
test "$(run rebuilt.wasm)" = 6765
# Graph inspection works even for a definition with inputs and no main.
echo 'triple = n -> n * 3' >library_value.fri
codebase import maths.triple library_value.fri triple
rm library_value.fri
codebase show maths.triple | grep -Fq '@0 = (fn 1 (* $0 3))'
if codebase build maths.triple triple.wasm >message 2>&1; then exit 1; fi
test ! -e triple.wasm
grep -Fq 'has to be a function that takes no input' message

# An edited row cannot silently change a program under its original ID.
"${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
db.exec("UPDATE term SET value = '123' WHERE kind = 'amount'");
db.close();
JS
if codebase build fib stale.wasm >message 2>&1; then exit 1; fi
test ! -e stale.wasm
grep -Fq 'graph identity mismatch' message
echo "Stored definitions, revisions and checked calls passed"
