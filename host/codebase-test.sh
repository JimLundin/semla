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
"${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("unrelated.db");
db.exec("PRAGMA user_version = 2");
db.close();
const old = new DatabaseSync("version-1.db");
old.exec("PRAGMA application_id = 0x524F5354; PRAGMA user_version = 1");
old.close();
JS
if "$root/host/codebase" unrelated.db import maths maths.fri add >message 2>&1; then exit 1; fi
grep -Fq 'not a Rostfri codebase' message
if "$root/host/codebase" version-1.db import maths maths.fri add >message 2>&1; then exit 1; fi
grep -Fq 'unsupported codebase version' message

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
cp "$root/test/wasm/fib.fri" fib.fri
codebase import fib fib.fri
rm fib.fri
codebase build fib fib.wasm
test "$(run fib.wasm)" = 6765
"${NODE:-node}" --input-type=module <<'JS'
import assert from "node:assert/strict";
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
assert.deepEqual(db.prepare("PRAGMA foreign_key_check").all(), []);
assert.equal(db.prepare("PRAGMA integrity_check").get().integrity_check, "ok");
const count = table => db.prepare("SELECT count(*) AS n FROM " + table).get().n;
assert.equal(count("revision"), 7);
assert.equal(count("graph"), 5);
assert.ok(count("call_edge WHERE caller = callee"));
assert.ok(count("reference WHERE member = target"));
assert.ok(count("checked_call WHERE root AND effects = 'Print'"));
const members = db.prepare(`
  SELECT m.definition, d.body
  FROM binding b JOIN member m ON b.graph = m.graph JOIN definition d ON d.id = m.definition
  WHERE b.revision = ? AND b.name = ? ORDER BY m.slot
`);
const original = members.all(1, "demo");
const revised = members.all(4, "answer");
assert.deepEqual(members.all(4, "alias"), original);
assert.equal(original[0].body, revised[0].body);
assert.notEqual(original[0].definition, revised[0].definition);
assert.notEqual(original[1].body, revised[1].body);
assert.notEqual(original[1].definition, revised[1].definition);
assert.equal(count("expression WHERE kind = 'ref'"), 1);
db.exec("DELETE FROM checked_call; DELETE FROM checked_occurrence");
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

cat >cycles.fri <<'SOURCE'
from terminal import Print!
even = n -> if n == 0 then 1 else odd(n - 1)
odd = n -> if n == 0 then 0 else even(n - 1)
same = n -> n + 1
copy = n -> n + 1
export first = () -> [
    Print!(even(4))
    Print!(odd(4))
]
export second = () -> [
    Print!(odd(4))
    Print!(even(4))
]
export repeat = () -> [
    Print!(same(4))
    Print!(same(4))
]
export split = () -> [
    Print!(same(4))
    Print!(copy(4))
]
SOURCE
codebase import first cycles.fri first
codebase import second cycles.fri second
codebase import parity.even cycles.fri even
codebase import repeat cycles.fri repeat
codebase import split cycles.fri split
rm cycles.fri
codebase build first first.wasm
codebase build second second.wasm
codebase build repeat repeat.wasm
codebase build split split.wasm
test "$(run first.wasm)" = "$(printf '1\n0')"
test "$(run second.wasm)" = "$(printf '0\n1')"
test "$(run repeat.wasm)" = "$(printf '5\n5')"
test "$(run split.wasm)" = "$(printf '5\n5')"

"${NODE:-node}" --input-type=module <<'JS'
import assert from "node:assert/strict";
import { copyFileSync } from "node:fs";
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
const latest = db.prepare("SELECT max(id) AS id FROM revision").get().id;
const binding = db.prepare("SELECT graph FROM binding WHERE revision = ? AND name = ?");
const graph = name => binding.get(latest, name).graph;
const members = db.prepare(`
  SELECT m.definition, d.body
  FROM member m JOIN definition d ON d.id = m.definition WHERE m.graph = ? ORDER BY m.slot
`);
const [first, even, odd] = members.all(graph("first"));
const [second, oddAgain, evenAgain] = members.all(graph("second"));
assert.deepEqual(even, evenAgain);
assert.deepEqual(odd, oddAgain);
assert.deepEqual(members.all(graph("parity.even")), [even, odd]);
assert.equal(first.body, second.body);
assert.notEqual(first.definition, second.definition);

const [repeat, same] = members.all(graph("repeat"));
const [split, left, right] = members.all(graph("split"));
assert.equal(repeat.body, split.body);
assert.notEqual(repeat.definition, split.definition);
assert.deepEqual(same, left);
assert.deepEqual(left, right);

const sites = db.prepare(`
  SELECT e.site, o.expression, m.slot AS target
  FROM call_edge e
  JOIN checked_occurrence o ON o.graph = e.graph AND o.position = e.site
  JOIN checked_call c ON c.graph = e.graph AND c.number = e.callee
  JOIN member m ON m.graph = c.graph AND m.position = c.position
  WHERE e.graph = ? AND o.member = 0 ORDER BY e.site
`);
for (const [name, targets] of Object.entries({ first: [1, 2], second: [1, 2], repeat: [1, 1], split: [1, 2] })) {
  const [one, two, ...rest] = sites.all(graph(name));
  assert.deepEqual(rest, []);
  assert.deepEqual([one.target, two.target], targets);
  assert.equal(one.expression, two.expression);
  assert.notEqual(one.site, two.site);
}
assert.deepEqual(db.prepare("PRAGMA foreign_key_check").all(), []);
const firstGraph = graph("first");
db.close();

copyFileSync("store.db", "wrong-reference.db");
const wrongReference = new DatabaseSync("wrong-reference.db");
wrongReference.prepare("UPDATE reference SET target = 2 WHERE graph = ? AND member = 0 AND ordinal = 0")
  .run(firstGraph);
assert.deepEqual(wrongReference.prepare("PRAGMA foreign_key_check").all(), []);
wrongReference.close();

copyFileSync("store.db", "wrong-definition.db");
const wrongDefinition = new DatabaseSync("wrong-definition.db");
wrongDefinition.prepare("UPDATE member SET definition = ? WHERE graph = ? AND slot = 0")
  .run(second.definition, firstGraph);
wrongDefinition.close();
JS
for bad in wrong-reference.db wrong-definition.db; do
  if "$root/host/codebase" "$bad" build first invalid.wasm >message 2>&1; then exit 1; fi
  test ! -e invalid.wasm
  grep -Fq 'definition identity mismatch' message
done

# An edited row cannot silently change a program under its original ID.
"${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
db.exec("UPDATE expression SET value = '123' WHERE kind = 'amount'");
db.close();
JS
if codebase build fib stale.wasm >message 2>&1; then exit 1; fi
test ! -e stale.wasm
grep -Fq 'expression identity mismatch' message
echo "Stored definitions, revisions and checked calls passed"
