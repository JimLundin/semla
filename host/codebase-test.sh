#!/bin/sh
# Import, close the database, discard the source, and build by name.
set -eu
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
. "$root/host/inputs.sh"
cd "$work"

codebase() {
  "$root/host/codebase" store.db "$@"
}

run() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/run.mjs" "$1" </dev/null
}

echo 'export add = x -> x + 1' >maths.semla
"${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("unrelated.db");
db.exec("PRAGMA user_version = 3");
db.close();
const old = new DatabaseSync("version-3.db");
old.exec("PRAGMA application_id = 0x53454D4C; PRAGMA user_version = 3");
old.close();
JS
if "$root/host/codebase" unrelated.db import maths maths.semla add >message 2>&1; then exit 1; fi
grep -Fq 'not a Semla codebase' message
if "$root/host/codebase" version-3.db import maths maths.semla add >message 2>&1; then exit 1; fi
grep -Fq 'unsupported codebase version' message

cat >first.semla <<'SOURCE'
from terminal import Print!
from maths import add
export main = () -> 41 |> add |> Print!
SOURCE
codebase import demo first.semla >initial
codebase rename demo answer >renamed
codebase list 1 | diff -u initial -
codebase list | diff -u renamed -
test "$(cut -d' ' -f3 initial)" = "$(cut -d' ' -f3 renamed)"

# Module names, unused definitions, comments and local names can change.
cat >second.semla <<'SOURCE'
import terminal
unused = 100
# A new view
increment = number -> number + 1
export main = () -> increment(41) |> terminal.Print!
SOURCE
codebase import alias second.semla >alias
test "$(cut -d' ' -f3 initial)" = "$(cut -d' ' -f3 alias)"
sed -i 's/+ 1/+ 2/' maths.semla
codebase import answer first.semla >changed
test "$(cut -d' ' -f3 initial)" != "$(cut -d' ' -f3 changed)"
rm first.semla second.semla maths.semla
codebase show demo 1 >view
codebase show alias | diff -u view -
grep -Fq '@1 = (fn $ (+ $0 1))' view
codebase show answer | grep -Fq '@1 = (fn $ (+ $0 2))'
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
echo 'export main = () -> missing()' >invalid.semla
if codebase import answer invalid.semla >message 2>&1; then exit 1; fi
grep -Fq 'there is nothing called `missing`' message
codebase list | diff -u before -

# A graph can be named before it type checks. It must still go
# through the normal checker before any output is written.
echo 'export main = () -> "tea" + 1' >wrong.semla
codebase import broken wrong.semla
rm wrong.semla
if codebase build broken wrong.wasm >message 2>&1; then exit 1; fi
test ! -e wrong.wasm
grep -Fq 'each side of `+` has to be `Number`' message
grep -Fq -- '--> graph node ' message

# A function, its closure, a finite map and two outcome channels.
cat >values.semla <<'SOURCE'
from terminal import Print!
names = (200 = "ok", 201 = "créé\n世界")
describe = { 200 -> "ok", 201 -> "créé\n世界" }
apply = (.code = code, .f = f) -> code |> f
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
    (.code = 201, .f = names) |> apply |> Print!
    (.code = 201, .f = describe) |> apply |> Print!
    names |> label |> Print!
    0 |> show!
    1 |> show!
    2 |> show!
    0 |> divide |> Print!
    2 |> divide |> Print!
]
SOURCE
codebase import values values.semla
rm values.semla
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
cp "$docs/test/wasm/fib.semla" fib.semla
codebase import fib fib.semla
rm fib.semla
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
assert.equal(count("graph WHERE format = 'semla-graph-4'"), 5);
assert.ok(count("call_edge WHERE caller = callee"));
assert.ok(count("reference WHERE member = target"));
assert.ok(count(`checked_call c
  JOIN operand row ON row.expression = c.signature
  JOIN expression field ON field.id = row.child AND field.kind = 'field' AND field.value = 'effects'
  JOIN operand list ON list.expression = field.id
  JOIN operand reach ON reach.expression = list.child
  JOIN expression effect ON effect.id = reach.child
  WHERE c.root AND effect.kind = 'external' AND effect.value = 'terminal.Print'`));
assert.equal(count("expression WHERE kind = 'external' AND value = 'terminal.Print'"), 1);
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
assert.equal(count("checked_target"), 0);
db.close();
JS
codebase build fib rebuilt.wasm
test "$(run rebuilt.wasm)" = 6765
# Graph inspection works even for a definition with inputs and no main.
echo 'triple = n -> n * 3' >library_value.semla
codebase import maths.triple library_value.semla triple
rm library_value.semla
codebase show maths.triple | grep -Fq '@0 = (fn $ (* $0 3))'
if codebase build maths.triple triple.wasm >message 2>&1; then exit 1; fi
test ! -e triple.wasm
grep -Fq 'has to be a function that takes no input' message

cat >unit_calls.semla <<'SOURCE'
from terminal import Print!
identity = x -> x
constant = () -> 42
invoke = f -> f()
export direct = () -> [
    _ = identity()
    Print!(invoke((.get = constant).get))
]
export explicit = () -> [
    _ = identity(())
    Print!(invoke((.get = constant).get))
]
SOURCE
codebase import unit.direct unit_calls.semla direct >unit.direct
codebase import unit.explicit unit_calls.semla explicit >unit.explicit
test "$(cut -d' ' -f3 unit.direct)" = "$(cut -d' ' -f3 unit.explicit)"
rm unit_calls.semla
codebase build unit.direct unit.wasm
test "$(run unit.wasm)" = 42

cat >cycles.semla <<'SOURCE'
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
codebase import first cycles.semla first
codebase import second cycles.semla second
codebase import parity.even cycles.semla even
codebase import repeat cycles.semla repeat
codebase import split cycles.semla split
rm cycles.semla

# A definition has the same identity alone and under another root.
# Reaching a lookalike first must not reorder the inner union.
cat >nested.semla <<'SOURCE'
Tea: ()
Coffee: ()
Recipe: (.ingredient -> { Tea, Recipe })
Menu: (.recipe -> Recipe)
Item: (.drink -> { Tea, Coffee }, .special -> Tea)
With_tea: (.a -> Tea, .item -> Item)
With_coffee: (.a -> Coffee, .item -> Item)
SOURCE
for name in Recipe Menu Item With_tea With_coffee; do
  codebase import "$name" nested.semla "$name"
done
rm nested.semla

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
assert.deepEqual(members.all(graph("Menu"))[1], members.all(graph("Recipe"))[0]);
const item = members.all(graph("Item"))[0];
for (const name of ["With_tea", "With_coffee"]) {
  assert.deepEqual(members.all(graph(name))[2], item);
}
assert.notEqual(graph("With_tea"), graph("With_coffee"));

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
  JOIN operand owner ON owner.expression = c.callee AND owner.slot = 0
  JOIN checked_target t ON t.graph = c.graph AND t.target = owner.child
  JOIN member m ON m.graph = c.graph AND m.position = t.position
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

cat >functions.semla <<'SOURCE'
from terminal import Print!
make = fee -> n -> fee + n
inc = x -> x + 1
double = x -> x * 2
apply = f -> 10 |> f
export first = () -> [
    inc |> apply |> Print!
    double |> apply |> Print!
    f = if 2 == 3 then inc else double
    f |> apply |> Print!
    add = 5 |> make
    add |> apply |> Print!
    add6 = 6 |> make
    add6 |> apply |> Print!
]
export second = () -> [
    double |> apply |> Print!
    inc |> apply |> Print!
    f = if 2 == 3 then inc else double
    f |> apply |> Print!
    add = 5 |> make
    add |> apply |> Print!
]
SOURCE
codebase import functions functions.semla first
codebase import reordered functions.semla second
rm functions.semla
codebase build functions functions.wasm
codebase build reordered reordered.wasm
SEMLA_CODEBASE=/absent codebase calls functions >calls
grep -Fxq '@1: @2 -> Int' calls
grep -Fxq '@1: @3 -> Int' calls
grep -Eq '^@1: term[0-9]+\(\$0 = 5\) -> Int$' calls
grep -Eq '^@1: term[0-9]+\(\$0 = 6\) -> Int$' calls

cat >domains.semla <<'SOURCE'
Unit: ()
Impossible: {}
Blocked: (.value -> {})
export main = () -> Blocked(.value = ())
SOURCE
codebase import empty.product domains.semla Unit
codebase import empty.sum domains.semla Impossible
codebase import blocked domains.semla
rm domains.semla
codebase show empty.product | grep -Fxq '@0: ()'
codebase show empty.sum | grep -Fxq '@0: {}'
if codebase build empty.sum empty.wasm >message 2>&1; then exit 1; fi
test ! -e empty.wasm
grep -Fq 'has no `main`' message
if codebase build blocked blocked.wasm >message 2>&1; then exit 1; fi
test ! -e blocked.wasm
grep -Fq '`value` has to be `{}`, but this is `()`' message
grep -Fq -- '--> graph node ' message

cat >nat.semla <<'SOURCE'
from terminal import Print!
Nat: { Zero, Succ(Nat) }
Point: (.x -> Nat, .y -> Int)
count = n -> n |> { Zero -> 0, Succ(prev) -> 1 + count(prev) }
export main = () -> [
    value = Point(.x = Succ(Succ(Zero)), .y = 40)
    count(value.x) + value.y |> Print!
]
SOURCE
codebase import natural nat.semla Nat
codebase import count nat.semla
rm nat.semla
codebase show natural | grep -Fxq '@0: { Succ(@0), Zero }'
codebase show count | grep -Fxq '@2: { Succ(@2), Zero }'
codebase build count count.wasm
test "$(run count.wasm)" = 42

cat >product.semla <<'SOURCE'
from terminal import Print!
Point: (.z -> Int, .a -> Int)
number = n -> [
    n |> Print!
    n
]
export main = () -> [
    value = Point(.z = 40 |> number!, .a = 2 |> number!)
    value.z + value.a |> Print!
]
SOURCE
codebase import point product.semla
rm product.semla
codebase show point | grep -Fxq '@1: (.a -> Int, .z -> Int)'
codebase build point point.wasm
test "$(run point.wasm)" = "$(printf '40\n2\n42')"

echo 'export Color: { Same }' >color.semla
echo 'export Size: { Same }' >size.semla
cat >tags.semla <<'SOURCE'
from terminal import Print!
import color
import size
pick = n -> n |> { color.Same -> 1, size.Same -> 2 }
export main = () -> [
    color.Same |> pick |> Print!
    size.Same |> pick |> Print!
]
SOURCE
codebase import tags tags.semla
rm color.semla size.semla tags.semla
codebase build tags tags.wasm
test "$(run tags.wasm)" = "$(printf '1\n2')"

cp "$docs/test/selfhost/choice_payloads.semla" menu.semla
codebase import menu menu.semla >direct
sed -i 's/Special{ Tea, Coffee }/Special({ Tea, Coffee })/' menu.semla
codebase import grouped_menu menu.semla >grouped
test "$(cut -d' ' -f3 direct)" = "$(cut -d' ' -f3 grouped)"
sed -i 's/Tea, Coffee/Coffee, Tea/;s/Small, Medium, Large/Large, Small, Medium/;s/Medium, Large/Large, Medium/;s/Sold_out{}, Receipt/Receipt, Sold_out{}/' menu.semla
codebase import reordered_menu menu.semla >reordered
test "$(cut -d' ' -f3 direct)" = "$(cut -d' ' -f3 reordered)"
rm menu.semla
codebase show menu | grep -Fxq '@3: { Drink(@4), Receipt, Sold_out{}, Special{ @6, @5 } }'
codebase build menu menu.wasm
codebase build reordered_menu menu-reordered.wasm
codebase build grouped_menu grouped.wasm --clean
for example in menu menu-reordered grouped; do
  test "$(run "$example.wasm")" = "$(printf '1\n2\n2\n3\n4\n0')"
done

cp "$docs/test/selfhost/rows.semla" price.semla
codebase import price price.semla >original
previous=$(cut -d' ' -f1 original)
sed -i 's/Small, Large/Small, Medium, Large/' price.semla
codebase import price price.semla
rm price.semla
codebase build price old.wasm "$previous"
test "$(run old.wasm)" = 20
if codebase build price new.wasm >message 2>&1; then exit 1; fi
test ! -e new.wasm
grep -Fq 'no arm takes `Medium`' message
"${NODE:-node}" --input-type=module <<'JS'
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db");
const bindings = db.prepare("SELECT graph FROM binding WHERE name = ? ORDER BY revision DESC LIMIT 1");
const graph = name => bindings.get(name).graph;
db.exec(`
  CREATE TEMP VIEW arguments AS
  SELECT c.graph, c.callee, c.signature, value.kind, value.id
  FROM checked_call c
  JOIN operand row ON row.expression = c.signature
  JOIN expression field ON field.id = row.child AND field.kind = 'field' AND field.value = 'input'
  JOIN operand input ON input.expression = field.id
  JOIN expression value ON value.id = input.child
`);
const applied = db.prepare(`
  SELECT a.signature, a.id AS closure, owner.position
  FROM arguments a
  JOIN operand body ON body.expression = a.id AND body.slot = 0
  JOIN checked_target owner ON owner.graph = a.graph AND owner.target = body.child
  WHERE a.graph = ? AND a.kind = 'closure'
`);
const calls = applied.all(graph("functions"));
const reordered = applied.all(graph("reordered"));
assert.equal(calls.length, 4);
assert.equal(reordered.length, 3);
const signatures = new Set(calls.map(c => c.signature));
assert.equal(signatures.size, 4);
assert.equal(new Set(calls.map(c => c.closure)).size, 4);
assert.equal(new Set(calls.map(c => c.position)).size, 3);
for (const call of reordered) {
  const same = calls.find(c => c.closure === call.closure);
  assert.equal(call.signature, same.signature);
  assert.notEqual(call.position, same.position);
}
const alternatives = db.prepare("SELECT signature FROM arguments WHERE graph = ? AND kind = 'union'");
const full = alternatives.all(graph("functions"));
assert.equal(full.length, 1);
assert.deepEqual(alternatives.all(graph("reordered")), full);
const tags = db.prepare(`
  SELECT DISTINCT c.signature, t.position
  FROM arguments c JOIN operand owner ON owner.expression = c.id
  JOIN checked_target t ON t.graph = c.graph AND t.target = owner.child
  WHERE c.graph = ? AND c.kind = 'choice'
`).all(graph("tags"));
assert.equal(new Set(tags.map(t => t.signature)).size, 2);
assert.equal(new Set(tags.map(t => t.position)).size, 2);
const empty = db.prepare(`
  SELECT e.kind, count(*) AS copies FROM expression e
  WHERE e.kind IN ('sum', 'product') AND NOT EXISTS (SELECT 1 FROM operand WHERE expression = e.id)
  GROUP BY e.kind ORDER BY e.kind
`).all();
assert.deepEqual(empty.map(e => [e.kind, e.copies]), [["product", 1], ["sum", 1]]);
const prices = db.prepare(`
  SELECT m.position, m.definition, d.body, e.kind
  FROM binding b JOIN member m ON b.graph = m.graph JOIN definition d ON d.id = m.definition
  JOIN operand o ON d.body = o.expression JOIN expression e ON o.child = e.id
  WHERE b.name = 'price' AND e.kind = 'match' ORDER BY b.revision
`).all();
assert.equal(prices.length, 2);
assert.equal(prices[0].body, prices[1].body);
assert.notEqual(prices[0].definition, prices[1].definition);
assert.match(readFileSync("message", "utf8"), new RegExp(`--> graph node ${prices[1].position + 2}$`, "m"));
const fields = db.prepare(`
  SELECT e.value, count(*) AS copies FROM expression e
  WHERE e.kind = 'field' AND e.value IN ('Small', 'Medium', 'Large') GROUP BY e.value ORDER BY e.value
`).all();
assert.deepEqual(fields.map(f => [f.value, f.copies]), [["Large", 1], ["Medium", 1], ["Small", 1]]);
db.close();
JS

cat >sizes.semla <<'SOURCE'
from terminal import Print!
Size: { Small, Medium, Large }
export main = () -> (Medium = "M", Large = "L", Small = "S").join("") |> Print!
SOURCE
codebase import sizes sizes.semla >sizes
sed -i 's/Small, Medium, Large/Large, Small, Medium/' sizes.semla
codebase import reordered_sizes sizes.semla >reordered
test "$(cut -d' ' -f3 sizes)" = "$(cut -d' ' -f3 reordered)"
rm sizes.semla
codebase build sizes sizes.wasm
codebase build reordered_sizes sizes-reordered.wasm --clean
test "$(run sizes.wasm)" = LMS
test "$(run sizes-reordered.wasm)" = LMS

cat >applications.semla <<'SOURCE'
from terminal import Print!
Size: { Small, Large }
Box: (.size -> Size)
size_of = box -> box.size
price = { Small -> 20, Large -> 27 }
direct = box -> price(size_of(box))
piped = box -> size_of(box) |> price
equivalent = value -> price(value)
equivalent_pipe = value -> value |> price
literal = () -> price(Small)
literal_pipe = () -> Small |> price
keyed = box -> box("size")
zero = f -> f()
unit = f -> f(())
marked = f -> f!()
computed = (.f = f, .n = n) -> f(n)(n)
inputs_first = (.f = f, .n = n) -> n |> (f(n))
export main = () -> [
    order = Box(.size = Small)
    size = size_of(order)
    price(size) |> Print!
]
SOURCE
for definition in size_of keyed equivalent equivalent_pipe literal literal_pipe direct piped zero unit marked computed inputs_first; do
  codebase import "$definition" applications.semla "$definition"
done
codebase import applications applications.semla
rm applications.semla
codebase build applications applications.wasm
codebase build applications applications-warm.wasm
codebase build applications applications-clean.wasm --clean
for output in applications applications-warm applications-clean; do
  test "$(run "$output.wasm")" = 20
done
codebase infer size_of | grep -Fx 'size_of: (.size -> T, ...) -> T'
"${NODE:-node}" --input-type=module <<'JS'
import assert from "node:assert/strict";
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db", { readOnly: true });
const latest = db.prepare("SELECT max(id) AS id FROM revision").get().id;
const binding = db.prepare(`
  SELECT b.graph, m.definition FROM binding b
  JOIN member m ON m.graph = b.graph AND m.slot = 0
  WHERE b.revision = ? AND b.name = ?
`);
const identity = name => binding.get(latest, name);
assert.deepEqual(identity("equivalent"), identity("equivalent_pipe"));
assert.deepEqual(identity("literal"), identity("literal_pipe"));
assert.deepEqual(identity("zero"), identity("unit"));
for (const [left, right] of [
  ["size_of", "keyed"], ["direct", "piped"],
  ["zero", "marked"], ["computed", "inputs_first"],
]) {
  assert.notEqual(identity(left).definition, identity(right).definition);
}
const application = db.prepare(`
  SELECT e.kind, e.value, count(child.slot) AS operands
  FROM definition d JOIN expression fn ON fn.id = d.body
  JOIN operand body ON body.expression = fn.id AND body.slot = 1
  JOIN expression e ON e.id = body.child
  LEFT JOIN operand child ON child.expression = e.id
  WHERE d.id = ? GROUP BY e.id
`);
for (const [name, value, operands] of [
  ["size_of", "label:size", 1], ["keyed", "receiver", 2],
  ["zero", "receiver", 2], ["unit", "receiver", 2],
  ["marked", "receiver!", 2], ["inputs_first", "inputs", 2],
]) {
  assert.deepEqual({ ...application.get(identity(name).definition) }, { kind: "apply", value, operands });
}
db.close();
JS

cat >evaluation.semla <<'SOURCE'
from terminal import Print!
receiver = () -> [
    Print!("receiver")
    n -> n
]
input = () -> [
    Print!("input")
    7
]
export main = () -> [
    receiver!()(input!()) |> Print!
    input!() |> (receiver!()) |> Print!
    "tea:coffee".cut(":") |> {
        parts -> Print!(parts.before)
        ? -> Print!("missing")
    }
]
SOURCE
codebase import evaluation evaluation.semla
rm evaluation.semla
codebase build evaluation evaluation.wasm
run evaluation.wasm >actual
diff -u - actual <<'EXPECTED'
receiver
input
7
input
receiver
7
tea
EXPECTED

cat >labelled_inputs.semla <<'SOURCE'
from terminal import Print!
sum = (.first = a, .second = b) -> a + b
first = (.value = value) -> value
make = n -> x -> n + x
use = (.value = n, .lookup = f) -> n |> f
export main = () -> [
    sum(.first = 5, .second = 4) |> Print!
    use(.value = 3, .lookup = make(4)) |> Print!
    product = (.lookup = make(6))
    saved = product.lookup
    saved(5) |> Print!
    product.lookup(6) |> Print!
]
SOURCE
codebase import labelled labelled_inputs.semla >labelled-result
codebase import first_input labelled_inputs.semla first
sed 's/first = a, .second = b) -> a + b/first = left, .second = right) -> left + right/' \
  labelled_inputs.semla >renamed_inputs.semla
codebase import renamed_inputs renamed_inputs.semla >renamed-inputs-result
test "$(cut -d' ' -f3 labelled-result)" = "$(cut -d' ' -f3 renamed-inputs-result)"
rm labelled_inputs.semla renamed_inputs.semla
codebase infer first_input | grep -Fx 'first_input: (.value -> T) -> T'
codebase build labelled labelled.wasm
codebase build labelled labelled-warm.wasm
codebase calls labelled >labelled-warm.calls
codebase build labelled labelled-clean.wasm --clean
codebase calls labelled | diff -u labelled-warm.calls -
for output in labelled labelled-warm labelled-clean; do
  run "$output.wasm" >labelled-output
  diff -u - labelled-output <<'OUTPUT'
9
7
11
12
OUTPUT
done
# User effect requests refer to graph members, including in checked signatures.
cp "$docs/test/wasm/effects.semla" effects.semla
codebase import effects effects.semla
rm effects.semla
codebase build effects effects.wasm
codebase calls effects | grep -Eq '^@[0-9]+: .* ! @[0-9]+, @[0-9]+$'
test "$(run effects.wasm)" = "$(printf 'got 10\ngot 20\n30\ngot 20\ngot 1000\n1020\n73')"

# A computed label can refer to its receiver and make a value of that same type.
# The host receives the path before the bytes even though "bytes" sorts first.
cat >receipt.semla <<'SOURCE'
from file import Write_bytes!
from terminal import Print!
Box(Item): (
    .value -> Item
    .changed = v -> This(...this, .value = v)
)
export main = () -> [
    box = Box(.value = "before").changed("ok")
    Write_bytes!(.path = "proof.bin", .bytes = box.value.bytes) |> {
        -> Print!("wrote {box.value}")
        why? -> Print!(why)
    }
]
SOURCE
codebase import receipt receipt.semla
rm receipt.semla
codebase build receipt receipt.wasm
test "$(run receipt.wasm)" = "wrote ok"
test "$(cat proof.bin)" = ok

# Two alternatives bind the same names at different field positions.
# Reordering alternatives and renaming the locals preserve the graph.
cat >cross.semla <<'SOURCE'
from terminal import Print!
One: (.a -> Int, .b -> Int)
Two: (.a -> Int, .b -> Int)
diff = fee -> {
    { One(.a = x, .b = y), Two(.a = y, .b = x) } -> n -> x - y + fee + n
}
export main = () -> [
    Print!(diff(2)(One(.a = 9, .b = 2))(3))
    Print!(diff(2)(Two(.a = 9, .b = 2))(3))
]
SOURCE
sed 's/{ One(.a = x, .b = y), Two(.a = y, .b = x) }/{ Two(.a = y, .b = x), One(.a = x, .b = y) }/;s/\bx\b/debit/g;s/\by\b/paid/g' cross.semla >flipped.semla
sed 's/Two(.a = y, .b = x)/Two(.a = x, .b = y)/' cross.semla >parallel.semla
for name in cross flipped parallel; do
  codebase import "$name" "$name.semla" >"$name.id"
  rm "$name.semla"
  codebase build "$name" "$name.wasm"
done
test "$(cut -d' ' -f3 cross.id)" = "$(cut -d' ' -f3 flipped.id)"
test "$(cut -d' ' -f3 cross.id)" != "$(cut -d' ' -f3 parallel.id)"
test "$(run cross.wasm)" = "$(printf '12\n-2')"
test "$(run flipped.wasm)" = "$(run cross.wasm)"
test "$(run parallel.wasm)" = "$(printf '12\n12')"

# Local code can see both stored and computed private labels. A definition
# from another scope cannot acquire that access through a stored graph.
cat >items.semla <<'SOURCE'
export Item: (
    private .secret -> Int
    private .hidden = .secret + 1
    .open = .hidden
)
export item = Item(.secret = 40)
export read = value -> value.hidden
SOURCE
cat >shop.semla <<'SOURCE'
import items
from terminal import Print!
export main = () -> [
    Print!(items.read(items.item))
    Print!(items.item.open)
]
SOURCE
codebase import local_access shop.semla >original_scope
mv items.semla renamed.semla
sed -i 's/items/renamed/g' shop.semla
codebase import moved_access shop.semla >renamed_scope
test "$(cut -d' ' -f3 original_scope)" = "$(cut -d' ' -f3 renamed_scope)"
cat >forbidden.semla <<'SOURCE'
import renamed
from terminal import Print!
Other: (private .secret -> Int, .open = .secret)
export main = () -> [
    Print!(Other(.secret = 9).open)
    Print!(renamed.item.secret)
    Print!(renamed.item.hidden)
]
SOURCE
codebase import forbidden forbidden.semla
rm renamed.semla shop.semla forbidden.semla
codebase show local_access >local_scope
grep -Fq 'private .secret' local_scope
grep -Fq 'private .hidden' local_scope
# The first edge of the scoped root points to its scope marker. Walking
# the body before the marker used to give it a different number in show.
codebase show forbidden >private_view
scope=$("${NODE:-node}" --input-type=module <<'JS'
import { DatabaseSync } from "node:sqlite";
const db = new DatabaseSync("store.db", { readOnly: true });
const row = db.prepare(`
  SELECT r.target FROM binding b JOIN reference r ON r.graph = b.graph
  WHERE b.name = 'forbidden' AND r.member = 0 AND r.ordinal = 0
  ORDER BY b.revision DESC LIMIT 1
`).get();
console.log(row.target);
db.close();
JS
)
grep '^@0 ' private_view | grep -Fq "(scope @$scope)"
grep -Fxq "@$scope: {}" private_view
codebase build local_access local.wasm
test "$(run local.wasm)" = "$(printf '41\n41')"
if codebase build forbidden rejected.wasm >message 2>&1; then exit 1; fi
test ! -e rejected.wasm
grep -Fq '`secret` is private' message
grep -Fq '`hidden` is private' message
grep -Fq -- '--> graph node' message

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
"${NODE:-node}" "$root/host/incremental-test.mjs"
"${NODE:-node}" "$root/host/contracts-test.mjs"
