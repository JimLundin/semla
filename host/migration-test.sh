#!/bin/sh
# Exercise publication and backup failures on a tiny program. The full
# compiler rebuild and edit are tested separately by host/rehearse.sh.
set -eu
export SEMLA_TOOLS
SEMLA_TOOLS=$(realpath "$1")
cd "$(dirname "$0")/.."
root=$PWD
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work"
mkdir cafe
move() {
  "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref "$root/host/move-in.mjs" shop.semla cafe
}
refuses() {
  if "$@" >message 2>&1; then echo "$* should have failed" >&2; exit 1; fi
}
echo 'export price = 42' >cafe/menu.semla
echo 'export main = () -> missing' >cafe/shop.semla
refuses move
grep -Fq missing message
test ! -e shop.semla
echo 'export main = (' >cafe/shop.semla
refuses move
grep -Fq 'never closed' message
test ! -e shop.semla
cat >cafe/shop.semla <<'SOURCE'
from menu import price
from terminal import Print!
export main = () -> Print!(price)
SOURCE
move
refuses move
grep -Fq 'already exists' message
"${NODE:-node}" "$root/host/present.mjs" shop.semla view
diff -r cafe view/cafe
rm -r cafe view
test "$("$root/host/semla" run shop.semla cafe/shop)" = 42
"$root/host/backup.sh" shop.semla "$SEMLA_TOOLS/codebase.wasm" kit >digest
sum=$(cut -d' ' -f1 digest)
refuses kit/host/recover.sh "$sum" bad-save 99
grep -Fq 'no such save' message
test ! -e bad-save/tools/save
echo broken >>kit/seed.wasm
refuses kit/host/recover.sh "$sum" broken
grep -Fq 'seed.wasm: FAILED' message
test ! -e broken

# Only the selected version belongs in a checkpoint. In particular, the
# old spelling of a renamed definition must disappear from its callers.
editor() { task=$1; shift; "$root/host/semla" "$task" shop.semla "$@"; }
editor comment cafe/menu.price private-discussion
editor rename cafe/menu.price cost --who private-author --why private-reason
editor set <<'SOURCE'
--- cafe/menu @2
export cost = 43
--- private
draft = "private-draft"
SOURCE
checkpoint() { "${NODE:-node}" "$root/host/checkpoint.mjs" shop.semla "$1" public.semla; }
refuses checkpoint 4
test ! -e public.semla
checkpoint 2
refuses checkpoint 2
"${NODE:-node}" "$root/host/present.mjs" public.semla view
grep -Fx 'export main = () -> Print!(cost)' view/cafe/shop.semla
test ! -e view/private.semla
if grep -aEq 'private-author|private-reason|private-discussion|private-draft' public.semla; then exit 1; fi
test "$("$root/host/semla" run public.semla cafe/shop)" = 42
test "$(editor run cafe/shop)" = 43
"$root/host/semla" rename public.semla cafe/menu.cost amount
"$root/host/semla" show public.semla cafe/shop | grep -Fx 'export main = () -> Print!(amount)'

# This is the public initial save. Use only its reader and host to
# open it. A broken checkpoint should fail before a long rebuild.
cd "$root/host/initial"
sha256sum -c CHECKSUMS
xz -dc program.semla.xz >"$work/initial.semla"
# Validate all bodies, including modules unreachable from any main.
"${NODE:-node}" --input-type=module - "$work/initial.semla" <<'JS'
import assert from "node:assert/strict";
import { DatabaseSync } from "node:sqlite";
import { Program } from "../program.mjs";
import { authoredReader, pins } from "../graph-edit.mjs";
import { expressionReader, load } from "../codebase.mjs";

const db = new DatabaseSync(process.argv[2], { readOnly: true });
assert.equal(db.prepare("PRAGMA integrity_check").get().integrity_check, "ok");
assert.deepEqual(db.prepare("PRAGMA foreign_key_check").all(), []);
assert.equal(db.prepare("SELECT count(*) AS n FROM comment").get().n, 0);
assert.equal(db.prepare("SELECT count(*) AS n FROM save").get().n, 1);
const program = Program.read(db), read = authoredReader(db), expression = expressionReader(db);
assert.equal(program.inModule.size, 194);
const counts = new Map();
function references(id) {
  if (counts.has(id)) return counts.get(id);
  const { kind, operands } = expression(id);
  const count = operands.reduce((n, child) => n + references(child), kind === "ref" ? 1 : 0);
  counts.set(id, count);
  return count;
}
let bodies = 0;
for (const row of program.rows.values()) {
  if (row.kind === "import") continue;
  const { body, targets } = read(row);
  assert.equal(references(body), targets.length);
  for (const id of targets) assert.ok(program.rows.has(id));
  bodies++;
}
assert.equal(bodies, 3316);
for (const [name, graph] of pins(db, 1)) {
  assert.ok(program.has(name));
  load(db, graph, true);
}
db.close();
JS
export SEMLA_CODEBASE="$PWD/seed.wasm"
test "$("$root/host/semla" run "$work/initial.semla" test/wasm/fib)" = 6765
# Sending a module with several import groups back unchanged is a no-op.
"$root/host/semla" show "$work/initial.semla" compiler/canonical compiler/link >"$work/draft"
"$root/host/semla" set "$work/initial.semla" <"$work/draft" | grep -Fx "nothing has changed"
echo "Migration, checkpoint, backup checks and the initial graph passed"
