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
editor() { task=$1; shift; "$root/host/semla" "$task" shop.semla "$@"; }
refuses() {
  if "$@" >message 2>&1; then echo "$* should have failed" >&2; exit 1; fi
}
editor new
editor set --who private-author --why private-reason <<'SOURCE'
--- cafe/menu
export old_price = 42
--- cafe/shop
from menu import old_price
from terminal import Print!
export main = () -> Print!(old_price)
SOURCE
editor comment cafe/menu.old_price private-discussion
editor rename cafe/menu.old_price price
editor set <<'SOURCE'
--- cafe/menu @2
export price = 43
--- private
secret = "private-draft"
SOURCE
checkpoint() { "${NODE:-node}" "$root/host/checkpoint.mjs" shop.semla "$1" public.semla; }
refuses checkpoint 4
test ! -e public.semla
checkpoint 2
refuses checkpoint 2
"${NODE:-node}" "$root/host/present.mjs" public.semla view
grep -Fx 'export main = () -> Print!(price)' view/cafe/shop.semla
test ! -e view/private.semla
if grep -aEq 'private-author|private-reason|private-discussion|private-draft|old_price' public.semla; then exit 1; fi
test "$("$root/host/semla" run public.semla cafe/shop)" = 42
test "$(editor run cafe/shop)" = 43
"$root/host/semla" rename public.semla cafe/menu.price cost
"$root/host/semla" show public.semla cafe/shop | grep -Fx 'export main = () -> Print!(cost)'
"$root/host/backup.sh" shop.semla "$SEMLA_TOOLS/codebase.wasm" kit >digest
sum=$(cut -d' ' -f1 digest)
refuses kit/host/recover.sh "$sum" bad-save 99
grep -Fq 'no such save' message
test ! -e bad-save/tools/save
echo broken >>kit/seed.wasm
refuses kit/host/recover.sh "$sum" broken
grep -Fq 'seed.wasm: FAILED' message
test ! -e broken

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
assert.ok(program.has("compiler/compile"));
assert.ok(program.has("compiler/codebase"));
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
assert.equal(bodies, db.prepare("SELECT count(*) AS n FROM authored").get().n);
for (const [name, graph] of pins(db, 1)) {
  assert.ok(program.has(name));
  load(db, graph, true);
}
db.close();
JS
export SEMLA_CODEBASE="$PWD/seed.wasm"
test "$("$root/host/semla" run "$work/initial.semla" test/wasm/fib)" = 6765

# A module can import from one place more than once. Sending its full
# presentation back unchanged must preserve all imports and save numbers.
"$root/host/semla" show "$work/initial.semla" compiler/canonical compiler/link >"$work/draft"
"$root/host/semla" set "$work/initial.semla" <"$work/draft" | grep -Fx "nothing has changed"
echo "Checkpoint, backup checks and the published graph passed"
