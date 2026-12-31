import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { fileURLToPath } from "node:url";

const directory = mkdtempSync(join(tmpdir(), "semla-checks."));
const tool = fileURLToPath(new URL("codebase", import.meta.url));
const store = join(directory, "edits.db");

function run(args, status = 0) {
  const result = spawnSync(tool, [store, ...args], { cwd: directory, encoding: "utf8" });
  assert.equal(result.status, status, result.stderr || result.error?.message);
  return status === 0 ? result.stdout : result.stderr;
}

function edit(source) {
  const path = join(directory, "example.semla");
  writeFileSync(path, "from terminal import Print!\n" + source);
  run(["import", "demo", path]);
  rmSync(path);
}

function snapshot(reused) {
  const db = new DatabaseSync(store, { readOnly: true });
  try {
    const { graph } = db.prepare("SELECT graph FROM binding ORDER BY revision DESC LIMIT 1").get();
    const rows = (table, columns = "*") =>
      db.prepare(`SELECT ${columns} FROM ${table} WHERE graph = ? ORDER BY 1, 2, 3`).all(graph);
    const calls = rows("checked_call");
    assert.ok(calls.length);
    assert.equal(calls.filter(c => c.reused).length, reused);
    return [
      rows("checked_call", "graph, number, root, callee, signature"),
      rows("checked_read"), rows("call_edge"), rows("checked_query"), rows("query_type"),
      rows("checked_occurrence"), rows("checked_target"),
      rows("general_contract"), rows("contract_dependency"), rows("contract_application"),
    ];
  } finally {
    db.close();
  }
}

function compare(reused) {
  run(["build", "demo", "incremental.wasm"]);
  const saved = snapshot(reused);
  run(["build", "demo", "clean.wasm", "--clean"]);
  assert.deepEqual(snapshot(0), saved);
  const [again, whole] = ["incremental.wasm", "clean.wasm"].map(name => readFileSync(join(directory, name)));
  assert.ok(again.equals(whole));
  for (const name of ["incremental.wasm", "clean.wasm"]) rmSync(join(directory, name));
  return saved;
}

function reject(expected) {
  const build = ["build", "demo", "rejected.wasm"];
  const error = run(build, 1);
  assert.match(error, expected);
  assert.equal(error, run([...build, "--clean"], 1));
  assert.ok(!existsSync(join(directory, "rejected.wasm")));
}

function chain(body, pattern = "x", application = "x |> helper") {
  edit(`helper = ${pattern} -> ${body}
mid = x -> ${application}
other = x -> x + 1
export main = () -> [
    3 |> other |> Print!
    1 |> mid |> Print!
]`);
}

function price(choices, amount) {
  edit(`Size: { ${choices} }
Box: (.size -> Size)
price = size -> size |> { Small -> ${amount}, Large -> 27 }
export main = () -> Box(.size = Small).size |> price |> Print!`);
}

function drinks(types) {
  edit(`Tea: (.price -> Int)
Coffee: (.price -> Int)
Juice: (.price -> Int)
Item: (.drink -> { ${types} })
price = { Tea -> 1, Coffee -> 2 }
export main = () -> [
    Item(.drink = Tea(.price = 3)).drink |> price |> Print!
    Item(.drink = Coffee(.price = 4)).drink |> price |> Print!
]`);
}

function refined(choices) {
  edit(`Size: { ${choices} }
Box: (.size -> Size)
remove_small = { Small -> ?, ...other -> other }
forward = x -> x
pack = x -> (.outer = (.kept = x))
export main = () -> [
    Box(.size = Medium).size |> remove_small |> forward |> pack |> {
        ? -> "removed"
        result -> result.outer.kept |> { Medium -> "medium", Large -> "large" }
    } |> Print!
    Small |> remove_small |> { ? -> "removed" } |> Print!
]`);
}

try {
  chain("x + 1");
  compare(0);
  const before = compare(4);
  chain("x + 1", "x", "helper(x)");
  assert.deepEqual(compare(4), before);
  const db = new DatabaseSync(store);
  db.exec("DELETE FROM call_edge WHERE caller IN (SELECT number FROM checked_call WHERE root)");
  db.close();
  compare(3);
  chain("x * 2");
  compare(3);
  chain('"coffee"');
  compare(1);
  chain('if x == 0 then "bad"? else x + 1');
  reject(/nothing takes care of `\? String`/);
  chain("[ x |> Print!, x + 1 ]");
  reject(/needs a `!`/);
  chain("x + 1", "(.first = x, .second = y)");
  reject(/no pattern here is for `Int`/);
  chain('x + "no"');
  reject(/each side of `\+`/);

  // A labelled head is one input, and its caller can be reused too.
  for (const [body, reused] of [["a + b", 0], ["a * b", 2]]) {
    edit(`Pair: (.left -> Int, .right -> Int)
join = (.left = a, .right = b) -> ${body}
both = pair -> join(pair)
export main = () -> Pair(.left = 3, .right = 4) |> both |> Print!`);
    compare(reused);
  }
  compare(3);
  edit(`Pair: (.left -> Int, .right -> String)
join = (.left = a, .right = b) -> a * b
both = pair -> join(pair)
export main = () -> Pair(.left = 3, .right = "4") |> both |> Print!`);
  reject(/each side of `\*`/);

  // How a fraction is worked out in wasm isn't stored, so such a check isn't either.
  for (const amount of [5, 7]) {
    edit(`half = n -> n / 2
twice = n -> half(n)
export main = () -> twice(${amount}) |> Print!`);
    compare(0);
  }

  price("Small, Large", 20);
  const smallAndLarge = compare(0);
  const [, reads] = smallAndLarge;
  assert.deepEqual(reads.map(r => r.kind).sort(), ["coverage", "label"]);
  assert.equal(reads.find(r => r.kind === "label").answer, reads.find(r => r.kind === "coverage").subject);
  price("Large, Small", 20);
  assert.deepEqual(compare(2), smallAndLarge);
  const missing = new DatabaseSync(store);
  missing.exec("DELETE FROM query_type");
  missing.close();
  compare(0);
  price("Small, Large", 21);
  compare(1);
  price("Small, Medium, Large", 21);
  reject(/no arm takes `Medium`\n  --> graph node 15/);

  drinks("Tea, Coffee");
  const menu = compare(0);
  drinks("Coffee, Tea");
  assert.deepEqual(compare(2), menu);
  const drinkTypes = run(["calls", "demo"]).match(/: \{ (@\d+), (@\d+) \} -> Int$/m);
  assert.ok(drinkTypes);
  assert.notEqual(drinkTypes[1], drinkTypes[2]);
  drinks("Tea, Coffee, Juice");
  reject(/no arm takes `@5`\n  --> graph node 33/);

  refined("Small, Medium, Large");
  compare(0);
  const refinedCalls = run(["calls", "demo"]);
  assert.match(refinedCalls, / -> @\d+\.\{ Large, Medium \} \?$/m);
  assert.match(refinedCalls, / -> \{\} \?$/m);
  assert.match(refinedCalls, /\.outer -> \(\.kept -> @\d+\.\{ Large, Medium \}\)/);
  refined("Small, Medium, Large, ExtraLarge");
  reject(/no arm takes `ExtraLarge`/);

  for (const [type, value, reused] of [["Int", "1", 0], ["String", '"one"', 1]]) {
    edit(`Box: (.size -> Int)
Extra: (.n -> ${type})
size_of = box -> box.size
export main = () -> [
    Box(.size = 5) |> size_of |> Print!
    Extra(.n = ${value}).n |> Print!
]`);
    compare(reused);
  }

  edit(`Box: (.size -> String)
Extra: (.n -> String)
size_of = box -> box.size
export main = () -> [
    Box(.size = 5) |> size_of |> Print!
    Extra(.n = "one").n |> Print!
]`);
  reject(/size.*has to be `String`/);

  edit(`from memory import New!, Load!
take = p -> Load!(p)
export main = () -> New!(1) |> take! |> Print!`);
  compare(0);
  compare(0);
  console.log("Incremental and clean calls, reads and diagnostics agree");
} finally {
  rmSync(directory, { recursive: true, force: true });
}
