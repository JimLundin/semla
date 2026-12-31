import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { existsSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { fileURLToPath } from "node:url";

const directory = mkdtempSync(join(tmpdir(), "rostfri-contracts."));
const tool = fileURLToPath(new URL("codebase", import.meta.url));
const store = join(directory, "contracts.db");

function run(args, status = 0, env = process.env) {
  const result = spawnSync(tool, [store, ...args], { cwd: directory, encoding: "utf8", env });
  assert.equal(result.status, status, result.stderr || result.error?.message);
  return status === 0 ? result.stdout : result.stderr;
}

function publish(name, source, root) {
  const path = join(directory, "example.fri");
  writeFileSync(path, source);
  const line = run(["import", name, path, ...(root ? [root] : [])]);
  rmSync(path);
  return line.trim().split(" ")[2];
}

function database(read) {
  const db = new DatabaseSync(store);
  try {
    db.exec("PRAGMA foreign_keys = ON");
    return read(db);
  } finally {
    db.close();
  }
}

function snapshot(graph) {
  const rows = (db, table) => db.prepare(`SELECT * FROM ${table} WHERE graph = ? ORDER BY 1, 2, 3`).all(graph);
  return database(db => ({
    contracts: rows(db, "general_contract"), calls: rows(db, "contract_dependency"),
    applications: rows(db, "contract_application"),
    signatures: rows(db, "checked_call").map(({ reused, ...call }) => call),
  }));
}

function exercise(name, graph, expected) {
  function build(path, ...flags) {
    run(["build", name, path, ...flags]);
    const result = spawnSync(process.execPath, ["--wasm-wasmfx", "--wasm-stringref",
      fileURLToPath(new URL("run.mjs", import.meta.url)), join(directory, path)], { encoding: "utf8" });
    assert.equal(result.status, 0, result.stderr);
    assert.equal(result.stdout, expected);
    rmSync(join(directory, path));
  }
  build("incremental.wasm");
  const checked = snapshot(graph);
  build("clean.wasm", "--clean");
  assert.deepEqual(snapshot(graph), checked);
  assert.ok(checked.applications.length);
  return checked;
}

function reject(name, expected) {
  const args = ["build", name, "rejected.wasm"];
  const error = run(args, 1);
  assert.match(error, expected);
  assert.equal(run([...args, "--clean"], 1), error);
  assert.ok(!existsSync(join(directory, "rejected.wasm")));
}

const size = "size_of = box -> box.size\n";

try {
  const alone = publish("size_of", size, "size_of");
  const view = "size_of: (.size -> T, ...) -> T\n";
  assert.equal(run(["contracts", "size_of"], 0, { ...process.env, ROSTFRI_CODEBASE: "/absent" }), view);
  const original = snapshot(alone);
  assert.equal(original.signatures.length, 0);
  assert.equal(original.contracts.length, 1);
  assert.deepEqual(original.applications, []);
  run(["rename", "size_of", "payload_of"]);
  assert.equal(run(["contracts", "payload_of"]), view.replace("size_of", "payload_of"));
  database(db => db.prepare("DELETE FROM general_contract WHERE graph = ?").run(alone));
  assert.equal(run(["contracts", "size_of", "1"]), "");
  assert.equal(run(["infer", "size_of", "1"]), view);
  assert.deepEqual(snapshot(alone), original);
  const sizeContract = original.contracts[0].contract;

  // A version 4 database has the authored graph and no contract tables.
  database(db => {
    db.exec(`DROP TABLE contract_application;
      DROP TABLE contract_dependency;
      DROP TABLE general_contract;
      PRAGMA user_version = 4`);
  });
  assert.equal(run(["infer", "size_of", "1"]), view);
  assert.deepEqual(snapshot(alone), original);

  const nested = publish("pair", size + `
nested = envelope -> size_of(envelope.box)
pair = (.left = left, .right = right) -> [
    a = size_of(left)
    b = right |> nested
    (.first = a, .second = b)
]
`, "pair");
  const pairView = run(["contracts", "pair"]);
  assert.match(pairView, /^pair: \(\.left -> \(\.size -> T, \.\.\.\), \.right -> \(\.box -> \(\.size -> U, \.\.\.\), \.\.\.\)\) -> \(\.first -> T, \.second -> U\)$/m);
  assert.match(pairView, /^@\d+: \(\.box -> \(\.size -> T, \.\.\.\), \.\.\.\) -> T$/m);
  const composed = snapshot(nested);
  assert.equal(composed.calls.length, 3);
  assert.ok(composed.contracts.some(row => row.contract === sizeContract));
  assert.equal(run(["infer", "pair"]), pairView);
  const nestedMember = composed.calls.find(row => row.member !== 0).member;
  const nestedContract = composed.contracts.find(row => row.member === nestedMember).contract;

  const discarded = publish("discarded", size + `
keep_box = box -> [
    _ = size_of(box)
    box
]
`, "keep_box");
  assert.match(run(["contracts", "discarded"]), /^discarded: T with \(\.size -> U, \.\.\.\) -> T$/m);
  assert.equal(snapshot(discarded).calls.length, 1);

  const multi = publish("multi", size + `
from terminal import Print!
Counted: (.size -> Int)
Named: (.size -> String, .other -> Int)
Envelope: (.box -> Named)
take_both = (.a = a, .b = b) -> (.first = size_of(a), .second = size_of(b.box))
export main = () -> [
    both = take_both(.a = Counted(.size = 17), .b = Envelope(.box = Named(.size = "tea", .other = 1)))
    both.first |> Print!
    both.second |> Print!
]
`);
  const checked = exercise("multi", multi, "17\ntea\n");
  const sizeMembers = checked.contracts.filter(row => row.contract === sizeContract);
  assert.equal(sizeMembers.length, 1);
  const applications = checked.applications.filter(row => row.member === sizeMembers[0].member);
  assert.equal(new Set(applications.map(row => row.application)).size, 2);

  function box(rows, values) {
    return publish("edit", size + `
from terminal import Print!
Contents: (${rows})
Box: (.box -> Contents)
through = box -> size_of(box.box)
export main = () -> Box(.box = Contents(${values})) |> through |> Print!
`);
  }
  function projection(graph, output) {
    const checked = exercise("edit", graph, output);
    return [sizeContract, nestedContract].map(contract => {
      const { member } = checked.contracts.find(row => row.contract === contract);
      const { application } = checked.applications.find(row => row.member === member);
      return application;
    });
  }
  const int = projection(box(".size -> Int", ".size = 1"), "1\n");
  const extra = projection(box(".size -> Int, .unused -> String", '.size = 1, .unused = "unused"'), "1\n");
  assert.deepEqual(extra, int);
  const text = projection(box(".size -> String", '.size = "one"'), "one\n");
  text.forEach((application, i) => assert.notEqual(application, int[i]));
  const missing = box(".other -> Int", ".other = 1");
  assert.deepEqual(new Set(snapshot(missing).contracts.map(row => row.contract)), new Set([nestedContract, sizeContract]));
  reject("edit", /has no label `size`/);
  assert.deepEqual(snapshot(missing).applications, []);

  const computed = size + `
from terminal import Print!
Box: (.size = 2, .count -> Int)
export main = () -> Box(.count = 1) |> size_of |> Print!
`;
  const computedPath = join(directory, "computed.fri");
  writeFileSync(computedPath, computed);
  assert.match(run(["import", "computed", computedPath], 1), /no definition identity yet for a computed label/);

  publish("remove_x", "remove_x = (.x = x, ...rest) -> rest\n", "remove_x");
  publish("ignore_extra", "ignore_extra = (.x = x, ...) -> x\n", "ignore_extra");
  publish("exact_x", "exact_x = (.x = x) -> x\n", "exact_x");
  const offline = { ...process.env, ROSTFRI_CODEBASE: "/absent" };
  assert.equal(run(["contracts", "remove_x"], 0, offline), "remove_x: (.x -> T, ...R) -> (...R)\n");
  assert.equal(run(["contracts", "ignore_extra"], 0, offline), "ignore_extra: (.x -> T, ...) -> T\n");
  assert.equal(run(["contracts", "exact_x"], 0, offline), "exact_x: (.x -> T) -> T\n");
  assert.equal(run(["infer", "remove_x"]), "remove_x: (.x -> T, ...R) -> (...R)\n");

  publish("select_tail", `
remove_x = (.x = x, ...rest) -> rest
select_tail = value -> remove_x(value).y
`, "select_tail");
  assert.match(run(["contracts", "select_tail"], 0, offline),
    /^select_tail: \(\.x -> T, \.y -> U, \.\.\.\) -> U$/m);

  const productRest = publish("product_rest", `
from terminal import Print!
remove_x = (.x = x, ...rest) -> rest
export main = () -> remove_x(.x = 0, .y = 23).y |> Print!
`);
  exercise("product_rest", productRest, "23\n");

  const sumRest = publish("sum_rest", `
from terminal import Print!
Size: { Small, Medium, Large }
Box: (.size -> Size)
remove_small = { Small -> ?, ...other -> other }
export main = () -> Box(.size = Medium).size |> remove_small |> {
    ? -> "removed"
    Medium -> "medium"
    Large -> "large"
} |> Print!
`);
  assert.match(run(["contracts", "sum_rest"], 0, offline), /@\d+: \{ @\d+\.Small, \.\.\.R \} -> \{ \.\.\.R \} \?/);
  exercise("sum_rest", sumRest, "medium\n");

  const nestedSource = `
from terminal import Print!
Size: { Small, Medium, Large }
Order: { Drink(Size), Receipt }
Box: (.order -> Order)
remove_small = { Drink(Small) -> ?, ...other -> other }
export main = () -> Box(.order = Drink(Medium)).order |> remove_small |> {
    ? -> "removed"
    Drink{ Medium, Large } -> "drink"
    Receipt -> "receipt"
} |> Print!
`;
  const nestedRest = publish("nested_rest", nestedSource);
  const grouped = nestedSource.replace("Drink{ Medium, Large }", "Drink({ Medium, Large })");
  assert.equal(publish("nested_grouped", grouped), nestedRest);
  run(["build", "nested_rest", "nested.wasm"]);
  const nestedCalls = run(["calls", "nested_rest"], 0, offline);
  assert.match(nestedCalls, / -> @\d+\.\{ Drink\{ Medium, Large \}, Receipt \} \?$/m);
  const nestedChecked = snapshot(nestedRest);
  run(["build", "nested_rest", "nested-clean.wasm", "--clean"]);
  assert.deepEqual(snapshot(nestedRest), nestedChecked);

  publish("nested_missing", nestedSource.replace("Drink{ Medium, Large }", "Drink(Medium)"));
  reject("nested_missing", /no arm takes `Drink` with `Large` in it/);

  const unsupported = [
    'work = x -> x.size |> { 1 -> 0, ... -> 1 }',
    'work = x -> x.size?',
    'work = x -> work(x)',
    'first = x -> second(x)\nsecond = x -> first(x)\nwork = x -> first(x)',
    'work = f -> f(1)',
    'from terminal import Print!\nwork = x -> Print!(x.size)',
    'from memory import Load!\nwork = x -> Load!(x)',
  ];
  for (const source of unsupported) {
    publish("fallback", source + "\n", "work");
    assert.equal(run(["contracts", "fallback"]), "");
  }
  console.log("Structural contracts, checked applications and clean builds agree");
} finally {
  rmSync(directory, { recursive: true, force: true });
}
