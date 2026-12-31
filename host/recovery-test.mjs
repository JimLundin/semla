// Exercise a restored toolchain on a disposable copy, with no checkout.
import assert from "node:assert/strict";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { run } from "./run.mjs";

const out = resolve(process.argv[2]), tools = join(out, "tools");
process.env.SEMLA_TOOLS = tools;
delete process.env.SEMLA_CODEBASE;
const { Store } = await import("./store.mjs");
const { latest, Program, set } = await import("./program.mjs");
const { rebuild, runGraph } = await import("./graph-program.mjs");
const reader = join(tools, "codebase.wasm");

// All file effects are local to this invocation. Even the lexer reads its
// input from the selected view. A miss is a Semla file error.
async function execute(bytes, files, lines = []) {
  const output = [], written = new Map();
  await run(bytes, {
    line() {
      if (!lines.length) throw Error("there are no more lines");
      return lines.shift();
    },
    print: text => output.push(text + "\n"),
    read(name) {
      if (written.has(name)) return written.get(name);
      if (Object.hasOwn(files, name)) return files[name];
      throw Error("no such file");
    },
    write: (name, data) => written.set(name, data),
  });
  return { said: output.join(""), written };
}

async function examples(store, at) {
  const { db } = store, program = Program.index(db, at);
  const suite = db.prepare("SELECT * FROM runtime_suite").get();
  const cases = JSON.parse(suite.cases), inputs = JSON.parse(suite.inputs);
  assert.ok(cases.length > 0);
  inputs["source.txt"] = Program.read(db, at).source("test/wasm/lexer");
  const output = [];
  for (const [name, module] of cases) {
    const bytes = await runGraph(store, program, module, "build");
    const { said } = await execute(bytes, inputs);
    output.push("--- " + name + ".semla\n" + said);
  }
  assert.equal(output.join("\n"), suite.expected);
  console.log(cases.length + " programs matched the saved expectations");
}

async function compiler(bytes, files, marker) {
  const { said, written } = await execute(bytes, files, ["fib"]);
  assert.ok(written.has("fib.wasm"), said);
  assert.equal(said.startsWith("recovered "), marker, said);
  assert.equal((await execute(written.get("fib.wasm"), {})).said, "6765\n");
  const wrong = await execute(bytes, files, ["wrong"]);
  assert.match(wrong.said, /^error:/);
  assert.equal(wrong.written.size, 0);
}

async function edit(store, at) {
  const { db } = store, before = Program.read(db, at);
  const module = "compiler/compile", main = before.find(module, "main");
  const original = before.text(main);
  const changed = original.replace("Print!(done)", 'Print!("recovered {done}")');
  assert.notEqual(changed, original, "update the edit probe for the current compiler entry point");
  const files = { "fib.semla": before.source("test/wasm/fib"), "wrong.semla": 'export main = () -> "tea" + 1\n' };
  for (const name of before.modules.values()) {
    if (name.startsWith("library/")) files[name + ".semla"] = before.source(name);
  }
  const digest = db.prepare("SELECT digest FROM authored WHERE definition = ? AND save = ?");
  const body = save => digest.get(main.definition, save).digest;
  const save = (text, version) => set(store, { who: "recovery test", why: "check compiler edit" },
    "--- " + module + " @" + version + "\n" + text);
  const edited = await save(changed, at);
  assert.notEqual(body(edited.save), body(main.save));
  console.log("Edited compiler/compile.main at save " + edited.save);
  await compiler(await rebuild(db, Program.index(db, edited.save), module, reader), files, true);
  const history = Program.read(db, at);
  assert.equal(history.text(history.find(module, "main")), original);
  const restored = store.restore(at, edited.save, { who: "recovery test", why: "restore save " + at });
  assert.equal(body(restored), body(main.save));
  const after = Program.read(db);
  assert.equal(after.text(after.find(module, "main")), original);
  assert.notEqual(body(edited.save), body(main.save));
  await compiler(readFileSync(join(tools, "semla.wasm")), files, false);
  console.log("The edited compiler and the original both ran fib and refused a type error");
  console.log("Restored the original compiler body at save " + restored + " and retained both earlier saves");
}

const work = mkdtempSync(join(tmpdir(), "rehearse-"));
try {
  const file = join(work, "test.semla");
  const original = new Store(join(out, "program.semla"));
  try {
    original.copy(file);
  } finally {
    original.close();
  }
  const store = new Store(file);
  try {
    const at = Number(readFileSync(join(tools, "save"), "utf8"));
    assert.equal(at, latest(store.db), "test a fresh restore of the latest save");
    const tasks = await Promise.allSettled([edit(store, at), examples(store, at)]);
    for (const task of tasks) if (task.status === "rejected") throw task.reason;
  } finally {
    store.close();
  }
} finally {
  rmSync(work, { recursive: true });
}
