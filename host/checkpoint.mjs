// Rebuild one save in a fresh database. Never publish a copy of the live
// file, even after deleting rows. Its history and unused pages are private.
import { DatabaseSync } from "node:sqlite";
import { decodeGraph, expressionReader, load } from "./codebase.mjs";
import { editGraph, pins } from "./graph-edit.mjs";
import { Program, tablesOf } from "./program.mjs";
import { create, readVersions, Store } from "./store.mjs";

const [file, save, out] = process.argv.slice(2);
if (!out || process.argv.length !== 5) throw Error("usage: checkpoint.mjs COPY SAVE NEW_DATABASE");

// A rename leaves the original spelling in old callers. Materialize the
// current names and rebase the byte ranges, keeping every target handle.
function presentation(program, row) {
  const text = program.text(row);
  if (row.text === text) return row;
  let offset = 0;
  const links = row.links.map(({ start, stop, kind, target }) => {
    const from = start + offset;
    if (kind === "definition") offset += Buffer.byteLength(program.rows.get(target).name) - (stop - start);
    return { start: from, stop: stop + offset, kind, target };
  });
  return { ...row, text, links };
}

function checkpoint(db, at) {
  const stamp = db.prepare("SELECT at FROM save WHERE id = ?").get(at);
  if (!stamp) throw Error("no such save " + at);
  const program = Program.read(db, at);
  const ids = [...program.rows.keys()].sort((a, b) => a - b);
  const modules = new Map([...program.modules].filter(([id]) => program.inModule.has(id)));
  const rows = new Map(ids.map(id => [id, presentation(program, program.rows.get(id))]));
  const current = new Program(modules, rows, at);
  const edit = editGraph(current);
  readVersions(db, current, ids, edit);
  const read = expressionReader(db), counts = new Map();
  function references(id) {
    if (counts.has(id)) return counts.get(id);
    const node = read(id);
    edit.expressions.set(id, node);
    const count = node.operands.reduce((n, child) => n + references(child), node.kind === "ref" ? 1 : 0);
    counts.set(id, count);
    return count;
  }
  for (const { body, targets } of edit.bodies.values()) {
    if (references(body) !== targets.length) throw Error("invalid authored reference count");
  }
  for (const [name, graph, implicit] of pins(db, at)) {
    edit.library.set(name, decodeGraph(load(db, graph, true).data, 0));
    if (implicit) edit.implicit.add(name);
  }
  for (const uses of edit.uses.values()) {
    if (uses.some(name => !edit.library.has(name))) throw Error("missing pinned import");
  }
  create(out);
  const store = new Store(out);
  try {
    const about = { at: stamp.at, who: "", why: "published checkpoint" };
    if (!store.save(0, about, tablesOf(current, ids), edit)) throw Error("expected a fresh database");
    const saved = Program.read(store.db);
    for (const name of modules.values()) {
      if (saved.source(name) !== program.source(name)) throw Error("changed presentation of " + name);
    }
    // Only these public runtime fixtures travel with an offline recovery.
    if (db.prepare("SELECT 1 FROM sqlite_schema WHERE type='table' AND name='runtime_suite'").get()) {
      const suite = db.prepare("SELECT cases, inputs, expected FROM runtime_suite").get();
      for (const [, module] of JSON.parse(suite.cases)) {
        if (!saved.find(module, "main")?.exported) throw Error("missing runtime example " + module);
      }
      store.db.exec("CREATE TABLE runtime_suite (cases TEXT NOT NULL, inputs TEXT NOT NULL, expected TEXT NOT NULL) STRICT");
      store.db.prepare("INSERT INTO runtime_suite VALUES (?, ?, ?)").run(suite.cases, suite.inputs, suite.expected);
    }
    console.log(modules.size + " modules with " + edit.bodies.size + " definitions from save " + at);
  } finally {
    store.close();
  }
}

if (!/^[1-9]\d*$/.test(save) || !Number.isSafeInteger(Number(save))) throw Error("expected a save number");
const db = new DatabaseSync(file, { readOnly: true });
try {
  if (db.prepare("SELECT format FROM semla").get()?.format !== 2) throw Error("expected a graph database");
  checkpoint(db, Number(save));
} finally {
  db.close();
}
