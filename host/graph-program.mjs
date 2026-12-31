// Select a rooted graph from editor versions without reparsing their text.
import { readFileSync } from "node:fs";
import { compiler, decode, decodeGraph, expressionReader, format, generalContracts,
  identity, libraryInput, load, nameInput, number, recordCheck, save, saveContracts, saveExpressions,
  signatures, targetKeys, transaction } from "./codebase.mjs";
import { authoredReader, pins } from "./graph-edit.mjs";
import { inference } from "./incremental.mjs";
import { graphTool, imports, invoke, latest, Program, readable, wanted } from "./program.mjs";
import { Refused, refuse } from "./refused.mjs";

const savedType = readFileSync(new URL("./saved-type.sql", import.meta.url), "utf8");

// Build a temporary numbering, starting at the requested definition. Extra
// entry points and type declarations are checked but aren't part of its ID.
function projection(db, program, root, whole) {
  const module = program.modules.get(root.module), modules = imports(program, module);
  const read = expressionReader(db), nodes = new Map(), scopes = new Map();
  const member = authoredReader(db);
  const uses = db.prepare("SELECT name FROM library_import WHERE definition = ? AND save = ?");
  const order = [], slots = new Map(), tests = [], types = [], names = new Set();
  function slot(id) {
    if (!slots.has(id)) {
      slots.set(id, order.length);
      order.push(id);
    }
    return slots.get(id);
  }
  slot(root.definition);
  for (const id of modules) {
    if (program.modules.get(id).startsWith("library/")) continue;
    for (const row of program.inModule.get(id) ?? []) {
      if (row.kind === "import") {
        for (const { name } of uses.all(row.definition, row.save)) names.add(name);
      } else if (row.kind === "type") types.push(row.definition);
      else if (id === root.module && row.kind === "value" && row.name.startsWith("test_")) {
        tests.push(row.definition);
      }
    }
  }
  if (whole) {
    tests.forEach(slot);
    types.forEach(slot);
  }
  const manifest = pins(db, program.at).filter(([name, , implicit]) => implicit || names.has(name))
    .map(([name, graph]) => [name, graph]);
  if (!manifest.length || [...names].some(name => !manifest.some(([key]) => key === name))) {
    throw Error("incomplete saved library");
  }
  const members = [], handles = new Map();
  for (const id of order) {
    const row = program.rows.get(id);
    if (!row) throw Error("missing authored target");
    if (row.kind === "type") handles.set(slots.get(id), String(id));
    const { body: expression, targets: references } = member(row);
    const body = [];
    let ordinal = 0;
    function visit(key) {
      if (!nodes.has(key)) nodes.set(key, read(key));
      const { kind, value, operands } = nodes.get(key);
      if (kind === "private_field" || kind === "private_method" || kind === "private_method_this") {
        if (!scopes.has(row.module)) scopes.set(row.module, scopes.size);
      }
      body.push(kind, kind === "ref" ? String(slot(references[ordinal++])) : value, String(operands.length));
      operands.forEach(visit);
    }
    visit(expression);
    if (ordinal !== references.length) throw Error("invalid authored reference count");
    members.push({ module: row.module, body });
  }
  const data = libraryInput(db, manifest);
  if (whole && tests.length) data.push("semla-tests-1", String(tests.length), ...tests.map(id => String(slots.get(id))));
  data.push(format, String(order.length + scopes.size));
  for (const { module, body } of members) {
    if (scopes.has(module)) data.push("scoped", "", "2", "ref", String(order.length + scopes.get(module)), "0");
    for (const value of body) data.push(value);
  }
  for (const _ of scopes) data.push("domain", "", "1", "sum", "", "0");
  return { data, manifest, handles, extra: tests.length > 0 || types.some(id => !slots.has(id)) };
}

export function selection(db, entry) {
  const match = /^([^@.]+)(?:\.([A-Za-z]\w*))?(?:@(\d+))?$/.exec(entry);
  if (!match) refuse("expected MODULE[.DEFINITION][@SAVE]");
  const [, module, name = "main", save] = match, now = latest(db), at = save ? Number(save) : now;
  if (save && (!Number.isSafeInteger(at) || at < 1 || at > now)) refuse("there is no save " + save);
  return { program: Program.index(db, at), module, name };
}

async function rooted({ data, manifest, handles }, tool) {
  const { values } = await invoke("codebase", null, ["root", ...data, ...nameInput(handles)], tool);
  if (values[0] !== format) refuse(values.join("\n"));
  return { ...decode(values), manifest };
}

export async function exportRoot(store, entry, tool) {
  const { program, module, name } = selection(store.db, entry);
  const result = await rooted(projection(store.db, program, wanted(program, module + "." + name), false), tool);
  const library = new Map(result.manifest.map(([name, id]) => {
    const { data } = load(store.db, id, true);
    return [name, decodeGraph(data, 0)];
  }));
  return { ...result, manifest: undefined, library, names: spellings(program, result.names) };
}

function spellings(program, handles) {
  const names = new Map();
  for (const [slot, handle] of handles) {
    const row = program.rows.get(number(handle));
    if (row?.kind !== "type") throw Error("missing type name");
    names.set(slot, row.name);
  }
  return names;
}

// The first compiler after a restore has no caches or helper tools. Give it
// the complete authored projection, including tests and type declarations.
// The same build operation checks it with zero prior answers before linking.
export async function rebuild(db, program, module, reader) {
  const root = wanted(program, module + ".main");
  const { data, handles } = projection(db, program, root, true);
  const args = ["build", ...data, "0", ...nameInput(spellings(program, handles))];
  const { values, written } = await invoke("codebase", null, args, reader);
  if (written.length !== 1 || values[0] !== "semla-check-4") {
    refuse(module + ": " + (values.join("\n") || "graph build failed"));
  }
  return Buffer.from(written[0], "base64");
}

async function materialize(db, program, root, input, version) {
  const cached = db.prepare("SELECT graph, proof FROM saved_root WHERE save = ? AND definition = ?")
    .get(program.at, root.definition);
  const proof = (id, handles) => identity([version, input.data, [...input.handles], id, [...handles]]);
  if (cached && db.prepare("SELECT 1 FROM sqlite_schema WHERE name = 'saved_type'").get()) {
    const rows = db.prepare("SELECT slot, target FROM saved_type WHERE save = ? AND definition = ? ORDER BY slot");
    const handles = new Map(rows.all(program.at, root.definition).map(row => [row.slot, String(row.target)]));
    if (proof(cached.graph, handles) === cached.proof) {
      return { id: cached.graph, names: spellings(program, handles) };
    }
  }
  const data = await rooted(input, graphTool);
  return transaction(db, () => {
    const id = save(db, data);
    saveExpressions(db, data.derived);
    saveContracts(db, id, data.contracts);
    const handles = new Map([...data.names].sort(([a], [b]) => a - b));
    db.exec(savedType);
    db.prepare(`INSERT INTO saved_root VALUES (?, ?, ?, ?)
      ON CONFLICT(save, definition) DO UPDATE SET graph = excluded.graph, proof = excluded.proof`)
      .run(program.at, root.definition, id, proof(id, handles));
    db.prepare("DELETE FROM saved_type WHERE save = ? AND definition = ?").run(program.at, root.definition);
    const insert = db.prepare("INSERT INTO saved_type VALUES (?, ?, ?, ?)");
    for (const [slot, target] of handles) insert.run(program.at, root.definition, slot, number(target));
    return { id, names: spellings(program, handles) };
  });
}

// Only ask for ranges in the editable presentation after rejection. Its
// checker can improve a diagnostic but can never approve a graph or emit Wasm.
async function diagnostic(db, program, module, values) {
  const message = values.join("\n");
  if (message.includes("--> graph node")) {
    const view = Program.read(db, program.at);
    // The graph checker uses slot numbers where this view has names. Report
    // errors from the same save in its own terms, even when the words differ.
    const details = await invoke("check", view.sources(), [module]);
    const text = details.values.join("\n");
    if (text.startsWith("error:") && text.includes("--> ")) refuse(readable(view, text));
  }
  refuse(message || "graph check failed");
}

export async function runGraph(store, program, module, action, name = "main", print) {
  const { db } = store;
  if (!program.has(module)) refuse("there is no module " + module);
  const root = program.find(module, name);
  if (!root) refuse("there is no " + module + "." + name);
  const input = projection(db, program, root, false);
  if (input.extra && ["check", "build", "run"].includes(action)) {
    const full = projection(db, program, root, true);
    const { values } = await invoke("codebase", null, ["check", ...full.data], graphTool);
    if (values.length !== 1 || values[0] !== "checked") await diagnostic(db, program, module, values);
  }
  const current = compiler(graphTool, input.manifest);
  const { id, names } = await materialize(db, program, root, input, current.version);
  const graph = load(db, id);
  if (action === "contracts") return generalContracts(db, id, name, print);
  if (action === "calls") return signatures(db, id, name, print);
  if (action === "graph") {
    const { values } = await invoke("codebase", null, ["show", ...graph.data], graphTool);
    if (!values[0]?.startsWith("semla-terms-v3\n")) refuse(values.join("\n"));
    print(program.title(root) + "@" + program.at + " " + id);
    print(values[0]);
    return;
  }
  const analyze = action === "check";
  const checks = inference(db, graph, current.version, expressionReader(db), targetKeys(graph.members), identity);
  const args = [analyze ? "analyze" : "build", ...graph.data, ...checks.previous(id)];
  if (!analyze) args.push(...nameInput(names));
  const { values, written } = await invoke("codebase", null, args, graphTool);
  if (written.length !== (analyze ? 0 : 1) || values[0] !== "semla-check-4") await diagnostic(db, program, module, values);
  transaction(db, () => recordCheck(db, id, graph, values, checks));
  if (!analyze) return Buffer.from(written[0], "base64");
}

export async function check(store, program, module) {
  try {
    await runGraph(store, program, module, "check");
    store.passed(program.byName.get(module), program.at);
    return { passed: true, says: `${module}: nothing wrong` };
  } catch (why) {
    if (!(why instanceof Refused)) throw why;
    return { passed: false, says: why.message };
  }
}
