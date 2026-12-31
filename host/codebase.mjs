// Persistence for the compiler's resolved graph. The compiler supplies
// the nodes, their order and the targets of references.
import { installedLibrary } from "./library.mjs";
import { createHash } from "node:crypto";
import { accessSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { DatabaseSync } from "node:sqlite";
import { renderContract } from "./contracts.mjs";
import { inference } from "./incremental.mjs";
import { renderSignature } from "./signatures.mjs";
import { run } from "./run.mjs";

const format = "semla-graph-3";
const libraryFormat = "semla-library-1";
const pinnedFormat = "semla-graph-4";
const schema = readFileSync(new URL("./codebase.sql", import.meta.url), "utf8");
const namespace = readFileSync(new URL("./namespace.sql", import.meta.url), "utf8");
const bindingType = readFileSync(new URL("./binding-type.sql", import.meta.url), "utf8");
const librarySchema = readFileSync(new URL("./library.sql", import.meta.url), "utf8");
const contractSchema = readFileSync(new URL("./contracts.sql", import.meta.url), "utf8");
const contractFormat = "semla-contracts-1";
const unorderedDerived = new Set(["union", "effects", "requires", "contract_bindings", "product_shapes"]);

function number(value) {
  const n = Number(value);
  if (!Number.isSafeInteger(n) || n < 0 || String(n) !== value) throw Error("invalid graph index");
  return n;
}

const identity = data => createHash("sha256").update(JSON.stringify(data)).digest("hex");
const expressionId = ({ kind, value, operands }) => identity(["semla-expression-1", kind, value, operands]);

function stream(data, unordered = new Set(), cursor = 1) {
  const expressions = new Map();
  let position = 0;
  function next() {
    if (cursor >= data.length) throw Error("truncated graph");
    return data[cursor++];
  }
  function read(resolve) {
    const kind = next(), value = next(), arity = number(next());
    ++position;
    const scalar = resolve(kind, value, arity);
    const operands = [];
    for (let i = 0; i < arity; ++i) operands.push(read(resolve));
    const children = unordered.has(kind) ? [...new Set(operands)].sort() : operands;
    return add(kind, scalar, children);
  }
  function add(kind, value, operands) {
    const expression = { kind, value, operands };
    const id = expressionId(expression);
    if (!expressions.has(id)) expressions.set(id, expression);
    return id;
  }
  return { expressions, next, read, add, done: () => cursor === data.length,
    position: () => position, cursor: () => cursor };
}

function decodeGraph(data, start) {
  if (data[start] !== format) throw Error("missing graph header");
  const input = stream(data, new Set(), start + 1);
  const count = number(input.next()), members = [];
  for (let i = 0; i < count; ++i) {
    const targets = [], position = input.position();
    const body = input.read((kind, value, arity) => {
      if (kind !== "ref") return value;
      const target = number(value);
      if (target >= count || arity !== 0) throw Error("invalid reference");
      targets.push(target);
      return "";
    });
    members.push({ body, position, targets });
  }
  if (!count) throw Error("invalid graph boundary");
  return { data: data.slice(start, input.cursor()), expressions: input.expressions, members };
}

function decodeLibrary(data, start = 0) {
  const library = new Map();
  if (data[start] === libraryFormat) {
    const count = number(data[start + 1]);
    start += 2;
    for (let i = 0; i < count; ++i) {
      const name = data[start++];
      if (!/^library\/[a-z]+$/.test(name) || library.has(name)) throw Error("invalid library module");
      const module = decodeGraph(data, start);
      library.set(name, module);
      start += module.data.length;
    }
    if (!count) throw Error("missing library");
  }
  return { library, start };
}

function decode(data) {
  const { library, start } = decodeLibrary(data);
  const graph = decodeGraph(data, start);
  let boundary = start + graph.data.length;
  if (data[boundary++] !== "semla-names-1") throw Error("missing type names, rebuild the codebase tool");
  const count = number(data[boundary++]), names = new Map();
  for (let i = 0; i < count; ++i) {
    const slot = number(data[boundary++]), name = data[boundary++];
    if (!graph.members[slot] || names.has(slot) || !name) throw Error("invalid type name");
    names.set(slot, name);
  }
  const derived = stream(data.slice(boundary), unorderedDerived);
  const contracts = readContracts(derived, graph.members, data[boundary]);
  if (!derived.done()) throw Error("invalid contract boundary");
  return { ...graph, library, names, contracts, derived: derived.expressions };
}

export function nameInput(names) {
  const input = [String(names.size)];
  for (const [slot, name] of names) input.push(String(slot), name);
  return input;
}

function definitionId(members, root) {
  const order = [root], slots = new Map([[root, 0]]);
  const closure = ["semla-definition-1"];
  for (const slot of order) {
    const { body, targets } = members[slot];
    const references = targets.map(target => {
      if (!slots.has(target)) {
        slots.set(target, order.length);
        order.push(target);
      }
      return slots.get(target);
    });
    closure.push([body, references]);
  }
  return identity(closure);
}

function expressionReader(db) {
  const node = db.prepare("SELECT kind, value FROM expression WHERE id = ?");
  const edges = db.prepare("SELECT slot, child FROM operand WHERE expression = ? ORDER BY slot");
  return id => {
    const expression = node.get(id);
    if (!expression) throw Error("missing expression");
    expression.operands = edges.all(id).map(({ slot, child }, i) => {
      if (slot !== i) throw Error("invalid operand slot");
      return child;
    });
    if (expressionId(expression) !== id) throw Error("expression identity mismatch");
    return expression;
  };
}

function saveExpressions(db, expressions) {
  const readExpression = expressionReader(db);
  const node = db.prepare("INSERT INTO expression VALUES (?, ?, ?) ON CONFLICT(id) DO NOTHING");
  const edge = db.prepare("INSERT INTO operand VALUES (?, ?, ?)");
  for (const [key, { kind, value, operands }] of expressions) {
    if (node.run(key, kind, value).changes) {
      operands.forEach((child, slot) => edge.run(key, slot, child));
    } else {
      readExpression(key);
    }
  }
}

// The program and the standard library have separate member spaces.
// Include the manifest in the snapshot ID, keeping user definition IDs
// independent of the installed toolchain and its library version.
function graphId(data, manifest) {
  return manifest.length ? identity([pinnedFormat, manifest, data]) : identity(data);
}

function save(db, { data, expressions, members, library, manifest }) {
  manifest ??= [...(library ?? [])].map(([name, module]) => [name, save(db, module)]).sort(byName);
  const id = graphId(data, manifest);
  const version = manifest.length ? pinnedFormat : format;
  if (!db.prepare("INSERT INTO graph VALUES (?, ?) ON CONFLICT(id) DO NOTHING").run(id, version).changes) {
    load(db, id);
    return id;
  }
  if (manifest.length) {
    db.exec(librarySchema);
    const insert = db.prepare("INSERT INTO graph_library(graph, module, target) VALUES (?, ?, ?)");
    for (const [name, target] of manifest) insert.run(id, name, target);
  }
  saveExpressions(db, expressions);
  const definition = db.prepare("INSERT INTO definition VALUES (?, ?) ON CONFLICT(id) DO NOTHING");
  const readBody = db.prepare("SELECT body FROM definition WHERE id = ?");
  const member = db.prepare("INSERT INTO member VALUES (?, ?, ?, ?)");
  const reference = db.prepare("INSERT INTO reference VALUES (?, ?, ?, ?)");
  members.forEach(({ body, position }, slot) => {
    const key = definitionId(members, slot);
    if (!definition.run(key, body).changes && readBody.get(key).body !== body) {
      throw Error("definition identity mismatch");
    }
    member.run(id, slot, key, position);
  });
  members.forEach(({ targets }, slot) => {
    targets.forEach((target, ordinal) => reference.run(id, slot, ordinal, target));
  });
  return id;
}

function load(db, id, module = false) {
  const graph = db.prepare("SELECT format FROM graph WHERE id = ?").get(id);
  const pinned = graph?.format === pinnedFormat;
  if (graph?.format !== format && (!pinned || module)) throw Error("unsupported graph format, import this definition again");
  const manifest = pinned ? db.prepare("SELECT module, target FROM graph_library WHERE graph = ? ORDER BY module")
    .all(id).map(row => [row.module, row.target]) : [];
  if (pinned && !manifest.length) throw Error("missing library manifest");
  const members = db.prepare(`
    SELECT m.slot, m.definition, m.position, d.body
    FROM member m LEFT JOIN definition d ON d.id = m.definition
    WHERE m.graph = ? ORDER BY m.slot
  `).all(id);
  if (!members.length) throw Error("missing graph members");
  members.forEach((member, i) => {
    if (member.slot !== i || member.body === null) throw Error("invalid graph member");
    member.targets = [];
  });
  const references = db.prepare(`
    SELECT member, ordinal, target FROM reference WHERE graph = ? ORDER BY member, ordinal
  `).all(id);
  for (const { member, ordinal, target } of references) {
    const targets = members[member]?.targets;
    if (targets?.length !== ordinal || !members[target]) throw Error("invalid reference");
    targets.push(target);
  }

  const data = [format, String(members.length)];
  const readExpression = expressionReader(db);
  const expressions = new Map(), occurrences = [];
  members.forEach(({ body, position, targets, definition }, member) => {
    if (position !== occurrences.length) throw Error("invalid member position");
    let ordinal = 0;
    function visit(id, parent, slot) {
      if (!expressions.has(id)) expressions.set(id, readExpression(id));
      const { kind, value, operands } = expressions.get(id);
      const at = occurrences.length;
      const occurrence = { member, expression: id, kind, value, parent, slot };
      occurrences.push(occurrence);
      let scalar = value;
      if (kind === "ref") {
        if (ordinal >= targets.length) throw Error("missing reference");
        occurrence.target = targets[ordinal++];
        scalar = String(occurrence.target);
      }
      data.push(kind, scalar, String(operands.length));
      operands.forEach((child, slot) => visit(child, at, slot));
    }
    visit(body);
    if (ordinal !== targets.length) throw Error("unused reference");
    if (definitionId(members, member) !== definition) throw Error("definition identity mismatch");
  });
  if (graphId(data, manifest) !== id) throw Error("graph identity mismatch");
  if (!pinned) return { data, occurrences, members };
  return { data: libraryInput(db, manifest).concat(data), occurrences, members, manifest };
}

const byName = ([a], [b]) => a < b ? -1 : a > b ? 1 : 0;

function libraryInput(db, manifest) {
  const input = [libraryFormat, String(manifest.length)];
  for (const [name, target] of manifest) {
    const library = load(db, target, true);
    input.push(name, String(library.members.length));
    for (const { position } of library.members) {
      const entry = library.occurrences[position];
      if (entry.kind !== "export" && entry.kind !== "internal") throw Error("invalid library entry");
      input.push(entry.value);
    }
    for (const token of library.data.slice(2)) input.push(token);
  }
  return input;
}

function transaction(db, change) {
  db.exec("BEGIN IMMEDIATE");
  try {
    const result = change();
    db.exec("COMMIT");
    return result;
  } catch (err) {
    try {
      db.exec("ROLLBACK");
    } catch {} // A failed COMMIT may have ended the transaction.
    throw err;
  }
}

function latest(db) {
  return db.prepare("SELECT max(id) AS id FROM revision").get().id;
}

function lookup(db, revision, name) {
  const row = db.prepare("SELECT graph FROM binding WHERE revision = ? AND name = ?").get(revision, name);
  if (!row) throw Error(`no binding for ${name} at revision ${revision}`);
  return row.graph;
}

function checkSchema(db, importing = false) {
  const app = db.prepare("PRAGMA application_id").get().application_id;
  const version = db.prepare("PRAGMA user_version").get().user_version;
  if (app === 0 && version === 0 && importing && !db.prepare("SELECT 1 FROM sqlite_schema").get()) {
    db.exec(schema + namespace);
  } else if (app !== 0x53454D4C) throw Error("not a Semla codebase");
  else if (version !== 4 && version !== 5) throw Error("unsupported codebase version, reimport into a fresh database");
}

function migrateContracts(db) {
  if (db.prepare("PRAGMA user_version").get().user_version === 4) db.exec(contractSchema);
}

function publish(db, name, data, previous) {
  return transaction(db, () => {
    checkSchema(db, data !== null);
    const parent = latest(db);
    const id = data ? save(db, data) : lookup(db, parent, previous);
    if (data) {
      migrateContracts(db);
      saveExpressions(db, data.derived);
      saveContracts(db, id, data.contracts);
    }
    if (previous && previous !== name && db.prepare(
      "SELECT 1 FROM binding WHERE revision = ? AND name = ?"
    ).get(parent, name)) throw Error(`binding already exists: ${name}`);
    const { lastInsertRowid: revision } = db.prepare("INSERT INTO revision(parent) VALUES (?)").run(parent);
    db.prepare(`INSERT INTO binding SELECT ?, name, graph FROM binding
                WHERE revision = ? AND name <> ?`).run(revision, parent, previous ?? name);
    db.prepare("INSERT INTO binding VALUES (?, ?, ?)").run(revision, name, id);
    db.exec(bindingType);
    db.prepare(`INSERT INTO binding_type
      SELECT ?, CASE WHEN name = ? THEN ? ELSE name END, slot, spelling
      FROM binding_type WHERE revision = ? AND name IS NOT ?`).run(revision, previous ?? null, name, parent, data ? name : null);
    if (data) {
      const insert = db.prepare("INSERT INTO binding_type VALUES (?, ?, ?, ?)");
      for (const [slot, spelling] of data.names) insert.run(revision, name, slot, spelling);
    }
    return { revision, name, id };
  });
}

function targetKeys(members) {
  const counts = new Map();
  const keys = members.map(({ definition, position }) => {
    const ordinal = counts.get(definition) ?? 0;
    counts.set(definition, ordinal + 1);
    return at => identity(["semla-target-1", definition, ordinal, at - position]);
  });
  return (member, at) => keys[member](at);
}

function readContracts(input, members, format) {
  let ownerKeys;
  if (format !== contractFormat) throw Error("missing contract stream, rebuild the codebase tool");
  const contracts = new Map(), count = number(input.next());
  for (let i = 0; i < count; ++i) {
    const member = number(input.next());
    const contract = input.read((kind, value, arity) => {
      if (kind !== "contract_owner") return value;
      const slot = number(value);
      if (!members[slot] || arity !== 0) throw Error("invalid contract owner");
      ownerKeys ??= targetKeys(members.map((member, at) => ({
        ...member, definition: member.definition ?? definitionId(members, at),
      })));
      return ownerKeys(slot, members[slot].position);
    });
    if (!members[member] || contracts.has(member) || input.expressions.get(contract).kind !== "contract") {
      throw Error("invalid general contract");
    }
    const callees = Array.from({ length: number(input.next()) }, () => number(input.next()));
    contracts.set(member, { contract, callees });
  }
  return contracts;
}

function saveContracts(db, graph, contracts) {
  const prior = db.prepare("SELECT member, contract FROM general_contract WHERE graph = ?").all(graph);
  const remove = db.prepare("DELETE FROM general_contract WHERE graph = ? AND member = ?");
  for (const { member, contract } of prior) {
    if (contracts.get(member)?.contract !== contract) remove.run(graph, member);
  }
  const insert = db.prepare("INSERT INTO general_contract VALUES (?, ?, ?) ON CONFLICT DO NOTHING");
  for (const [member, { contract }] of contracts) insert.run(graph, member, contract);
  db.prepare("DELETE FROM contract_dependency WHERE graph = ?").run(graph);
  const dependency = db.prepare("INSERT INTO contract_dependency VALUES (?, ?, ?)");
  for (const [member, { callees }] of contracts) {
    for (const callee of callees) dependency.run(graph, member, callee);
  }
}

function recordCheck(db, id, { occurrences, members }, values, checks) {
  migrateContracts(db);
  const input = stream(values, unorderedDerived);
  const contracts = readContracts(input, members, input.next());
  const key = targetKeys(members);
  const targets = new Map(), calls = new Map(), edges = [];
  const occurrence = db.prepare(`
    INSERT INTO checked_occurrence VALUES (?, ?, ?, ?) ON CONFLICT(graph, position) DO NOTHING
  `);
  function recordPosition(position) {
    const node = occurrences[position];
    if (!node) throw Error("invalid checked occurrence");
    occurrence.run(id, position, node.member, node.expression);
    return node.member;
  }
  function resolve(kind, value, arity) {
    if (kind === "ref") throw Error("unresolved domain reference");
    if (kind !== "target") return value;
    if (arity !== 0) throw Error("invalid target");
    const position = number(value);
    const target = key(recordPosition(position), position);
    targets.set(target, position);
    return target;
  }
  db.prepare("DELETE FROM checked_call WHERE graph = ?").run(id);
  db.prepare("DELETE FROM checked_occurrence WHERE graph = ?").run(id);
  while (!input.done()) {
    const tag = input.next();
    if (tag === "call") {
      const index = number(input.next()), root = number(input.next()), state = number(input.next());
      const reused = state === 1 ? 1 : 0, noted = state === 2;
      const callee = input.read(resolve), signature = input.read(resolve);
      const closure = input.expressions.get(callee);
      if (calls.has(index) || closure.kind !== "closure" || input.expressions.get(signature).kind !== "signature") {
        throw Error("invalid checked call");
      }
      const owner = input.expressions.get(closure.operands[0]);
      const position = targets.get(owner.value);
      const reads = [], count = number(input.next());
      for (let i = 0; i < count; ++i) {
        const kind = input.next(), site = number(input.next());
        recordPosition(site);
        reads.push([site, kind, input.read(resolve), input.read(resolve)]);
      }
      const hasApplication = number(input.next());
      let application;
      if (hasApplication) {
        const member = occurrences[position]?.member;
        const summary = contracts.get(member);
        const bindings = input.read(resolve);
        if (hasApplication !== 1 || !summary || members[member].position !== position ||
            input.expressions.get(bindings).kind !== "contract_bindings") {
          throw Error("invalid contract application");
        }
        application = input.add("contract_application", "", [summary.contract, bindings]);
      }
      calls.set(index, { root, callee, signature, position, reads, reused, noted, application, dependencies: [] });
    } else if (tag === "edge") {
      edges.push([number(input.next()), number(input.next()), number(input.next())]);
    } else throw Error("invalid check record");
  }
  saveExpressions(db, input.expressions);
  saveContracts(db, id, contracts);
  const target = db.prepare("INSERT INTO checked_target VALUES (?, ?, ?)");
  for (const [value, position] of targets) {
    target.run(id, expressionId({ kind: "target", value, operands: [] }), position);
  }
  const call = db.prepare("INSERT INTO checked_call VALUES (?, ?, ?, ?, ?, ?)");
  const read = db.prepare("INSERT INTO checked_read VALUES (?, ?, ?, ?, ?, ?, ?)");
  const apply = db.prepare("INSERT INTO contract_application VALUES (?, ?, ?, ?)");
  let reused = 0;
  for (const [index, entry] of calls) {
    call.run(id, index, entry.root, entry.callee, entry.signature, entry.reused);
    entry.reads.forEach((fact, ordinal) => read.run(id, index, ordinal, ...fact));
    if (entry.application) apply.run(id, index, occurrences[entry.position].member, entry.application);
    reused += entry.reused;
  }
  const edge = db.prepare("INSERT INTO call_edge VALUES (?, ?, ?, ?, ?)");
  for (const [caller, callee, site] of edges) {
    const entry = calls.get(caller);
    const local = entry.position !== undefined;
    if (local) recordPosition(site);
    edge.run(id, caller, callee, local ? site : null, entry.dependencies.length);
    entry.dependencies.push([site, callee]);
  }
  checks.save(id, calls);
  return { reused, checked: calls.size - reused };
}

function generalContracts(db, graph, name, print = console.log) {
  if (db.prepare("PRAGMA user_version").get().user_version === 4) {
    throw Error("no stored contracts, run infer for this definition first");
  }
  const read = expressionReader(db);
  const members = db.prepare("SELECT definition, position FROM member WHERE graph = ? ORDER BY slot").all(graph);
  const key = targetKeys(members);
  const names = new Map(members.map(({ position }, slot) => [key(slot, position), "@" + slot]));
  for (const { member, contract } of db.prepare(`
    SELECT member, contract FROM general_contract WHERE graph = ? ORDER BY member
  `).all(graph)) {
    print(`${member === 0 ? name : "@" + member}: ${renderContract(read, contract, owner => names.get(owner) ?? "?")}`);
  }
}

function signatures(db, id, name, print = console.log) {
  const rows = db.prepare("SELECT * FROM checked_call WHERE graph = ? ORDER BY number").all(id);
  if (!rows.length) throw Error("no checked calls available, build this definition first");
  const members = db.prepare("SELECT definition, position FROM member WHERE graph = ? ORDER BY slot").all(id);
  const key = targetKeys(members);
  const targets = new Map();
  for (const { target, position, member } of db.prepare(`
    SELECT t.target, t.position, o.member FROM checked_target t
    JOIN checked_occurrence o ON o.graph = t.graph AND o.position = t.position WHERE t.graph = ?
  `).all(id)) {
    const expected = expressionId({ kind: "target", value: key(member, position), operands: [] });
    if (target !== expected) throw Error("checked target identity mismatch");
    targets.set(target, members[member].position === position ? "@" + member : "term" + position);
  }
  const render = renderSignature(expressionReader(db), targets);
  for (const { root, callee, signature } of rows) {
    print(render(callee, signature, root ? name : undefined));
  }
}

function compiler(tool, manifest) {
  const bytes = readFileSync(tool);
  const directory = manifest ? null : installedLibrary();
  const library = new Map();
  for (const name of manifest ? [] : readdirSync(directory).sort()) {
    if (name.endsWith(".semla")) library.set("library/" + name, readFileSync(resolve(directory, name), "utf8"));
  }
  const version = identity([createHash("sha256").update(bytes).digest("hex"), manifest ?? [...library]]);
  return { bytes, library, version };
}

async function invoke({ bytes, library }, input) {
  let cursor = 0, wasm;
  const values = [];
  await run(bytes, {
    line() {
      if (cursor >= input.length) throw Error("truncated graph");
      return input[cursor++];
    },
    print: value => values.push(value),
    read(name) {
      if (library.has(name)) return library.get(name);
      if (input[0] !== "import") throw Error("unexpected source read");
      return readFileSync(name, "utf8");
    },
    write(name, bytes) {
      if (input[0] !== "build" || name !== "graph.wasm") throw Error("unexpected compiler output");
      wasm = bytes;
    },
  });
  if (input[0] === "import") {
    if (values[0] !== format && values[0] !== libraryFormat) throw Error(values.join("\n") || "no graph returned");
    return decode(values);
  }
  if (input[0] === "show") {
    if (values.length !== 1 || !values[0].startsWith("semla-terms-v3\n") || cursor !== input.length) {
      throw Error(values.join("\n") || "could not read definition");
    }
    return values[0];
  }
  if (input[0] === "infer") {
    if (values[0] !== contractFormat || cursor !== input.length) {
      throw Error(values.join("\n") || "could not infer contracts");
    }
    return values;
  }
  if (!wasm || values[0] !== "semla-check-4" || cursor !== input.length) {
    throw Error(values.join("\n") || "build failed");
  }
  return { wasm, values };
}

// An explicit export into a standalone snapshot. Read the same resolved
// definitions and pinned libraries as the editor, even for historical saves.
async function importProgram(tool, file, entry) {
  const { Store } = await import("./store.mjs");
  const { exportRoot } = await import("./graph-program.mjs");
  const store = new Store(file);
  try {
    return await exportRoot(store, entry, tool instanceof URL ? fileURLToPath(tool) : tool);
  } finally {
    store.close();
  }
}

const usage = `usage: codebase DB import NAME SOURCE.semla [DEFINITION]
       codebase DB import-program NAME PROGRAM.semla MODULE[.DEFINITION][@SAVE]
       codebase DB rename NAME NEW_NAME
       codebase DB list [REVISION]
       codebase DB show NAME [REVISION]
       codebase DB calls NAME [REVISION]
       codebase DB contracts NAME [REVISION]
       codebase DB infer NAME [REVISION]
       codebase DB build NAME OUTPUT.wasm [REVISION] [--clean]`;

async function main([file, command, ...args]) {
  const clean = command === "build" && args.at(-1) === "--clean";
  if (clean) args.pop();
  const arities = new Map([
    ["import", [2, 3]], ["import-program", [3]], ["rename", [2]], ["list", [0, 1]],
    ["build", [2, 3]], ["calls", [1, 2]], ["show", [1, 2]],
    ["contracts", [1, 2]], ["infer", [1, 2]],
  ]);
  if (!file || !arities.get(command)?.includes(args.length) || args.some(x => !x)) throw Error(usage);
  const [name, path, arg] = args;
  const tool = process.env.SEMLA_CODEBASE ?? new URL("../_build/bootstrap/codebase.wasm", import.meta.url);
  let data;
  if (command === "import") {
    data = await invoke(compiler(tool), ["import", resolve(path).replace(/\.semla$/, ""), arg ?? "main"]);
  } else if (command === "import-program") {
    data = await importProgram(tool, path, arg);
  }
  const readOnly = ["calls", "contracts", "list", "show"].includes(command);
  if (!data && !readOnly) accessSync(file);
  const db = new DatabaseSync(file, { readOnly });
  try {
    db.exec("PRAGMA foreign_keys = ON; PRAGMA busy_timeout = 5000");
    if (readOnly || command === "build" || command === "infer") checkSchema(db);
    switch (command) {
      case "import":
      case "import-program":
      case "rename": {
        const result = data ? publish(db, name, data) : publish(db, path, null, name);
        console.log(result.revision, result.name, result.id);
        break;
      }
      case "list": {
        const revision = name ? number(name) : latest(db);
        const rows = db.prepare("SELECT name, graph FROM binding WHERE revision = ? ORDER BY name").all(revision);
        if (!rows.length) throw Error(`unknown revision ${revision}`);
        for (const row of rows) console.log(revision, row.name, row.graph);
        break;
      }
      case "show": {
        const id = lookup(db, path ? number(path) : latest(db), name);
        const graph = load(db, id);
        console.log(await invoke(compiler(tool, graph.manifest), ["show", ...graph.data]));
        break;
      }
      case "calls":
        signatures(db, lookup(db, path ? number(path) : latest(db), name), name);
        break;
      case "contracts":
        generalContracts(db, lookup(db, path ? number(path) : latest(db), name), name);
        break;
      case "infer": {
        const id = lookup(db, path ? number(path) : latest(db), name);
        const graph = load(db, id);
        const values = await invoke(compiler(tool, graph.manifest), ["infer", ...graph.data]);
        const input = stream(values, unorderedDerived);
        const contracts = readContracts(input, graph.members, values[0]);
        if (!input.done()) throw Error("invalid contract boundary");
        transaction(db, () => {
          migrateContracts(db);
          saveExpressions(db, input.expressions);
          saveContracts(db, id, contracts);
        });
        generalContracts(db, id, name);
        break;
      }
      case "build": {
        const revision = arg ? number(arg) : latest(db);
        const id = lookup(db, revision, name);
        const graph = load(db, id);
        const names = new Map();
        if (db.prepare("SELECT 1 FROM sqlite_schema WHERE name = 'binding_type'").get()) {
          const rows = db.prepare("SELECT slot, spelling FROM binding_type WHERE revision = ? AND name = ?");
          for (const { slot, spelling } of rows.all(revision, name)) names.set(slot, spelling);
        }
        const current = compiler(tool, graph.manifest);
        const checks = inference(db, graph, current.version, expressionReader(db), targetKeys(graph.members), identity);
        const plans = clean ? ["0"] : checks.previous(id);
        const { wasm: bytes, values } = await invoke(current, ["build", ...graph.data, ...plans, ...nameInput(names)]);
        const stats = transaction(db, () => recordCheck(db, id, graph, values, checks));
        writeFileSync(path, bytes, { flag: "wx" });
        console.log(`${path}: ${bytes.length} bytes`);
        console.log(`Checked ${stats.checked} calls, reused ${stats.reused}`);
      }
    }
  } finally {
    db.close();
  }
}

export const graphSchema = schema + librarySchema + contractSchema;
export { byName, compiler, decode, decodeGraph, decodeLibrary, expressionReader, format,
  generalContracts, identity, libraryInput, load, number, recordCheck, save, saveContracts,
  saveExpressions, signatures, targetKeys, transaction };

if (import.meta.main) main(process.argv.slice(2)).catch(err => {
  console.error(err.message);
  process.exitCode = 1;
});
