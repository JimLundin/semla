// Persistence for the compiler's resolved graph. The compiler supplies
// the nodes, their order and the targets of references.
import { createHash } from "node:crypto";
import { accessSync, readFileSync, writeFileSync } from "node:fs";
import { resolve } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { run } from "./run.mjs";

const format = "rostfri-graph-1";
const schema = readFileSync(new URL("./codebase.sql", import.meta.url), "utf8");

function number(value) {
  const n = Number(value);
  if (!Number.isSafeInteger(n) || n < 0 || String(n) !== value) throw Error("invalid graph index");
  return n;
}

// The wire format starts with a member count. Each node is a tag,
// a value and an arity, followed by its children in argument order.
function decode(data) {
  const count = number(data[1]);
  const terms = [], members = [], children = [];
  let cursor = 2;
  function read() {
    const kind = data[cursor++];
    const value = data[cursor++];
    const arity = number(data[cursor++]);
    const position = terms.length;
    const target = kind === "ref" ? number(value) : null;
    if (target !== null && target >= count) throw Error("unknown reference");
    terms.push([kind, target === null ? value : "", target]);
    for (let i = 0; i < arity; ++i) children.push([position, i, read()]);
    return position;
  }
  for (let i = 0; i < count; ++i) members.push(read());
  if (!count || cursor !== data.length) throw Error("invalid graph boundary");
  return { terms, members, children };
}

const identity = data => createHash("sha256").update(JSON.stringify(data)).digest("hex");

function save(db, data) {
  const { terms, members, children } = decode(data);
  const id = identity(data);
  if (!db.prepare("INSERT INTO graph VALUES (?, ?) ON CONFLICT(id) DO NOTHING").run(id, format).changes) {
    load(db, id);
    return id;
  }
  const term = db.prepare("INSERT INTO term VALUES (?, ?, ?, ?, ?)");
  const member = db.prepare("INSERT INTO member VALUES (?, ?, ?)");
  const edge = db.prepare("INSERT INTO child VALUES (?, ?, ?, ?)");
  terms.forEach((node, i) => term.run(id, i, ...node));
  members.forEach((body, i) => member.run(id, i, body));
  for (const child of children) edge.run(id, ...child);
  return id;
}

function load(db, id) {
  const graph = db.prepare("SELECT format FROM graph WHERE id = ?").get(id);
  if (graph?.format !== format) throw Error("unsupported graph format");
  const nodes = db.prepare("SELECT * FROM term WHERE graph = ? ORDER BY position").all(id);
  const roots = db.prepare("SELECT * FROM member WHERE graph = ? ORDER BY slot").all(id);
  const edges = db.prepare("SELECT * FROM child WHERE graph = ? ORDER BY parent, slot").all(id);
  const children = nodes.map(() => []);
  for (const { parent, slot, body } of edges) {
    if (children[parent]?.length !== slot) throw Error("invalid child slot");
    children[parent].push(body);
  }
  const data = [format, String(roots.length)];
  let next = 0;
  function visit(position) {
    const node = nodes[position];
    if (!node || position !== next++ || node.position !== position) throw Error("invalid graph order");
    const value = node.target === null ? node.value : String(node.target);
    data.push(node.kind, value, String(children[position].length));
    children[position].forEach(visit);
  }
  roots.forEach(({ slot, body }, i) => {
    if (slot !== i) throw Error("invalid member slot");
    visit(body);
  });
  if (next !== nodes.length || identity(data) !== id) throw Error("graph identity mismatch");
  return data;
}

function transaction(db, change) {
  db.exec("BEGIN IMMEDIATE");
  try {
    const result = change();
    db.exec("COMMIT");
    return result;
  } catch (err) {
    db.exec("ROLLBACK");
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

function publish(db, name, data, previous) {
  return transaction(db, () => {
    const parent = latest(db);
    const id = data ? save(db, data) : lookup(db, parent, previous);
    if (previous && previous !== name && db.prepare(
      "SELECT 1 FROM binding WHERE revision = ? AND name = ?"
    ).get(parent, name)) throw Error(`binding already exists: ${name}`);
    const { lastInsertRowid: revision } = db.prepare("INSERT INTO revision(parent) VALUES (?)").run(parent);
    db.prepare(`INSERT INTO binding SELECT ?, name, graph FROM binding
                WHERE revision = ? AND name <> ?`).run(revision, parent, previous ?? name);
    db.prepare("INSERT INTO binding VALUES (?, ?, ?)").run(revision, name, id);
    return { revision, name, id };
  });
}

// The checker emits these separately after a successful build. They
// can be discarded and reconstructed from the stored graph.
function recordCheck(db, id, values) {
  const call = db.prepare("INSERT INTO checked_call VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)");
  const edge = db.prepare("INSERT INTO call_edge VALUES (?, ?, ?, ?)");
  const local = new Set(), edges = [];
  db.prepare("DELETE FROM checked_call WHERE graph = ?").run(id);
  for (let at = 1; at < values.length;) {
    const tag = values[at++];
    if (tag === "call") {
      const [key, root, ns, name, pos, inputs, result, failures, effects] = values.slice(at, at + 9);
      at += 9;
      if (ns === "graph") local.add(key);
      call.run(id, number(key), number(root), ns, name, local.has(key) ? number(pos) : null,
        inputs, result, failures, effects);
    } else if (tag === "edge") {
      edges.push(values.slice(at, at + 3));
      at += 3;
    } else throw Error("invalid check record");
  }
  for (const [caller, callee, site] of edges) {
    edge.run(id, number(caller), number(callee), local.has(caller) ? number(site) : null);
  }
}

function signatures(db, id, name) {
  const rows = db.prepare(`
    SELECT c.*, m.slot FROM checked_call c
    LEFT JOIN member m ON m.graph = c.graph AND m.body = c.position
    WHERE c.graph = ? ORDER BY c.number
  `).all(id);
  if (!rows.length) throw Error("no checked calls available, build this definition first");
  for (const row of rows) {
    let label = row.namespace + "." + row.name;
    if (row.root) label = name;
    else if (row.slot !== null) label = "@" + row.slot;
    else if (row.position !== null) label = "term" + row.position;
    const why = row.failures ? " " + row.failures : "";
    const effects = row.effects ? " ! " + row.effects : "";
    console.log(label + ": " + row.inputs + " -> " + row.result + why + effects);
  }
}

async function invoke(tool, input) {
  let cursor = 0, wasm;
  const values = [];
  await run(readFileSync(tool), {
    line() {
      if (cursor >= input.length) throw Error("truncated graph");
      return input[cursor++];
    },
    print: value => values.push(value),
    read(name) {
      if (name.startsWith("library/")) {
        return readFileSync(new URL("../compiler/" + name, import.meta.url), "utf8");
      }
      if (input[0] !== "import") throw Error("unexpected source read");
      return readFileSync(name, "utf8");
    },
    write(name, bytes) {
      if (input[0] !== "build" || name !== "graph.wasm") throw Error("unexpected compiler output");
      wasm = bytes;
    },
  });
  if (input[0] === "import") {
    if (values[0] !== format) throw Error(values.join("\n") || "no graph returned");
    return values;
  }
  if (input[0] === "show") {
    if (values.length !== 1 || !values[0].startsWith("rostfri-terms-v2\n") || cursor !== input.length) {
      throw Error(values.join("\n") || "could not read definition");
    }
    return values[0];
  }
  if (!wasm || values[0] !== "rostfri-check-1" || cursor !== input.length) {
    throw Error(values.join("\n") || "build failed");
  }
  return { wasm, values };
}

const usage = `usage: codebase DB import NAME SOURCE.fri [DEFINITION]
       codebase DB rename NAME NEW_NAME
       codebase DB list [REVISION]
       codebase DB show NAME [REVISION]
       codebase DB calls NAME [REVISION]
       codebase DB build NAME OUTPUT.wasm [REVISION]`;

async function main([file, command, ...args]) {
  const arities = new Map([
    ["import", [2, 3]], ["rename", [2]], ["list", [0, 1]],
    ["build", [2, 3]], ["calls", [1, 2]], ["show", [1, 2]],
  ]);
  if (!file || !arities.get(command)?.includes(args.length) || args.some(x => !x)) throw Error(usage);
  const [name, path, arg] = args;
  const tool = process.env.ROSTFRI_CODEBASE ?? new URL("../_build/bootstrap/codebase.wasm", import.meta.url);
  const data = command === "import"
    ? await invoke(tool, ["import", resolve(path).replace(/\.fri$/, ""), arg ?? "main"])
    : null;
  const readOnly = ["calls", "list", "show"].includes(command);
  if (!data && !readOnly) accessSync(file);
  const db = new DatabaseSync(file, { readOnly });
  try {
    db.exec("PRAGMA foreign_keys = ON; PRAGMA busy_timeout = 5000");
    const app = db.prepare("PRAGMA application_id").get().application_id;
    const version = db.prepare("PRAGMA user_version").get().user_version;
    if (app === 0 && version === 0 && data && !db.prepare("SELECT 1 FROM sqlite_schema").get()) {
      transaction(db, () => db.exec(schema));
    } else if (app !== 0x524F5354) throw Error("not a Rostfri codebase");
    else if (version !== 1) throw Error("unsupported codebase version");
    switch (command) {
      case "import":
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
        console.log(await invoke(tool, ["show", ...load(db, id)]));
        break;
      }
      case "calls":
        signatures(db, lookup(db, path ? number(path) : latest(db), name), name);
        break;
      case "build": {
        const id = lookup(db, arg ? number(arg) : latest(db), name);
        const { wasm: bytes, values } = await invoke(tool, ["build", ...load(db, id)]);
        transaction(db, () => recordCheck(db, id, values));
        writeFileSync(path, bytes, { flag: "wx" });
        console.log(`${path}: ${bytes.length} bytes`);
      }
    }
  } finally {
    db.close();
  }
}

main(process.argv.slice(2)).catch(err => {
  console.error(err.message);
  process.exitCode = 1;
});
