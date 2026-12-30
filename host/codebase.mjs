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

const identity = data => createHash("sha256").update(JSON.stringify(data)).digest("hex");
const expressionId = ({ kind, value, operands }) => identity(["rostfri-expression-1", kind, value, operands]);

function decode(data) {
  const count = number(data[1]);
  const expressions = new Map(), members = [];
  let cursor = 2, position = 0;
  function read(targets) {
    const kind = data[cursor++];
    const value = data[cursor++];
    const arity = number(data[cursor++]);
    ++position;
    if (kind === "ref") {
      const target = number(value);
      if (target >= count || arity !== 0) throw Error("invalid reference");
      targets.push(target);
    }
    const operands = [];
    for (let i = 0; i < arity; ++i) operands.push(read(targets));
    const expression = { kind, value: kind === "ref" ? "" : value, operands };
    const id = expressionId(expression);
    if (!expressions.has(id)) expressions.set(id, expression);
    return id;
  }
  for (let i = 0; i < count; ++i) {
    const targets = [];
    const start = position;
    const body = read(targets);
    members.push({ body, position: start, targets });
  }
  if (!count || cursor !== data.length) throw Error("invalid graph boundary");
  return { expressions, members };
}

function definitionId(members, root) {
  const order = [root], slots = new Map([[root, 0]]);
  const closure = ["rostfri-definition-1"];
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

function save(db, data) {
  const id = identity(data);
  if (!db.prepare("INSERT INTO graph VALUES (?, ?) ON CONFLICT(id) DO NOTHING").run(id, format).changes) {
    load(db, id);
    return id;
  }
  const { expressions, members } = decode(data);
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

function load(db, id) {
  const graph = db.prepare("SELECT format FROM graph WHERE id = ?").get(id);
  if (graph?.format !== format) throw Error("unsupported graph format");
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
    function visit(id) {
      if (!expressions.has(id)) expressions.set(id, readExpression(id));
      const { kind, value, operands } = expressions.get(id);
      occurrences.push({ member, expression: id });
      let scalar = value;
      if (kind === "ref") {
        if (ordinal >= targets.length) throw Error("missing reference");
        scalar = String(targets[ordinal++]);
      }
      data.push(kind, scalar, String(operands.length));
      operands.forEach(visit);
    }
    visit(body);
    if (ordinal !== targets.length) throw Error("unused reference");
    if (definitionId(members, member) !== definition) throw Error("definition identity mismatch");
  });
  if (identity(data) !== id) throw Error("graph identity mismatch");
  return { data, occurrences };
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

function checkSchema(db, importing = false) {
  const app = db.prepare("PRAGMA application_id").get().application_id;
  const version = db.prepare("PRAGMA user_version").get().user_version;
  if (app === 0 && version === 0 && importing && !db.prepare("SELECT 1 FROM sqlite_schema").get()) {
    db.exec(schema);
  } else if (app !== 0x524F5354) throw Error("not a Rostfri codebase");
  else if (version !== 2) throw Error("unsupported codebase version");
}

function publish(db, name, data, previous) {
  return transaction(db, () => {
    checkSchema(db, data !== null);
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

function recordCheck(db, id, occurrences, values) {
  const call = db.prepare("INSERT INTO checked_call VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)");
  const edge = db.prepare("INSERT INTO call_edge VALUES (?, ?, ?, ?)");
  const occurrence = db.prepare(`
    INSERT INTO checked_occurrence VALUES (?, ?, ?, ?) ON CONFLICT(graph, position) DO NOTHING
  `);
  function recordPosition(value) {
    const position = number(value);
    const node = occurrences[position];
    if (!node) throw Error("invalid checked occurrence");
    occurrence.run(id, position, node.member, node.expression);
    return position;
  }
  const local = new Set(), edges = [];
  db.prepare("DELETE FROM checked_call WHERE graph = ?").run(id);
  db.prepare("DELETE FROM checked_occurrence WHERE graph = ?").run(id);
  for (let at = 1; at < values.length;) {
    const tag = values[at++];
    if (tag === "call") {
      const [key, root, ns, name, pos, inputs, result, failures, effects] = values.slice(at, at + 9);
      at += 9;
      if (ns === "graph") local.add(key);
      call.run(id, number(key), number(root), ns, name, local.has(key) ? recordPosition(pos) : null,
        inputs, result, failures, effects);
    } else if (tag === "edge") {
      edges.push(values.slice(at, at + 3));
      at += 3;
    } else throw Error("invalid check record");
  }
  for (const [caller, callee, site] of edges) {
    edge.run(id, number(caller), number(callee), local.has(caller) ? recordPosition(site) : null);
  }
}

function signatures(db, id, name) {
  const rows = db.prepare(`
    SELECT c.*, m.slot FROM checked_call c
    LEFT JOIN member m ON m.graph = c.graph AND m.position = c.position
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
    if (readOnly || command === "build") checkSchema(db);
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
        const { data } = load(db, id);
        console.log(await invoke(tool, ["show", ...data]));
        break;
      }
      case "calls":
        signatures(db, lookup(db, path ? number(path) : latest(db), name), name);
        break;
      case "build": {
        const id = lookup(db, arg ? number(arg) : latest(db), name);
        const { data, occurrences } = load(db, id);
        const { wasm: bytes, values } = await invoke(tool, ["build", ...data]);
        transaction(db, () => recordCheck(db, id, occurrences, values));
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
