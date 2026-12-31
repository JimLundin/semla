// Save editor versions with their resolved bodies, before type checking.
import { byName, decodeGraph, decodeLibrary, format, identity, number, save, saveExpressions } from "./codebase.mjs";

export function editGraph(program) {
  return { program, expressions: new Map(), bodies: new Map(), library: new Map(), uses: new Map(), implicit: new Set() };
}

export function addEdit(edit, values, at) {
  const { program, expressions, bodies } = edit;
  function handle(module, name) {
    const row = program.find(module, name);
    if (!row) throw Error("missing handle for " + module + "." + name);
    return row.definition;
  }
  const always = number(values[at++]);
  for (let i = 0; i < always; ++i) edit.implicit.add(values[at++]);
  const count = number(values[at++]), handles = [];
  for (let slot = 0; slot < count; ++slot) {
    const module = values[at++], name = values[at++];
    handles.push(handle(module, name));
  }
  const { library, start } = decodeLibrary(values, at);
  if (!library.size) throw Error("missing library in edit");
  for (const [name, graph] of library) {
    const previous = edit.library.get(name);
    if (previous && identity(previous.data) !== identity(graph.data)) throw Error("inconsistent library in edit");
    edit.library.set(name, graph);
    // Library bodies carry their public ABI in an extra wrapper.
    if (program.has(name)) {
      const entries = graph.members.map(({ body }) => graph.expressions.get(body));
      const ids = entries.map(entry => handle(name, entry.value));
      entries.forEach(({ operands }, i) => {
        bodies.set(ids[i], { body: operands[0], targets: graph.members[i].targets.map(t => ids[t]) });
      });
    }
  }
  if (!count) {
    if (values[start] !== format || values[start + 1] !== "0" || start + 2 !== values.length) {
      throw Error("invalid empty edit");
    }
    return;
  }
  const graph = decodeGraph(values, start);
  if (graph.members.length !== count || start + graph.data.length !== values.length) throw Error("invalid edit boundary");
  for (const [id, node] of graph.expressions) expressions.set(id, node);
  graph.members.forEach(({ body, targets }, i) => {
    bodies.set(handles[i], { body, targets: targets.map(t => handles[t]) });
  });
}

// Read and validate a version before following its handles or restoring it.
export function authoredReader(db) {
  const body = db.prepare("SELECT body, digest FROM authored WHERE definition = ? AND save = ?");
  const refs = db.prepare("SELECT ordinal, target FROM authored_target WHERE definition = ? AND save = ? ORDER BY ordinal");
  return ({ definition, save }) => {
    const found = body.get(definition, save);
    const targets = refs.all(definition, save).map(({ ordinal, target }, i) => {
      if (ordinal !== i) throw Error("invalid authored reference");
      return target;
    });
    if (!found || identity([found.body, targets]) !== found.digest) throw Error("authored definition identity mismatch");
    return { body: found.body, targets };
  };
}

export function pins(db, at) {
  if (!at) return [];
  const rows = db.prepare("SELECT name, graph, implicit FROM saved_library WHERE save = ? ORDER BY name")
    .all(at).map(({ name, graph, implicit }) => [name, graph, implicit]);
  if (identity(rows) !== db.prepare("SELECT manifest FROM graph_save WHERE save = ?").get(at)?.manifest) {
    throw Error("saved library identity mismatch");
  }
  return rows;
}

// Called inside the same transaction that appends the versions and text links.
// The compiler never holds the write lock. A lost race discards the entire edit.
export function saveEdit(db, at, edit, changed, before) {
  const manifest = new Map(pins(db, edit.restore ?? before).map(([name, graph, implicit]) => [name, [graph, implicit]]));
  for (const [name, graph] of edit.library) {
    const old = manifest.get(name);
    const id = old?.[0] === identity(graph.data) ? old[0] : save(db, graph);
    manifest.set(name, [id, edit.implicit.has(name) ? 1 : 0]);
  }
  const pin = db.prepare("INSERT INTO saved_library VALUES (?, ?, ?, ?)");
  const rows = [...manifest].sort(byName).map(([name, pair]) => [name, ...pair]);
  for (const row of rows) pin.run(at, ...row);
  db.prepare("INSERT INTO graph_save VALUES (?, ?)").run(at, identity(rows));

  const insert = db.prepare("INSERT INTO authored VALUES (?, ?, ?, ?)");
  const target = db.prepare("INSERT INTO authored_target VALUES (?, ?, ?, ?)");
  const use = db.prepare("INSERT INTO library_import VALUES (?, ?, ?) ON CONFLICT DO NOTHING");
  const needed = new Map();
  function keep(id) {
    const node = edit.expressions.get(id);
    if (!node || needed.has(id)) return;
    node.operands.forEach(keep);
    needed.set(id, node);
  }
  for (const id of changed) if (edit.bodies.has(id)) keep(edit.bodies.get(id).body);
  saveExpressions(db, needed);
  for (const id of changed) {
    const row = edit.program.rows.get(id);
    if (row.kind === "import") {
      for (const name of edit.uses.get(id) ?? []) use.run(id, at, name);
      continue;
    }
    const found = edit.bodies.get(id);
    if (!found) throw Error("missing resolved body for " + edit.program.title(row));
    const { body, targets } = found;
    const digest = identity([body, targets]);
    insert.run(id, at, body, digest);
    targets.forEach((other, ordinal) => target.run(id, at, ordinal, other));
  }
}
