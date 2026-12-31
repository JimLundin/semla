import { signatureParts } from "./signatures.mjs";

const inputModes = new Set(["receiver", "receiver!", "inputs", "inputs!"]);

const scalar = new Set(["int", "number", "string", "bytes", "text", "amount", "product", "sum"]);

function analyze({ members, occurrences }, version, targetKey, identity) {
  const types = new Map(), contexts = new Map(), direct = new Map();
  const roots = members.map(m => occurrences[m.position]);
  // Methods may add implicit calls, including overloaded arithmetic.
  // Their dispatch and user effect handlers need their own dependencies
  // before this direct-call cache can replay them.
  if (occurrences.some(node => node.kind === "method" || node.kind === "method_this" ||
      node.kind === "handler" || node.kind === "request" || node.kind === "scoped" ||
      (node.kind === "external" && node.value.startsWith("memory.")))) {
    return { types, contexts, direct };
  }
  const owners = members.map(m => targetKey(m.slot, m.position));
  for (const m of members) {
    if (roots[m.slot].kind !== "domain") continue;
    types.set(owners[m.slot], m.slot);
  }
  function declarations(roots) {
    const needed = new Set(roots);
    const links = [];
    for (const slot of needed) {
      const targets = members[slot].targets;
      for (const target of targets) needed.add(target);
      links.push([owners[slot], targets.map(t => owners[t])]);
    }
    return { needed, links };
  }
  const visited = new Set();
  function eligible(slot) {
    if (visited.has(slot)) return contexts.has(slot);
    visited.add(slot);
    const { position, body } = members[slot];
    if (roots[slot].kind !== "fn") return false;
    const roles = [];
    for (let at = position + 1; occurrences[at]?.member === slot; ++at) {
      const { kind, parent, slot: operand, target } = occurrences[at];
      if (kind === "fn") return false;
      if (kind !== "ref") continue;
      if (roots[target].kind === "domain") {
        roles.push(["type", owners[target]]);
      } else {
        const { kind: op, value: mode } = occurrences[parent];
        const appliesInput = op === "apply" && inputModes.has(mode);
        if (operand !== 0 || !appliesInput || !eligible(target)) return false;
        direct.set(parent, target);
        roles.push(["call"]);
      }
    }
    contexts.set(slot, identity(["semla-query-1", version, body, roles]));
    return true;
  }
  members.forEach(m => eligible(m.slot));
  return { contexts, direct, types, declarations };
}

export function inference(db, graph, version, read, targetKey, identity) {
  const { contexts, direct, types, declarations } = analyze(graph, version, targetKey, identity);
  const { members, occurrences } = graph;
  const nodes = new Map();
  function node(id) {
    if (!nodes.has(id)) nodes.set(id, read(id));
    return nodes.get(id);
  }

  function prepare(slot, signature, reads, dependencies) {
    const context = contexts.get(slot);
    if (!context) return;
    const { position } = members[slot];
    const lines = [];
    const roots = new Set(members[slot].targets.filter(t =>
      occurrences[members[t].position].kind === "domain"));
    function domain(id, allowUnion = true) {
      const { kind, value, operands } = node(id);
      if (allowUnion && kind === "union" && operands.length > 1) {
        // A failure can combine separate reasons. Only restore value unions.
        if (!operands.every(part => node(part).kind === "target")) return false;
        lines.push(kind, String(operands.length));
        return operands.every(part => domain(part, false));
      }
      if (operands.length) return false;
      if (kind === "target" && types.has(value)) {
        roots.add(types.get(value));
        lines.push(kind, String(types.get(value)));
      } else if (scalar.has(kind)) {
        lines.push(kind, value);
      } else return false;
      return true;
    }
    function call(target, type) {
      const parts = signatureParts(node, type);
      if (parts.input === undefined) return;
      lines.push(String(target));
      if (!domain(parts.input) || !domain(parts.result) || !domain(parts.failureId, false)) return;
      lines.push(String(parts.effects.operands.length));
      for (const effect of parts.effects.operands) {
        const { kind, value } = node(effect);
        if (kind !== "external") return;
        lines.push(value);
      }
      return parts.input;
    }
    const inputs = call(slot, signature);
    if (!inputs) return;
    lines.push(String(reads.length));
    for (const [offset, kind, subject, answer] of reads) {
      const site = position + offset;
      if (occurrences[site]?.member !== slot) return;
      lines.push(kind, String(site));
      if (!domain(subject) || !domain(answer)) return;
    }
    lines.push(String(dependencies.length));
    for (const [offset, expected] of dependencies) {
      const site = position + offset, child = direct.get(site);
      if (child === undefined || occurrences[site].member !== slot) return;
      lines.push(String(site));
      if (!call(child, expected)) return;
    }
    const { needed, links } = declarations(roots);
    const proof = identity([context, signature, reads, dependencies, links]);
    return { inputs, proof, lines, needed };
  }

  function save(graph, calls) {
    const insert = db.prepare("INSERT INTO checked_query VALUES (?, ?, ?, ?, ?)");
    const record = db.prepare("INSERT INTO query_type VALUES (?, ?, ?)");
    // The facts for wasm aren't stored, so neither are the calls that lead to them.
    const noted = new Set([...calls].filter(([, entry]) => entry.noted).map(([index]) => index));
    for (let before = -1; before !== noted.size;) {
      before = noted.size;
      for (const [index, { dependencies }] of calls) {
        if (dependencies.some(([, child]) => noted.has(child))) noted.add(index);
      }
    }
    for (const [index, entry] of calls) {
      const { position, signature } = entry;
      if (position === undefined || noted.has(index)) continue;
      const slot = occurrences[position].member;
      if (position !== members[slot].position || !contexts.has(slot)) continue;
      const reads = entry.reads.map(([site, ...fact]) => [site - position, ...fact]);
      const dependencies = [];
      for (const [site, child] of entry.dependencies) {
        const target = direct.get(site);
        if (target === undefined || members[target].position !== calls.get(child).position) break;
        dependencies.push([site - position, calls.get(child).signature]);
      }
      if (dependencies.length !== entry.dependencies.length) continue;
      const plan = prepare(slot, signature, reads, dependencies);
      if (!plan) continue;
      insert.run(graph, index, contexts.get(slot), plan.inputs, plan.proof);
      for (const type of plan.needed) record.run(graph, index, type);
    }
  }

  function previous(id) {
    const candidates = db.prepare(`
      SELECT q.*, c.signature, t.position
      FROM checked_query q JOIN checked_call c USING (graph, number)
      JOIN operand owner ON owner.expression = c.callee AND owner.slot = 0
      JOIN checked_target t ON t.graph = c.graph AND t.target = owner.child
      WHERE q.context = ? ORDER BY q.graph = ? DESC, t.position = ? DESC, q.rowid DESC
    `);
    const observations = db.prepare(`
      SELECT site, kind, subject, answer FROM checked_read
      WHERE graph = ? AND caller = ? ORDER BY ordinal
    `);
    const edges = db.prepare(`
      SELECT e.site, child.signature FROM call_edge e
      JOIN checked_call child ON child.graph = e.graph AND child.number = e.callee
      WHERE e.graph = ? AND e.caller = ? ORDER BY e.ordinal
    `);
    const typeDependencies = db.prepare(`
      SELECT m.definition FROM query_type q JOIN member m ON m.graph = q.graph AND m.slot = q.member
      WHERE q.graph = ? AND q.number = ? ORDER BY m.definition
    `);
    const plans = [];
    for (const [slot, context] of contexts) {
      const seen = new Set();
      for (const row of candidates.iterate(context, id, members[slot].position)) {
        if (seen.has(row.inputs)) continue;
        const { graph, number, position } = row;
        const reads = observations.all(graph, number).map(r =>
          [r.site - position, r.kind, r.subject, r.answer]);
        const dependencies = edges.all(graph, number).map(e => [e.site - position, e.signature]);
        const plan = prepare(slot, row.signature, reads, dependencies);
        if (!plan || plan.inputs !== row.inputs || plan.proof !== row.proof) continue;
        const required = [...plan.needed].map(t => members[t].definition).sort();
        const recorded = typeDependencies.all(graph, number);
        if (required.length !== recorded.length || recorded.some((r, i) => r.definition !== required[i])) continue;
        seen.add(row.inputs);
        plans.push(plan.lines);
      }
    }
    return [String(plans.length), ...plans.flat()];
  }

  return { save, previous };
}
