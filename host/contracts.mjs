// The compiler supplies input paths. Group them as open product
// requirements for display and name equal paths with the same variable.
export function renderContract(read, id, ownerName) {
  const { value: arity, operands: [requires, result, shapes] } = read(id);
  const variables = new Map();
  const pathOf = id => {
    const { kind, value, operands } = read(id);
    if (kind === "input") return [0];
    if (kind === "parameter") return [Number(value)];
    if (kind === "stored_label") return [...pathOf(operands[0]), value];
    throw Error("invalid contract path");
  };
  const variable = path => {
    const key = JSON.stringify(path);
    if (!variables.has(key)) {
      const n = variables.size;
      variables.set(key, ["T", "U", "V", "W"][n] ?? "T" + (n + 1));
    }
    return variables.get(key);
  };
  const product = fields => "(" + fields.join(", ") + ")";
  const inputs = Array.from({ length: arity === "" ? 1 : Number(arity) }, () => new Map());
  for (const id of read(requires).operands) {
    const [input, ...labels] = pathOf(id);
    let rows = inputs[input];
    for (const label of labels) {
      if (!rows.has(label)) rows.set(label, new Map());
      rows = rows.get(label);
    }
  }
  const shapeAt = new Map();
  for (const id of shapes ? read(shapes).operands : []) {
    const shape = read(id);
    const path = pathOf(shape.operands[0]);
    const [arg, ...labels] = path;
    let rows = inputs[arg];
    for (const label of labels) {
      if (!rows.has(label)) rows.set(label, new Map());
      rows = rows.get(label);
    }
    shapeAt.set(JSON.stringify(path), shape.kind);
  }
  const tails = new Map();
  const tail = id => {
    if (!tails.has(id)) tails.set(id, tails.size ? "R" + (tails.size + 1) : "R");
    return tails.get(id);
  };
  const shared = new Map();
  const sums = new Map();
  const used = new Set();
  function findResultPaths(id) {
    const { kind, operands } = read(id);
    if (kind === "product") {
      for (const field of operands) findResultPaths(read(field).operands[0]);
    } else if (kind === "product_tail") {
      const [path] = read(operands[0]).operands;
      shared.set(JSON.stringify(pathOf(path)), tail(path));
    } else if (kind === "sum_tail") {
      const [path, ...excluded] = operands;
      sums.set(JSON.stringify(pathOf(path)), [...excluded.map(choice => {
        const { value, operands: [owner] } = read(choice);
        return ownerName(read(owner).value) + "." + value;
      }), "..." + tail(id)]);
    } else used.add(JSON.stringify(pathOf(id)));
  }
  findResultPaths(result);
  function input(rows, path) {
    const key = JSON.stringify(path);
    if (sums.has(key)) return sum(sums.get(key));
    if (!rows.size && !shapeAt.has(key)) return variable(path);
    const prefix = used.has(key) ? variable(path) + " with " : "";
    const fields = [...rows].sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0);
    const rendered = fields.map(([label, child]) =>
      "." + label + " -> " + input(child, [...path, label]));
    const row = shared.get(key);
    if (shapeAt.get(key) !== "closed_product") {
      rendered.push(row ? "..." + row : "...");
    }
    return prefix + product(rendered);
  }
  const sum = rows => "{ " + rows.join(", ") + " }";
  function output(id) {
    const { kind, operands } = read(id);
    if (kind === "product_tail") {
      const [source, ...excluded] = read(operands[0]).operands;
      const path = pathOf(source);
      let rows = inputs[path[0]];
      for (const label of path.slice(1)) rows = rows.get(label);
      const without = new Set(excluded.map(label => read(label).value));
      const fields = [...rows].sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0).flatMap(([label, child]) =>
        without.has(label) ? [] : ["." + label + " -> " + input(child, [...path, label])]);
      if (shapeAt.get(JSON.stringify(path)) === "open_product") fields.push("..." + tail(source));
      return product(fields);
    }
    if (kind === "sum_tail") return sum(["..." + tail(id)]) + " ?";
    if (kind !== "product") return variable(pathOf(id));
    return product(operands.map(field => {
      const { value: label, operands: [part] } = read(field);
      return "." + label + " -> " + output(part);
    }));
  }
  const args = inputs.map((rows, i) => input(rows, [i]));
  return (args.length === 1 ? args[0] : product(args)) + " -> " + output(result);
}
