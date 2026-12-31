// The compiler supplies input paths. Group them as open product
// requirements for display and name equal paths with the same variable.
export function renderContract(read, id) {
  const { value: arity, operands: [requires, result] } = read(id);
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
  const used = new Set();
  function findResultPaths(id) {
    const { kind, operands } = read(id);
    if (kind === "product") {
      for (const field of operands) findResultPaths(read(field).operands[0]);
    } else used.add(JSON.stringify(pathOf(id)));
  }
  findResultPaths(result);
  function input(rows, path) {
    const key = JSON.stringify(path);
    if (!rows.size) return variable(path);
    const prefix = used.has(key) ? variable(path) + " with " : "";
    const fields = [...rows].sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0);
    return prefix + product(fields.map(([label, child]) =>
      "." + label + " -> " + input(child, [...path, label])));
  }
  function output(id) {
    const { kind, operands } = read(id);
    if (kind !== "product") return variable(pathOf(id));
    return product(operands.map(field => {
      const { value: label, operands: [part] } = read(field);
      return "." + label + " -> " + output(part);
    }));
  }
  const args = inputs.map((rows, i) => input(rows, [i]));
  return (args.length === 1 ? args[0] : product(args)) + " -> " + output(result);
}
