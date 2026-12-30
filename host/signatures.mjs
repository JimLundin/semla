const union = values => values.length ? "{ " + values.join(", ") + " }" : "{}";
const tuple = values => "(" + values.join(", ") + ")";

export function renderSignature(read, targets) {
  const nodes = new Map();
  function node(id) {
    if (!nodes.has(id)) nodes.set(id, read(id));
    return nodes.get(id);
  }

  function signature(fields) {
    const parts = new Map(fields.map(id => {
      const { kind, value, operands } = node(id);
      if (kind !== "field" || operands.length !== 1) throw Error("invalid signature field");
      return [value, operands[0]];
    }));
    const inputs = node(parts.get("inputs"));
    const failures = node(parts.get("failures"));
    const effects = node(parts.get("effects"));
    if (inputs.kind !== "inputs" || effects.kind !== "effects") {
      throw Error("invalid signature domains");
    }
    const args = inputs.operands.map(show);
    const input = args.length === 1 ? args[0] : tuple(args);
    let result = input + " -> " + show(parts.get("result"));
    if (failures.kind !== "sum" || failures.operands.length) {
      result += failures.kind === "product" && !failures.operands.length
        ? " ?" : " ? " + show(parts.get("failures"));
    }
    if (effects.operands.length) result += " ! " + effects.operands.map(show).join(", ");
    return result;
  }

  function product(rows) {
    if (rows.length && rows.every(id => node(id).kind === "entry")) {
      const entries = rows.map(id => node(id).operands);
      const results = entries.map(([, id]) => node(id).kind === "text" ? "String" : show(id));
      if (new Set(results).size === 1) {
        return "(" + union(entries.map(([key]) => show(key))) + " -> " + results[0] + ")";
      }
    }
    return tuple(rows.map(show));
  }

  function show(id) {
    const { kind, value, operands } = node(id);
    const [first, second] = operands;
    switch (kind) {
      case "target":
        if (!targets.has(id)) throw Error("missing checked target");
        return targets.get(id);
      case "local": return "$" + value;
      case "select": return show(first) + "." + value;
      case "int": return "Int";
      case "number": return "Number";
      case "string": return "String";
      case "bytes": return "Bytes";
      case "unknown": return "unknown";
      case "text": return JSON.stringify(value).replace(/[{}]/g, "$&$&");
      case "amount": case "rigid": case "tag":
      case "library_type": case "library_function": case "library_site": return value;
      case "external": return value.split(".").at(-1);
      case "choice": return show(first) + "." + value;
      case "subset": return show(first) + "." + union(operands.slice(1).map(show));
      case "instance": return show(first) + tuple(operands.slice(1).map(show));
      case "inner": return show(first) + ".choices";
      case "sum": case "union": return union(operands.map(show));
      case "product": return product(operands);
      case "field": return "." + value + " -> " + show(first);
      case "entry": return show(first) + " -> " + show(second);
      case "open": return "... " + show(first) + " -> " + show(second);
      case "mapping": case "total":
        return "(" + show(first) + " -> " + show(second) + (kind === "mapping" ? " ?)" : ")");
      case "signature": return "(" + signature(operands) + ")";
      case "closure": {
        const captures = node(second).operands.map(id => {
          const field = node(id);
          const [key, type] = field.operands;
          if (field.kind === "entry") return show(key) + " = " + show(type);
          if (field.kind === "field") return field.value + " = " + show(key);
          throw Error("invalid capture");
        });
        return show(first) + (captures.length ? tuple(captures) : "");
      }
      case "method": return show(first) + "." + value;
      case "on": return show(first) + " on " + show(second);
      case "site": return show(first) + "(" + show(second) + ")";
      case "cell": return "Place(" + show(first) + ")";
      default: throw Error("unknown domain " + kind);
    }
  }

  return (callee, type, name) => {
    const label = show(callee);
    const domain = node(type);
    if (domain.kind !== "signature") throw Error("invalid checked signature");
    return (name ?? label) + ": " + signature(domain.operands);
  };
}
