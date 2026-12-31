const union = values => values.length ? "{ " + values.join(", ") + " }" : "{}";
const tuple = values => "(" + values.join(", ") + ")";

export function signatureParts(node, id) {
  const { kind, operands: fields } = node(id);
  if (kind !== "signature" || fields.length !== 4) throw Error("invalid checked signature");
  const parts = new Map(fields.map(id => {
    const { kind, value, operands } = node(id);
    if (kind !== "field" || operands.length !== 1) throw Error("invalid signature field");
    return [value, operands[0]];
  }));
  if (parts.size !== 4 || !parts.has("result")) throw Error("invalid signature fields");
  const single = parts.has("input");
  const inputId = parts.get(single ? "input" : "inputs");
  const input = node(inputId);
  const failures = node(parts.get("failures"));
  const effects = node(parts.get("effects"));
  if ((!single && input.kind !== "inputs") || effects.kind !== "effects") {
    throw Error("invalid signature domains");
  }
  return {
    arguments: single ? [inputId] : input.operands,
    failures, effects, inputId,
    result: parts.get("result"),
    failureId: parts.get("failures"),
  };
}

export function renderSignature(read, targets) {
  const nodes = new Map();
  function node(id) {
    if (!nodes.has(id)) nodes.set(id, read(id));
    return nodes.get(id);
  }

  function signature(id) {
    const { arguments: domains, failures, effects, result: output, failureId } = signatureParts(node, id);
    const args = domains.map(show);
    const input = args.length === 1 ? args[0] : tuple(args);
    let result = input + " -> " + show(output);
    if (failures.kind !== "sum" || failures.operands.length) {
      result += failures.kind === "product" && !failures.operands.length
        ? " ?" : " ? " + show(failureId);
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

  function subset([owner, ...tags], nested = false) {
    const name = show(owner);
    const choices = tags.map(show);
    if (!nested) return name + "." + union(choices);
    return choices.length === 1 ? tuple(choices) : union(choices);
  }

  function tag(name, payload) {
    if (!payload) return name;
    const { kind, operands } = node(payload);
    if (kind === "subset") return name + subset(operands, true);
    if (kind === "union" || kind === "sum") return name + union(operands.map(show));
    return name + "(" + show(payload) + ")";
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
      case "tag": return tag(value, first);
      case "amount": case "rigid":
      case "library_type": case "library_function": case "library_site": return value;
      case "external": return value.split(".").at(-1);
      case "choice": return show(first) + "." + value;
      case "subset": return subset(operands);
      case "instance": return show(first) + tuple(operands.slice(1).map(show));
      case "inner": return show(first) + ".choices";
      case "sum": case "union": return union(operands.map(show));
      case "product": return product(operands);
      case "field": return "." + value + " -> " + show(first);
      case "entry": return show(first) + " -> " + show(second);
      case "open": return "... " + show(first) + " -> " + show(second);
      case "mapping": case "total":
        return "(" + show(first) + " -> " + show(second) + (kind === "mapping" ? " ?)" : ")");
      case "signature": return "(" + signature(id) + ")";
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
    return (name ?? label) + ": " + signature(type);
  };
}
