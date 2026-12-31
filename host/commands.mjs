// What `host/semla` can do with a program, in the process that has its database open.
import { check, runGraph, selection } from "./graph-program.mjs";
import { header, latest, Program, remove, rename, set, unchecked, wanted } from "./program.mjs";
import { refuse } from "./refused.mjs";

function report(print, { save, changed, gone, before, after, told }) {
  if (!changed.length && !gone.length) return print("nothing has changed");
  const names = changed.map((id) => after.rows.get(id)).filter(({ kind }) => kind !== "import")
    .map((row) => after.title(row));
  const lost = gone.map((id) => before.title(before.rows.get(id)));
  print(`save ${save}: ${[...names, ...lost.map((name) => `${name} removed`)].join(", ") || "imports"}`);
  for (const line of told ?? []) print(line);
  for (const id of changed) {
    const row = before.rows.get(id), users = row?.name ? after.users(id).filter((user) => !changed.includes(user.definition)) : [];
    if (users.length && row.text !== after.rows.get(id).text && row.name === after.rows.get(id).name) {
      const some = users.slice(0, 5).map((user) => after.title(user)).join(", ");
      print(`${after.title(row)} is used by ${some}${users.length > 5 ? ` and ${users.length - 5} more` : ""}`);
    }
  }
}

function show(print, db, names) {
  const programsAt = new Map();
  const read = (at) => {
    if (at > latest(db)) refuse(`there is no save ${at} yet`);
    if (!programsAt.has(at)) programsAt.set(at, Program.read(db, at));
    return programsAt.get(at);
  };
  const parts = new Map();
  for (const name of names) {
    const [, title, at] = /^(.*?)(?:@(\d+))?$/.exec(name);
    const program = read(at ? Number(at) : latest(db));
    const rows = program.has(title) ? program.of(title) : [wanted(program, title)];
    const head = header(program.modules.get(rows[0].module), program.at);
    if (!parts.has(head)) parts.set(head, { program, rows: new Set(), said: at ? new Map() : comments(db) });
    for (const row of rows) parts.get(head).rows.add(row);
  }
  print([...parts].map(([head, { program, rows, said }]) => `${head}\n${[...rows].map((row, i) => {
    const about = (said.get(row.definition) ?? []).map((one) => told(program, one)).join("");
    return (i ? row.gap : "") + about + program.text(row);
  }).join("")}`).join("\n"));
}

// The comments that aren't settled, with their answers, for each definition.
function comments(db) {
  const open = new Map();
  for (const one of db.prepare("SELECT * FROM comment ORDER BY id").all()) {
    if (one.answers === null) open.set(one.id, { ...one, below: [] });
    else if (one.settles) open.delete(one.answers);
    else open.get(one.answers)?.below.push(one);
  }
  return Map.groupBy(open.values(), ({ definition }) => definition);
}

// Lines that begin with `>> ` are no code, and `set` leaves them out.
const told = (program, { id, who, save, text, below, definition }) => {
  const older = program.rows.get(definition)?.save > save ? `, about save ${save}` : "";
  const all = [`${id}, ${who || "somebody"}${older}: ${text}`, ...below.map((one) => `  ${one.who || "somebody"}: ${one.text}`)];
  return all.join("\n").trimEnd().split("\n").map((line) => `>> ${line}\n`).join("");
};

function openComments(print, db) {
  const program = Program.read(db), all = comments(db);
  if (!all.size) return print("no comments");
  for (const [id, own] of all) {
    const row = program.rows.get(id);
    print(`${row ? program.title(row) : "a definition that was removed"}\n${own.map((one) => told(program, one)).join("")}`);
  }
}

function comment(store, who, title, text) {
  if (!text.trim()) refuse("a comment says something");
  const program = Program.read(store.db), row = wanted(program, title);
  store.say({ definition: row.definition, save: program.at, who, text: text.trim() });
}

function answer(store, who, number, text, settles) {
  if (!text.trim() && !settles) refuse("an answer says something");
  const first = [...comments(store.db).values()].flat().find(({ id }) => String(id) === number);
  if (!first) refuse(`there is no open comment ${number}`);
  store.say({
    definition: first.definition, save: latest(store.db), answers: first.id, settles: settles ? 1 : 0, who, text: text.trim(),
  });
}

function list(print, db, module) {
  const program = Program.read(db);
  if (!module) {
    for (const [id, rows] of [...program.inModule].map(([id, rows]) => [program.modules.get(id), rows]).sort()) {
      print(`${id}  ${rows.filter(({ kind }) => kind !== "import").length} definitions`);
    }
  } else {
    if (!program.has(module)) refuse(`there is no module ${module}`);
    for (const row of program.of(module)) {
      if (row.kind !== "import") print(`${row.kind.padEnd(6)} ${row.name}${row.exported ? "  exported" : ""}  @${row.save}`);
    }
  }
}

function history(print, db, title) {
  const id = title && wanted(Program.read(db), title).definition;
  for (const { id: save, at, who, why } of db.prepare("SELECT * FROM save ORDER BY id DESC").all()) {
    const rows = db.prepare(`SELECT v.definition, v.name, m.name AS module FROM version v JOIN module m ON m.id = v.module
      WHERE v.save = ? AND v.name <> '' ORDER BY m.name, v.place`).all(save);
    const gone = db.prepare(`SELECT v.definition, v.name, m.name AS module FROM version v JOIN module m ON m.id = v.module
      WHERE v.until = ? AND v.name <> '' AND NOT EXISTS
        (SELECT 1 FROM version n WHERE n.definition = v.definition AND n.save = v.until)`).all(save);
    if (id && ![...rows, ...gone].some(({ definition }) => definition === id)) continue;
    const names = [...rows.map(({ module, name }) => `${module}.${name}`),
      ...gone.map(({ module, name }) => `${module}.${name} removed`)];
    const few = names.length > 8 ? [...names.slice(0, 8), `and ${names.length - 8} more`] : names;
    print(`${save}  ${at}${who ? `  ${who}` : ""}${why ? `  "${why}"` : ""}  ${few.join(", ") || "imports"}`);
  }
}

// Does one command. What it says goes to `print`, bit by bit. Gives wasm for `run` and `build`.
export async function act(store, { command, rest, who = "", why = "", settled = false, input = "" }, print) {
  const { db } = store, about = { who, why };
  switch (command) {
    case "list": return list(print, db, rest[0]);
    case "show": return show(print, db, rest);
    case "history": return history(print, db, rest[0]);
    case "set": return report(print, await set(store, about, input));
    case "rename": return report(print, await rename(store, about, rest[0], rest[1]));
    case "remove": return report(print, await remove(store, about, rest[0]));
    case "restore": {
      if (rest.length !== 2 || !rest.every(n => /^[1-9]\d*$/.test(n))) refuse("expected EARLIER CURRENT");
      const [at, before] = rest.map(Number);
      const save = await store.alone(() => store.restore(at, before, { who, why: why || "restore save " + at }));
      print("save " + save + ": restored save " + at);
      return;
    }
    case "comments": return openComments(print, db);
    case "comment": return comment(store, who, rest[0], rest[1]);
    case "answer": return answer(store, who, rest[0], rest[1] ?? "", settled);
    case "users": {
      const program = Program.read(db);
      for (const row of program.users(wanted(program, rest[0]).definition)) print(program.title(row));
      return;
    }
    case "check": {
      const program = rest.length ? undefined : Program.index(db), all = rest.length ? rest : unchecked(db, program);
      if (!all.length) print("no program has changed since it was checked");
      let wrong = 0;
      for (const module of all) {
        const at = rest.length ? selection(db, module) : { program, module };
        if (at.name && at.name !== "main") refuse("check expects a module");
        const { passed, says } = await check(store, at.program, at.module);
        print(says);
        if (!passed) ++wrong;
      }
      if (wrong) refuse(wrong === 1 ? "one program doesn't pass" : `${wrong} programs don't pass`);
      return;
    }
    case "run":
    case "build":
    case "graph":
    case "contracts":
    case "calls": {
      const { program, module, name } = selection(db, rest[0]);
      if ((command === "build" || command === "run") && name !== "main") refuse("expected a module");
      return runGraph(store, program, module, command, name, print);
    }
    default: refuse(`there is no command ${command}`);
  }
}
