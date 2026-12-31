// Works on a program in a .semla file, which is a database of definitions, or on one at Turso.
import { readFileSync, writeFileSync } from "node:fs";
import { build, check, header, latest, Program, remove, rename, set, unchecked, wanted } from "./program.mjs";
import { Refused } from "./refused.mjs";
import { run } from "./run.mjs";
import { copy, create, open } from "./store.mjs";

const usage = `usage: semla new FILE                       make an empty program
       semla copy FILE NEW                   all of it with its history, for safety or to move it
       semla list FILE [MODULE]              what is in it
       semla show FILE NAME..[@SAVE]         definitions as text, \`prices.price\`, or a whole module, \`prices\`
       semla set FILE                        save the definitions that come as input, in the form that \`show\` gives
       semla rename FILE prices.price cost   give a definition another name, everywhere
       semla remove FILE prices.price        remove a definition that nothing uses
       semla users FILE prices.price         what names it
       semla history FILE [prices.price]     what was saved
       semla check FILE [MODULE]             the types, of all programs that have changed since they were checked
       semla run FILE MODULE                 run the \`main\` of a module
       semla build FILE MODULE OUTPUT.wasm
       semla comment FILE prices.price TEXT  say something about a definition
       semla comments FILE                   the comments that aren't settled. \`show\` gives those on a definition
       semla answer FILE NUMBER TEXT [--settled]
FILE can be the address of a database at Turso, \`libsql://..\`, with a token for it in SEMLA_TOKEN.
Whatever saves takes \`--who NAME\`, or has it from SEMLA_WHO. \`set\`, \`rename\` and \`remove\` take \`--why TEXT\`.`;

const print = (text) => process.stdout.write(text.endsWith("\n") ? text : text + "\n");

function option(args, name) {
  const at = args.indexOf(name);
  if (at < 0) return undefined;
  if (at + 1 === args.length) throw new Refused(usage);
  return args.splice(at, 2)[1];
}

function report({ save, changed, gone, before, after, told }) {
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

function show(db, names) {
  const programsAt = new Map();
  const read = (at) => {
    if (at > latest(db)) throw new Refused(`there is no save ${at} yet`);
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

// Lines that begin with `>> ` are no code, and \`set\` leaves them out.
const told = (program, { id, who, save, text, below, definition }) => {
  const older = program.rows.get(definition)?.save > save ? `, about save ${save}` : "";
  const all = [`${id}, ${who || "somebody"}${older}: ${text}`, ...below.map((one) => `  ${one.who || "somebody"}: ${one.text}`)];
  return all.join("\n").trimEnd().split("\n").map((line) => `>> ${line}\n`).join("");
};

function openComments(db) {
  const program = Program.read(db), all = comments(db);
  if (!all.size) return print("no comments");
  for (const [id, own] of all) {
    const row = program.rows.get(id);
    print(`${row ? program.title(row) : "a definition that was removed"}\n${own.map((one) => told(program, one)).join("")}`);
  }
}

async function comment(store, who, title, text) {
  if (!text.trim()) throw new Refused("a comment says something");
  const program = Program.read(store.db), row = wanted(program, title);
  await store.say({ definition: row.definition, save: program.at, who, text: text.trim() });
}

async function answer(store, who, number, text, settles) {
  if (!text.trim() && !settles) throw new Refused("an answer says something");
  const first = [...comments(store.db).values()].flat().find(({ id }) => String(id) === number);
  if (!first) throw new Refused(`there is no open comment ${number}`);
  await store.say({
    definition: first.definition, save: latest(store.db), answers: first.id, settles: settles ? 1 : 0, who, text: text.trim(),
  });
}

function list(db, module) {
  const program = Program.read(db);
  if (!module) {
    for (const [id, rows] of [...program.inModule].map(([id, rows]) => [program.modules.get(id), rows]).sort()) {
      print(`${id}  ${rows.filter(({ kind }) => kind !== "import").length} definitions`);
    }
  } else {
    if (!program.has(module)) throw new Refused(`there is no module ${module}`);
    for (const row of program.of(module)) {
      if (row.kind !== "import") print(`${row.kind.padEnd(6)} ${row.name}${row.exported ? "  exported" : ""}  @${row.save}`);
    }
  }
}

function history(db, title) {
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

async function main(args) {
  const [command, file, ...rest] = args;
  const about = { who: option(rest, "--who") ?? process.env.SEMLA_WHO ?? "", why: option(rest, "--why") ?? "" };
  const settled = rest.indexOf("--settled");
  if (settled >= 0) rest.splice(settled, 1);
  const counts = {
    new: [0, 0], copy: [1, 1], list: [0, 1], show: [1, Infinity], set: [0, 0], rename: [2, 2], remove: [1, 1], users: [1, 1],
    history: [0, 1], check: [0, 1], run: [1, 1], build: [2, 2],
    comment: [2, 2], comments: [0, 0], answer: [settled < 0 ? 2 : 1, 2],
  }[command];
  if (!file || !counts || rest.length < counts[0] || rest.length > counts[1]) throw new Refused(usage);
  if (command === "new") return create(file);
  const store = await open(file), { db } = store;
  try {
    switch (command) {
      case "copy": return await copy(store, rest[0]);
      case "list": return list(db, rest[0]);
      case "show": return show(db, rest);
      case "history": return history(db, rest[0]);
      case "set": return report(await set(store, about, readFileSync(0, "utf8")));
      case "rename": return report(await rename(store, about, rest[0], rest[1]));
      case "remove": return report(await remove(store, about, rest[0]));
      case "comments": return openComments(db);
      case "comment": return await comment(store, about.who, rest[0], rest[1]);
      case "answer": return await answer(store, about.who, rest[0], rest[1] ?? "", settled >= 0);
      case "users": {
        const program = Program.read(db);
        for (const row of program.users(wanted(program, rest[0]).definition)) print(program.title(row));
        return;
      }
      case "check": {
        const program = Program.read(db), all = rest.length ? rest : unchecked(db, program);
        if (!all.length) print("no program has changed since it was checked");
        for (const module of all) {
          const { passed, says } = await check(store, program, module);
          print(says);
          if (!passed) process.exitCode = 1;
        }
        return;
      }
      case "run": return await run(await build(Program.read(db), rest[0]));
      case "build": return writeFileSync(rest[1], await build(Program.read(db), rest[0]), { flag: "wx" });
    }
  } finally {
    store.close();
  }
}

main(process.argv.slice(2)).catch((why) => {
  console.error(why instanceof Refused || why.code ? why.message : why);
  process.exitCode = 1;
});
