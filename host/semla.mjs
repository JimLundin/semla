// Works on a program in a .semla file, which is a database of definitions.
import { readFileSync, writeFileSync } from "node:fs";
import {
  build, check, header, latest, open, Program, Refused, remove, rename, set, unchecked, wanted,
} from "./program.mjs";
import { run } from "./run.mjs";
import { sync } from "./sync.mjs";

const usage = `usage: semla new FILE                       make an empty program
       semla list FILE [MODULE]              what is in it
       semla show FILE NAME..[@SAVE]         definitions as text, \`prices.price\`, or a whole module, \`prices\`
       semla set FILE                        save the definitions that come as input, in the form that \`show\` gives
       semla rename FILE prices.price cost   give a definition another name, everywhere
       semla remove FILE prices.price        remove a definition that nothing uses
       semla users FILE prices.price         what names it
       semla history FILE [prices.price]     what was saved
       semla check FILE [MODULE]             the types, of all programs that have changed since they were checked
       semla run FILE MODULE                 run the \`main\` of a module
       semla sync FILE OTHER                 take in what is new in another copy, and put what is new here on top
       semla build FILE MODULE OUTPUT.wasm
\`set\`, \`rename\` and \`remove\` take \`--who NAME\` and \`--why TEXT\`. \`sync\` takes \`--mine NAME\` and
\`--theirs NAME\` for a definition that both copies have changed.`;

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
    const [, title, at] = /^(.*?)(?:@(\d+)(?:-\w+)?)?$/.exec(name);
    const program = read(at ? Number(at) : latest(db));
    const rows = program.has(title) ? program.of(title) : [wanted(program, title)];
    const head = header(db, program.modules.get(rows[0].module), program.at);
    if (!parts.has(head)) parts.set(head, { program, rows: new Set() });
    for (const row of rows) parts.get(head).rows.add(row);
  }
  print([...parts].map(([head, { program, rows }]) =>
    `${head}\n${[...rows].map((row, i) => (i ? row.gap : "") + program.text(row)).join("")}`).join("\n"));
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
  const choices = new Map();
  for (const side of ["mine", "theirs"]) {
    for (let name; (name = option(rest, `--${side}`)) !== undefined;) choices.set(name, side);
  }
  const counts = {
    new: [0, 0], list: [0, 1], show: [1, Infinity], set: [0, 0], rename: [2, 2], remove: [1, 1], users: [1, 1],
    history: [0, 1], check: [0, 1], run: [1, 1], build: [2, 2], sync: [1, 1],
  }[command];
  if (!file || !counts || rest.length < counts[0] || rest.length > counts[1]) throw new Refused(usage);
  if (command === "new") {
    writeFileSync(file, "", { flag: "wx" });
    return open(file, { create: true }).close();
  }
  readFileSync(file, { flag: "r" });
  if (command === "sync") {
    readFileSync(rest[0]);
    const { theirs, mine, save } = await sync(file, rest[0], choices);
    const saves = (n) => n === 1 ? "1 save" : `${n} saves`;
    print(!theirs ? `nothing new in ${rest[0]}` : `took in ${saves(theirs)}${mine ? `, and put ${saves(mine)} of this copy on top` : ""}`);
    return print(`this copy is at save ${save}`);
  }
  const db = open(file);
  try {
    switch (command) {
      case "list": return list(db, rest[0]);
      case "show": return show(db, rest);
      case "history": return history(db, rest[0]);
      case "set": return report(await set(db, about, readFileSync(0, "utf8")));
      case "rename": return report(await rename(db, about, rest[0], rest[1]));
      case "remove": return report(await remove(db, about, rest[0]));
      case "users": {
        const program = Program.read(db);
        for (const row of program.users(wanted(program, rest[0]).definition)) print(program.title(row));
        return;
      }
      case "check": {
        const program = Program.read(db), all = rest.length ? rest : unchecked(db, program);
        if (!all.length) print("no program has changed since it was checked");
        for (const module of all) {
          const { passed, says } = await check(db, program, module);
          print(says);
          if (!passed) process.exitCode = 1;
        }
        return;
      }
      case "run": return await run(await build(Program.read(db), rest[0]));
      case "build": return writeFileSync(rest[1], await build(Program.read(db), rest[0]), { flag: "wx" });
    }
  } finally {
    db.close();
  }
}

main(process.argv.slice(2)).catch((why) => {
  console.error(why instanceof Refused || why.code ? why.message : why);
  process.exitCode = 1;
});
