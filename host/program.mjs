// A program in a database. A .semla file holds definitions that point to each other, and every version they have had.
// The compiler says where the definitions and the names stand (compiler/places.semla), and this file keeps them.
import { spawn } from "node:child_process";
import { hash } from "node:crypto";
import { once } from "node:events";
import { existsSync, readFileSync } from "node:fs";
import { availableParallelism } from "node:os";
import { resolve } from "node:path";
import { transaction } from "./codebase.mjs";
import { addEdit, editGraph, saveEdit } from "./graph-edit.mjs";
import { Refused, refuse } from "./refused.mjs";

const path = (name) => new URL(name, import.meta.url).pathname;
const built = process.env.SEMLA_TOOLS ?? path("../_build/bootstrap");
const libraryFolder = path("../compiler/library");

export const latest = (db) => db.prepare("SELECT coalesce(max(id), 0) AS id FROM save").get().id;

// --- the program at one moment

export class Program {
  constructor(modules, rows, at) {
    this.modules = modules; // number -> name
    this.rows = rows; // definition -> its version
    this.at = at;
    this.byName = new Map([...modules].map(([id, name]) => [name, id]));
    this.arrange();
  }

  // Checks and builds need the namespace and module dependencies only.
  static index(db, at = latest(db)) {
    return Program.read(db, at, false);
  }

  static read(db, at = latest(db), presentation = true) {
    const modules = new Map(db.prepare("SELECT id, name FROM module").all().map(({ id, name }) => [id, name]));
    const rows = new Map();
    const when = "v.save <= ? AND (v.until IS NULL OR v.until > ?)";
    const columns = presentation ? "*" : "definition, save, module, kind, name, place";
    for (const row of db.prepare(`SELECT ${columns} FROM version v WHERE ${when}`).all(at, at)) {
      rows.set(row.definition, { ...row, links: [] });
    }
    for (const { definition, start, stop, kind, target, module } of db.prepare(`
      SELECT l.* FROM link l JOIN version v ON v.definition = l.definition AND v.save = l.save
      WHERE ${when} ${presentation ? "ORDER BY l.start, l.stop, l.target" : "AND l.kind = 'module'"}`).all(at, at)) {
      rows.get(definition).links.push({ start, stop, kind, target: target ?? module });
    }
    return new Program(modules, rows, at);
  }

  arrange() {
    this.inModule = new Map();
    for (const row of this.rows.values()) {
      if (!this.inModule.has(row.module)) this.inModule.set(row.module, []);
      this.inModule.get(row.module).push(row);
    }
    for (const all of this.inModule.values()) all.sort((a, b) => a.place - b.place || a.definition - b.definition);
  }

  // The same program with other versions of some definitions, or without them.
  with(changes, modules = this.modules) {
    const rows = new Map(this.rows);
    for (const [id, row] of changes) row ? rows.set(id, row) : rows.delete(id);
    return new Program(modules, rows, this.at);
  }

  has(module) {
    return this.inModule.has(this.byName.get(module));
  }

  of(module) {
    return this.inModule.get(this.byName.get(module)) ?? [];
  }

  find(module, name) {
    return this.of(module).find((row) => row.name === name && row.kind !== "import");
  }

  title(row) {
    return row.name ? `${this.modules.get(row.module)}.${row.name}` : `an import in ${this.modules.get(row.module)}`;
  }

  // Definitions that name this one, itself left out.
  users(id) {
    return [...this.rows.values()].filter((row) =>
      row.definition !== id && row.links.some((link) => link.kind !== "module" && link.target === id));
  }

  // As it reads now, when what it names may have got another name.
  text(row) {
    const names = row.links.filter(({ kind }) => kind === "definition");
    if (!names.length) return row.text;
    const bytes = Buffer.from(row.text), parts = [];
    let from = 0;
    for (const { start, stop, target } of names) {
      const other = target === row.definition ? row : this.rows.get(target);
      if (!other || start < from) continue;
      parts.push(bytes.subarray(from, start), Buffer.from(other.name));
      from = stop;
    }
    parts.push(bytes.subarray(from));
    return Buffer.concat(parts).toString();
  }

  // A module as the compiler reads it.
  source(module) {
    return this.of(module).map((row) => row.gap + this.text(row)).join("");
  }

  sources() {
    return Object.fromEntries([...this.inModule.keys()].map((id) => this.modules.get(id)).map((name) => [name, this.source(name)]));
  }
}

// --- the compiler

const flags = ["--stack-size=30000", "--wasm-wasmfx", "--wasm-stringref"];
const most = Math.max(1, availableParallelism() - 1), minutes = 15;
let running = 0;
const waiting = [];

// Runs one of the compiler's tools on some modules, `{ prices: "export price = .." }`.
export const graphTool = process.env.SEMLA_CODEBASE ?? resolve(built, "codebase.wasm");

export async function invoke(tool, modules, input, file = resolve(built, `${tool}.wasm`)) {
  if (!existsSync(file)) refuse(`${file} isn't there. Build it with host/tools.sh.`);
  if (running >= most) await new Promise((next) => waiting.push(next));
  else ++running;
  try {
    const child = spawn(process.execPath, [...flags, new URL("./tool.mjs", import.meta.url).pathname], {
      stdio: ["pipe", "pipe", "pipe"], timeout: minutes * 60000,
    });
    const said = [], wrong = [];
    child.stdout.on("data", (part) => said.push(part));
    child.stderr.on("data", (part) => wrong.push(part));
    child.stdin.on("error", () => {}); // it ended early, and says why below
    child.stdin.end(JSON.stringify({ file, library: libraryFolder, modules, input }));
    const [code, signal] = await once(child, "close");
    if (signal === "SIGTERM") refuse(`the compiler didn't finish in ${minutes} minutes`);
    if (code !== 0) throw Error(`the compiler broke down: ${Buffer.concat(wrong)}`);
    return JSON.parse(Buffer.concat(said).toString());
  } finally {
    if (waiting.length) waiting.shift()();
    else --running;
  }
}

// For other tools, which ask for the files of a program one by one.
export function readModule(program, file) {
  const name = file.replace(/\.semla$/, "");
  if (program.has(name)) return program.source(name);
  if (/^library\/\w+$/.test(name)) return readFileSync(`${libraryFolder}/${name.slice("library/".length)}.semla`, "utf8");
  throw Error("no such module");
}

// The compiler's answers with the modules it read for them. When somebody else saved first, the same question comes
// again, and most often nothing that it read has changed.
let answers = [];
const print = (text) => text === undefined ? undefined : hash("sha256", text);
async function asked(modules, input) {
  const question = input.join("\n");
  const old = answers.find((one) => one.question === question && [...one.read].every(([name, text]) => print(modules[name]) === text));
  if (old) return old.values;
  const { values, read } = input[0] === "edit"
    ? await invoke("codebase", modules, input, graphTool)
    : await invoke("places", modules, input);
  answers = [{ question, read: new Map(read.map((name) => [name, print(modules[name])])), values }, ...answers.slice(0, input[0] === "edit" ? 3 : 200)];
  return values;
}

// What compiler/places.semla says: the definitions of each module, and what its names stand for.
async function places(modules, input, edit) {
  const values = await asked(modules, input);
  if (values[0] !== "semla-places-1") refuse(values.join("\n"));
  const files = [];
  let file = { name: input[1], items: [], links: [] }, at = 1;
  const next = () => values[at++], count = () => Number(next());
  if (input[0] === "split") files.push(file);
  while (at < values.length) {
    const tag = next();
    if (tag === "semla-edit-1" && edit) {
      addEdit(edit, values, at);
      return files;
    } else if (tag === "file") {
      file = { name: next(), items: [], links: [] };
      files.push(file);
    } else if (tag === "item") {
      file.items.push({
        start: count(), stop: count(), exported: count(), kind: next(), name: next(),
        nameStart: count(),
      });
      next();
    } else if (tag === "link" || tag === "choice") {
      file.links.push({ kind: tag, start: count(), stop: count(), module: next(), name: next() });
    } else throw Error(`unknown answer ${tag}`);
  }
  if (edit) throw Error("missing resolved definitions");
  return files;
}

// Cuts a text at its definitions. All of it ends up in one of them: a comment belongs to what comes after it, and what
// stands on the same line to what comes before.
function cut(text, items) {
  const bytes = Buffer.from(text);
  let from = 0;
  return items.map((item, i) => {
    let to = bytes.length;
    if (i < items.length - 1) {
      const line = bytes.indexOf(10, item.stop);
      to = line < 0 ? bytes.length : Math.min(line + 1, items[i + 1].start);
    }
    const whole = bytes.subarray(from, to).toString();
    const gap = /^\n*/.exec(whole)[0];
    const piece = { ...item, gap, text: whole.slice(gap.length), from: from + gap.length, to };
    from = to;
    return piece;
  });
}

export const split = async (text) => {
  const [{ items }] = await places({ text }, ["split", "text"]);
  if (!items.length && text.trim()) refuse("there is no definition in this text, only comments");
  return cut(text, items);
};

// All modules that a module needs, itself included.
export function imports(program, module) {
  const seen = new Set([program.byName.get(module)]);
  for (const id of seen) {
    for (const { links } of program.inModule.get(id) ?? []) {
      for (const { kind, target } of links) if (kind === "module") seen.add(target);
    }
  }
  return seen;
}

const folderOf = (module) => module.slice(0, module.lastIndexOf("/") + 1);
const full = (module, name) => name.startsWith("library/") ? name : folderOf(module) + name;

// The links of all definitions in some modules, worked out by the compiler from their text. With `others`, a set of
// modules that are done, also those in all modules that they import.
export async function linksIn(program, modules, others, edit) {
  const found = new Map(), wanted = new Set(modules);
  const many = others || wanted.size > 1;
  // One look at a program tells about all modules that it imports, so begin with those that import the most.
  const order = many ? [...modules].sort((a, b) => imports(program, b).size - imports(program, a).size) : modules;
  for (const module of order) {
    if (!wanted.has(module)) continue;
    let files;
    try {
      files = await places(program.sources(), [edit ? "edit" : many ? "links all" : "links", module], edit);
    } catch (why) {
      if (why instanceof Refused) refuse(readable(program, why.message));
      throw why;
    }
    for (const { name, items, links } of files) {
      const here = full(module, name);
      if (others ? others.has(here) || !program.has(here) : !wanted.has(here)) continue;
      wanted.delete(here);
      others?.add(here);
      const source = program.source(here), bytes = Buffer.from(source);
      const pieces = cut(source, items), rows = program.of(here);
      if (pieces.length !== rows.length) throw Error(`${here} has other definitions than it is stored with`);
      const all = links.flatMap((link) => {
        const target = full(module, link.module);
        // The compiler counts a mark after a name in, as in `Size:`.
        const name = link.name || target.split("/").at(-1);
        const stop = link.kind === "choice" ? link.stop : link.start + Buffer.byteLength(name);
        if (link.kind !== "choice" && bytes.subarray(link.start, stop).toString() !== name) {
          throw Error(`${here} doesn't say ${name} at byte ${link.start}`);
        }
        // The library that comes with the compiler has no place in this database, so its names stay text.
        if (!program.has(target)) return [];
        if (link.name === "") return [{ ...link, stop, kind: "module", target: program.byName.get(target) }];
        const other = program.find(target, link.name);
        if (!other) throw Error(`${target}.${link.name} isn't stored`);
        return [{ ...link, stop, kind: link.kind === "choice" ? "choice" : "definition", target: other.definition }];
      });
      pieces.forEach(({ from, to, kind, name, nameStart }, i) => {
        const row = rows[i];
        if (row.kind !== kind || row.name !== name) throw Error(`${here}: ${name} is stored as ${row.name}`);
        if (edit && kind === "import") {
          edit.uses.set(row.definition, new Set(links.filter(link =>
            link.start >= from && link.start < to && !link.name && link.module.startsWith("library/"))
            .map(link => link.module)));
        }
        const own = all.filter(({ start }) => start >= from && start < to);
        if (name) {
          const stop = nameStart + Buffer.byteLength(name);
          own.push({ kind: "definition", start: nameStart, stop, target: row.definition });
        }
        const seen = new Set();
        found.set(row.definition, own
          .map(({ kind, start, stop, target }) => ({ start: start - from, stop: stop - from, kind, target }))
          .filter((link) => {
            const key = Object.values(link).join();
            return !seen.has(key) && seen.add(key);
          })
          .sort((a, b) => a.start - b.start || a.stop - b.stop || a.target - b.target));
      });
    }
  }
  return found;
}

// The compiler counts lines in a module. Here they are counted in the definition.
export function readable(program, message) {
  return message.replace(/--> (.+?)\.semla:(\d+):(\d+)/g, (all, module, line, column) => {
    let first = 1;
    for (const row of program.of(module)) {
      const start = first + row.gap.length, whole = row.gap + program.text(row);
      const next = first + whole.split("\n").length - 1;
      if (+line < next || (+line === next && !whole.endsWith("\n"))) {
        return `--> ${program.title(row)}, line ${+line - start + 1}, column ${column}`;
      }
      first = next;
    }
    return all;
  });
}

// --- saving

// An old save had no graph. Resolve it once, preserving its number and every
// version interval. A missing graph on a new save is corruption, never a cue
// to compile the presentation.
export async function ensureGraph({ db }, program) {
  const at = program.at;
  if (!at || !db.prepare("SELECT 1 FROM legacy_save WHERE save = ?").get(at)) return;
  program = Program.read(db, at);
  const edit = editGraph(program);
  await linksIn(program, [...program.inModule.keys()].map(id => program.modules.get(id)), undefined, edit);
  transaction(db, () => {
    if (db.prepare("DELETE FROM legacy_save WHERE save = ?").run(at).changes) {
      saveEdit(db, at, edit, [...program.rows.keys()]);
    }
  });
}

const sameLinks = (a, b) => a.length === b.length &&
  a.every(({ kind, target }, i) => kind === b[i].kind && target === b[i].target);

const sameRow = (a, b) => a && b && a.module === b.module && a.name === b.name && a.text === b.text &&
  a.gap === b.gap && a.exported === b.exported && a.kind === b.kind;

// Finds a new state of the program with `plan`, and saves it if the program is still the one it was made from. If
// somebody else was faster, it is made again from what is there now, and after that the others wait.
export async function commit(store, about, plan) {
  for (let i = 0; i < 2; ++i) {
    const done = await attempt(store, about, plan);
    if (done) return done;
  }
  return store.alone(async (me) => await attempt(store, about, plan, me) ?? refuse("somebody else saved. Try again."));
}

async function attempt(store, about, plan, me) {
  const before = Program.read(store.db);
  const { after, told } = await plan(before);
  const changed = [];
  for (const [id, row] of after.rows) if (!sameRow(before.rows.get(id), row)) changed.push(id);
  const gone = [...before.rows.keys()].filter((id) => !after.rows.has(id));
  if (!changed.length && !gone.length) return { save: before.at, changed, gone, before, after: before, told };
  await ensureGraph(store, before);
  const edit = editGraph(after);
  const links = await linksIn(after, modulesToCheck(before, after, changed, gone), undefined, edit);
  const fresh = new Set(changed);
  for (const [id, all] of links) {
    const row = after.rows.get(id);
    if (!fresh.has(id) && !sameLinks(row.links, all)) {
      refuse(`${after.title(row)} would come to mean something else, though its text stays the same`);
    }
    if (fresh.has(id)) after.rows.set(id, { ...row, links: all });
  }
  await store.free(me);
  if (!store.save(before.at, about, tablesOf(after, changed, gone), edit)) return undefined;
  return { save: before.at + 1, changed, gone, before, after, told };
}

// Besides the modules with changes, those that name something whose outside may be different.
function modulesToCheck(before, after, changed, gone) {
  const modules = new Set();
  for (const id of changed) modules.add(after.modules.get(after.rows.get(id).module));
  const outside = [...gone, ...changed.filter((id) => {
    const a = before.rows.get(id), b = after.rows.get(id);
    return a && (b.kind === "type" || a.kind !== b.kind || a.exported !== b.exported || a.name !== b.name);
  })];
  for (const id of outside) {
    modules.add(before.modules.get(before.rows.get(id).module));
    for (const user of before.users(id)) {
      if (after.rows.has(user.definition)) modules.add(after.modules.get(user.module));
    }
  }
  return [...modules].filter((name) => after.has(name));
}

// The rows that a save adds.
export const tablesOf = (after, changed, gone = []) => ({
  module: [...after.modules],
  definition: changed.map((id) => [id]),
  ended: [...gone, ...changed],
  version: changed.map((id) => {
    const { module, place, kind, name, exported, gap, text } = after.rows.get(id);
    return [id, module, place, kind, name, exported, gap, text];
  }),
  link: changed.flatMap((id) => after.rows.get(id).links.map(({ start, stop, kind, target }) =>
    [id, start, stop, kind, kind === "module" ? null : target, kind === "module" ? target : null])),
});

// Numbers for new definitions and modules. Those of removed ones aren't used again.
export function numbers(db) {
  let definition = db.prepare("SELECT coalesce(max(id), 0) AS id FROM handle").get().id;
  let module = db.prepare("SELECT coalesce(max(id), 0) AS id FROM module").get().id;
  return { definition: () => ++definition, module: () => ++module };
}

// --- changes

// `--- prices @12` before the definitions of a module, read at save 12.
export const header = (module, at) => `--- ${module} @${at}`;

export function sections(text) {
  const all = [];
  for (const line of text.split(/(?<=\n)/)) {
    if (/^>>\s/.test(line)) continue; // a comment that `show` gave
    const head = /^--- (\S+?)(?: @(\d+))?\s*$/.exec(line);
    if (head) all.push({ module: head[1], since: head[2] && Number(head[2]), text: "" });
    else if (all.length) all.at(-1).text += line;
    else if (line.trim()) refuse("start with a line that names the module, `--- prices`");
  }
  if (!all.length) refuse("there is nothing to save");
  for (const { module } of all) {
    if (!/^[a-z][\w-]*(\/[a-z][\w-]*)*$/.test(module)) refuse(`a module can't be called \`${module}\``);
  }
  return all;
}

const importOf = (text) => {
  const plain = text.replace(/#.*$/gm, " ").replace(/\s+/g, " ").trim();
  const some = /^from (\S+) import (.*)$/.exec(plain);
  return some ? { from: some[1], names: some[2].split(/, ?/).filter(Boolean) } : { whole: plain };
};

function importText(from, names) {
  const sorted = [...names].sort((a, b) => a.replace("!", "") < b.replace("!", "") ? -1 : 1);
  let text = `from ${from} import`, width = text.length;
  sorted.forEach((name, i) => {
    const word = name + (i < sorted.length - 1 ? "," : "");
    if (width + 1 + word.length > 64) {
      text += `\n    ${word}`;
      width = 4 + word.length;
    } else {
      text += ` ${word}`;
      width += 1 + word.length;
    }
  });
  return text + "\n";
}

const ended = (text) => text.trimEnd() + "\n";

// Takes the text of some definitions, new ones or new versions.
export async function set(store, about, text) {
  const { db } = store;
  const parts = [];
  for (const { module, since, text: own } of sections(text)) {
    let pieces;
    try {
      pieces = await split(own);
    } catch (why) {
      if (why instanceof Refused) refuse(why.message.replaceAll("--> text.semla:", `--> your text for ${module}, line `));
      throw why;
    }
    parts.push({ module, since, pieces });
  }
  return commit(store, about, (before) => {
    const modules = new Map(before.modules), rows = new Map(), next = numbers(db);
    const told = [];
    const moduleId = (name) => {
      const known = [...modules].find(([, other]) => other === name);
      if (known) return known[0];
      const id = next.module();
      modules.set(id, name);
      return id;
    };
    for (const { module, since, pieces } of parts) {
      if (since > before.at) refuse(`there is no save ${since} yet`);
      const id = moduleId(module);
      const now = () => [...before.with(rows, modules).of(module)];
      for (const [i, piece] of pieces.entries()) {
        if (piece.kind === "import") {
          addImport({ program: before, id, piece, rows, now: now(), next });
          continue;
        }
        const old = before.find(module, piece.name);
        if (rows.get(old?.definition)) refuse(`${module}.${piece.name} is in your text twice`);
        const body = {
          module: id, kind: piece.kind, name: piece.name, exported: piece.exported, text: ended(piece.text), links: [],
        };
        if (old) {
          if (since === undefined) {
            refuse(`${module}.${piece.name} exists already. Read it first, and keep the line ` +
              `\`${header(module, before.at)}\` above your text.`);
          }
          unchangedSince(db, before, old, since);
          if (before.text(old) === body.text) continue;
          rows.set(old.definition, { ...old, ...body });
          told.push(...changedBelow(db, before, old, since));
        } else {
          if (since !== undefined) existedAt(db, before, module, piece.name, since);
          const last = now().at(-1);
          const definition = next.definition();
          rows.set(definition, {
            ...body, definition, place: (last?.place ?? 0) + 1,
            gap: !last ? "" : i ? piece.gap : piece.gap || "\n",
          });
        }
      }
    }
    return { after: withoutUnused(before.with(rows, modules), parts.map(({ module }) => module)), told };
  });
}

// Imports of the same module are joined, so two people never fight over them.
function addImport({ program, id, piece, rows, now, next }) {
  const wanted = importOf(piece.text);
  const imports = now.filter(({ kind }) => kind === "import");
  const read = (row) => importOf(program.text(row));
  const mine = imports.find((row) => read(row).from === wanted.from && read(row).whole === wanted.whole);
  if (mine) {
    if (wanted.whole) return;
    const names = read(mine).names, missing = wanted.names.filter((name) => !names.includes(name));
    if (!missing.length) return;
    const comment = /^(?:#.*\n)*/.exec(mine.text)[0];
    rows.set(mine.definition, { ...mine, text: comment + importText(wanted.from, [...names, ...missing]), links: [] });
    return;
  }
  const last = imports.at(-1), first = now.find(({ kind }) => kind !== "import");
  const place = !first ? (last?.place ?? 0) + 1 : last ? (last.place + first.place) / 2 : first.place - 1;
  const definition = next.definition();
  rows.set(definition, {
    definition, module: id, place, kind: "import", name: "", exported: 0,
    gap: "", text: ended(piece.text) + (last || !first ? "" : "\n"), links: [],
  });
}

// Leaves out the names that a module imports and no longer uses. A comment above such an import goes to what follows.
function withoutUnused(program, modules) {
  const changes = new Map();
  for (const module of modules) {
    const all = program.of(module);
    const words = new Set(all.filter(({ kind }) => kind !== "import")
      .flatMap((row) => program.text(row).replace(/^\s*#.*$/gm, "").match(/\w+/g)));
    let above = "";
    for (const row of all) {
      const text = program.text(row), { from, names, whole } = importOf(text);
      const comment = above + (/^(?:#.*\n|\n)*/.exec(text)[0]);
      const left = names?.filter((name) => words.has(name.replace("!", "")));
      if (row.kind === "import" && (whole ? !words.has(whole.replace("import ", "")) : !left.length)) {
        changes.set(row.definition, null);
        above = comment;
        continue;
      }
      if (above || (row.kind === "import" && left && left.length < names.length)) {
        const own = row.kind === "import" && left && left.length < names.length
          ? comment + importText(from, left) + (text.endsWith("\n\n") ? "\n" : "")
          : above + text;
        changes.set(row.definition, { ...row, text: own, links: [] });
      }
      above = "";
    }
  }
  return program.with(changes);
}

const saved = (db, id) => {
  const { who, why } = db.prepare("SELECT who, why FROM save WHERE id = ?").get(id);
  return `save ${id}${who ? ` by ${who}` : ""}${why ? `, "${why}"` : ""}`;
};

function unchangedSince(db, program, row, since) {
  if (row.save <= since) return;
  refuse(`${program.title(row)} was changed in ${saved(db, row.save)}, after save ${since} that you read. ` +
    `Nothing is saved. This is how it reads now:\n\n${header(program.modules.get(row.module), program.at)}\n` +
    program.text(row));
}

// A new name that isn't new: somebody else removed or renamed it after it was read.
function existedAt(db, now, module, name, since) {
  const old = db.prepare(`SELECT v.definition, v.until FROM version v JOIN module m ON m.id = v.module
    WHERE m.name = ? AND v.name = ? AND v.save <= ? AND v.until > ?`).get(module, name, since, since);
  if (!old) return;
  const row = now.rows.get(old.definition);
  refuse(row
    ? `${module}.${name} is called ${now.title(row)} since ${saved(db, row.save)}. Nothing is saved.`
    : `${module}.${name} was removed in ${saved(db, old.until)}, after save ${since} that you read. Nothing is saved.`);
}

// What a definition names, and that is different from what its writer read.
const changedBelow = (db, program, row, since) => [...new Set(row.links
  .filter(({ kind }) => kind !== "module").map(({ target }) => target))]
  .filter((id) => id !== row.definition && program.rows.get(id)?.save > since)
  .map((id) => `${program.title(row)} uses ${program.title(program.rows.get(id))}, which changed in ` +
    `${saved(db, program.rows.get(id).save)}`);

export const wanted = (program, title) => {
  const at = title.lastIndexOf("."), module = title.slice(0, at), name = title.slice(at + 1);
  return (at > 0 && program.find(module, name)) || refuse(`there is no ${title}`);
};

export const rename = (store, about, title, name) => commit(store, about, (before) => {
  const row = wanted(before, title);
  const start = row.kind === "value" ? /^[a-z]\w*$/ : /^[A-Z]\w*$/;
  if (!start.test(name)) refuse(`a ${row.kind} can't be called \`${name}\``);
  const module = before.modules.get(row.module);
  if (before.find(module, name)) refuse(`there is a ${module}.${name} already`);
  // Its own text is written anew, and its links are worked out again. Others read the new name through theirs.
  const text = before.with(new Map([[row.definition, { ...row, name }]])).text({ ...row, name });
  return { after: before.with(new Map([[row.definition, { ...row, name, text, links: [] }]])) };
});

export const remove = (store, about, title) => commit(store, about, (before) => {
  const row = wanted(before, title), all = before.users(row.definition);
  const users = all.filter(({ kind }) => kind !== "import");
  if (users.length) refuse(`${title} is used by ${users.map((user) => before.title(user)).join(", ")}`);
  const modules = [row, ...all].map(({ module }) => before.modules.get(module));
  return { after: withoutUnused(before.with(new Map([[row.definition, null]])), new Set(modules)) };
});

// --- programs in it

const programs = (program) => [...program.inModule.keys()].map((id) => program.modules.get(id))
  .filter((module) => program.find(module, "main")).sort();

// A test or a type with defaults can be checked even without a call from
// main. Include removals and library changes when deciding what to revisit.
export function unchecked(db, program) {
  const passed = new Map(db.prepare("SELECT module, save FROM checked").all().map(({ module, save }) => [module, save]));
  const changed = new Map(db.prepare("SELECT module, max(coalesce(until, save)) AS at FROM version GROUP BY module")
    .all().map(({ module, at }) => [module, at]));
  const manifest = db.prepare("SELECT manifest FROM graph_save WHERE save = ?");
  const current = manifest.get(program.at)?.manifest;
  return programs(program).filter(module => {
    const at = passed.get(program.byName.get(module));
    return at === undefined || current !== manifest.get(at)?.manifest ||
      [...imports(program, module)].some(id => changed.get(id) > at);
  });
}
