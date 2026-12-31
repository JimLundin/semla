// Moves the programs that are still text files into a database, all of them in one save. This is only for the move
// itself: remove this file when the text files are gone.
//
//     node --stack-size=30000 --wasm-wasmfx --wasm-stringref host/move-in.mjs DATABASE.semla [FOLDER..]
//
// A file becomes the module with its path, `test/wasm/fib`, and lib/library becomes `library`.
import { readdirSync, readFileSync } from "node:fs";
import { basename, join } from "node:path";
import { editGraph } from "./graph-edit.mjs";
import { linksIn, numbers, Program, split, tablesOf } from "./program.mjs";
import { Refused } from "./refused.mjs";
import { create, Store } from "./store.mjs";

const [file, ...given] = process.argv.slice(2);
const folders = given.length ? given : [
  "compiler/library", "compiler", "examples", "test/document", "test/programs", "test/selfhost", "test/wasm",
];
create(file);
const store = new Store(file);

const next = numbers(store.db), modules = new Map(), rows = new Map(), left = new Map(), sources = new Map();
for (const folder of folders) {
  for (const entry of readdirSync(folder).sort()) {
    if (!entry.endsWith(".semla")) continue;
    const path = join(folder, basename(entry, ".semla")).replace(/^compiler\/library\//, "library/");
    const text = readFileSync(join(folder, entry), "utf8"), id = next.module();
    let pieces;
    try {
      pieces = await split(text);
    } catch (why) {
      if (!(why instanceof Refused)) throw why;
      left.set(path, why.message);
      continue;
    }
    modules.set(id, path);
    sources.set(path, text);
    pieces.forEach((piece, place) => {
      const { kind, name, exported, gap } = piece, definition = next.definition();
      rows.set(definition, {
        definition, module: id, place: place + 1, kind, name, exported, gap, text: piece.text, links: [],
      });
    });
  }
}
const names = [...modules.values()];
let program = new Program(modules, rows, 0);
for (const name of names) if (program.source(name) !== sources.get(name)) throw Error(`${name} doesn't come back as it was`);

// Programs that import others first, since the compiler tells about all files it reads.
const imported = new Set([...rows.values()].filter(({ kind }) => kind === "import")
  .map(({ module, text }) => modules.get(module).replace(/[^/]*$/, "") + /(?:import|from) (\S+)/.exec(text)[1]));
const waiting = [...names.filter((name) => !imported.has(name)), ...names.filter((name) => imported.has(name))];
const links = new Map(), told = new Set(), edit = editGraph(program);
for (const name of waiting) {
  if (told.has(name)) continue;
  try {
    for (const [id, all] of await linksIn(program, [name], told, edit)) links.set(id, all);
  } catch (why) {
    if (!(why instanceof Refused)) throw why;
    left.set(name, why.message);
  }
}
for (const [id, row] of rows) {
  if (links.has(id)) rows.set(id, { ...row, links: links.get(id) });
  else rows.delete(id);
}
program = new Program(modules, rows, 0);
for (const [id, name] of modules) if (!program.has(name)) modules.delete(id);
const about = { who: "", why: "moved in from text files" };
if (!store.save(0, about, tablesOf(program, [...rows.keys()]), edit)) throw Error("somebody else saved first");
store.close();
for (const [name, why] of left) console.log(`left out: ${name}\n${why}\n`);
console.log(`${modules.size} modules with ${[...rows.values()].filter(({ name }) => name).length} definitions`);
