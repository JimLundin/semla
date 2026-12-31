// One-time migration. Publish only a closed, fully verified database.
import { execFileSync } from "node:child_process";
import { existsSync, linkSync, lstatSync, mkdtempSync, readdirSync, readFileSync, realpathSync, rmSync } from "node:fs";
import { dirname, join } from "node:path";
import { editGraph } from "./graph-edit.mjs";
import { linksIn, numbers, Program, split, tablesOf } from "./program.mjs";
import { create, Store } from "./store.mjs";

const [file, ...folders] = process.argv.slice(2);
if (!file) throw Error("usage: move-in.mjs DATABASE.semla [FOLDER..]");
if (existsSync(file) || existsSync(file + "-wal")) throw Error(file + " already exists");

const listed = (pattern, ...options) => execFileSync("git", ["ls-files", "-z", ...options, "--", pattern],
  { encoding: "utf8" }).split("\0").filter(Boolean);

// The checkout is an inventory only during migration. An untracked source
// needs a deliberate decision before we can retire the working tree.
function inventory() {
  if (folders.length) return folders.flatMap(folder => readdirSync(folder).sort()
    .filter(entry => entry.endsWith(".semla")).map(entry => join(folder, entry)));
  const untracked = listed("*.semla", "--others", "--exclude-standard");
  if (untracked.length) throw Error("untracked Semla files: " + untracked.join(", "));
  const all = listed("*.semla");
  return all.filter(path => {
    if (!lstatSync(path).isSymbolicLink()) return true;
    const target = path.replace(/^compiler\/library\//, "lib/library/");
    if (target === path || !all.includes(target) || realpathSync(path) !== realpathSync(target)) {
      throw Error("unaccounted source link: " + path);
    }
    return false;
  });
}

// Keep the runtime oracle and its external inputs with the backup. The
// program bodies themselves are always selected through their module handles.
function fixtures(db, program) {
  const cases = execFileSync("host/programs.sh", ["--list"], { encoding: "utf8" }).trim().split("\n")
    .map(line => line.split(" ")).filter(([, module]) => {
      if (!program.has(module)) throw Error("missing fixture module " + module);
      return program.find(module, "main")?.exported;
    }).sort(([a], [b]) => a < b ? -1 : a > b ? 1 : 0);
  const expected = readFileSync("test/wasm-output.txt", "utf8");
  const names = [...expected.matchAll(/^--- (\w+)\.semla$/gm)].map(match => match[1]);
  if (!cases.length || cases.length !== names.length || cases.some(([name], i) => name !== names[i])) {
    throw Error("runtime cases disagree with test/wasm-output.txt");
  }
  const inputs = Object.fromEntries(listed("examples/*.txt").map(path => {
    if (!lstatSync(path).isFile()) throw Error("unexpected input link: " + path);
    return [path.slice("examples/".length), readFileSync(path, "utf8")];
  }));
  db.exec("CREATE TABLE runtime_suite (cases TEXT NOT NULL, inputs TEXT NOT NULL, expected TEXT NOT NULL) STRICT");
  db.prepare("INSERT INTO runtime_suite VALUES (?, ?, ?)").run(JSON.stringify(cases), JSON.stringify(inputs), expected);
  console.log(cases.length + " runtime cases");
}

const moduleOf = path => path.slice(0, -6).replace(/^(compiler|lib)\/library\//, "library/");

async function migrate(store, paths) {
  const next = numbers(store.db), modules = new Map(), rows = new Map(), sources = new Map();
  for (const path of paths) {
    const name = moduleOf(path);
    if (sources.has(name)) throw Error("duplicate module " + name);
    const text = readFileSync(path, "utf8"), id = next.module();
    const pieces = await split(text).catch(why => { throw Error(path + ": " + why.message); });
    if (!pieces.length) throw Error("empty module " + name);
    modules.set(id, name);
    sources.set(name, text);
    pieces.forEach(({ kind, name, exported, gap, text }, place) => {
      const definition = next.definition();
      rows.set(definition, { definition, module: id, place: place + 1, kind, name, exported, gap, text, links: [] });
    });
  }
  if (!modules.size) throw Error("no Semla modules to import");
  const program = new Program(modules, rows, 0);
  // A root gives us all its imports too. Visit those roots first.
  const imported = new Set();
  for (const { kind, module, text } of rows.values()) {
    if (kind !== "import") continue;
    const name = /^(?:import|from)\s+(\S+)/m.exec(text)?.[1];
    if (name) imported.add(modules.get(module).replace(/[^/]*$/, "") + name);
  }
  const waiting = [...sources.keys()].sort((a, b) => Number(imported.has(a)) - Number(imported.has(b)));
  const told = new Set(), edit = editGraph(program);
  for (const name of waiting) {
    if (told.has(name)) continue;
    for (const [id, links] of await linksIn(program, [name], told, edit)) rows.get(id).links = links;
    if (!told.has(name)) throw Error("unresolved module " + name);
  }
  const about = { who: "", why: "moved in from text files" };
  if (!store.save(0, about, tablesOf(program, [...rows.keys()]), edit)) throw Error("somebody else saved first");
  const saved = Program.read(store.db);
  for (const [name, text] of sources) {
    if (saved.source(name) !== text) throw Error(name + " didn't come back as it was");
  }
  const count = store.db.prepare("SELECT count(*) AS n FROM authored").get().n;
  if (count !== [...rows.values()].filter(row => row.kind !== "import").length) throw Error("missing authored bodies");
  if (!folders.length) {
    fixtures(store.db, saved);
    if (JSON.stringify(inventory()) !== JSON.stringify(paths)) throw Error("source inventory changed during migration");
    for (const path of paths) {
      if (!readFileSync(path).equals(Buffer.from(saved.source(moduleOf(path))))) throw Error(path + " changed during migration");
    }
  }
  return modules.size + " modules with " + count + " definitions";
}

const paths = inventory();
const work = mkdtempSync(join(dirname(file), ".moving-")), temp = join(work, "program");
try {
  create(temp);
  const store = new Store(temp);
  let result;
  try {
    result = await migrate(store, paths);
  } finally {
    store.close();
  }
  if (existsSync(temp + "-wal") && lstatSync(temp + "-wal").size) throw Error("incomplete checkpoint");
  linkSync(temp, file);
  console.log(result);
} finally {
  rmSync(work, { recursive: true });
}
