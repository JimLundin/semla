// The seed reads only stored nodes. Its successor builds the other tools
// from the same immutable save, with no installed library or prior answers.
import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { rebuild } from "./graph-program.mjs";
import { latest, Program } from "./program.mjs";
import { Store } from "./store.mjs";

const [out, save] = process.argv.slice(2);
const store = new Store(join(out, "program.semla"));
try {
  const now = latest(store.db), at = save ? Number(save) : now;
  if (!Number.isSafeInteger(at) || at < 1 || at > now) throw Error("no such save " + save);
  if (at < now) {
    const next = store.restore(at, now, { who: "recovery", why: "restore save " + at });
    console.log("Restored save " + at + " at save " + next);
  }
  const program = Program.index(store.db);
  console.log("Building from save " + program.at);
  async function build(name, reader) {
    const bytes = await rebuild(store.db, program, "compiler/" + name, reader);
    const file = join(out, "tools", (name === "compile" ? "semla" : name) + ".wasm");
    writeFileSync(file, bytes, { flag: "wx" });
    console.log(name + " built from the graph");
    return file;
  }
  const reader = await build("codebase", "seed.wasm");
  await Promise.all(["compile", "places", "check", "lint", "graph", "identity", "tree", "tokens"]
    .map(name => build(name, reader)));
  writeFileSync(join(out, "tools", "save"), program.at + "\n", { flag: "wx" });
} finally {
  store.close();
}
