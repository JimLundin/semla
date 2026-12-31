// Export a saved view for tools which still consume documents. Use a closed
// copy, so a running editor's WAL never needs to be read by another process.
import { DatabaseSync } from "node:sqlite";
import { mkdirSync, symlinkSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { latest, Program } from "./program.mjs";

const [file, out, save] = process.argv.slice(2);
if (!file || !out || process.argv.length > 5) throw Error("usage: present.mjs COPY NEW_DIRECTORY [SAVE]");
const db = new DatabaseSync(file, { readOnly: true });
try {
  if (db.prepare("SELECT format FROM semla").get()?.format !== 2) throw Error("expected a graph database");
  const last = latest(db), at = save ? Number(save) : last;
  if (!Number.isSafeInteger(at) || at < 1 || at > last) throw Error("no such save " + save);
  const program = Program.read(db, at);
  mkdirSync(out);
  for (const id of program.inModule.keys()) {
    const name = program.modules.get(id);
    if (!/^[a-z][\w-]*(\/[a-z][\w-]*)*$/.test(name)) throw Error("invalid module name " + name);
    const library = name.startsWith("library/");
    const path = join(out, (library ? "compiler/" : "") + name + ".semla");
    mkdirSync(dirname(path), { recursive: true });
    if (library && name !== "library/runtime") {
      const original = join(out, "lib", name + ".semla");
      mkdirSync(dirname(original), { recursive: true });
      writeFileSync(original, program.source(name), { flag: "wx" });
      symlinkSync("../../lib/" + name + ".semla", path);
    } else {
      writeFileSync(path, program.source(name), { flag: "wx" });
    }
  }
  console.log("Presented " + program.inModule.size + " modules at save " + at);
} finally {
  db.close();
}
