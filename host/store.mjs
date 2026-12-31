// The database that holds a program: a Turso database in one file. Only one process can have it open, so when several
// work on it they go through host/serve.mjs.
import { existsSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { Database } from "@tursodatabase/database/compat";
import { graphSchema, transaction } from "./codebase.mjs";
import { authoredReader, editGraph, saveEdit } from "./graph-edit.mjs";
import { latest, Program, tablesOf } from "./program.mjs";
import { refuse } from "./refused.mjs";

const schema = readFileSync(new URL("./program.sql", import.meta.url), "utf8");
const authored = graphSchema + readFileSync(new URL("./authored.sql", import.meta.url), "utf8");
const format = 2;

export function create(name) {
  writeFileSync(name, "", { flag: "wx" });
  const db = connect(name);
  transaction(db, () => db.exec(schema + authored));
  close(db);
}

// Turso leaves what is new in a second file, NAME-wal. This brings all of it into the first one.
function close(db) {
  try {
    db.prepare("PRAGMA wal_checkpoint(TRUNCATE)").all();
  } finally {
    db.close();
  }
}

function connect(name, readonly = false) {
  try {
    const db = new Database(name, { readonly });
    if (readonly) return db;
    db.exec("PRAGMA foreign_keys = ON");
    db.exec("PRAGMA synchronous = FULL");
    return db;
  } catch (why) {
    if (/locked by another process/.test(why.message)) {
      refuse(`${name} is open in another process. If that is \`semla serve\`, use its address instead of the file.`);
    }
    if (/not a database|corrupt/i.test(why.message)) refuse(`${name} isn't a Semla program`);
    throw why;
  }
}

const cells = (columns) => columns.map((_, i) => `value ->> ${i}`).join(", ");

// Both restoring a save and publishing it start from the same resolved versions.
export function readVersions(db, old, changed, edit) {
  const read = authoredReader(db);
  const uses = db.prepare("SELECT name FROM library_import WHERE definition = ? AND save = ?");
  for (const id of changed) {
    const row = old.rows.get(id);
    if (row.kind === "import") {
      edit.uses.set(id, uses.all(id, row.save).map(item => item.name));
    } else {
      const entry = read(row);
      if (!entry.targets.every(target => old.rows.has(target))) throw Error("missing authored target");
      edit.bodies.set(id, entry);
    }
  }
}

export class Store {
  #turn = Promise.resolve();
  #alone;

  constructor(name) {
    if (!existsSync(name)) refuse(`there is no ${name}`);
    // Even opening a writable Turso connection can change the journal mode.
    const probe = connect(name, true);
    let found;
    try {
      found = probe.prepare("SELECT format FROM semla").get()?.format;
    } catch {} finally {
      probe.close();
    }
    if (found !== format) {
      if (found === 1) refuse(`${name} uses the old text format. Import its definitions into a new program.`);
      refuse(`${name} isn't a Semla program`);
    }
    this.db = connect(name);
  }

  // Adds a save after `before`, all or nothing. False if somebody else has saved since then.
  save(before, { who, why, at = new Date().toISOString() }, { module, definition, ended, version, link }, edit) {
    const { db } = this, save = before + 1;
    let first = true;
    transaction(db, () => {
      first = db.prepare("SELECT coalesce(max(id), 0) AS id FROM save").get().id === before;
      if (!first) return;
      const insert = (table, columns, rows, more = "") => rows.length && db.prepare(
        `INSERT INTO ${table}(${columns.join(", ")}) SELECT ${cells(columns)} FROM json_each(?) WHERE true ${more}`,
      ).run(JSON.stringify(rows));
      db.prepare("INSERT INTO save(id, at, who, why) VALUES (?, ?, ?, ?)").run(save, at, who, why);
      insert("module", ["id", "name"], module, "ON CONFLICT DO NOTHING");
      insert("handle", ["id"], definition, "ON CONFLICT DO NOTHING");
      const end = db.prepare("UPDATE version SET until = ? WHERE until IS NULL AND definition = ?");
      for (const id of ended) end.run(save, id);
      insert("version", ["save", "definition", "module", "place", "kind", "name", "exported", "gap", "text"],
        version.map((row) => [save, ...row]));
      insert("link", ["save", "definition", "start", "stop", "kind", "target", "module"], link.map((row) => [save, ...row]));
      saveEdit(db, save, edit, version.map(([id]) => id), before);
    });
    return first;
  }

  // Append the changes needed to bring back a whole save, including removed
  // handles, their local names, the old links and the libraries in effect then.
  // Keep the intervening history and comments. No compiler is needed here.
  restore(at, before, about) {
    const { db } = this;
    if (before !== latest(db)) refuse("the program changed since you read it");
    if (!Number.isSafeInteger(at) || at < 1 || at >= before) refuse("expected an earlier save");
    const old = Program.read(db, at), now = Program.index(db, before);
    const gone = [...now.rows.keys()].filter(id => !old.rows.has(id));
    const changed = [...old.rows.keys()].filter(id => old.rows.get(id).save !== now.rows.get(id)?.save);
    const edit = editGraph(old);
    edit.restore = at;
    readVersions(db, old, changed, edit);
    if (!this.save(before, about, tablesOf(old, changed, gone), edit)) refuse("the program changed since you read it");
    return before + 1;
  }

  // Lets one of those that work here at once go first, while the others wait with saving.
  async alone(act) {
    const before = this.#turn, me = {};
    let done;
    this.#turn = new Promise((resolve) => { done = resolve; });
    await before;
    this.#alone = me;
    try {
      return await act(me);
    } finally {
      this.#alone = undefined;
      done();
    }
  }

  async free(me) {
    while (this.#alone && this.#alone !== me) await this.#turn;
  }

  passed(module, save) {
    this.db.prepare("INSERT INTO checked VALUES (?, ?) ON CONFLICT(module) DO UPDATE SET save = max(save, excluded.save)")
      .run(module, save);
  }

  say({ definition, save, answers = null, settles = 0, who, text }) {
    this.db.prepare("INSERT INTO comment(definition, save, answers, settles, at, who, text) VALUES (?, ?, ?, ?, ?, ?, ?)")
      .run(definition, save, answers, settles, new Date().toISOString(), who, text);
  }

  // The whole program with its history in a new file, as it is at this moment. The name only appears when all is there.
  copy(name) {
    if (existsSync(name)) refuse(`there is a ${name} already`);
    const making = `${name}.part`;
    for (const file of [making, `${making}-wal`]) rmSync(file, { force: true });
    this.db.exec(`VACUUM INTO '${making.replaceAll("'", "''")}'`);
    const wal = `${making}-wal`;
    if (existsSync(wal)) {
      if (readFileSync(wal).length) throw Error(`${making} isn't whole`);
      rmSync(wal);
    }
    renameSync(making, name);
  }

  close() {
    close(this.db);
  }
}

// A program as it was at a save, or as it is now, for other tools. The file is closed again afterwards.
export function programIn(name, at) {
  const store = new Store(name);
  try {
    const now = latest(store.db);
    if (at !== undefined && !(Number.isSafeInteger(at) && at > 0 && at <= now)) refuse(`there is no save ${at}`);
    return Program.read(store.db, at ?? now);
  } finally {
    store.close();
  }
}
