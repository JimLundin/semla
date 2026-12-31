// Where a program is kept: in a SQLite file, or in one database at Turso that everybody works against.
//
// Reading always happens in SQLite here. For a database far away that is a copy, brought up to date before each command
// with what was saved since. Nothing is ever overwritten, so that is little. Saving happens far away, all or nothing.
import { createHash, randomUUID } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { Refused, refuse } from "./refused.mjs";

const schema = readFileSync(new URL("./program.sql", import.meta.url), "utf8");
const format = 1;

export const isAddress = (name) => /^(https?|libsql):\/\//.test(name);

// An empty program, or one with the rows of another.
export async function create(name, rows = []) {
  if (isAddress(name)) return new Turso(name).create(rows);
  writeFileSync(name, "", { flag: "wx" });
  const db = new DatabaseSync(name);
  transaction(db, () => {
    db.exec(schema);
    for (const [sql, args] of rows) db.prepare(sql).run(...args);
  });
  db.close();
}

// The whole program with all it remembers, in a new place.
export function copy(store, name) {
  const all = ([table, columns]) => insert(table, columns,
    store.db.prepare(`SELECT ${columns.join(", ")} FROM ${table} ORDER BY rowid`).all().map((row) => columns.map((one) => row[one])));
  return create(name, Object.entries(tables).flatMap(all));
}

export async function open(name) {
  if (!isAddress(name)) return new File(name);
  const store = new Turso(name);
  await store.refresh();
  return store;
}

// --- what a save is, for both

// In an order where each row only points to those before it.
const tables = {
  save: ["id", "key", "at", "who", "why"],
  module: ["id", "name"],
  definition: ["id"],
  version: ["definition", "save", "until", "module", "place", "kind", "name", "exported", "gap", "text"],
  link: ["definition", "save", "start", "stop", "kind", "target", "module"],
  comment: ["id", "definition", "save", "answers", "settles", "at", "who", "text"],
  checked: ["module", "save"],
};

const rows = (columns) => columns.map((_, i) => `value ->> ${i}`).join(", ");
const insert = (table, columns, all, more = "") => all.length ? [[
  `INSERT INTO ${table}(${columns.join(", ")}) SELECT ${rows(columns)} FROM json_each(?) WHERE true ${more}`,
  [JSON.stringify(all)],
]] : [];

// The number of the save is the next one. If somebody took it, all of this fails.
const savingOf = (before, { who, why, key, at }, { module, definition, ended, version, link }) => {
  const save = before + 1;
  return [
    ["INSERT INTO save(id, key, at, who, why) VALUES (?, ?, ?, ?, ?)", [save, key, at, who, why]],
    ...insert("module", ["id", "name"], module, "ON CONFLICT DO NOTHING"),
    ...insert("definition", ["id"], definition, "ON CONFLICT DO NOTHING"),
    ["UPDATE version SET until = ? WHERE until IS NULL AND definition IN (SELECT value FROM json_each(?))",
      [save, JSON.stringify(ended)]],
    ...insert("version", ["save", "definition", "module", "place", "kind", "name", "exported", "gap", "text"],
      version.map((row) => [save, ...row])),
    ...insert("link", ["save", "definition", "start", "stop", "kind", "target", "module"], link.map((row) => [save, ...row])),
  ];
};
const taken = (why) => /UNIQUE constraint failed: save\.id/.test(why.message);
const passing = (module, save) => ["INSERT INTO checked VALUES (?, ?) ON CONFLICT(module) DO UPDATE SET " +
  "save = max(save, excluded.save)", [module, save]];
const saying = ({ definition, save, answers = null, settles = 0, who, text }) => [
  "INSERT INTO comment(definition, save, answers, settles, at, who, text) VALUES (?, ?, ?, ?, ?, ?, ?)",
  [definition, save, answers, settles, new Date().toISOString(), who, text]];

class Store {
  // Whether it went in. If not, somebody else was faster, and `db` has what they saved.
  async save(before, { who, why }, tables) {
    const about = { who, why, key: randomUUID(), at: new Date().toISOString() };
    try {
      await this.write(savingOf(before, about, tables));
    } catch (problem) {
      await this.refresh();
      if (this.db.prepare("SELECT 1 FROM save WHERE key = ?").get(about.key)) return true;
      if (taken(problem)) return false;
      throw problem;
    }
    await this.refresh();
    return true;
  }

  async passed(module, save) {
    await this.write([passing(module, save)]);
  }

  async say(comment) {
    await this.write([saying(comment)]);
    await this.refresh();
  }
}

// --- a file

class File extends Store {
  constructor(name) {
    super();
    if (!existsSync(name)) refuse(`there is no ${name}`);
    this.db = new DatabaseSync(name);
    this.db.exec("PRAGMA foreign_keys = ON; PRAGMA busy_timeout = 60000");
    if (formatOf(this.db) !== format) {
      this.close();
      refuse(`${name} isn't a Semla program`);
    }
  }

  async refresh() {}

  async write(statements) {
    transaction(this.db, () => {
      for (const [sql, args] of statements) this.db.prepare(sql).run(...args);
    });
  }

  close() {
    this.db.close();
  }
}

function formatOf(db) {
  try {
    return db.prepare("SELECT format FROM semla").get()?.format;
  } catch {
    return undefined;
  }
}

function transaction(db, act) {
  db.exec("BEGIN IMMEDIATE");
  try {
    act();
    db.exec("COMMIT");
  } catch (why) {
    db.exec("ROLLBACK");
    throw why;
  }
}

// --- Turso, over HTTP: https://docs.turso.tech/sdk/http/reference

const plain = ({ type, value }) => type === "null" ? null : type === "integer" ? Number(value) : value;
const typed = (value) => value === null ? { type: "null" }
  : typeof value === "number" ? { type: "integer", value: String(value) } : { type: "text", value };

const list = (table, columns, when) =>
  `SELECT json_group_array(json_array(${columns.join(", ")})) FROM ${table} WHERE ${when}`;

class Turso extends Store {
  constructor(name) {
    super();
    const url = new URL(name.replace(/^libsql:/, "https:"));
    if (url.protocol === "http:" && !["localhost", "127.0.0.1"].includes(url.hostname)) {
      refuse("the token would go over the network for all to read, so use https");
    }
    this.address = url.origin;
  }

  async pipeline(requests) {
    const token = process.env.SEMLA_TOKEN;
    let response, body;
    try {
      response = await fetch(`${this.address}/v2/pipeline`, {
        method: "POST", redirect: "error", signal: AbortSignal.timeout(60000),
        headers: { "content-type": "application/json", ...(token && { authorization: `Bearer ${token}` }) },
        body: JSON.stringify({ requests: [...requests, { type: "close" }] }),
      });
      body = await response.text();
    } catch (why) {
      refuse(`${this.address} doesn't answer: ${why.cause?.message ?? why.message}`);
    }
    if (response.status === 401 || response.status === 403) {
      refuse(`${this.address} doesn't let you in. Put a token for the database in SEMLA_TOKEN.`);
    }
    if (!response.ok) refuse(`${this.address} answers ${response.status}: ${body.slice(0, 300)}`);
    return JSON.parse(body).results.map(({ type, response: result, error }) => {
      if (type === "error") throw new Refused(error.message);
      return result.result;
    });
  }

  // All of them or none. Each goes on only if the one before it went well.
  async batch(begin, statements) {
    const steps = [[begin, []], ...statements, ["COMMIT", []]].map(([sql, args], i) => ({
      ...(i && { condition: { type: "ok", step: i - 1 } }), stmt: { sql, args: args.map(typed) },
    }));
    steps.push({ condition: { type: "not", cond: { type: "ok", step: steps.length - 1 } }, stmt: { sql: "ROLLBACK" } });
    const [{ step_results: results, step_errors: errors }] = await this.pipeline([{ type: "batch", batch: { steps } }]);
    const problem = errors.find((error, i) => error && i < steps.length - 1);
    if (problem) throw new Refused(problem.message);
    if (!results[steps.length - 2]) throw new Refused(`${this.address} didn't finish`);
    return results.slice(1, -2);
  }

  write(statements) {
    return this.batch("BEGIN IMMEDIATE", statements);
  }

  async create(rows) {
    const making = schema.replace(/--.*$/gm, "").split(";").map((sql) => sql.trim()).filter(Boolean).map((sql) => [sql, []]);
    try {
      await this.write([...making, ...rows]);
    } catch (why) {
      if (/already exists/.test(why.message)) refuse(`there is a program at ${this.address} already`);
      throw why;
    }
  }

  cache() {
    if (this.db) return;
    const folder = join(process.env.XDG_CACHE_HOME || join(homedir(), ".cache"), "semla");
    mkdirSync(folder, { recursive: true, mode: 0o700 });
    const name = join(folder, `${createHash("sha256").update(this.address).digest("hex").slice(0, 32)}.semla`);
    this.db = new DatabaseSync(name);
    this.db.exec("PRAGMA busy_timeout = 60000");
    transaction(this.db, () => {
      if (!this.db.prepare("SELECT 1 FROM sqlite_schema").get()) this.db.exec(schema);
    });
    if (formatOf(this.db) !== format) {
      this.db.close();
      rmSync(name);
      this.db = undefined;
      this.cache();
    }
  }

  // Everything new since the last time, seen at one moment.
  async refresh() {
    this.cache();
    const { id: at, key } = this.db.prepare("SELECT id, key FROM save ORDER BY id DESC LIMIT 1").get() ?? { id: 0, key: "" };
    const { id: said } = this.db.prepare("SELECT coalesce(max(id), 0) AS id FROM comment").get();
    const { id: known } = this.db.prepare("SELECT coalesce(max(id), 0) AS id FROM module").get();
    let results;
    try {
      results = await this.batch("BEGIN", [
        ["SELECT format FROM semla", []],
        ["SELECT coalesce((SELECT key FROM save WHERE id = ?), '')", [at]],
        [list("save", tables.save, "id > ?"), [at]],
        [list("module", ["id", "name"], "id > ?"), [known]],
        [list("version", tables.version, "save > ?"), [at]],
        [list("version", ["definition", "save", "until"], "until > ? AND save <= ?"), [at, at]],
        [list("link", tables.link, "save > ?"), [at]],
        [list("comment", tables.comment, "id > ?"), [said]],
        [list("checked", ["module", "save"], "true"), []],
      ]);
    } catch (why) {
      if (/no such table/.test(why.message)) refuse(`there is no program at ${this.address}. Make one with \`semla new\`.`);
      throw why;
    }
    const [[found], [same], ...fresh] = results.map(({ rows }) => rows.map((row) => plain(row[0])));
    if (found !== format) refuse(`the program at ${this.address} is of another version than this tool`);
    if (same !== key) {
      // It isn't the program that this is a copy of. Somebody made it anew, or went back to an older state.
      this.empty();
      return this.refresh();
    }
    const [saves, modules, versions, ended, links, comments, checked] = fresh.map(([text]) => JSON.parse(text));
    transaction(this.db, () => {
      const run = (statements) => {
        for (const [sql, args] of statements) this.db.prepare(sql).run(...args);
      };
      // Another command here may have fetched the same just now.
      const now = this.db.prepare("SELECT coalesce(max(id), 0) AS id FROM save").get().id;
      const isNew = (save) => save > now;
      const none = "ON CONFLICT DO NOTHING";
      run(insert("save", tables.save, saves, none));
      run(insert("module", ["id", "name"], modules, none));
      run(insert("definition", ["id"], [...new Set(versions.map(([id]) => id))].map((id) => [id]), none));
      const end = this.db.prepare("UPDATE version SET until = ? WHERE definition = ? AND save = ?");
      for (const [definition, save, until] of [...ended, ...versions.filter((row) => row[2])]) end.run(until, definition, save);
      run(insert("version", tables.version, versions.filter((row) => isNew(row[1])), none));
      run(insert("link", tables.link, links.filter((row) => isNew(row[1]))));
      run(insert("comment", tables.comment, comments, none));
      run(checked.map(([module, save]) => passing(module, save)));
    });
  }

  empty() {
    this.db.exec("PRAGMA foreign_keys = OFF");
    transaction(this.db, () => {
      for (const table of Object.keys(tables).reverse()) {
        this.db.exec(`DELETE FROM ${table}`);
      }
    });
    this.db.exec("PRAGMA foreign_keys = ON");
  }

  close() {
    this.db?.close();
  }
}
