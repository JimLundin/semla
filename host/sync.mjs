// Joins two copies of a program. What was saved in this copy since they parted is saved again on top of the other
// copy, one save at a time. Only a definition that was changed in both can stand in the way.
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { backup } from "node:sqlite";
import {
  importOf, importText, latest, linksIn, open, Program, Refused, sameLinks, sameRow, transaction, write,
} from "./program.mjs";

const keys = (db) => db.prepare("SELECT key FROM save ORDER BY id").all().map(({ key }) => key);

const tables = ["save", "module", "definition", "version", "link", "checked"];

// `choices` says for a definition that was changed in both whether `mine` or `theirs` counts.
export async function sync(file, other, choices = new Map()) {
  const work = mkdtempSync(join(tmpdir(), "semla-")), joined = join(work, "joined");
  const mine = open(file), theirs = open(other);
  let result;
  try {
    await backup(theirs, joined);
    const own = keys(mine), found = keys(theirs);
    let base = 0;
    while (base < own.length && own[base] === found[base]) ++base;
    if (!base && own.length && found.length) throw new Refused(`${other} isn't a copy of the same program`);
    const news = { theirs: found.length - base, mine: own.length - base };
    if (news.theirs) {
      result = open(joined);
      if (news.mine) await replay(mine, result, base, choices);
      result.close();
      take(mine, joined, own.length);
    }
    return { ...news, save: latest(mine) };
  } finally {
    if (result?.isOpen) result.close();
    mine.close();
    theirs.close();
    rmSync(work, { recursive: true });
  }
}

// Puts the joined program in the place of this copy, unless somebody saved here in the meantime.
function take(db, joined, before) {
  db.prepare("ATTACH ? AS joined").run(joined);
  transaction(db, () => {
    if (latest(db) !== before) throw new Refused("somebody saved in this copy at the same time, so try again");
    db.exec("PRAGMA defer_foreign_keys = ON");
    for (const table of tables) db.exec(`DELETE FROM main.${table}`);
    for (const table of tables) db.exec(`INSERT INTO main.${table} SELECT * FROM joined.${table}`);
  });
  db.exec("DETACH joined");
}

const onlyRenamed = (program, a, b) => a.name !== b.name && a.exported === b.exported &&
  program.text({ ...a, name: b.name }) === program.text(b);

async function replay(mine, db, base, choices) {
  const start = Program.read(mine, base), theirs = Program.read(db);
  const next = { definition: count(db, "definition"), module: count(db, "module") };
  const modules = new Map(theirs.modules), toModule = new Map();
  const ids = new Map([...start.rows.keys()].map((id) => [id, id]));
  // Definitions made before they parted have the same number in both, also those that are gone.
  const old = new Set(mine.prepare("SELECT DISTINCT definition FROM version WHERE save <= ?").all(base)
    .map(({ definition }) => definition));
  const touched = new Set(db.prepare("SELECT definition FROM version WHERE save > ? UNION " +
    "SELECT definition FROM version WHERE until > ?").all(base, base).map(({ definition }) => definition));
  const clashes = new Map(), skipped = new Set(), saves = [];

  const moduleOf = (program, id) => {
    if (!toModule.has(id)) {
      const name = program.modules.get(id), known = [...modules].find(([, other]) => other === name);
      toModule.set(id, known ? known[0] : ++next.module);
      modules.set(toModule.get(id), name);
    }
    return toModule.get(id);
  };
  // Whether a definition that both changed is to be left as the other copy has it.
  const leave = (title, id, own, other) => {
    if (skipped.has(id)) return true;
    const choice = choices.get(title);
    if (choice === "mine") return false;
    if (choice === "theirs") skipped.add(id);
    else clashes.set(title, { own, other });
    return true;
  };

  let now = theirs, before = start;
  for (const save of mine.prepare("SELECT * FROM save WHERE id > ? ORDER BY id").all(base)) {
    const after = Program.read(mine, save.id), changes = new Map(), own = new Set();
    for (const [id, row] of after.rows) {
      const last = before.rows.get(id);
      if (last?.save === row.save) continue;
      const module = moduleOf(after, row.module), first = start.rows.get(id);
      // It is told by the name that both knew.
      const title = first ? start.title(first) : after.title(row);
      if (!ids.has(id) && old.has(id)) ids.set(id, id);
      if (!ids.has(id)) {
        const twin = row.kind === "import"
          ? now.of(after.modules.get(row.module)).find((one) => one.kind === "import" && sameImport(now.text(one), row.text))
          : now.find(after.modules.get(row.module), row.name);
        ids.set(id, twin ? twin.definition : ++next.definition);
        if (twin) touched.add(twin.definition);
        if (twin && row.kind !== "import" && now.text(twin) !== after.text(row) &&
          leave(title, id, after.text(row), now.text(twin))) continue;
      }
      if (skipped.has(id)) continue;
      const definition = ids.get(id), here = now.rows.get(definition);
      let made = { ...row, definition, module };
      if (touched.has(definition)) {
        if (row.kind === "import") {
          if (!here && last) continue;
          if (here) made = { ...here, text: joinImports(last ? before.text(last) : "", after.text(row), now.text(here)), links: [] };
        } else if (!here) {
          if (leave(title, id, after.text(row), "it was removed")) continue;
        } else if (now.text(here) === after.text(row) && here.name === row.name) {
          continue;
        } else if (last && onlyRenamed(after, last, row)) {
          const there = theirs.rows.get(definition);
          if (first && there && there.name !== first.name && there.name !== row.name &&
            leave(title, id, after.text(row), now.text(here))) continue;
          made = { ...here, name: row.name };
        } else if (first && theirs.rows.has(definition) &&
          onlyRenamed(theirs, first, theirs.rows.get(definition))) {
          made.name = here.name;
        } else if (last && leave(title, id, after.text(row), now.text(here))) {
          continue;
        }
      }
      if (made.links === row.links) own.add(definition);
      changes.set(definition, made);
    }
    for (const [id, row] of before.rows) {
      if (after.rows.has(id) || skipped.has(id) || !ids.has(id) || !now.rows.has(ids.get(id))) continue;
      if (touched.has(ids.get(id)) && row.kind !== "import" &&
        leave(start.rows.has(id) ? start.title(start.rows.get(id)) : before.title(row), id, "it was removed", now.text(now.rows.get(ids.get(id))))) continue;
      changes.set(ids.get(id), null);
    }
    for (const [id, row] of changes) {
      if (!row || !own.has(id)) continue;
      const links = row.links.flatMap((link) => {
        const target = link.kind === "module" ? moduleOf(after, link.target) : ids.get(link.target);
        return target === undefined ? [] : [{ ...link, target }];
      });
      changes.set(id, { ...row, links });
    }
    for (const [id, row] of changes) if (row && sameRow(now.rows.get(id), row)) changes.delete(id);
    now = now.with(changes, modules);
    saves.push({ save, after: now, changes });
    before = after;
  }
  if (clashes.size) {
    throw new Refused([
      "These were changed in both copies, so nothing is joined yet:",
      ...[...clashes].map(([title, { own, other }]) =>
        `\n--- ${title}, mine\n${own.trimEnd()}\n--- ${title}, theirs\n${other.trimEnd()}`),
      `\nSay for each of them which one counts, as in \`--mine ${[...clashes.keys()][0]}\` or \`--theirs ..\`.`,
    ].join("\n"));
  }
  await relink(theirs, now, saves, base);
  transaction(db, () => {
    for (const { save, after, changes } of saves) {
      const changed = [...changes].filter(([, row]) => row).map(([id]) => id);
      const gone = [...changes].filter(([, row]) => !row).map(([id]) => id);
      write(db, save, after, changed, gone);
    }
  });
}

// The compiler looks at all that either copy has changed, and at what uses it.
async function relink(theirs, now, saves, base) {
  const changed = new Set(saves.flatMap(({ changes }) => [...changes.keys()]));
  for (const row of theirs.rows.values()) if (row.save > base) changed.add(row.definition);
  const modules = new Set();
  for (const row of now.rows.values()) {
    if (changed.has(row.definition) || row.links.some(({ kind, target }) => kind !== "module" &&
      (changed.has(target) || !now.rows.has(target)))) modules.add(now.modules.get(row.module));
  }
  const links = await linksIn(now, [...modules]);
  // The places are those in the text with the names of now, so the text is kept in that form too.
  const texts = new Map([...links.keys()].map((id) => [id, now.text(now.rows.get(id))]));
  const written = new Set();
  for (const { changes } of saves) {
    for (const [id, row] of changes) {
      if (!row || now.rows.get(id) !== row) continue;
      row.text = texts.get(id);
      row.links = links.get(id);
      written.add(id);
    }
  }
  for (const [id, all] of links) {
    const row = now.rows.get(id);
    if (!written.has(id) && !sameLinks(row.links, all)) {
      throw new Refused(`${now.title(row)} would come to mean something else, though its text stays the same`);
    }
  }
}

const count = (db, table) => db.prepare(`SELECT coalesce(max(id), 0) AS id FROM ${table}`).get().id;

const sameImport = (a, b) => importOf(a).from === importOf(b).from && importOf(a).whole === importOf(b).whole;

// What each copy added is there, and what one of them left out isn't.
function joinImports(before, mine, theirs) {
  const [a, b, c] = [before, mine, theirs].map((text) => importOf(text).names ?? []);
  if (!c.length) return theirs;
  const names = [...c.filter((name) => b.includes(name) || !a.includes(name)), ...b.filter((name) => !a.includes(name) && !c.includes(name))];
  if (names.length === c.length && names.every((name) => c.includes(name))) return theirs;
  return /^(?:#.*\n|\n)*/.exec(theirs)[0] + importText(importOf(theirs).from, names) + (theirs.endsWith("\n\n") ? "\n" : "");
}
