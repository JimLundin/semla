// What host/reader.html can ask for, and the comments it sends.
import { Program } from "./program.mjs";
import { refuse } from "./refused.mjs";

const number = (value) => Number.isSafeInteger(value) ? value : refuse("that isn't a number");
const text = (value) => typeof value === "string" ? value : refuse("that isn't text");
const last = ({ db }) => db.prepare(`SELECT (SELECT coalesce(max(id), 0) FROM save) AS save,
  (SELECT coalesce(max(id), 0) FROM comment) AS comment`).get();

export const readings = {
  now: (store) => last(store),

  all: (store) => {
    const { db } = store, all = (sql) => db.prepare(sql).all();
    const changed = db.prepare("SELECT definition FROM version WHERE save = ? AND name <> ''");
    return {
      now: last(store),
      modules: all(`SELECT m.id, m.name, count(*) AS size FROM version v JOIN module m ON m.id = v.module
        WHERE v.until IS NULL AND v.name <> '' GROUP BY m.id, m.name ORDER BY m.name`),
      names: all("SELECT definition, module, name FROM version WHERE until IS NULL AND name <> '' ORDER BY name"),
      comments: all(`SELECT id, definition, save, answers, who, at, text FROM comment c WHERE NOT EXISTS
        (SELECT 1 FROM comment s WHERE s.settles = 1 AND s.answers = coalesce(c.answers, c.id)) ORDER BY id`),
      saves: all("SELECT id, at, who, why FROM save ORDER BY id DESC LIMIT 15")
        .map((save) => ({ ...save, changed: changed.all(save.id).map(({ definition }) => definition) })),
    };
  },

  module: ({ db }, { module }) => {
    number(module);
    return {
      rows: db.prepare(`SELECT definition, save, kind, name, text FROM version
        WHERE until IS NULL AND module = ? ORDER BY place, definition`).all(module),
      links: db.prepare(`SELECT l.definition, l.start, l.stop, l.kind, l.target, l.module FROM link l
        JOIN version v ON v.definition = l.definition AND v.save = l.save
        WHERE v.until IS NULL AND v.module = ? ORDER BY l.definition, l.start, l.stop DESC`).all(module),
    };
  },

  users: ({ db }, { definition }) => Program.read(db).users(number(definition))
    .filter(({ name }) => name).map((row) => row.definition),

  say: (store, { definition, save, answers, settles, who, text: said }) => {
    const first = answers && store.db.prepare("SELECT definition, answers FROM comment WHERE id = ?").get(number(answers));
    if (answers && first?.answers !== null) refuse(`there is no comment ${answers}`);
    if (answers && first.definition !== definition) refuse("that comment is about something else");
    if (!store.db.prepare("SELECT 1 FROM definition WHERE id = ?").get(number(definition))) refuse("there is no such definition");
    if (number(save) > last(store).save || save < 1) refuse(`there is no save ${save}`);
    if (!text(said).trim() && !(answers && settles)) refuse("a comment says something");
    store.say({ definition, save, answers: answers || null, settles: answers && settles ? 1 : 0, who: text(who).trim(), text: said.trim() });
  },
};
