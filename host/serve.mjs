// One process that has the database of a program open, for all who work on it: `semla serve shop.semla`.
//
// Commands come over HTTP on this machine only, unless SEMLA_TOKEN is set. The compiler runs in processes of its own,
// so others can read and save in the meantime. It keeps copies of the database if it is told where.
import { timingSafeEqual } from "node:crypto";
import { mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync } from "node:fs";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { act } from "./commands.mjs";
import { readings } from "./reading.mjs";
import { Refused, refuse } from "./refused.mjs";

const page = readFileSync(new URL("./reader.html", import.meta.url));
const local = /^(localhost|127\.0\.0\.1|\[::1\])(:\d+)?$/;
const most = 50e6;

async function bodyOf(request) {
  const parts = [];
  let size = 0;
  for await (const part of request) {
    size += part.length;
    if (size > most) refuse("that is too much at once");
    parts.push(part);
  }
  try {
    return JSON.parse(Buffer.concat(parts).toString());
  } catch {
    refuse("that isn't JSON");
  }
}

function mayAsk(request, token) {
  if (token) {
    const given = Buffer.from(request.headers.authorization ?? ""), right = Buffer.from(`Bearer ${token}`);
    return given.length === right.length && timingSafeEqual(given, right);
  }
  // Without a token only this machine can reach it. A page from elsewhere in a browser here can neither use its own
  // name for this address nor send JSON without asking first.
  return local.test(request.headers.host ?? "");
}

const texts = (all) => Array.isArray(all) && all.every((one) => typeof one === "string");

async function command(store, request, response) {
  const { command, rest, who = "", why = "", settled = false, input = "" } = await bodyOf(request);
  if (!texts([command, who, why, input]) || !texts(rest)) refuse("that isn't a command");
  response.writeHead(200, { "content-type": "application/x-ndjson", "cache-control": "no-store" });
  const tell = (value) => response.write(JSON.stringify(value) + "\n");
  const alive = setInterval(() => response.write("\n"), 20000);
  try {
    const wasm = await act(store, { command, rest, who, why, settled: settled === true, input }, (say) => tell({ say }));
    tell({ wasm: wasm && Buffer.from(wasm).toString("base64") });
  } catch (problem) {
    if (!(problem instanceof Refused)) console.error(problem);
    tell({ refused: problem instanceof Refused ? problem.message : `something broke: ${problem.message}` });
  } finally {
    clearInterval(alive);
    response.end();
  }
}

// What the page asks for.
async function reading(store, request) {
  const { name, given } = await bodyOf(request);
  if (!Object.hasOwn(readings, name)) refuse(`there is no ${name}`);
  return readings[name](store, given ?? {});
}

function copyFor(store) {
  const folder = mkdtempSync(join(tmpdir(), "semla-"));
  try {
    store.copy(join(folder, "copy"));
    return readFileSync(join(folder, "copy"));
  } finally {
    rmSync(folder, { recursive: true });
  }
}

// --- copies, for the day when the database or its disk breaks

const between = 10 * 60000, newest = 50;
const isCopy = /^(\d{4}-\d\d-\d\d)T[\d-]+Z-save-\d+\.semla$/;

export class Copies {
  constructor(store, folder) {
    this.store = store;
    this.folder = folder;
    this.last = -Infinity;
    this.has = undefined;
    mkdirSync(folder, { recursive: true });
  }

  // Makes one if something is new, at most every ten minutes.
  look(now = Date.now(), must = false) {
    const { save, comment } = this.store.db.prepare(`SELECT (SELECT coalesce(max(id), 0) FROM save) AS save,
      (SELECT coalesce(max(id), 0) FROM comment) AS comment`).get();
    const has = `${save} ${comment}`;
    if (has === this.has || (!must && now - this.last < between)) return;
    this.store.copy(join(this.folder, `${new Date(now).toISOString().replace(/[:.]/g, "-")}-save-${save}.semla`));
    this.has = has;
    this.last = now;
    this.tidy();
  }

  // Keeps the newest ones, and the last of each day before that.
  tidy() {
    const all = readdirSync(this.folder).filter((name) => isCopy.test(name)).sort().reverse(), days = new Set();
    all.forEach((name, i) => {
      const [, day] = isCopy.exec(name);
      if (i >= newest && days.has(day)) rmSync(join(this.folder, name));
      days.add(day);
    });
  }
}

export function serve(store, { port, copies }) {
  const token = process.env.SEMLA_TOKEN;
  if (token !== undefined && token.length < 20) refuse("SEMLA_TOKEN has to be 20 characters or more");
  const kept = copies && new Copies(store, copies);
  kept?.look();
  const keep = (must) => {
    try {
      kept?.look(Date.now(), must);
    } catch (why) {
      console.error(`no copy was made: ${why.message}`);
    }
  };
  const timer = setInterval(keep, 60000, false);

  const server = createServer(async (request, response) => {
    const answer = (status, type, body) => response.writeHead(status, {
      "content-type": type, "cache-control": "no-store", "x-content-type-options": "nosniff",
    }).end(body);
    try {
      const { method, url } = request;
      if (method === "GET" && url === "/") {
        response.setHeader("content-security-policy", "default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline' " +
          "https://fonts.googleapis.com; font-src https://fonts.gstatic.com; connect-src 'self'; base-uri 'none'; " +
          "form-action 'none'; frame-ancestors 'none'");
        response.setHeader("referrer-policy", "no-referrer");
        return answer(200, "text/html; charset=utf-8", page);
      }
      if (!mayAsk(request, token)) return answer(401, "text/plain", "You need the token of this program, in SEMLA_TOKEN.");
      if (method !== "POST" || request.headers["content-type"] !== "application/json") {
        return answer(404, "text/plain", "There is nothing here.");
      }
      if (url === "/act") return await command(store, request, response);
      if (url === "/read") return answer(200, "application/json", JSON.stringify(await reading(store, request) ?? null));
      if (url === "/copy") return answer(200, "application/octet-stream", copyFor(store));
      return answer(404, "text/plain", "There is nothing here.");
    } catch (why) {
      if (!(why instanceof Refused)) console.error(why);
      if (response.headersSent) return response.end();
      return answer(why instanceof Refused ? 400 : 500, "text/plain; charset=utf-8", why.message);
    }
  });
  server.on("error", (why) => {
    console.error(why.code === "EADDRINUSE" ? `something else is at port ${port} already` : why.message);
    process.exit(1);
  });
  // With a token others may reach it too.
  server.listen(port, token ? undefined : "127.0.0.1", () => {
    console.log(`http://localhost:${server.address().port}`);
  });

  // A save that is being written is always finished before this runs.
  for (const signal of ["SIGINT", "SIGTERM"]) {
    process.once(signal, () => {
      clearInterval(timer);
      keep(true);
      store.close();
      process.exit(0);
    });
  }
}
