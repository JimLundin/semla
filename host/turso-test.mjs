// Answers as a database at Turso does, for host/turso-test.sh: the part of its HTTP protocol that host/store.mjs
// uses, on a SQLite file. It keeps a connection for each request, so that requests at once wait for each other as
// they do there. SEMLA_TOKEN is the token it wants. After LOSE requests that save, it hangs up on one of them.
import { createServer } from "node:http";
import { DatabaseSync } from "node:sqlite";

const [file] = process.argv.slice(2);
let lose = Number(process.env.LOSE ?? 0);
const value = (one) => one === null ? { type: "null" } : typeof one === "number"
  ? Number.isInteger(one) ? { type: "integer", value: String(one) } : { type: "float", value: one }
  : { type: "text", value: one };
const given = ({ type, value: one }) => type === "null" ? null : type === "integer" ? BigInt(one) : one;

function execute(db, { sql, args = [] }) {
  const all = db.prepare(sql);
  if (!all.columns().length) return { cols: [], rows: [], affected_row_count: Number(all.run(...args.map(given)).changes) };
  all.setReturnArrays(true);
  return { cols: all.columns().map(({ name }) => ({ name })), rows: all.all(...args.map(given)).map((row) => row.map(value)) };
}

function batch(db, { steps }) {
  const results = [], errors = [];
  const holds = ({ type, step, cond }) => type === "ok" ? results[step] !== null && errors[step] === null : !holds(cond);
  for (const [i, { condition, stmt }] of steps.entries()) {
    results[i] = errors[i] = null;
    if (condition && !holds(condition)) continue;
    try {
      results[i] = execute(db, stmt);
    } catch (why) {
      errors[i] = { message: `SQLite error: ${why.message}`, code: "SQLITE_ERROR" };
    }
  }
  return { step_results: results, step_errors: errors };
}

createServer(async (request, response) => {
  const parts = [];
  for await (const part of request) parts.push(part);
  if (request.headers.authorization !== `Bearer ${process.env.SEMLA_TOKEN}`) return response.writeHead(401).end();
  if (request.url !== "/v2/pipeline") return response.writeHead(404).end();
  const db = new DatabaseSync(file);
  db.exec("PRAGMA foreign_keys = ON; PRAGMA busy_timeout = 5000");
  const { requests } = JSON.parse(Buffer.concat(parts).toString());
  const results = requests.map((one) => ({
    type: "ok", response: one.type === "close" ? { type: "close" } : { type: "batch", result: batch(db, one.batch) },
  }));
  db.close();
  if (lose && JSON.stringify(requests).includes("INSERT INTO save") && !--lose) return request.socket.destroy();
  response.writeHead(200, { "content-type": "application/json" });
  response.end(JSON.stringify({ baton: null, base_url: null, results }));
}).listen(0, "127.0.0.1", function () {
  console.log(`http://127.0.0.1:${this.address().port}`);
});
