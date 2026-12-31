// Runs one of the compiler's tools for host/program.mjs, in a process of its own: it can take a minute, and nothing
// that it does reaches the database. It gets modules as text where it asks for files.
import { installedLibrary } from "./library.mjs";
import { readFileSync } from "node:fs";
import { run } from "./run.mjs";

const { file, modules, input } = JSON.parse(readFileSync(0, "utf8"));
const values = [], written = [], read = [];
let cursor = 0;
await run(readFileSync(file), {
  line: () => {
    if (cursor >= input.length) throw Error("there are no more lines");
    return input[cursor++];
  },
  print: (value) => values.push(value),
  read: (path) => {
    if (!modules) throw Error("unexpected source read");
    const name = path.replace(/\.semla$/, "");
    read.push(name);
    if (Object.hasOwn(modules, name)) return modules[name];
    if (/^library\/\w+$/.test(name)) return readFileSync(`${installedLibrary()}/${name.slice("library/".length)}.semla`, "utf8");
    throw Error("no such module");
  },
  write: (_, bytes) => written.push(Buffer.from(bytes).toString("base64")),
});
if (!modules && written.length && cursor !== input.length) throw Error("unconsumed graph input");
process.stdout.write(JSON.stringify({ values, written, read }));
