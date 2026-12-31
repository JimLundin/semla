// Runs one of the compiler's tools for host/program.mjs, in a process of its own: it can take a minute, and nothing
// that it does reaches the database. It gets modules as text where it asks for files.
import { readFileSync } from "node:fs";
import { run } from "./run.mjs";

const { file, library, modules, input } = JSON.parse(readFileSync(0, "utf8"));
const values = [], written = [], read = [];
await run(readFileSync(file), {
  line: () => {
    if (!input.length) throw Error("there are no more lines");
    return input.shift();
  },
  print: (value) => values.push(value),
  read: (path) => {
    const name = path.replace(/\.semla$/, "");
    read.push(name);
    if (Object.hasOwn(modules, name)) return modules[name];
    if (/^library\/\w+$/.test(name)) return readFileSync(`${library}/${name.slice("library/".length)}.semla`, "utf8");
    throw Error("no such module");
  },
  write: (_, bytes) => written.push(Buffer.from(bytes).toString("base64")),
});
process.stdout.write(JSON.stringify({ values, written, read }));
