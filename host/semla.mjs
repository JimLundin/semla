// Works on a program in a .semla file, which is a database of definitions, or through a `semla serve` that has it open.
import { readFileSync, writeFileSync } from "node:fs";
import { ask, download, isAddress } from "./far.mjs";
import { Refused, refuse } from "./refused.mjs";
import { run } from "./run.mjs";

const usage = `usage: semla new FILE                       make an empty program
       semla serve FILE [--port N] [--copies FOLDER]
                                             let many work on it at once, with a page to read it and comment on it
       semla copy FILE NEW                   all of it with its history, in a new file
       semla list FILE [MODULE]              what is in it
       semla show FILE NAME..[@SAVE]         definitions as text, \`prices.price\`, or a whole module, \`prices\`
       semla set FILE                        save the definitions that come as input, in the form that \`show\` gives
       semla rename FILE prices.price cost   give a definition another name, everywhere
       semla remove FILE prices.price        remove a definition that nothing uses
       semla users FILE prices.price         what names it
       semla restore FILE EARLIER CURRENT    bring back an earlier save only if CURRENT is still the latest
       semla history FILE [prices.price]     what was saved
       semla graph FILE MODULE[.NAME][@SAVE]  resolved definition and its graph ID
       semla contracts FILE MODULE[.NAME][@SAVE]  inferred contracts
       semla calls FILE MODULE[@SAVE]        calls after a check or build
       semla check FILE [MODULE[@SAVE]]      check a module or all changed programs
       semla run FILE MODULE[@SAVE]                 run the \`main\` of a module
       semla build FILE MODULE[@SAVE] OUTPUT.wasm
       semla comment FILE prices.price TEXT  say something about a definition
       semla comments FILE                   the comments that aren't settled. \`show\` gives those on a definition
       semla answer FILE NUMBER TEXT [--settled]
FILE can be the address of a \`semla serve\`, such as http://localhost:4040.
Whatever saves takes \`--who NAME\`, or has it from SEMLA_WHO. \`set\`, \`rename\`, \`remove\` and \`restore\` take \`--why TEXT\`.`;

const print = (text) => process.stdout.write(text.endsWith("\n") ? text : text + "\n");

function option(args, name) {
  const at = args.indexOf(name);
  if (at < 0) return undefined;
  if (at + 1 === args.length) refuse(usage);
  return args.splice(at, 2)[1];
}

async function main(args) {
  const [command, file, ...rest] = args;
  const port = command === "serve" ? option(rest, "--port") : undefined;
  const copies = command === "serve" ? option(rest, "--copies") : undefined;
  const who = option(rest, "--who") ?? process.env.SEMLA_WHO ?? "", why = option(rest, "--why") ?? "";
  const at = rest.indexOf("--settled"), settled = at >= 0;
  if (settled) rest.splice(at, 1);
  const counts = {
    new: [0, 0], serve: [0, 0], copy: [1, 1], list: [0, 1], show: [1, Infinity], set: [0, 0], rename: [2, 2],
    remove: [1, 1], restore: [2, 2], users: [1, 1], history: [0, 1], check: [0, 1], run: [1, 1], build: [2, 2],
    graph: [1, 1], contracts: [1, 1], calls: [1, 1],
    comment: [2, 2], comments: [0, 0], answer: [settled ? 1 : 2, 2],
  }[command];
  if (!file || !counts || rest.length < counts[0] || rest.length > counts[1]) refuse(usage);
  const far = isAddress(file);
  if (far && (command === "new" || command === "serve")) refuse(`\`semla ${command}\` takes a file`);
  if (far && command === "copy") return download(file, rest[0]);

  const task = { command, rest, who, why, settled, input: command === "set" ? readFileSync(0, "utf8") : "" };
  let wasm;
  if (far) wasm = await ask(file, task, print);
  else {
    // A remote client needs neither the native Turso binding nor any local tools.
    const { create, Store } = await import("./store.mjs");
    if (command === "new") return create(file);
    if (command === "serve") {
      const { serve } = await import("./serve.mjs");
      return serve(new Store(file), { port: Number(port ?? 4040), copies });
    }
    const { act } = await import("./commands.mjs");
    const store = new Store(file);
    try {
      if (command === "copy") return store.copy(rest[0]);
      wasm = await act(store, task, print);
    } finally {
      store.close();
    }
  }
  if (command === "run") await run(wasm);
  if (command === "build") writeFileSync(rest[1], wasm, { flag: "wx" });
}

main(process.argv.slice(2)).catch((why) => {
  console.error(why instanceof Refused || why.code ? why.message : why);
  process.exitCode = 1;
});
