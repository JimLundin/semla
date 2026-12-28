// Runs a program that `rostfri wasm` made:
//
//     node --experimental-wasm-wasmfx host/run.mjs FILE.wasm
//
// This is all that a program needs from outside. A number comes as a BigInt and a text as a string.

import { readFile } from "node:fs/promises";
import { readFileSync, writeFileSync } from "node:fs";

let program;

// A failure in the program is an exception in wasm, so a failure out here has to be one too.
const or_fail = (act) => (...values) => {
  try {
    return act(...values);
  } catch (why) {
    throw new WebAssembly.Exception(program.exports.fail, [why.message]);
  }
};

const world = {
  terminal: { Print: (value) => console.log(String(value)) },
  file: {
    Read: or_fail((name) => readFileSync(name, "utf8")),
    Write: or_fail((name, text) => writeFileSync(name, text)),
  },
};

const texts = { builtins: ["js-string"], importedStringConstants: "'" };
const { instance } = await WebAssembly.instantiate(await readFile(process.argv[2]), world, texts);
program = instance;
program.exports.main();
