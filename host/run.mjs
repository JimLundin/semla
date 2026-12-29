// Runs a program that `rostfri wasm` made:
//
//     node --wasm-wasmfx --wasm-stringref host/run.mjs FILE.wasm
//
// This is all that a program needs from outside. A number comes as a BigInt and a text as a string.

import { readFile } from "node:fs/promises";
import { readFileSync, writeFileSync } from "node:fs";

let program;

// "ENOENT: no such file or directory, open 'a.txt'", without what the program knows itself.
const reason_of = (why) => {
  const reason = why.code ? why.message.replace(/^\w+: /, "").replace(/, .*$/s, "") : why.message;
  return reason === "no such file or directory" ? "no such file" : reason;
};

// A failure in the program is an exception in wasm, so a failure out here has to be one too.
const or_fail = (act) => (...values) => {
  try {
    return act(...values);
  } catch (why) {
    throw new WebAssembly.Exception(program.exports.fail, [reason_of(why)]);
  }
};

// Bytes come as something that only the program can look into.
const bytes_of = (bytes) => {
  const { "bytes.len": count, "bytes.at": at } = program.exports;
  return Uint8Array.from({ length: count(bytes) }, (_, place) => at(bytes, place));
};

let lines;
function next_line() {
  lines ??= readFileSync(0, "utf8").split("\n");
  if (lines.length < 2) throw new Error("there are no more lines");
  return lines.shift();
}

const world = {
  terminal: { Print: (value) => console.log(String(value)) },
  input: { Line: or_fail(next_line) },
  file: {
    Read: or_fail((name) => readFileSync(name, "utf8")),
    Write: or_fail((name, text) => writeFileSync(name, text)),
    Write_bytes: or_fail((name, bytes) => writeFileSync(name, bytes_of(bytes))),
  },
};

const { instance } = await WebAssembly.instantiate(await readFile(process.argv[2]), world);
program = instance;
program.exports.main();
