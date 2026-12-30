// Runs a program that `rostfri wasm` made:
//
//     node --wasm-wasmfx --wasm-stringref host/run.mjs FILE.wasm
//
// This is all that a program needs from outside. A number comes as a BigInt and a text as a string.

import { readFile } from "node:fs/promises";
import { readFileSync, writeFileSync } from "node:fs";

// "ENOENT: no such file or directory, open 'a.txt'", without what the program knows itself.
const reason_of = (why) => {
  const reason = why.code ? why.message.replace(/^\w+: /, "").replace(/, .*$/s, "") : why.message;
  return reason === "no such file or directory" ? "no such file" : reason;
};

let lines;
function next_line() {
  lines ??= readFileSync(0, "utf8").split("\n");
  if (lines.length < 2) throw new Error("there are no more lines");
  return lines.shift();
}

// Keep each invocation's imports and exception tag with its own instance.
// A host may supply values directly, preserving embedded newlines.
export async function run(wasm, {
  line = next_line,
  print = console.log,
  read = (name) => readFileSync(name, "utf8"),
  write = writeFileSync,
} = {}) {
  let program;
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

  const world = {
    terminal: { Print: (value) => print(String(value)) },
    input: { Line: or_fail(line) },
    file: {
      Read: or_fail(read),
      Write: or_fail(write),
      Write_bytes: or_fail((name, bytes) => write(name, bytes_of(bytes))),
    },
  };
  const { instance } = await WebAssembly.instantiate(wasm, world);
  program = instance;
  program.exports.main();
}

if (import.meta.main) await run(await readFile(process.argv[2]));
