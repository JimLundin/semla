// Asks a `semla serve` to do a command. It has the database, and this process has the terminal and the files.
import { writeFileSync } from "node:fs";
import { Refused, refuse } from "./refused.mjs";

export const isAddress = (name) => /^https?:\/\//.test(name);

async function post(address, path, body) {
  const token = process.env.SEMLA_TOKEN;
  let response;
  try {
    response = await fetch(new URL(path, address), {
      method: "POST", redirect: "error", body: JSON.stringify(body),
      headers: { "content-type": "application/json", ...(token && { authorization: `Bearer ${token}` }) },
    });
  } catch (why) {
    refuse(`nobody answers at ${address}: ${why.cause?.message || why.cause?.code || why.message}`);
  }
  if (!response.ok) refuse(`${address} answers ${response.status}: ${(await response.text()).slice(0, 500)}`);
  return response;
}

const lost = (address) => refuse(`${address} stopped answering before it was done. Look at \`semla history\` to see if a save went in.`);

// It answers with a JSON value on each line, and with empty lines while it works.
export async function ask(address, task, print) {
  const { body } = await post(address, "/act", task);
  let left = "", end;
  try {
    for await (const part of body.pipeThrough(new TextDecoderStream())) {
      const lines = (left + part).split("\n");
      left = lines.pop();
      for (const line of lines.filter(Boolean)) {
        const answer = JSON.parse(line);
        if ("say" in answer) print(answer.say);
        else end = answer;
      }
    }
  } catch {
    lost(address);
  }
  if (!end) lost(address);
  if ("refused" in end) throw new Refused(end.refused);
  return end.wasm && Buffer.from(end.wasm, "base64");
}

export async function download(address, name) {
  const response = await post(address, "/copy", {});
  let bytes;
  try {
    bytes = Buffer.from(await response.arrayBuffer());
  } catch {
    refuse(`${address} stopped answering, so there is no copy`);
  }
  writeFileSync(name, bytes, { flag: "wx" });
}
