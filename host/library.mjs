// The installed library is only for document imports and small, independent
// programs. A saved graph already carries its own library and needs no files.
import { execFileSync } from "node:child_process";
import { existsSync, mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

let folder;
export function installedLibrary() {
  if (folder) return folder;
  const root = process.env.SEMLA_DOCUMENTS ?? fileURLToPath(new URL("../", import.meta.url));
  const directory = join(root, "compiler/library");
  if (existsSync(directory) || process.env.SEMLA_DOCUMENTS) return directory;
  const work = mkdtempSync(join(tmpdir(), "semla-library-"));
  process.on("exit", () => rmSync(work, { recursive: true, force: true }));
  const docs = join(work, "view");
  execFileSync(join(root, "host/documents.sh"), [docs], { env: { ...process.env, NODE: process.execPath } });
  return folder = join(docs, "compiler/library");
}
