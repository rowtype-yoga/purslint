// After an install, puts the native binary where `purslint` points, so running it starts no
// Node at all. Skipped on Windows, in purslint's own repository, and wherever the binary is
// missing or doesn't run: the Node entry script then starts it, or falls back to JS.
import { spawnSync } from "node:child_process";
import { copyFileSync, existsSync, renameSync, rmSync } from "node:fs";
import { fileURLToPath } from "node:url";

const native = fileURLToPath(new URL(`../native/purslint-${process.platform}-${process.arch}`, import.meta.url));
const entry = fileURLToPath(new URL("./purslint.js", import.meta.url));
const installed = entry.includes(`${"/"}node_modules${"/"}`);

if (installed && process.platform !== "win32" && existsSync(native)) {
  const candidate = `${entry}.native`;
  copyFileSync(native, candidate);
  if (spawnSync(candidate, ["--list"], { stdio: "ignore" }).status === 0) {
    renameSync(candidate, entry);
  } else {
    rmSync(candidate, { force: true });
  }
}
