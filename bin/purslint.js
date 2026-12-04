#!/usr/bin/env node
// Runs the native Go build of purslint when one ships for this platform, else the JS one.
import { spawnSync } from "node:child_process";
import { existsSync } from "node:fs";
import { fileURLToPath } from "node:url";

const extension = process.platform === "win32" ? ".exe" : "";
const native = fileURLToPath(
  new URL(`../native/purslint-${process.platform}-${process.arch}${extension}`, import.meta.url),
);

if (existsSync(native) && !process.env.PURSLINT_JS) {
  const { status, signal, error } = spawnSync(native, process.argv.slice(2), { stdio: "inherit" });
  if (error) throw error;
  if (signal) process.kill(process.pid, signal);
  process.exit(status ?? 1);
} else {
  await import("../dist/purslint.js");
}
