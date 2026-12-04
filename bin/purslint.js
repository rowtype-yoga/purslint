#!/usr/bin/env node
// Starts the native purslint for this platform. After `npm install` on macOS and Linux the
// binary itself replaces this script (see install-native.js), so this runs only on Windows
// or where install scripts didn't run.
import { spawnSync } from "node:child_process";
import { existsSync } from "node:fs";
import { fileURLToPath } from "node:url";

const target = `${process.platform}-${process.arch}`;
const native = fileURLToPath(
  new URL(`../native/purslint-${target}${process.platform === "win32" ? ".exe" : ""}`, import.meta.url),
);

if (!existsSync(native)) {
  console.error(
    `purslint has no binary for ${target}. It ships for darwin-arm64, darwin-x64, linux-x64, linux-arm64 and win32-x64.`,
  );
  process.exit(1);
}

const { status, signal, error } = spawnSync(native, process.argv.slice(2), { stdio: "inherit" });
if (error) throw error;
if (signal) process.kill(process.pid, signal);
process.exit(status ?? 1);
