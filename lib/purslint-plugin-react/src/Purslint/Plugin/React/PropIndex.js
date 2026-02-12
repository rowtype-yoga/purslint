import { homedir } from "node:os";
import { join } from "node:path";
import { mkdirSync, existsSync } from "node:fs";

export function ensureDatabaseDir() {
  try {
    const home = homedir();
    const purslintDir = join(home, ".purslint");

    if (!existsSync(purslintDir)) {
      mkdirSync(purslintDir, { recursive: true });
    }

    return join(purslintDir, "cache.db");
  } catch (err) {
    console.error("[purslint-cache] Failed to ensure database directory:", err);
    throw err;
  }
}
