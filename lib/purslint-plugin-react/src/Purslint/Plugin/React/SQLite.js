import { DatabaseSync } from "node:sqlite";
import { homedir } from "node:os";
import { join } from "node:path";
import { mkdirSync, existsSync } from "node:fs";

export function openDatabaseImpl(path) {
  return function() {
    try {
      const db = new DatabaseSync(path);
      db.exec("PRAGMA journal_mode = WAL");
      db.exec("PRAGMA busy_timeout = 5000");
      db.exec("PRAGMA synchronous = NORMAL");
      return db;
    } catch (err) {
      console.error("[purslint-sqlite] Failed to open database:", err);
      throw err;
    }
  };
}

export function closeDatabaseImpl(db) {
  return function() {
    try {
      db.close();
    } catch (err) {
      console.error("[purslint-sqlite] Failed to close database:", err);
    }
  };
}

export function execSyncImpl(db, sql) {
  return function() {
    try {
      db.exec(sql);
    } catch (err) {
      console.error("[purslint-sqlite] Failed to exec:", sql, err);
      throw err;
    }
  };
}

export function querySyncImpl(db, sql) {
  return function() {
    try {
      const stmt = db.prepare(sql);
      const rows = stmt.all();
      return rows;
    } catch (err) {
      console.error("[purslint-sqlite] Failed to query:", sql, err);
      return [];
    }
  };
}

export function prepareStatementImpl(db, sql) {
  return function() {
    try {
      return db.prepare(sql);
    } catch (err) {
      console.error("[purslint-sqlite] Failed to prepare:", sql, err);
      throw err;
    }
  };
}

export function runStatementImpl(stmt, params) {
  return function() {
    try {
      stmt.run(...params);
    } catch (err) {
      console.error("[purslint-sqlite] Failed to run statement:", err);
      throw err;
    }
  };
}

export function queryStatementImpl(stmt, params) {
  return function() {
    try {
      const rows = stmt.all(...params);
      return rows;
    } catch (err) {
      console.error("[purslint-sqlite] Failed to query statement:", err);
      return [];
    }
  };
}

export function ensureDatabaseDirImpl() {
  return function() {
    try {
      const home = homedir();
      const purslintDir = join(home, ".purslint");

      if (!existsSync(purslintDir)) {
        mkdirSync(purslintDir, { recursive: true });
      }

      return join(purslintDir, "cache.db");
    } catch (err) {
      console.error("[purslint-sqlite] Failed to ensure database directory:", err);
      throw err;
    }
  };
}
