import { createRequire } from "node:module";

// Loaded on first use: importing node:sqlite makes Node print an experimental-feature
// warning, which the CLI, never opening a database, shouldn't show.
const require = createRequire(import.meta.url);
let sqlite = null;
const loadSqlite = () => (sqlite ??= require("node:sqlite"));

export function openDatabaseImpl(path) {
  return function () {
    try {
      const db = new (loadSqlite().DatabaseSync)(path);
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
  return function () {
    try {
      db.close();
    } catch (err) {
      console.error("[purslint-sqlite] Failed to close database:", err);
    }
  };
}

export function execSyncImpl(db) {
  return function (sql) {
    return function () {
      try {
        db.exec(sql);
      } catch (err) {
        console.error("[purslint-sqlite] Failed to exec:", sql, err);
        throw err;
      }
    };
  };
}

export function querySyncImpl(db) {
  return function (sql) {
    return function () {
      try {
        const stmt = db.prepare(sql);
        const rows = stmt.all();
        return rows;
      } catch (err) {
        console.error("[purslint-sqlite] Failed to query:", sql, err);
        return [];
      }
    };
  };
}

export function prepareStatementImpl(db) {
  return function (sql) {
    return function () {
      try {
        return db.prepare(sql);
      } catch (err) {
        console.error("[purslint-sqlite] Failed to prepare:", sql, err);
        throw err;
      }
    };
  };
}

export function runStatementImpl(stmt) {
  return function (params) {
    return function () {
      try {
        stmt.run(...params);
      } catch (err) {
        console.error("[purslint-sqlite] Failed to run statement:", err);
        throw err;
      }
    };
  };
}

export function queryStatementImpl(stmt) {
  return function (params) {
    return function () {
      try {
        const rows = stmt.all(...params);
        return rows;
      } catch (err) {
        console.error("[purslint-sqlite] Failed to query statement:", err);
        return [];
      }
    };
  };
}
