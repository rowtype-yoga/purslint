import sqlite from "node:sqlite";

// openImpl :: String -> Effect (Promise Database)
export const openImpl = (path) => sqlite.open(path);

// closeImpl :: Database -> Effect (Promise Unit)
export const closeImpl = (db) => db.close();

// execImpl :: String -> Database -> Effect (Promise Unit)
export const execImpl = (sql, db) => db.exec(sql);

// prepareImpl :: String -> Database -> Effect (Promise Statement)
export const prepareImpl = (sql, db) => db.prepare(sql);

// stmtRunImpl :: Array Foreign -> Statement -> Effect (Promise Unit)
export const stmtRunImpl = (params, stmt) => stmt.run(...params);

// stmtGetImpl :: Array Foreign -> Statement -> Effect (Promise (Nullable Foreign))
export const stmtGetImpl = (params, stmt) =>
  stmt.get(...params).then((row) => row || null);

// stmtAllImpl :: Array Foreign -> Statement -> Effect (Promise (Array Foreign))
export const stmtAllImpl = (params, stmt) => stmt.all(...params);
