import { DatabaseSync } from "node:sqlite";

export const openImpl = (path) => new DatabaseSync(path);

export const closeImpl = (db) => {
  db.close();
};

export const execImpl = (sql, db) => {
  db.exec(sql);
};

export const prepareImpl = (sql, db) => db.prepare(sql);

export const stmtRunImpl = (params, stmt) => {
  stmt.run(...params);
};

export const stmtGetImpl = (params, stmt) => {
  const row = stmt.get(...params);
  return row || null;
};

export const stmtAllImpl = (params, stmt) => stmt.all(...params);
