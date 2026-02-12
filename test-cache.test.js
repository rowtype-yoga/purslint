import { describe, test, expect, beforeEach, afterEach } from "vitest";
import { unlinkSync, writeFileSync, utimesSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

// Import compiled PureScript modules
import * as SQLite from "./output-lsp/Purslint.Plugin.React.SQLite/index.js";
import * as Schema from "./output-lsp/Purslint.Plugin.React.Schema/index.js";
import * as PropIndex from "./output-lsp/Purslint.Plugin.React.PropIndex/index.js";
import * as Maybe from "./output-lsp/Data.Maybe/index.js";

const testDbPath = join(tmpdir(), `purslint-test-${Date.now()}.db`);
const testSourceFile = join(tmpdir(), `purslint-test-${Date.now()}.purs`);

function unwrapMaybe(m) {
  if (m instanceof Maybe.Just) return m.value0;
  return null;
}

describe("SQLite cache layer", () => {
  let db;

  beforeEach(() => {
    db = SQLite.openDatabase(testDbPath)();
    Schema.initSchema(db)();
  });

  afterEach(() => {
    SQLite.closeDatabase(db)();
    try {
      unlinkSync(testDbPath);
    } catch (_) {}
    try {
      unlinkSync(testDbPath + "-wal");
    } catch (_) {}
    try {
      unlinkSync(testDbPath + "-shm");
    } catch (_) {}
  });

  test("opens database and creates schema", () => {
    const rows = SQLite.querySync(db)(
      "SELECT name FROM sqlite_master WHERE type='table' ORDER BY name",
    )();
    const names = rows.map((r) => r.name);
    expect(names).toContain("type_cache");
    expect(names).toContain("doc_cache");
  });

  test("inserts and queries type_cache", () => {
    const stmt = SQLite.prepareStatement(db)(
      "INSERT INTO type_cache (identifier, module_name, expanded_type, defined_at_path, defined_at_start, defined_at_end, file_mtime, cached_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    )();
    SQLite.runStatement(stmt)([
      "map",
      "Data.Functor",
      "(a -> b) -> f a -> f b",
      "/tmp/test.purs",
      10,
      12,
      1000,
      0,
    ])();

    const qStmt = SQLite.prepareStatement(db)(
      "SELECT * FROM type_cache WHERE identifier = ? AND module_name = ?",
    )();
    const rows = SQLite.queryStatement(qStmt)(["map", "Data.Functor"])();
    expect(rows.length).toBe(1);
    expect(rows[0].expanded_type).toBe("(a -> b) -> f a -> f b");
  });

  test("inserts and queries doc_cache", () => {
    const stmt = SQLite.prepareStatement(db)(
      "INSERT INTO doc_cache (identifier, module_name, file_path, documentation, examples, file_mtime, cached_at) VALUES (?, ?, ?, ?, ?, ?, ?)",
    )();
    SQLite.runStatement(stmt)([
      "map",
      "Data.Functor",
      "/tmp/test.purs",
      "Maps a function over a functor",
      "map show [1, 2]",
      1000,
      0,
    ])();

    const qStmt = SQLite.prepareStatement(db)(
      "SELECT * FROM doc_cache WHERE identifier = ? AND module_name = ?",
    )();
    const rows = SQLite.queryStatement(qStmt)(["map", "Data.Functor"])();
    expect(rows.length).toBe(1);
    expect(rows[0].documentation).toBe("Maps a function over a functor");
    expect(rows[0].examples).toBe("map show [1, 2]");
  });

  test("upsert replaces existing entries", () => {
    const stmt = SQLite.prepareStatement(db)(
      "INSERT OR REPLACE INTO type_cache (identifier, module_name, expanded_type, defined_at_path, defined_at_start, defined_at_end, file_mtime, cached_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
    )();
    SQLite.runStatement(stmt)([
      "map",
      "Data.Functor",
      "old type",
      "/tmp/test.purs",
      10,
      12,
      1000,
      0,
    ])();
    SQLite.runStatement(stmt)([
      "map",
      "Data.Functor",
      "new type",
      "/tmp/test.purs",
      10,
      12,
      2000,
      0,
    ])();

    const qStmt = SQLite.prepareStatement(db)(
      "SELECT * FROM type_cache WHERE identifier = ? AND module_name = ?",
    )();
    const rows = SQLite.queryStatement(qStmt)(["map", "Data.Functor"])();
    expect(rows.length).toBe(1);
    expect(rows[0].expanded_type).toBe("new type");
    expect(rows[0].file_mtime).toBe(2000);
  });
});

describe("PropIndex two-tier cache", () => {
  let store;

  beforeEach(() => {
    // Create a real source file so mtime checks work
    writeFileSync(
      testSourceFile,
      "module Test where\n\nfoo :: String -> Int\nfoo x = 42\n",
    );
    store = PropIndex.mkStore();
  });

  afterEach(() => {
    try {
      unlinkSync(testSourceFile);
    } catch (_) {}
  });

  test("cacheTypeInfo and lookupTypeInfo round-trip", () => {
    const entry = {
      identifier: "foo",
      module: "Test.Module",
      expandedType: "String -> Int -> Effect Unit",
      definedAt: { name: testSourceFile, start: [3], end: [4] },
    };

    PropIndex.cacheTypeInfo(entry)(store)();

    const result = PropIndex.lookupTypeInfo(store)("foo")("Test.Module")();
    const value = unwrapMaybe(result);
    expect(value).not.toBeNull();
    expect(value.identifier).toBe("foo");
    expect(value.module).toBe("Test.Module");
    expect(value.expandedType).toBe("String -> Int -> Effect Unit");
  });

  test("lookupTypeInfo returns Nothing for missing entry", () => {
    const result =
      PropIndex.lookupTypeInfo(store)("nonexistent")("Some.Module")();
    expect(unwrapMaybe(result)).toBeNull();
  });

  test("lookupTypeInfo invalidates when file mtime changes", () => {
    const entry = {
      identifier: "bar",
      module: "Test.Module",
      expandedType: "Int -> String",
      definedAt: { name: testSourceFile, start: [3], end: [4] },
    };

    PropIndex.cacheTypeInfo(entry)(store)();

    // Verify it's cached
    const cached = PropIndex.lookupTypeInfo(store)("bar")("Test.Module")();
    expect(unwrapMaybe(cached)).not.toBeNull();

    // Touch the file to change mtime
    const future = new Date(Date.now() + 5000);
    utimesSync(testSourceFile, future, future);

    // Should return Nothing now (stale)
    const stale = PropIndex.lookupTypeInfo(store)("bar")("Test.Module")();
    expect(unwrapMaybe(stale)).toBeNull();
  });

  test("cacheFunctionDoc and lookupFunctionDoc round-trip", () => {
    PropIndex.cacheFunctionDoc("myFunc")("My.Module")(testSourceFile)(
      "Does something useful",
    )("myFunc 42")(store)();

    const result = PropIndex.lookupFunctionDoc(store)("myFunc")("My.Module")();
    const value = unwrapMaybe(result);
    expect(value).not.toBeNull();
    expect(value.documentation).toBe("Does something useful");
    expect(value.examples).toBe("myFunc 42");
  });

  test("lookupFunctionDoc returns Nothing for missing entry", () => {
    const result =
      PropIndex.lookupFunctionDoc(store)("missing")("Some.Module")();
    expect(unwrapMaybe(result)).toBeNull();
  });

  test("lookupFunctionDoc invalidates when file mtime changes", () => {
    PropIndex.cacheFunctionDoc("staleFunc")("Stale.Module")(testSourceFile)(
      "Old docs",
    )("old example")(store)();

    // Verify it's cached
    const cached =
      PropIndex.lookupFunctionDoc(store)("staleFunc")("Stale.Module")();
    expect(unwrapMaybe(cached)).not.toBeNull();

    // Touch the file
    const future = new Date(Date.now() + 5000);
    utimesSync(testSourceFile, future, future);

    // Clear L1 cache by creating a fresh store pointing at same DB
    // Actually, the L1 cache is populated too, so we need to bypass it.
    // We can test L2 invalidation by creating a new store (same DB, empty L1)
    const store2 = PropIndex.mkStore();
    const stale =
      PropIndex.lookupFunctionDoc(store2)("staleFunc")("Stale.Module")();
    expect(unwrapMaybe(stale)).toBeNull();
  });

  test("lookupFunctionDoc returns Nothing when file is deleted", () => {
    PropIndex.cacheFunctionDoc("deletedFunc")("Del.Module")(testSourceFile)(
      "Docs",
    )("ex")(store)();

    unlinkSync(testSourceFile);

    const store2 = PropIndex.mkStore();
    const result =
      PropIndex.lookupFunctionDoc(store2)("deletedFunc")("Del.Module")();
    expect(unwrapMaybe(result)).toBeNull();

    // Recreate so afterEach doesn't error
    writeFileSync(testSourceFile, "module Test where\n");
  });

  test("L1 cache serves without hitting DB on second lookup", () => {
    PropIndex.cacheFunctionDoc("fastFunc")("Fast.Module")(testSourceFile)(
      "Fast docs",
    )("fast example")(store)();

    // First lookup populates L1
    const first =
      PropIndex.lookupFunctionDoc(store)("fastFunc")("Fast.Module")();
    expect(unwrapMaybe(first)).not.toBeNull();

    // Second lookup should also work (from L1)
    const second =
      PropIndex.lookupFunctionDoc(store)("fastFunc")("Fast.Module")();
    expect(unwrapMaybe(second)).not.toBeNull();
    expect(unwrapMaybe(second).documentation).toBe("Fast docs");
  });
});
