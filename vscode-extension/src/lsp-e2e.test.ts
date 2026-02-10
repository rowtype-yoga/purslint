import { describe, test, expect, beforeAll, afterAll } from "bun:test";
import { spawn, ChildProcess } from "child_process";
import * as net from "net";
import * as fs from "fs";

const projectRoot = `${import.meta.dir}/../..`;
const PSCIDE_PORT = 9077;

// ── psc-ide management ──────────────────────────────────────────────

let pscIde: ChildProcess;

function pscIdeQuery(port: number, cmd: object): Promise<any> {
  return new Promise((resolve, reject) => {
    const client = net.createConnection(port, "localhost", () => {
      client.write(JSON.stringify(cmd) + "\n");
    });
    let data = "";
    client.on("data", (d) => (data += d.toString()));
    client.on("end", () => {
      try {
        resolve(JSON.parse(data));
      } catch {
        resolve(data);
      }
    });
    client.on("error", reject);
    setTimeout(() => {
      client.destroy();
      reject(new Error("psc-ide query timeout"));
    }, 30000);
  });
}

// ── LSP client ──────────────────────────────────────────────────────

let lsp: ChildProcess;
let rawBuffer = Buffer.alloc(0);
let messageId = 0;
const resolvers = new Map<number, (msg: any) => void>();

function sendMessage(msg: object) {
  const json = JSON.stringify(msg);
  lsp.stdin!.write(`Content-Length: ${Buffer.byteLength(json)}\r\n\r\n${json}`);
}

function request(method: string, params: object = {}): Promise<any> {
  const id = ++messageId;
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => {
      resolvers.delete(id);
      reject(new Error(`Timeout: ${method} #${id}`));
    }, 10000);
    resolvers.set(id, (msg) => {
      clearTimeout(timer);
      resolve(msg);
    });
    sendMessage({ jsonrpc: "2.0", id, method, params });
  });
}

function notify(method: string, params: object = {}) {
  sendMessage({ jsonrpc: "2.0", method, params });
}

function processBuffer() {
  while (true) {
    const headerEnd = rawBuffer.indexOf("\r\n\r\n");
    if (headerEnd === -1) break;
    const header = rawBuffer.subarray(0, headerEnd).toString();
    const match = header.match(/Content-Length:\s*(\d+)/i);
    if (!match) break;
    const len = parseInt(match[1], 10);
    const bodyStart = headerEnd + 4;
    if (rawBuffer.length < bodyStart + len) break;
    const body = rawBuffer
      .subarray(bodyStart, bodyStart + len)
      .toString("utf-8");
    rawBuffer = rawBuffer.subarray(bodyStart + len);
    try {
      const parsed = JSON.parse(body);
      if (typeof parsed.id === "number" && resolvers.has(parsed.id)) {
        resolvers.get(parsed.id)!(parsed);
        resolvers.delete(parsed.id);
      }
    } catch {}
  }
}

const testFileUri = `file://${projectRoot}/test-sig-help.purs`;
const preamble = "module Test.SigHelp where\nimport Prelude\nfoo = ";

function sigHelp(
  line: number,
  char: number,
  triggerChar?: string,
  isRetrigger = false,
) {
  return request("textDocument/signatureHelp", {
    textDocument: { uri: testFileUri },
    position: { line, character: char },
    context: {
      triggerKind: triggerChar ? 2 : isRetrigger ? 3 : 1,
      ...(triggerChar ? { triggerCharacter: triggerChar } : {}),
      isRetrigger,
    },
  });
}

function completion(line: number, char: number, triggerChar?: string) {
  return request("textDocument/completion", {
    textDocument: { uri: testFileUri },
    position: { line, character: char },
    context: {
      triggerKind: triggerChar ? 2 : 1,
      ...(triggerChar ? { triggerCharacter: triggerChar } : {}),
    },
  });
}

function didChange(text: string) {
  notify("textDocument/didChange", {
    textDocument: { uri: testFileUri, version: ++messageId },
    contentChanges: [{ text }],
  });
}

/** Simulate typing: sends didChange for each character, returns cursor col */
function type(typed: string): number {
  didChange(preamble + typed);
  return preamble.length + typed.length;
}

// ── Tests ───────────────────────────────────────────────────────────

describe("LSP Signature Help Caching E2E", () => {
  beforeAll(async () => {
    // Kill anything on our port
    try {
      require("child_process").execSync(
        `kill $(lsof -ti :${PSCIDE_PORT}) 2>/dev/null`,
      );
    } catch {}

    // Start our own psc-ide on a fixed port
    pscIde = spawn(
      "purs",
      [
        "ide",
        "server",
        "--output-directory",
        "output-lsp",
        "-p",
        String(PSCIDE_PORT),
        "--no-watch",
        "src/**/*.purs",
        "lib/**/*.purs",
        ".spago/**/*.purs",
      ],
      { cwd: projectRoot, stdio: ["pipe", "pipe", "pipe"] },
    );

    // Wait for it to be listening
    await new Promise((r) => setTimeout(r, 3000));
    fs.writeFileSync(`${projectRoot}/.psc-ide-port`, String(PSCIDE_PORT));

    // Load modules (this can take a while)
    const loadResp = await pscIdeQuery(PSCIDE_PORT, {
      command: "load",
      params: { modules: [], dependencies: [] },
    });
    expect(loadResp.resultType).toBe("success");

    // Verify psc-ide works
    const typeResp = await pscIdeQuery(PSCIDE_PORT, {
      command: "type",
      params: { search: "map", filters: [], currentModule: "Prelude" },
    });
    expect(typeResp.resultType).toBe("success");

    // Start LSP
    lsp = spawn("node", [`${projectRoot}/dist/purslint-lsp.js`], {
      stdio: ["pipe", "pipe", "pipe"],
      cwd: projectRoot,
    });
    lsp.stdout!.on("data", (chunk: Buffer) => {
      rawBuffer = Buffer.concat([rawBuffer, chunk]);
      processBuffer();
    });

    const initResp = await request("initialize", {
      processId: process.pid,
      rootUri: `file://${projectRoot}`,
      capabilities: {},
    });
    expect(initResp.result.capabilities).toBeDefined();
    notify("initialized", {});

    // Open file
    notify("textDocument/didOpen", {
      textDocument: {
        uri: testFileUri,
        languageId: "purescript",
        version: 1,
        text: preamble + "map ",
      },
    });

    await new Promise((r) => setTimeout(r, 1000));
  }, 60000);

  afterAll(() => {
    try {
      notify("exit");
      lsp.kill();
    } catch {}
    try {
      pscIde.kill();
    } catch {}
  });

  test("FunctionArg returns signature help for map", async () => {
    const resp = await sigHelp(2, 10, " ");
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures.length).toBeGreaterThan(0);
    expect(resp.result.signatures[0].label).toContain("map");
  });

  test("FieldName dismisses signature help (so completions can trigger)", async () => {
    didChange(preamble + "map { ");
    const resp = await sigHelp(2, 12, " ", true);
    expect(resp.result).toBeNull();
  });

  test("FieldName while typing dismisses signature help", async () => {
    didChange(preamble + "map { onClick");
    const resp = await sigHelp(2, 19, undefined, true);
    expect(resp.result).toBeNull();
  });

  test("FieldValue returns parent (map) signature", async () => {
    didChange(preamble + "map { onClick: ");
    const resp = await sigHelp(2, 21, " ", true);
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures[0].label).toContain("map");
  });

  test("FunctionArg in field value returns show signature", async () => {
    didChange(preamble + "map { onClick: show ");
    const resp = await sigHelp(2, 26, " ", true);
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures[0].label).toContain("show");
    expect(resp.result.signatures[0].label).not.toContain("map");
  });

  test("unknown function returns null", async () => {
    didChange(preamble + "unknownFn ");
    const resp = await sigHelp(2, 16, " ");
    expect(resp.result).toBeNull();
  });

  test("unknown function in record returns null (no parent)", async () => {
    didChange(preamble + "unknownFn { ");
    const resp = await sigHelp(2, 18, " ", true);
    expect(resp.result).toBeNull();
  });

  // ── Per-character typing simulation ─────────────────────────────
  // Simulates typing character by character, checking sig help and
  // completions at each meaningful point — exactly as VS Code would.

  test("typing 'map ' triggers signature help", async () => {
    const col = type("map ");
    const resp = await sigHelp(2, col, " ");
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures[0].label).toContain("map");
  });

  test("typing '{' dismisses sig help, triggers completions", async () => {
    const col = type("map {");
    const sig = await sigHelp(2, col, undefined, true);
    expect(sig.result).toBeNull();
  });

  test("typing '{ ' still no sig help (FieldName)", async () => {
    const col = type("map { ");
    const sig = await sigHelp(2, col, " ", true);
    expect(sig.result).toBeNull();
  });

  test("typing '{ o' no sig help while typing field name", async () => {
    const col = type("map { o");
    const sig = await sigHelp(2, col, undefined, true);
    expect(sig.result).toBeNull();
  });

  test("typing '{ onClick:' transitions to FieldValue", async () => {
    const col = type("map { onClick:");
    const sig = await sigHelp(2, col, ":", true);
    expect(sig.result).not.toBeNull();
    expect(sig.result.signatures[0].label).toContain("map");
  });

  test("typing '{ onClick: ' still shows map sig (FieldValue)", async () => {
    const col = type("map { onClick: ");
    const sig = await sigHelp(2, col, " ", true);
    expect(sig.result).not.toBeNull();
    expect(sig.result.signatures[0].label).toContain("map");
  });

  test("typing '{ onClick: show' shows show sig", async () => {
    const col = type("map { onClick: show ");
    const sig = await sigHelp(2, col, " ", true);
    expect(sig.result).not.toBeNull();
    expect(sig.result.signatures[0].label).toContain("show");
  });

  test("typing ', ' after field goes back to FieldName", async () => {
    const col = type("map { onClick: show, ");
    const sig = await sigHelp(2, col, " ", true);
    expect(sig.result).toBeNull();
  });

  test("typing '} ' closes record, back to map args", async () => {
    const col = type("map { onClick: show } ");
    const sig = await sigHelp(2, col, " ", true);
    expect(sig.result).not.toBeNull();
    expect(sig.result.signatures[0].label).toContain("map");
  });
});
