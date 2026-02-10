import { describe, test, expect, beforeAll, afterAll } from "bun:test";
import { spawn, ChildProcess } from "child_process";

let lsp: ChildProcess;
let rawBuffer = Buffer.alloc(0);
let messageId = 0;
const resolvers = new Map<number, (msg: any) => void>();

function sendMessage(msg: object) {
  const json = JSON.stringify(msg);
  const content = `Content-Length: ${Buffer.byteLength(json)}\r\n\r\n${json}`;
  lsp.stdin!.write(content);
}

function request(method: string, params: object = {}): Promise<any> {
  const id = ++messageId;
  return new Promise((resolve, reject) => {
    const timer = setTimeout(() => {
      resolvers.delete(id);
      reject(new Error(`Timeout waiting for ${method} #${id}`));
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

const projectRoot = `${import.meta.dir}/../..`;
const testFileUri = `file://${projectRoot}/test-sig-help.purs`;

function sigHelp(line: number, char: number, isRetrigger: boolean) {
  return request("textDocument/signatureHelp", {
    textDocument: { uri: testFileUri },
    position: { line, character: char },
    context: {
      triggerKind: isRetrigger ? 3 : 2,
      triggerCharacter: " ",
      isRetrigger,
    },
  });
}

function didChange(text: string) {
  notify("textDocument/didChange", {
    textDocument: { uri: testFileUri, version: ++messageId },
    contentChanges: [{ text }],
  });
}

describe("LSP Signature Help Caching E2E", () => {
  beforeAll(async () => {
    const serverPath = `${projectRoot}/dist/purslint-lsp.js`;
    lsp = spawn("node", [serverPath], {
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

    const content = [
      "module Test.SigHelp where",
      "import Prelude",
      "import Yoga.React.DOM (span)",
      "foo = span ",
    ].join("\n");

    notify("textDocument/didOpen", {
      textDocument: {
        uri: testFileUri,
        languageId: "purescript",
        version: 1,
        text: content,
      },
    });

    await new Promise((r) => setTimeout(r, 2000));
  }, 15000);

  afterAll(() => {
    try {
      notify("exit");
      lsp.kill();
    } catch {}
  });

  test("FunctionArg returns signature help for span", async () => {
    const resp = await sigHelp(3, 11, false);
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures.length).toBeGreaterThan(0);
    expect(resp.result.signatures[0].label).toContain("span");
  });

  test("FieldName retrigger returns cached span signature (not null)", async () => {
    didChange(
      "module Test.SigHelp where\nimport Prelude\nimport Yoga.React.DOM (span)\nfoo = span { ",
    );
    const resp = await sigHelp(3, 13, true);
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures[0].label).toContain("span");
  });

  test("FieldName retrigger still cached after typing field name", async () => {
    didChange(
      "module Test.SigHelp where\nimport Prelude\nimport Yoga.React.DOM (span)\nfoo = span { onClick",
    );
    const resp = await sigHelp(3, 20, true);
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures[0].label).toContain("span");
  });

  test("FieldValue retrigger still cached after colon", async () => {
    didChange(
      "module Test.SigHelp where\nimport Prelude\nimport Yoga.React.DOM (span)\nfoo = span { onClick: ",
    );
    const resp = await sigHelp(3, 22, true);
    expect(resp.result).not.toBeNull();
    expect(resp.result.signatures[0].label).toContain("span");
  });

  test("new trigger with unknown function returns null", async () => {
    didChange("module Test.SigHelp where\nimport Prelude\nfoo = unknownFn ");
    const resp = await sigHelp(2, 16, false);
    expect(resp.result).toBeNull();
  });

  test("retrigger after cleared cache returns null", async () => {
    didChange("module Test.SigHelp where\nimport Prelude\nfoo = unknownFn { ");
    const resp = await sigHelp(2, 18, true);
    expect(resp.result).toBeNull();
  });
});
