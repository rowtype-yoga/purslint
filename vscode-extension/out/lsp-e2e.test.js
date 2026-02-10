"use strict";
var __createBinding = (this && this.__createBinding) || (Object.create ? (function(o, m, k, k2) {
    if (k2 === undefined) k2 = k;
    var desc = Object.getOwnPropertyDescriptor(m, k);
    if (!desc || ("get" in desc ? !m.__esModule : desc.writable || desc.configurable)) {
      desc = { enumerable: true, get: function() { return m[k]; } };
    }
    Object.defineProperty(o, k2, desc);
}) : (function(o, m, k, k2) {
    if (k2 === undefined) k2 = k;
    o[k2] = m[k];
}));
var __setModuleDefault = (this && this.__setModuleDefault) || (Object.create ? (function(o, v) {
    Object.defineProperty(o, "default", { enumerable: true, value: v });
}) : function(o, v) {
    o["default"] = v;
});
var __importStar = (this && this.__importStar) || (function () {
    var ownKeys = function(o) {
        ownKeys = Object.getOwnPropertyNames || function (o) {
            var ar = [];
            for (var k in o) if (Object.prototype.hasOwnProperty.call(o, k)) ar[ar.length] = k;
            return ar;
        };
        return ownKeys(o);
    };
    return function (mod) {
        if (mod && mod.__esModule) return mod;
        var result = {};
        if (mod != null) for (var k = ownKeys(mod), i = 0; i < k.length; i++) if (k[i] !== "default") __createBinding(result, mod, k[i]);
        __setModuleDefault(result, mod);
        return result;
    };
})();
Object.defineProperty(exports, "__esModule", { value: true });
const bun_test_1 = require("bun:test");
const child_process_1 = require("child_process");
const net = __importStar(require("net"));
const fs = __importStar(require("fs"));
const projectRoot = `${import.meta.dir}/../..`;
const PSCIDE_PORT = 9077;
// ── psc-ide management ──────────────────────────────────────────────
let pscIde;
function pscIdeQuery(port, cmd) {
    return new Promise((resolve, reject) => {
        const client = net.createConnection(port, "localhost", () => {
            client.write(JSON.stringify(cmd) + "\n");
        });
        let data = "";
        client.on("data", (d) => (data += d.toString()));
        client.on("end", () => {
            try {
                resolve(JSON.parse(data));
            }
            catch {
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
let lsp;
let rawBuffer = Buffer.alloc(0);
let messageId = 0;
const resolvers = new Map();
function sendMessage(msg) {
    const json = JSON.stringify(msg);
    lsp.stdin.write(`Content-Length: ${Buffer.byteLength(json)}\r\n\r\n${json}`);
}
function request(method, params = {}) {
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
function notify(method, params = {}) {
    sendMessage({ jsonrpc: "2.0", method, params });
}
function processBuffer() {
    while (true) {
        const headerEnd = rawBuffer.indexOf("\r\n\r\n");
        if (headerEnd === -1)
            break;
        const header = rawBuffer.subarray(0, headerEnd).toString();
        const match = header.match(/Content-Length:\s*(\d+)/i);
        if (!match)
            break;
        const len = parseInt(match[1], 10);
        const bodyStart = headerEnd + 4;
        if (rawBuffer.length < bodyStart + len)
            break;
        const body = rawBuffer
            .subarray(bodyStart, bodyStart + len)
            .toString("utf-8");
        rawBuffer = rawBuffer.subarray(bodyStart + len);
        try {
            const parsed = JSON.parse(body);
            if (typeof parsed.id === "number" && resolvers.has(parsed.id)) {
                resolvers.get(parsed.id)(parsed);
                resolvers.delete(parsed.id);
            }
        }
        catch { }
    }
}
const testFileUri = `file://${projectRoot}/test-sig-help.purs`;
function sigHelp(line, char, isRetrigger) {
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
function didChange(text) {
    notify("textDocument/didChange", {
        textDocument: { uri: testFileUri, version: ++messageId },
        contentChanges: [{ text }],
    });
}
// ── Tests ───────────────────────────────────────────────────────────
(0, bun_test_1.describe)("LSP Signature Help Caching E2E", () => {
    (0, bun_test_1.beforeAll)(async () => {
        // Kill anything on our port
        try {
            require("child_process").execSync(`kill $(lsof -ti :${PSCIDE_PORT}) 2>/dev/null`);
        }
        catch { }
        // Start our own psc-ide on a fixed port
        pscIde = (0, child_process_1.spawn)("purs", [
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
        ], { cwd: projectRoot, stdio: ["pipe", "pipe", "pipe"] });
        // Wait for it to be listening
        await new Promise((r) => setTimeout(r, 3000));
        fs.writeFileSync(`${projectRoot}/.psc-ide-port`, String(PSCIDE_PORT));
        // Load modules (this can take a while)
        const loadResp = await pscIdeQuery(PSCIDE_PORT, {
            command: "load",
            params: { modules: [], dependencies: [] },
        });
        (0, bun_test_1.expect)(loadResp.resultType).toBe("success");
        // Verify psc-ide works
        const typeResp = await pscIdeQuery(PSCIDE_PORT, {
            command: "type",
            params: { search: "map", filters: [], currentModule: "Prelude" },
        });
        (0, bun_test_1.expect)(typeResp.resultType).toBe("success");
        // Start LSP
        lsp = (0, child_process_1.spawn)("node", [`${projectRoot}/dist/purslint-lsp.js`], {
            stdio: ["pipe", "pipe", "pipe"],
            cwd: projectRoot,
        });
        lsp.stdout.on("data", (chunk) => {
            rawBuffer = Buffer.concat([rawBuffer, chunk]);
            processBuffer();
        });
        const initResp = await request("initialize", {
            processId: process.pid,
            rootUri: `file://${projectRoot}`,
            capabilities: {},
        });
        (0, bun_test_1.expect)(initResp.result.capabilities).toBeDefined();
        notify("initialized", {});
        // Open file using map (from Prelude, available in this project)
        notify("textDocument/didOpen", {
            textDocument: {
                uri: testFileUri,
                languageId: "purescript",
                version: 1,
                text: "module Test.SigHelp where\nimport Prelude\nfoo = map ",
            },
        });
        await new Promise((r) => setTimeout(r, 1000));
    }, 60000);
    (0, bun_test_1.afterAll)(() => {
        try {
            notify("exit");
            lsp.kill();
        }
        catch { }
        try {
            pscIde.kill();
        }
        catch { }
    });
    (0, bun_test_1.test)("FunctionArg returns signature help for map", async () => {
        const resp = await sigHelp(2, 10, false);
        (0, bun_test_1.expect)(resp.result).not.toBeNull();
        (0, bun_test_1.expect)(resp.result.signatures.length).toBeGreaterThan(0);
        (0, bun_test_1.expect)(resp.result.signatures[0].label).toContain("map");
    });
    (0, bun_test_1.test)("FieldName returns parent (map) signature directly", async () => {
        didChange("module Test.SigHelp where\nimport Prelude\nfoo = map { ");
        const resp = await sigHelp(2, 12, false);
        (0, bun_test_1.expect)(resp.result).not.toBeNull();
        (0, bun_test_1.expect)(resp.result.signatures[0].label).toContain("map");
    });
    (0, bun_test_1.test)("FieldName while typing keeps parent signature", async () => {
        didChange("module Test.SigHelp where\nimport Prelude\nfoo = map { onClick");
        const resp = await sigHelp(2, 19, false);
        (0, bun_test_1.expect)(resp.result).not.toBeNull();
        (0, bun_test_1.expect)(resp.result.signatures[0].label).toContain("map");
    });
    (0, bun_test_1.test)("FieldValue returns parent (map) signature", async () => {
        didChange("module Test.SigHelp where\nimport Prelude\nfoo = map { onClick: ");
        const resp = await sigHelp(2, 21, false);
        (0, bun_test_1.expect)(resp.result).not.toBeNull();
        (0, bun_test_1.expect)(resp.result.signatures[0].label).toContain("map");
    });
    (0, bun_test_1.test)("FunctionArg in field value returns show signature", async () => {
        didChange("module Test.SigHelp where\nimport Prelude\nfoo = map { onClick: show ");
        const resp = await sigHelp(2, 26, false);
        (0, bun_test_1.expect)(resp.result).not.toBeNull();
        (0, bun_test_1.expect)(resp.result.signatures[0].label).toContain("show");
        (0, bun_test_1.expect)(resp.result.signatures[0].label).not.toContain("map");
    });
    (0, bun_test_1.test)("unknown function returns null", async () => {
        didChange("module Test.SigHelp where\nimport Prelude\nfoo = unknownFn ");
        const resp = await sigHelp(2, 16, false);
        (0, bun_test_1.expect)(resp.result).toBeNull();
    });
    (0, bun_test_1.test)("unknown function in record returns null (no parent)", async () => {
        didChange("module Test.SigHelp where\nimport Prelude\nfoo = unknownFn { ");
        const resp = await sigHelp(2, 18, false);
        (0, bun_test_1.expect)(resp.result).toBeNull();
    });
});
//# sourceMappingURL=lsp-e2e.test.js.map