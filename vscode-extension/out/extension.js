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
exports.activate = activate;
exports.deactivate = deactivate;
const vscode = __importStar(require("vscode"));
const node_1 = require("vscode-languageclient/node");
let client;
function activate(context) {
    const config = vscode.workspace.getConfiguration("purslint");
    if (!config.get("enable", true)) {
        return;
    }
    // Get server path from config or use default
    let serverPath = config.get("serverPath", "");
    if (!serverPath) {
        // Default to the purslint project location
        serverPath = "/Users/mark/Developer/purslint/dist/purslint-lsp.js";
    }
    const serverOptions = {
        run: {
            module: serverPath,
            transport: node_1.TransportKind.stdio,
        },
        debug: {
            module: serverPath,
            transport: node_1.TransportKind.stdio,
        },
    };
    const clientOptions = {
        documentSelector: [{ scheme: "file", language: "purescript" }],
        synchronize: {
            fileEvents: vscode.workspace.createFileSystemWatcher("**/*.purs"),
        },
    };
    client = new node_1.LanguageClient("purslint", "Purslint", serverOptions, clientOptions);
    client.start();
    // VS Code suppresses signature help when the completion popup is active
    // (e.g. from the PureScript IDE extension). Work around this by manually
    // triggering signature help after a short delay when the user types a space,
    // giving the completion popup time to close first.
    let triggerTimer;
    context.subscriptions.push(vscode.workspace.onDidChangeTextDocument((e) => {
        if (e.document.languageId !== "purescript")
            return;
        if (e.contentChanges.length === 0)
            return;
        const change = e.contentChanges[0];
        if (change.text === " ") {
            if (triggerTimer)
                clearTimeout(triggerTimer);
            triggerTimer = setTimeout(() => {
                vscode.commands.executeCommand("editor.action.triggerParameterHints");
            }, 100);
        }
    }));
}
function deactivate() {
    if (!client) {
        return undefined;
    }
    return client.stop();
}
//# sourceMappingURL=extension.js.map