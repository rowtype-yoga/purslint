import * as path from "path";
import * as vscode from "vscode";
import {
  LanguageClient,
  LanguageClientOptions,
  ServerOptions,
  TransportKind,
} from "vscode-languageclient/node";

let client: LanguageClient | undefined;

export function activate(context: vscode.ExtensionContext) {
  const config = vscode.workspace.getConfiguration("purslint");

  if (!config.get<boolean>("enable", true)) {
    return;
  }

  // Get server path from config or use default
  let serverPath = config.get<string>("serverPath", "");
  if (!serverPath) {
    // Default to the purslint project location
    serverPath = "/Users/mark/Developer/purslint/dist/purslint-lsp.js";
  }

  const serverOptions: ServerOptions = {
    run: {
      module: serverPath,
      transport: TransportKind.stdio,
    },
    debug: {
      module: serverPath,
      transport: TransportKind.stdio,
    },
  };

  const clientOptions: LanguageClientOptions = {
    documentSelector: [{ scheme: "file", language: "purescript" }],
    synchronize: {
      fileEvents: vscode.workspace.createFileSystemWatcher("**/*.purs"),
    },
  };

  client = new LanguageClient(
    "purslint",
    "Purslint",
    serverOptions,
    clientOptions,
  );

  client.start();

  // VS Code suppresses signature help when the completion popup is active
  // (e.g. from the PureScript IDE extension). Work around this by manually
  // triggering signature help when the user types a space in a PureScript file.
  context.subscriptions.push(
    vscode.workspace.onDidChangeTextDocument((e) => {
      if (e.document.languageId !== "purescript") return;
      if (e.contentChanges.length === 0) return;
      const change = e.contentChanges[0];
      if (change.text === " ") {
        vscode.commands.executeCommand("editor.action.triggerParameterHints");
      }
    }),
  );
}

export function deactivate(): Thenable<void> | undefined {
  if (!client) {
    return undefined;
  }
  return client.stop();
}
