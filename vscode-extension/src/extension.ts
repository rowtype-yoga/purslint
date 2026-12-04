import * as fs from "fs";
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

  const serverPath =
    config.get<string>("serverPath", "") ||
    projectServer() ||
    context.asAbsolutePath(path.join("server", "purslint-lsp.mjs"));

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
}

// The purslint the project installed, so the editor agrees with its lint script.
function projectServer(): string | undefined {
  return (vscode.workspace.workspaceFolders ?? [])
    .map((folder) =>
      path.join(folder.uri.fsPath, "node_modules", "purslint", "dist", "purslint-lsp.js"),
    )
    .find((candidate) => fs.existsSync(candidate));
}

export function deactivate(): Thenable<void> | undefined {
  if (!client) {
    return undefined;
  }
  return client.stop();
}
