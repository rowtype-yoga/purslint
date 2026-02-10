import * as vscode from "vscode";
import {
  LanguageClient,
  LanguageClientOptions,
  ServerOptions,
  TransportKind,
} from "vscode-languageclient/node";
import { createSignatureHelpCache } from "./signatureHelpCache";

let client: LanguageClient | undefined;

export function activate(context: vscode.ExtensionContext) {
  const config = vscode.workspace.getConfiguration("purslint");

  if (!config.get<boolean>("enable", true)) {
    return;
  }

  let serverPath = config.get<string>("serverPath", "");
  if (!serverPath) {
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

  const cache = createSignatureHelpCache<vscode.SignatureHelp>();

  const clientOptions: LanguageClientOptions = {
    documentSelector: [{ scheme: "file", language: "purescript" }],
    synchronize: {
      fileEvents: vscode.workspace.createFileSystemWatcher("**/*.purs"),
    },
    middleware: {
      provideSignatureHelp: async (
        document,
        position,
        context,
        token,
        next,
      ) => {
        const result = await next(document, position, context, token);
        return cache.process(
          result ?? null,
          context.isRetrigger,
          document.uri.toString(),
        );
      },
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

export function deactivate(): Thenable<void> | undefined {
  if (!client) {
    return undefined;
  }
  return client.stop();
}
