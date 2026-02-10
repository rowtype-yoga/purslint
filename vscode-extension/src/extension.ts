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

  // Cache the last valid signature help result so we can return it instead of
  // null when the server has no result for the current position. Returning null
  // kills VS Code's signature help session (and cancels any pending debounced
  // retriggers), which is the root cause of "works once then stops".
  let lastSignatureHelp: vscode.SignatureHelp | undefined;
  let lastUri: string | undefined;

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

        if (result) {
          lastSignatureHelp = result;
          lastUri = document.uri.toString();
          return result;
        }

        // Server returned null. If we're retriggering within the same file,
        // return the cached result to keep the session alive.
        if (
          context.isRetrigger &&
          lastUri === document.uri.toString() &&
          lastSignatureHelp
        ) {
          return lastSignatureHelp;
        }

        // New trigger with no result — clear cache and let the session die.
        lastSignatureHelp = undefined;
        lastUri = undefined;
        return undefined;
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
