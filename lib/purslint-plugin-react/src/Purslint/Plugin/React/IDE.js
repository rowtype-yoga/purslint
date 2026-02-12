import net from "net";
import fs from "fs";
import path from "path";

export const readPortFile = (filePath) => () => {
  try {
    return fs.readFileSync(filePath, "utf8").trim();
  } catch (e) {
    throw new Error("Could not read .psc-ide-port: " + e.message);
  }
};

export const watchPortFileImpl = (filePath) => (onChange) => () => {
  // Read initial value
  try {
    const content = fs.readFileSync(filePath, "utf8").trim();
    if (content) onChange(content)();
  } catch (_) {}

  // Watch the directory so we catch file creation/deletion too
  let watcher;
  const dir = path.dirname(filePath) || ".";
  const basename = path.basename(filePath);

  try {
    watcher = fs.watch(dir, (eventType, filename) => {
      if (filename === basename) {
        try {
          const content = fs.readFileSync(filePath, "utf8").trim();
          if (content) onChange(content)();
        } catch (_) {
          onChange("")();
        }
      }
    });
    watcher.on("error", () => {});
  } catch (_) {}

  return () => {
    if (watcher) watcher.close();
  };
};

export const queryPscIde = (port) => (command) => (onError, onSuccess) => {
  let settled = false;
  const client = net.createConnection({ port, host: "localhost" }, () => {
    client.write(JSON.stringify(command) + "\n");
  });

  client.setTimeout(5000);
  client.on("timeout", () => {
    if (!settled) {
      settled = true;
      client.destroy();
      onError(new Error("psc-ide query timed out after 5s"));
    }
  });

  let data = "";
  client.on("data", (chunk) => {
    data += chunk.toString();
  });
  client.on("end", () => {
    if (settled) return;
    settled = true;
    try {
      onSuccess(JSON.parse(data));
    } catch (e) {
      onError(new Error("Parse error: " + e.message));
    }
  });
  client.on("error", (err) => {
    if (!settled) {
      settled = true;
      onError(err);
    }
  });

  return (cancelError, onCancelerError, onCancelerSuccess) => {
    client.destroy();
    onCancelerSuccess();
  };
};
