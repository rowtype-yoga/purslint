import net from "net";
import fs from "fs";

export const readPortFile = (path) => () => {
  try {
    return fs.readFileSync(path, "utf8").trim();
  } catch (e) {
    throw new Error("Could not read .psc-ide-port: " + e.message);
  }
};

export const queryPscIde = (port) => (command) => (onError, onSuccess) => {
  const client = net.createConnection({ port, host: "localhost" }, () => {
    client.write(JSON.stringify(command) + "\n");
  });

  let data = "";
  client.on("data", (chunk) => { data += chunk.toString(); });
  client.on("end", () => {
    try { onSuccess(JSON.parse(data)); }
    catch (e) { onError(new Error("Parse error: " + e.message)); }
  });
  client.on("error", (err) => onError(err));

  return (cancelError, onCancelerError, onCancelerSuccess) => {
    client.destroy();
    onCancelerSuccess();
  };
};
