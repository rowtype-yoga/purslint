import net from "net";
import fs from "fs";

export const readPortFile = (path) => () => {
  try {
    return fs.readFileSync(path, "utf8").trim();
  } catch (e) {
    throw new Error("Could not read .psc-ide-port: " + e.message);
  }
};

export const queryPscIde = (port) => (command) => () => {
  return new Promise((resolve, reject) => {
    const client = net.createConnection({ port, host: "localhost" }, () => {
      client.write(JSON.stringify(command) + "\\n");
    });

    let data = "";
    client.on("data", (chunk) => { data += chunk.toString(); });
    client.on("end", () => {
      try { resolve(JSON.parse(data)); }
      catch (e) { reject(new Error("Parse error: " + e.message)); }
    });
    client.on("error", (err) => reject(err));
  });
};
