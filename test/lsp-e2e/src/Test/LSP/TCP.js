import net from "net";

export const queryTcpImpl = (port) => (message) => (onError, onSuccess) => {
  const client = net.createConnection({ port, host: "localhost" }, () => {
    client.write(message + "\n");
  });
  let data = "";
  client.on("data", (chunk) => { data += chunk.toString(); });
  client.on("end", () => {
    try { onSuccess(data); }
    catch (e) { onError(new Error("Parse error: " + e.message)); }
  });
  client.on("error", (err) => onError(err));
  return (cancelError, onCancelerError, onCancelerSuccess) => {
    client.destroy();
    onCancelerSuccess();
  };
};
