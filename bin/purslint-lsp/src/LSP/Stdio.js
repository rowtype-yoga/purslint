const mkJust = (x) => ({ tag: 1, _1: x, value0: x });
const mkNothing = { tag: 0 };

export const writeMessage = (msg) => () => {
  const header = `Content-Length: ${Buffer.byteLength(msg)}\r\n\r\n`;
  process.stdout.write(header + msg);
};

export const logMessage = (msg) => () => {
  process.stderr.write("[purslint-lsp] " + msg + "\n");
};

export const parseJSON = (str) => {
  try {
    return mkJust(JSON.parse(str));
  } catch (_) {
    return mkNothing;
  }
};

export const stringifyJSON = (obj) => JSON.stringify(obj);

export const setImmediateImpl = (eff) => () => setImmediate(() => eff());
