// LSP stdio FFI for JavaScript
import * as fs from "fs";

// PureScript Maybe representation
const mkJust = (x) => ({ tag: 1, _1: x, value0: x });
const mkNothing = { tag: 0 };

// Buffer for reading LSP messages (bytes, not strings)
let buffer = Buffer.alloc(0);
let messageQueue = [];
let waitingCallback = null;

// Try to parse a complete LSP message from buffer
function tryParseMessage() {
  const headerStr = buffer.toString("utf8", 0, Math.min(buffer.length, 256));
  const headerMatch = headerStr.match(/Content-Length:\s*(\d+)\r?\n\r?\n/);
  if (!headerMatch) return null;

  const headerEnd = Buffer.byteLength(
    headerStr.slice(0, headerMatch.index + headerMatch[0].length),
  );
  const contentLength = parseInt(headerMatch[1], 10);

  if (buffer.length < headerEnd + contentLength) return null;

  const content = buffer.toString("utf8", headerEnd, headerEnd + contentLength);
  buffer = buffer.subarray(headerEnd + contentLength);

  return content;
}

// Set up async stdin reading
process.stdin.on("data", (chunk) => {
  buffer = Buffer.concat([
    buffer,
    typeof chunk === "string" ? Buffer.from(chunk, "utf8") : chunk,
  ]);
  let msg;
  while ((msg = tryParseMessage()) !== null) {
    if (waitingCallback) {
      const cb = waitingCallback;
      waitingCallback = null;
      // Always use setImmediate to avoid synchronous callback execution
      setImmediate(() => cb(msg)());
    } else {
      messageQueue.push(msg);
    }
  }
});

process.stdin.on("end", () => {
  if (waitingCallback) {
    const cb = waitingCallback;
    waitingCallback = null;
    // Always use setImmediate for consistency
    setImmediate(() => cb(null)());
  }
});

// readMessageAsync :: (Maybe String -> Effect Unit) -> Effect Unit
// Calls the callback with the next message (or Nothing on EOF)
export const readMessageAsync = (callback) => () => {
  if (messageQueue.length > 0) {
    const msg = messageQueue.shift();
    // Use setImmediate to not starve the event loop
    setImmediate(() => callback(mkJust(msg))());
  } else {
    waitingCallback = (msg) => {
      if (msg === null) return callback(mkNothing);
      return callback(mkJust(msg));
    };
  }
};

// Write a JSON-RPC message to stdout
export const writeMessage = (msg) => () => {
  const content = msg;
  const header = `Content-Length: ${Buffer.byteLength(content)}\r\n\r\n`;
  process.stdout.write(header + content);
};

// Log a message to stderr (for debugging)
export const logMessage = (msg) => () => {
  process.stderr.write("[purslint-lsp] " + msg + "\n");
};

// Parse JSON string to Foreign (returns Maybe Foreign)
export const parseJSON = (str) => {
  try {
    return mkJust(JSON.parse(str));
  } catch (e) {
    return mkNothing;
  }
};

// Stringify Foreign to JSON
export const stringifyJSON = (obj) => {
  return JSON.stringify(obj);
};
