// LSP stdio FFI for JavaScript
import * as fs from "fs";

// PureScript Maybe representation
const mkJust = (x) => ({ tag: 1, _1: x, value0: x });
const mkNothing = { tag: 0 };

// Exit cleanly on signals to prevent orphaned processes
process.on("SIGTERM", () => {
  process.stderr.write("[purslint-lsp] Received SIGTERM, exiting\n");
  process.exit(0);
});
process.on("SIGINT", () => {
  process.stderr.write("[purslint-lsp] Received SIGINT, exiting\n");
  process.exit(0);
});

// Buffer for reading LSP messages (bytes, not strings)
let buffer = Buffer.alloc(0);
let messageQueue = [];
let waitingCallback = null;
let isEOF = false;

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
      const captured = msg;
      waitingCallback = null;
      // Yield to event loop to prevent blocking inside data handler
      setImmediate(() => cb(mkJust(captured))());
    } else {
      messageQueue.push(msg);
    }
  }
});

process.stdin.on("end", () => {
  isEOF = true;
  if (waitingCallback) {
    const cb = waitingCallback;
    waitingCallback = null;
    cb(mkNothing)();
  }
  // Safety net: force exit if main loop doesn't handle EOF within 2s
  setTimeout(() => {
    process.stderr.write("[purslint-lsp] stdin closed, forcing exit\n");
    process.exit(0);
  }, 2000).unref();
});

// subscribeMessageImpl :: (Maybe String -> Effect Unit) -> Effect (Effect Unit)
// Register a callback for the next message, returns cancellation token
export const subscribeMessageImpl = (callback) => () => {
  if (messageQueue.length > 0) {
    const msg = messageQueue.shift();
    // Yield to event loop to prevent synchronous recursion in mainLoop
    const timer = setImmediate(() => callback(mkJust(msg))());
    return () => {
      clearImmediate(timer);
    };
  }
  if (isEOF) {
    const timer = setImmediate(() => callback(mkNothing)());
    return () => {
      clearImmediate(timer);
    };
  }

  // Store the callback for when data arrives
  waitingCallback = callback;

  // Return cancellation token that clears the waiting callback
  return () => {
    if (waitingCallback === callback) {
      waitingCallback = null;
    }
  };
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
