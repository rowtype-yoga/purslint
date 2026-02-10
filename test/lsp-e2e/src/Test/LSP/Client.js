export const jsonParse = (str) => JSON.parse(str);
export const jsonStringify = (obj) => JSON.stringify(obj);
export const hasKeyImpl = (key) => (obj) =>
  key in obj && obj[key] !== undefined;
export const getKeyImpl = (key) => (obj) => obj[key];
export const byteLength = (str) => Buffer.byteLength(str, "utf-8");

// Buffer-based message parsing (Content-Length uses byte count, not char count)
let rawBuffer = Buffer.alloc(0);

export const appendBuffer = (chunk) => () => {
  rawBuffer = Buffer.concat([rawBuffer, Buffer.from(chunk, "utf-8")]);
};

export const tryParseBufferImpl = () => {
  const headerEnd = rawBuffer.indexOf("\r\n\r\n");
  if (headerEnd === -1) return null;
  const header = rawBuffer.subarray(0, headerEnd).toString();
  const match = header.match(/Content-Length:\s*(\d+)/i);
  if (!match) return null;
  const len = parseInt(match[1], 10);
  const bodyStart = headerEnd + 4;
  if (rawBuffer.length < bodyStart + len) return null;
  const body = rawBuffer.subarray(bodyStart, bodyStart + len).toString("utf-8");
  rawBuffer = rawBuffer.subarray(bodyStart + len);
  return body;
};
