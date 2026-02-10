export const cwd = () => process.cwd();
export const throwException = (msg) => () => {
  throw new Error(msg);
};
export const isNull = (x) => x === null || x === undefined;
export const exitFailure = () => process.exit(1);
export const hasKeyImpl = (key) => (obj) =>
  key in obj && obj[key] !== undefined;
export const getKeyImpl = (key) => (obj) => obj[key];
export const jsonStringify = (obj) => JSON.stringify(obj);
export const mergeContext = (base) => (triggerCharacter) => ({
  ...base,
  triggerCharacter,
});
