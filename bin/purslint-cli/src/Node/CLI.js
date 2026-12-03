// Node.CLI FFI for JavaScript
const evaluatesCode = (flag) =>
  flag === "-e" || flag === "--eval" || flag === "-p" || flag === "--print" ||
  flag.startsWith("--eval=") || flag.startsWith("--print=");
export const userArguments = () =>
  process.argv.slice(process.execArgv.some(evaluatesCode) ? 1 : 2);
export const cwd = () => process.cwd();
export const exit = (code) => () => process.exit(code);
