// Node.CLI FFI for JavaScript
const evaluatesCode = (flag) =>
  flag === "-e" || flag === "--eval" || flag === "-p" || flag === "--print" ||
  flag.startsWith("--eval=") || flag.startsWith("--print=");
export const userArguments = () =>
  process.argv.slice(process.execArgv.some(evaluatesCode) ? 1 : 2);
export const cwd = () => process.cwd();
// Node ends once stdout is written out: process.exit() would cut off output still on its
// way into a pipe, after the first 64 KB.
export const exit = (code) => () => {
  process.exitCode = code;
};
