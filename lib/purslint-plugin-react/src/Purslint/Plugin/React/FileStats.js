import { statSync } from "node:fs";

export function getFileMtimeImpl(path) {
  return function() {
    try {
      const stats = statSync(path);
      return Math.floor(stats.mtimeMs);
    } catch (err) {
      return 0;
    }
  };
}

export function fileExistsImpl(path) {
  return function() {
    try {
      statSync(path);
      return true;
    } catch (err) {
      return false;
    }
  };
}
