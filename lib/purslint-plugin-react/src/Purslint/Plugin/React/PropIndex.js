import fs from "fs";
import path from "path";

export const ensureDir = (filePath) => () => {
  const dir = path.dirname(filePath);
  fs.mkdirSync(dir, { recursive: true });
};
