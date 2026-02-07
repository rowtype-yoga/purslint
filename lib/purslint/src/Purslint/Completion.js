export const take' = (n) => (s) => s.substring(0, n);

export const indexOf' = (pattern) => (start) => (str) => {
  const idx = str.indexOf(pattern, start);
  return idx === -1 ? null : idx;
};
