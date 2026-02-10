export interface SignatureHelpCache<T> {
  process(
    result: T | null | undefined,
    isRetrigger: boolean,
    uri: string,
  ): T | undefined;
}

export function createSignatureHelpCache<T>(): SignatureHelpCache<T> {
  let cached: T | undefined;
  let cachedUri: string | undefined;

  return {
    process(result, isRetrigger, uri) {
      if (result) {
        cached = result;
        cachedUri = uri;
        return result;
      }

      // Server returned null. If we're retriggering within the same file,
      // return the cached result to keep the session alive.
      if (isRetrigger && cachedUri === uri && cached) {
        return cached;
      }

      // New trigger with no result -- clear cache and let the session die.
      cached = undefined;
      cachedUri = undefined;
      return undefined;
    },
  };
}
