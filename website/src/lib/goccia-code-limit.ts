/** The most code the API and the Playground take in one run. */
export const MAX_GOCCIA_CODE_BYTES = 8 * 1024;

export function utf8ByteLength(value: string) {
  return new TextEncoder().encode(value).byteLength;
}

/** Why `code` cannot run, or null. The Playground asks this and not the whole
 *  request schema, which would bring Zod (62 KB) to the page. */
export function codeProblem(code: string): string | null {
  if (code.length === 0) return "code is required";
  if (utf8ByteLength(code) > MAX_GOCCIA_CODE_BYTES) {
    return `code exceeds ${MAX_GOCCIA_CODE_BYTES} bytes`;
  }
  return null;
}
