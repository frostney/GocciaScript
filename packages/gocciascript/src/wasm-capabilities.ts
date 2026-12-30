/**
 * Whether a runtime can run the modules, which use standardized WebAssembly
 * exceptions. A leaf module without imports, so that a page, a worker and Node
 * share it.
 */

/** Minimum browser versions supporting standardized WebAssembly exceptions
 *  (`exnref` / `try_table`, ADR 0255). */
export const WASM_EXNREF_MIN_BROWSERS =
  "Chrome/Edge 137+, Firefox 131+, or Safari 18.4+";

/** Minimal valid WebAssembly module containing a tag and `try_table (catch 0 0)`
 *  for probing native WebAssembly exception handling (`exnref`). */
export const WASM_EXNREF_PROBE = new Uint8Array([
  0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00, 0x01, 0x04, 0x01, 0x60, 0x00,
  0x00, 0x03, 0x02, 0x01, 0x00, 0x0d, 0x03, 0x01, 0x00, 0x00, 0x0a, 0x0f, 0x01,
  0x0d, 0x00, 0x02, 0x40, 0x1f, 0x40, 0x01, 0x00, 0x00, 0x00, 0x01, 0x0b, 0x0b,
  0x0b,
]);

/** Whether this runtime validates standardized WebAssembly exceptions
 *  (`exnref` / `try_table`). */
export function browserSupportsWasmExceptions(
  scope: { WebAssembly?: unknown } = globalThis,
): boolean {
  const wasm = scope.WebAssembly as
    | { validate?: (bytes: BufferSource) => boolean }
    | null
    | undefined;
  if (typeof wasm !== "object" || wasm === null) return false;
  if (typeof wasm.validate !== "function") return false;
  try {
    return wasm.validate(WASM_EXNREF_PROBE);
  } catch {
    return false;
  }
}

/** Minimum browser versions that can suspend a module until a promise is
 *  settled (JavaScript Promise Integration). */
export const SUSPENDING_BROWSERS =
  "Chrome/Edge 137+, Firefox 153+, or Safari 27+";

/** Whether this runtime can suspend a module. */
export const browserSuspendsWasm = (): boolean =>
  "Suspending" in WebAssembly && "promising" in WebAssembly;
