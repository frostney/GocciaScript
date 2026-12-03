/**
 * Where a playground run goes: the version's WebAssembly modules in this
 * browser, or the server (ADR 0236, and ADR 0247 for the default).
 *
 *   - A version whose modules are staged runs in the browser by default, when
 *     the browser can run them (WebAssembly with native exnref exceptions and
 *     module workers).
 *   - The visitor's explicit choice, the Run in browser checkbox, is kept in
 *     this browser and wins over the default, in both directions.
 *   - A default browser run whose module does not load runs on the server
 *     instead, and that version stays on the server for the page's life. A
 *     run the visitor explicitly sent to the browser does not move: the
 *     visitor sees the error and the checkbox.
 */

import { browserRunFailureOutcome } from "@/lib/browser-engine";

export type EngineChoice = "browser" | "server";

const STORAGE_KEY = "goccia.playground.engine.v1";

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

/** The engine the visitor last chose with the checkbox, or `null` when they
 *  never chose one (or storage is unavailable): the default applies. */
export function loadEngineChoice(): EngineChoice | null {
  if (typeof window === "undefined") return null;
  try {
    const value = window.localStorage.getItem(STORAGE_KEY);
    return value === "browser" || value === "server" ? value : null;
  } catch {
    return null;
  }
}

export function saveEngineChoice(choice: EngineChoice): void {
  if (typeof window === "undefined") return;
  try {
    window.localStorage.setItem(STORAGE_KEY, choice);
  } catch {}
}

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

/** Whether this browser can run a module at all: the runner needs WebAssembly
 *  with native `exnref` exceptions and a worker. */
export function browserCanRunModules(
  scope: { WebAssembly?: unknown; Worker?: unknown } = globalThis,
): boolean {
  return (
    browserSupportsWasmExceptions(scope) && typeof scope.Worker === "function"
  );
}

/** Whether a run goes to the browser: the version has modules, the browser
 *  can run them, and neither the visitor's choice nor an earlier failure to
 *  load them (`unavailable`, set only for a default run) says otherwise. */
export function runsInBrowser(state: {
  offered: boolean;
  supported: boolean;
  choice: EngineChoice | null;
  unavailable: boolean;
}): boolean {
  if (!state.offered || !state.supported) return false;
  if (state.choice !== null) return state.choice === "browser";
  return !state.unavailable;
}

/** Whether a browser run that rejected with `error` goes to the server
 *  instead: only a default run (no explicit choice) whose module never
 *  started. A run that failed after its module started may have done part
 *  of its work, such as a `fetch`, so it is not repeated. */
export function fallsBackToServer(
  error: unknown,
  choice: EngineChoice | null,
): boolean {
  return choice === null && browserRunFailureOutcome(error) === "loadFailed";
}
