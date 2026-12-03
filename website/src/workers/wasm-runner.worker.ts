/**
 * The playground's browser runner: a dedicated worker that loads a version's
 * WebAssembly module and runs one request at a time on it
 * (`src/lib/wasm-runner.ts`). A run blocks this thread until the module
 * exits, so the page enforces the wall-clock limit by terminating the worker
 * (`src/lib/browser-engine.ts`).
 *
 * Compiled modules, and the ICU data a module reads on its first use of ICU
 * (`src/lib/icu-data.ts`), stay cached by URL for the worker's lifetime;
 * every run instantiates afresh, so a run that trapped leaves the next one
 * unaffected. Each URL carries a prefix of its archive's SHA-256 and is
 * served with long-lived caching, so a new worker gets them from the HTTP
 * cache.
 */

import { createIcuDataLoader, icuDataOption } from "@/lib/icu-data";
import {
  browserSupportsWasmExceptions,
  WASM_EXNREF_MIN_BROWSERS,
} from "@/lib/playground-engine";
import { createModuleCache } from "@/lib/wasm-module-cache";
import { runWasmRequest } from "@/lib/wasm-runner";
import {
  ModuleLoadError,
  type WasmWorkerRequest,
  type WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

const scope = globalThis as unknown as {
  onmessage: ((event: MessageEvent<WasmWorkerRequest>) => void) | null;
  postMessage: (message: WasmWorkerResponse) => void;
};

async function compile(url: string): Promise<WebAssembly.Module> {
  let response = await fetch(url);
  // Retry with `cache: "reload"` on 404 in case an earlier deployment or
  // intermediary cached a 404 under /engines/.
  if (response.status === 404) response = await fetch(url, { cache: "reload" });
  if (!response.ok) {
    throw new ModuleLoadError(
      `loading ${url} failed: HTTP ${response.status}`,
      response.status,
    );
  }
  // Streaming compilation needs exactly the application/wasm type, without
  // parameters; fall back to compiling the bytes when a server sends another.
  try {
    if (
      typeof WebAssembly.compileStreaming === "function" &&
      response.headers.get("content-type")?.trim().toLowerCase() ===
        "application/wasm"
    ) {
      return await WebAssembly.compileStreaming(response);
    }
    return await WebAssembly.compile(await response.arrayBuffer());
  } catch (error) {
    if (
      error instanceof WebAssembly.CompileError &&
      !browserSupportsWasmExceptions()
    ) {
      throw new ModuleLoadError(
        `this browser does not support WebAssembly exception handling (requires ${WASM_EXNREF_MIN_BROWSERS})`,
      );
    }
    throw error;
  }
}

const loadModule = createModuleCache(compile);

const loadIcuData = createIcuDataLoader();

scope.onmessage = async (event) => {
  const message = event.data;
  if (message?.type !== "run") return;
  const { id } = message;
  try {
    const module = await loadModule(message.moduleUrl);
    const { icuDataUrl } = message;
    const body = await runWasmRequest(module, message.request, {
      icuData: icuDataUrl ? icuDataOption(icuDataUrl, loadIcuData) : undefined,
      onHostWait: (waiting) =>
        scope.postMessage({ type: "waiting", id, waiting }),
      onStart: () => scope.postMessage({ type: "started", id }),
      // Passed on as written, so the page keeps what a run printed even when
      // it has to end the run by terminating this worker.
      onOutput: (stream, data) =>
        scope.postMessage({ type: "output", id, stream, data }),
    });
    scope.postMessage({ type: "result", id, body });
  } catch (error) {
    scope.postMessage({
      type: "failed",
      id,
      message: error instanceof Error ? error.message : String(error),
      ...(error instanceof ModuleLoadError && error.status !== undefined
        ? { status: error.status }
        : {}),
    });
  }
};
