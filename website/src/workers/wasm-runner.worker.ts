/**
 * The playground's browser runner: a dedicated worker that loads a version's
 * WebAssembly module and runs one request at a time on it
 * (`src/lib/wasm-runner.ts`). A run blocks this thread until the module
 * exits, so the page enforces the wall-clock limit by terminating the worker
 * (`src/lib/browser-engine.ts`).
 *
 * Compiled modules, and the ICU data a module reads on its first use of ICU
 * (`icu-data.ts` of the npm package), stay cached by URL for the worker's lifetime;
 * every run instantiates afresh, so a run that trapped leaves the next one
 * unaffected. Each URL carries a prefix of its archive's SHA-256 and is
 * served with long-lived caching, so a new worker gets them from the HTTP
 * cache.
 */

import { createModuleCache } from "@/lib/wasm-module-cache";
import { runWasmRequest } from "@/lib/wasm-runner";
import type {
  WasmWorkerRequest,
  WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";
import {
  createIcuDataLoader,
  icuDataOption,
} from "../../../packages/gocciascript/src/icu-data";
import {
  loadModule as load,
  ModuleNotLoaded,
} from "../../../packages/gocciascript/src/load-module";
import {
  browserSupportsWasmExceptions,
  WASM_EXNREF_MIN_BROWSERS,
} from "../../../packages/gocciascript/src/wasm-capabilities";

const scope = globalThis as unknown as {
  onmessage: ((event: MessageEvent<WasmWorkerRequest>) => void) | null;
  postMessage: (message: WasmWorkerResponse) => void;
};

/** The run that waits for the module: the page gives it one at a time. */
let loadingId = 0;

async function compile(url: string): Promise<WebAssembly.Module> {
  const onProgress = () =>
    scope.postMessage({ type: "loading", id: loadingId });
  try {
    return await load(url, { onProgress }).catch((error) => {
      if (!(error instanceof ModuleNotLoaded && error.status === 404))
        throw error;
      // An earlier deployment or an intermediary may have cached the 404.
      return load(url, { onProgress, cache: "reload" });
    });
  } catch (error) {
    if (
      error instanceof ModuleNotLoaded &&
      error.cause instanceof WebAssembly.CompileError &&
      !browserSupportsWasmExceptions()
    ) {
      throw new Error(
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
  loadingId = id;
  scope.postMessage({ type: "loading", id });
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
      ...(error instanceof ModuleNotLoaded && error.status !== undefined
        ? { status: error.status }
        : {}),
    });
  }
};
