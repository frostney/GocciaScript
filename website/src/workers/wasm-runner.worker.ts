/**
 * The playground's browser runner: a dedicated worker that loads a version's
 * WebAssembly module and runs one request at a time on it
 * (`src/lib/wasm-runner.ts`). A run blocks this thread until the module
 * exits, so the page enforces the wall-clock limit by terminating the worker
 * (`src/lib/browser-engine.ts`).
 *
 * Compiled modules stay cached by URL for the worker's lifetime; every run
 * instantiates afresh, so a run that trapped leaves the next one unaffected.
 * Each URL carries a prefix of its archive's SHA-256 and is served with
 * long-lived caching, so a new worker gets the module from the HTTP cache.
 */

import { runWasmRequest } from "@/lib/wasm-runner";
import type {
  WasmWorkerRequest,
  WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

const scope = globalThis as unknown as {
  onmessage: ((event: MessageEvent<WasmWorkerRequest>) => void) | null;
  postMessage: (message: WasmWorkerResponse) => void;
};

const modules = new Map<string, Promise<WebAssembly.Module>>();

async function compile(url: string): Promise<WebAssembly.Module> {
  const response = await fetch(url);
  if (!response.ok) {
    throw new Error(`loading ${url} failed: HTTP ${response.status}`);
  }
  // Streaming compilation needs the application/wasm type; fall back to
  // compiling the bytes when a server sends another.
  if (
    typeof WebAssembly.compileStreaming === "function" &&
    response.headers.get("content-type")?.startsWith("application/wasm")
  ) {
    return await WebAssembly.compileStreaming(response);
  }
  return await WebAssembly.compile(await response.arrayBuffer());
}

function loadModule(url: string): Promise<WebAssembly.Module> {
  let pending = modules.get(url);
  if (!pending) {
    pending = compile(url);
    modules.set(url, pending);
    // A failed load is retried on the next run instead of cached.
    pending.catch(() => modules.delete(url));
  }
  return pending;
}

scope.onmessage = async (event) => {
  const message = event.data;
  if (message?.type !== "run") return;
  const { id } = message;
  try {
    const module = await loadModule(message.moduleUrl);
    const body = await runWasmRequest(module, message.request, {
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
    });
  }
};
