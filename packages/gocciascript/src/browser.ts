/**
 * `gocciascript` in a browser.
 */

import { createRunner, type WorkerHandle } from "./runner";
import type { RunOptions, RunResult, RunSourceOptions } from "./types";
import {
  browserSupportsWasmExceptions,
  compileResponse,
  WASM_EXNREF_MIN_BROWSERS,
} from "./wasm-capabilities";
import type { WorkerMessage } from "./worker-messages";

/** `url` for a request from anywhere: a bundler may have made it relative to
 *  the page, and the worker is not at the page's address. */
const absolute = (url: URL) => new URL(url.href, globalThis.location.href).href;

let compiled: Promise<WebAssembly.Module> | undefined;

async function compileModule(): Promise<WebAssembly.Module> {
  if (!browserSupportsWasmExceptions())
    throw new Error(`gocciascript needs ${WASM_EXNREF_MIN_BROWSERS}`);
  const url = absolute(new URL("./GocciaRunner.wasm", import.meta.url));
  const response = await fetch(url);
  if (!response.ok)
    throw new Error(`loading ${url} failed: HTTP ${response.status}`);
  return await compileResponse(response);
}

function startWorker(): WorkerHandle {
  const url = URL.createObjectURL(
    new Blob([WORKER_SOURCE], { type: "text/javascript" }),
  );
  const worker = new Worker(url);
  const handle: WorkerHandle = {
    post: (message) => worker.postMessage(message),
    answer: () => {},
    hold: () => {},
    terminate: () => worker.terminate(),
    onMessage: () => {},
    onError: () => {},
  };
  worker.onmessage = ({ data }: MessageEvent<WorkerMessage>) => {
    URL.revokeObjectURL(url);
    handle.onMessage(data);
  };
  worker.onerror = (event) => {
    URL.revokeObjectURL(url);
    handle.onError(
      new Error(`the worker did not start: ${event.message ?? "blocked"}`),
    );
  };
  return handle;
}

const runner = createRunner({
  maxWorkers: Math.max(2, globalThis.navigator?.hardwareConcurrency ?? 2),
  startWorker,
  loadModule() {
    compiled ??= compileModule().catch((error) => {
      compiled = undefined;
      throw error;
    });
    return compiled;
  },
  get icuUrl() {
    return absolute(new URL(ICU_DATA_PATH, import.meta.url));
  },
  createCells: () =>
    globalThis.crossOriginIsolated
      ? new Int32Array(new SharedArrayBuffer(8))
      : null,
  // the worker answers its own questions
  answer: async () => null,
});

/** Runs `source`, a JavaScript or TypeScript module, in a sandbox of its own. */
export const run: (
  source: string,
  options?: RunSourceOptions,
) => Promise<RunResult> = runner.run;

/** Runs the file at `path` among `options.files` in a sandbox of its own. */
export const runFile: (
  path: string,
  options?: RunOptions,
) => Promise<RunResult> = runner.runFile;

export { guidance } from "./guidance";
