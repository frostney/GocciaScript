/**
 * The runner of a page: the module and ICU's data come over HTTP, and each run
 * has a Web Worker. The package's own entry (`browser.ts`) and the website,
 * which serves the modules of several versions, say where they are.
 */

import { once } from "./once";
import { createRunner, type WorkerHandle } from "./runner";
import {
  browserSupportsWasmExceptions,
  compileResponse,
  WASM_EXNREF_MIN_BROWSERS,
} from "./wasm-capabilities";
import type { IcuFile, WorkerMessage } from "./worker-messages";

/** The module's address did not answer with a module. */
export class ModuleNotLoaded extends Error {
  constructor(
    url: string,
    readonly status: number,
  ) {
    super(`loading ${url} failed: HTTP ${status}`);
    this.name = "ModuleNotLoaded";
  }
}

export function createBrowserRunner(page: {
  /** Absolute, as the worker has no address of its own. */
  moduleUrl(): string;
  icu(): IcuFile | null;
  /** Starts `worker.browser.ts`. */
  createWorker(): Worker;
}) {
  /** The compiled module, which the page's runs share. */
  const loadModule = once(async () => {
    if (!browserSupportsWasmExceptions())
      throw new Error(`gocciascript needs ${WASM_EXNREF_MIN_BROWSERS}`);
    const url = page.moduleUrl();
    const response = await fetch(url);
    if (!response.ok) throw new ModuleNotLoaded(url, response.status);
    return await compileResponse(response);
  });

  const startWorker = (): WorkerHandle => {
    const worker = page.createWorker();
    const handle: WorkerHandle = {
      post: (message) => worker.postMessage(message),
      answer: () => {},
      hold: () => {},
      terminate: () => worker.terminate(),
      onMessage: () => {},
      onError: () => {},
    };
    worker.onmessage = ({ data }: MessageEvent<WorkerMessage>) =>
      handle.onMessage(data);
    worker.onerror = (event) =>
      handle.onError(
        new Error(`the worker failed: ${event.message ?? "it was blocked"}`),
      );
    return handle;
  };

  const { run, runFile } = createRunner({
    maxWorkers: Math.max(2, globalThis.navigator?.hardwareConcurrency ?? 2),
    startWorker,
    loadModule,
    get icu() {
      return page.icu();
    },
    createCells: () =>
      globalThis.crossOriginIsolated
        ? new Int32Array(new SharedArrayBuffer(8))
        : null,
    // the worker answers its own questions
    answer: async () => null,
  });
  return { run, runFile, loadModule };
}
