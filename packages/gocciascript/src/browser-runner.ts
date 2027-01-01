/**
 * The runner of a page: the module and ICU's data come over HTTP, and each run
 * has a Web Worker. The package's own entry (`browser.ts`) and the website,
 * which serves the modules of several versions, say where they are.
 */

import { loadModule as load } from "./load-module";
import { once } from "./once";
import { createRunner, type Place, type WorkerHandle } from "./runner";
import {
  browserSupportsWasmExceptions,
  browserSuspendsWasm,
  SUSPENDING_BROWSERS,
  WASM_EXNREF_MIN_BROWSERS,
} from "./wasm-capabilities";
import type { IcuFile, WorkerMessage } from "./worker-messages";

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
    return await load(page.moduleUrl());
  });

  const startWorker = (): WorkerHandle => {
    const worker = page.createWorker();
    const handle: WorkerHandle = {
      post: (message) => worker.postMessage(message),
      answer: (answer) => worker.postMessage(answer),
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

  /** A page has no asynchronous context, so this is known until a function
   *  first waits. */
  let around: Place | undefined;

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
    // the worker loads ICU's data and performs the script's requests itself
    answer: async () => null,
    inContext:
      (place, call) =>
      (...args) => {
        const before = around;
        around = place;
        try {
          call(...args);
        } finally {
          around = before;
        }
      },
    placeAround: () => around,
    checkFunctions() {
      if (!browserSuspendsWasm())
        throw new Error(
          `gocciascript needs ${SUSPENDING_BROWSERS} for the options functions and modules`,
        );
    },
  });
  return { run, runFile, loadModule };
}
