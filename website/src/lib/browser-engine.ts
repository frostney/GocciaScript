/**
 * The page's side of the browser runner: hands each run to the worker
 * (`src/workers/wasm-runner.worker.ts`) and enforces two limits on it.
 *
 *   - Loading: fetching and compiling a module of tens of megabytes may take
 *     a while, but not for ever; past `LOAD_LIMIT_MS` the run fails with a
 *     clear error and the worker is replaced.
 *   - Running: the API route's kill timer, `WALL_CLOCK_LIMIT_MS` from the
 *     moment the module starts. The module's own `--timeout` normally ends a
 *     script first; when it does not, the worker is terminated, the run is
 *     answered as the API answers a killed process, keeping what it printed,
 *     and the next run starts in a new worker.
 */

import { WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import {
  killedRunBody,
  type WasmRunRequest,
  type WasmWorkerRequest,
  type WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

/** The part of a DOM `Worker` the engine uses, so tests can supply one. */
export type WorkerLike = {
  postMessage(message: WasmWorkerRequest): void;
  terminate(): void;
  onmessage: ((event: MessageEvent<WasmWorkerResponse>) => void) | null;
  onerror: ((event: Event) => void) | null;
};

/** How long a run may spend fetching and compiling its module. */
export const LOAD_LIMIT_MS = 120_000;

export type BrowserEngineLimits = {
  wallClockMs?: number;
  loadMs?: number;
};

/** How a browser run ended, for telemetry: the module ran to its exit
 *  (`ok`, whatever the script did), trapped, was stopped by the page or
 *  its output cap (`killed`), or never got to run (`loadFailed`). */
export type BrowserRunOutcome = "ok" | "trap" | "killed" | "loadFailed";

export function browserRunOutcome(
  body: Record<string, unknown>,
): BrowserRunOutcome {
  if (body.signal === "SIGKILL") return "killed";
  // Only a trap ends a run with neither an exit code nor a signal.
  if (body.exitCode === null) return "trap";
  return "ok";
}

function concat(chunks: Uint8Array[]): string {
  const total = chunks.reduce((sum, chunk) => sum + chunk.length, 0);
  const out = new Uint8Array(total);
  let offset = 0;
  for (const chunk of chunks) {
    out.set(chunk, offset);
    offset += chunk.length;
  }
  return new TextDecoder().decode(out);
}

export class BrowserEngine {
  private worker: WorkerLike | null = null;
  private nextId = 1;
  private busy = false;
  private cancelPending: ((error: Error) => void) | null = null;
  private readonly wallClockMs: number;
  private readonly loadMs: number;

  constructor(
    private readonly createWorker: () => WorkerLike,
    limits: BrowserEngineLimits = {},
  ) {
    this.wallClockMs = limits.wallClockMs ?? WALL_CLOCK_LIMIT_MS;
    this.loadMs = limits.loadMs ?? LOAD_LIMIT_MS;
  }

  /** Run one request on the module at `moduleUrl` and resolve with the
   *  response body the API route would send. Rejects when the worker cannot
   *  be created, the module cannot be loaded in time, the worker fails, or
   *  the engine is disposed. One run at a time. */
  run(
    moduleUrl: string,
    request: WasmRunRequest,
  ): Promise<Record<string, unknown>> {
    if (this.busy) {
      return Promise.reject(new Error("a browser run is already in progress"));
    }
    let worker: WorkerLike;
    try {
      worker = this.worker ?? this.createWorker();
    } catch (error) {
      return Promise.reject(
        error instanceof Error ? error : new Error(String(error)),
      );
    }
    this.worker = worker;
    this.busy = true;
    const id = this.nextId++;

    return new Promise<Record<string, unknown>>((resolve, reject) => {
      const stdout: Uint8Array[] = [];
      const stderr: Uint8Array[] = [];
      let runTimer: ReturnType<typeof setTimeout> | null = null;
      const settle = () => {
        clearTimeout(loadTimer);
        if (runTimer !== null) clearTimeout(runTimer);
        worker.onmessage = null;
        worker.onerror = null;
        this.busy = false;
        this.cancelPending = null;
      };
      const discardWorker = () => {
        worker.terminate();
        if (this.worker === worker) this.worker = null;
      };
      const fail = (error: Error) => {
        settle();
        discardWorker();
        reject(error);
      };

      const loadTimer = setTimeout(
        () =>
          fail(
            new Error(
              `the WebAssembly module did not load within ${Math.round(this.loadMs / 1000)} s`,
            ),
          ),
        this.loadMs,
      );
      this.cancelPending = fail;

      worker.onmessage = (event) => {
        const message = event.data;
        if (message.id !== id) return;
        switch (message.type) {
          case "started":
            clearTimeout(loadTimer);
            runTimer = setTimeout(() => {
              settle();
              discardWorker();
              resolve(killedRunBody(request, concat(stdout), concat(stderr)));
            }, this.wallClockMs);
            return;
          case "output":
            (message.stream === "stdout" ? stdout : stderr).push(message.data);
            return;
          case "result":
            settle();
            resolve(message.body);
            return;
          case "failed":
            settle();
            reject(new Error(message.message));
            return;
        }
      };
      worker.onerror = (event) => {
        fail(
          new Error(
            "message" in event && typeof event.message === "string"
              ? event.message
              : "the browser engine's worker failed",
          ),
        );
      };

      worker.postMessage({ type: "run", id, moduleUrl, request });
    });
  }

  /** Stop the worker, e.g. when the page goes away; a run in progress
   *  rejects. */
  dispose(): void {
    const cancel = this.cancelPending;
    if (cancel) {
      cancel(new Error("the browser engine was stopped"));
      return;
    }
    this.worker?.terminate();
    this.worker = null;
  }
}

/** The worker the playground runs modules in. The `new Worker(new URL(…,
 *  import.meta.url))` form is what lets the bundler emit the worker. */
export function createWasmRunnerWorker(): WorkerLike {
  const worker = new Worker(
    new URL("../workers/wasm-runner.worker.ts", import.meta.url),
    { type: "module" },
  );
  return worker as unknown as WorkerLike;
}
