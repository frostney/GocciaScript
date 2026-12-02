/**
 * The page's side of the browser runner: hands each run to the worker
 * (`src/workers/wasm-runner.worker.ts`) and enforces the wall-clock limit the
 * API route's kill timer enforces on a native binary, `TIMEOUT_MS` plus
 * `KILL_GRACE_MS` from the moment the module starts. The module's own
 * `--timeout` normally ends a script first; when it does not, the worker is
 * terminated, the run is answered as the API answers a killed process, and
 * the next run starts in a new worker.
 */

import { KILL_GRACE_MS, TIMEOUT_MS } from "@/lib/engine-args";
import { buildResponseBody, type RunnerKind } from "@/lib/runner-protocol";
import type { WasmRunRequest } from "@/lib/wasm-runner";
import type {
  WasmWorkerRequest,
  WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

/** The part of a DOM `Worker` the engine uses, so tests can supply one. */
export type WorkerLike = {
  postMessage(message: WasmWorkerRequest): void;
  terminate(): void;
  onmessage: ((event: MessageEvent<WasmWorkerResponse>) => void) | null;
  onerror: ((event: Event) => void) | null;
};

export const WALL_CLOCK_LIMIT_MS = TIMEOUT_MS + KILL_GRACE_MS;

/** What the API route answers when its kill timer stops a run: the process
 *  was killed, nothing parseable came back, and the output counts as
 *  truncated. The engine answers the same when its limit ends the worker. */
export function wallClockTimeoutBody(
  kind: RunnerKind,
): Record<string, unknown> {
  return buildResponseBody(kind, {}, null, "", "", null, "SIGKILL", true);
}

export class BrowserEngine {
  private worker: WorkerLike | null = null;
  private nextId = 1;
  private busy = false;

  constructor(
    private readonly createWorker: () => WorkerLike,
    private readonly wallClockLimitMs = WALL_CLOCK_LIMIT_MS,
  ) {}

  /** Run one request on the module at `moduleUrl` and resolve with the
   *  response body the API route would send. Rejects when the module cannot
   *  be loaded or the worker fails. One run at a time. */
  run(
    moduleUrl: string,
    request: WasmRunRequest,
  ): Promise<Record<string, unknown>> {
    if (this.busy) {
      return Promise.reject(new Error("a browser run is already in progress"));
    }
    this.busy = true;
    if (!this.worker) this.worker = this.createWorker();
    const worker = this.worker;
    const id = this.nextId++;

    return new Promise<Record<string, unknown>>((resolve, reject) => {
      let timer: ReturnType<typeof setTimeout> | null = null;
      const settle = () => {
        if (timer !== null) clearTimeout(timer);
        worker.onmessage = null;
        worker.onerror = null;
        this.busy = false;
      };
      const discardWorker = () => {
        worker.terminate();
        if (this.worker === worker) this.worker = null;
      };

      worker.onmessage = (event) => {
        const message = event.data;
        if (message.id !== id) return;
        if (message.type === "started") {
          timer = setTimeout(() => {
            settle();
            discardWorker();
            resolve(wallClockTimeoutBody(request.kind));
          }, this.wallClockLimitMs);
          return;
        }
        settle();
        if (message.type === "result") resolve(message.body);
        else reject(new Error(message.message));
      };
      worker.onerror = (event) => {
        settle();
        discardWorker();
        const message =
          "message" in event && typeof event.message === "string"
            ? event.message
            : "the browser engine's worker failed";
        reject(new Error(message));
      };

      worker.postMessage({ type: "run", id, moduleUrl, request });
    });
  }

  /** Stop the worker, e.g. when the page goes away. */
  dispose(): void {
    this.worker?.terminate();
    this.worker = null;
    this.busy = false;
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
