/**
 * The page's side of the browser runner: hands each run to the worker
 * (`src/workers/wasm-runner.worker.ts`) and enforces two limits on it.
 *
 *   - Loading: fetching and compiling the module may take as long as it needs
 *     while the worker reports that it gets on. The worker itself ends a
 *     download that brings nothing (`load-module.ts` of the npm package); past
 *     `SILENCE_LIMIT_MS` without a word, as when its own script does not
 *     arrive, the run fails and the worker is replaced.
 *   - Running: the API route's kill timer, `WALL_CLOCK_LIMIT_MS` from the
 *     moment the module starts. The module's own `--timeout` normally ends a
 *     script first; when it does not, the worker is terminated, the run is
 *     answered as the API answers a killed process, keeping what it printed,
 *     and the next run starts in a new worker.
 *
 * While the worker loads a file for the module mid-run (ICU's data, on the
 * first use of ICU), the kill timer stands still, as the module's clock
 * does; the read has a limit of its own (`icu-data.ts` of the npm package).
 */

import { WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import type { BrowserEngineEntry } from "@/lib/vendor-manifest";
import {
  type BrowserModule,
  killedRunBody,
  type WasmRunRequest,
  type WasmWorkerRequest,
  type WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";
import { ICU_DATA_TIMEOUT_MS } from "../../../packages/gocciascript/src/icu-data";
import {
  ModuleNotLoaded,
  STALL_LIMIT_MS,
} from "../../../packages/gocciascript/src/load-module";

/** The part of a DOM `Worker` the engine uses, so tests can supply one. */
export type WorkerLike = {
  postMessage(message: WasmWorkerRequest): void;
  terminate(): void;
  onmessage: ((event: MessageEvent<WasmWorkerResponse>) => void) | null;
  onerror: ((event: Event) => void) | null;
};

/** How long the worker may be silent before its module starts: longer than it
 *  waits for a download, so that its own words reach the visitor. */
export const SILENCE_LIMIT_MS = STALL_LIMIT_MS + 10_000;
/** The same while it reads a file for the module. */
const WAIT_LIMIT_MS = ICU_DATA_TIMEOUT_MS + 10_000;

/** How long the page may wait for the list of the site's engines. */
const LOOKUP_LIMIT_MS = 20_000;

export type BrowserEngineLimits = {
  wallClockMs?: number;
  silenceMs?: number;
  waitMs?: number;
};

/** How a browser run ended, for telemetry: the module ran to its exit
 *  (`ok`, whatever the script did), trapped, was stopped by the page's kill
 *  timer or its output cap (`killed`), never got to run because its module
 *  did not load (`loadFailed`), or the worker failed after the module had
 *  started (`failed`). A run the page stopped has no outcome. */
export type BrowserRunOutcome =
  | "ok"
  | "trap"
  | "killed"
  | "loadFailed"
  | "failed";

/** The page stopped the run in progress, with `stop` or `dispose`. */
export class BrowserEngineStopped extends Error {
  constructor() {
    super("the browser engine was stopped");
    this.name = "BrowserEngineStopped";
  }
}

/** A run rejected before or after its module started; `started` says which,
 *  so a caller can tell a load failure from a worker failure mid-run. */
export class BrowserRunError extends Error {
  constructor(
    readonly cause: Error,
    readonly started: boolean,
  ) {
    super(cause.message);
    this.name = "BrowserRunError";
  }
}

export function browserRunOutcome(
  body: Record<string, unknown>,
): BrowserRunOutcome {
  if (body.signal === "SIGKILL") return "killed";
  // Only a trap ends a run with neither an exit code nor a signal.
  if (body.exitCode === null) return "trap";
  return "ok";
}

/** The outcome of a run that rejected: `failed` once its module had
 *  started, `loadFailed` before, and none for a run the page stopped. */
export function browserRunFailureOutcome(
  error: unknown,
): BrowserRunOutcome | null {
  if (error instanceof BrowserEngineStopped) return null;
  return error instanceof BrowserRunError && error.started
    ? "failed"
    : "loadFailed";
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

/** What a caller hears of a run while it goes on. */
export type RunHooks = {
  /** The module is loaded. */
  onStarted?: () => void;
  /** The run waits for a file: one its script asked for at `url`, or ICU's
   *  data. It gets null when the run goes on. */
  onWait?: (file: { url?: string } | null) => void;
};

export class BrowserEngine {
  private worker: WorkerLike | null = null;
  private nextId = 1;
  private busy = false;
  private cancelPending: (() => void) | null = null;
  private readonly wallClockMs: number;
  private readonly silenceMs: number;
  private readonly waitMs: number;

  constructor(
    private readonly createWorker: () => WorkerLike,
    limits: BrowserEngineLimits = {},
  ) {
    this.wallClockMs = limits.wallClockMs ?? WALL_CLOCK_LIMIT_MS;
    this.silenceMs = limits.silenceMs ?? SILENCE_LIMIT_MS;
    this.waitMs = limits.waitMs ?? WAIT_LIMIT_MS;
  }

  /** Run one request on the module at `moduleUrl` and resolve with the
   *  response body the API route would send; `onStarted` fires once the
   *  module is loaded and running. Rejects with a `BrowserRunError` when the
   *  worker cannot be created, the module cannot be loaded, or the worker
   *  fails, its `cause` a `ModuleNotLoaded` for a module the server did not
   *  deliver; and with `BrowserEngineStopped` when the engine is
   *  disposed. One run at a time. */
  run(
    module: string | BrowserModule,
    request: WasmRunRequest,
    hooks: RunHooks = {},
  ): Promise<Record<string, unknown>> {
    const { url: moduleUrl, icuDataUrl } =
      typeof module === "string" ? { url: module } : module;
    if (this.busy) {
      return Promise.reject(new Error("a browser run is already in progress"));
    }
    let worker: WorkerLike;
    try {
      worker = this.worker ?? this.createWorker();
    } catch (error) {
      return Promise.reject(
        new BrowserRunError(
          error instanceof Error ? error : new Error(String(error)),
          false,
        ),
      );
    }
    this.worker = worker;
    this.busy = true;
    const id = this.nextId++;

    return new Promise<Record<string, unknown>>((resolve, reject) => {
      const stdout: Uint8Array[] = [];
      const stderr: Uint8Array[] = [];
      let runTimer: ReturnType<typeof setTimeout> | null = null;
      let waitTimer: ReturnType<typeof setTimeout> | null = null;
      let started = false;
      // What is left of the kill timer, and when it last started counting
      let runLeftMs = this.wallClockMs;
      let runSince = 0;
      const startRunTimer = () => {
        runSince = Date.now();
        runTimer = setTimeout(() => {
          settle();
          discardWorker();
          resolve(killedRunBody(request, concat(stdout), concat(stderr)));
        }, runLeftMs);
      };
      const settle = () => {
        if (loadTimer !== null) clearTimeout(loadTimer);
        if (runTimer !== null) clearTimeout(runTimer);
        if (waitTimer !== null) clearTimeout(waitTimer);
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
        reject(new BrowserRunError(error, started));
      };

      let loadTimer: ReturnType<typeof setTimeout> | null = null;
      const expectWord = () => {
        if (loadTimer !== null) clearTimeout(loadTimer);
        loadTimer = setTimeout(
          () => fail(new Error("the engine's code did not load")),
          this.silenceMs,
        );
      };
      expectWord();
      this.cancelPending = () => {
        settle();
        discardWorker();
        reject(new BrowserEngineStopped());
      };

      worker.onmessage = (event) => {
        const message = event.data;
        if (message.id !== id) return;
        switch (message.type) {
          case "loading":
            expectWord();
            return;
          case "started":
            started = true;
            if (loadTimer !== null) clearTimeout(loadTimer);
            hooks.onStarted?.();
            startRunTimer();
            return;
          case "waiting":
            if (!started) return;
            hooks.onWait?.(message.waiting ? { url: message.url } : null);
            if (message.waiting && runTimer !== null) {
              clearTimeout(runTimer);
              runTimer = null;
              runLeftMs = Math.max(0, runLeftMs - (Date.now() - runSince));
              waitTimer = setTimeout(
                () =>
                  fail(
                    new Error(
                      message.url
                        ? `${new URL(message.url).host} did not answer`
                        : "the browser engine's data did not load",
                    ),
                  ),
                this.waitMs,
              );
            } else if (!message.waiting && runTimer === null) {
              if (waitTimer !== null) clearTimeout(waitTimer);
              waitTimer = null;
              startRunTimer();
            }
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
            // Before `started` the worker was loading the module.
            reject(
              new BrowserRunError(
                started
                  ? new Error(message.message)
                  : new ModuleNotLoaded(message.message, message.status),
                started,
              ),
            );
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

      worker.postMessage({
        type: "run",
        id,
        moduleUrl,
        ...(icuDataUrl ? { icuDataUrl } : {}),
        request,
      });
    });
  }

  /** Stop a run in progress, which rejects. An idle worker stays, with the
   *  module it compiled. */
  stop(): void {
    this.cancelPending?.();
  }

  /** Stop the worker, e.g. when the page goes away; a run in progress
   *  rejects. */
  dispose(): void {
    this.stop();
    this.worker?.terminate();
    this.worker = null;
  }
}

/** The module that took the place of the one at `goneUrl`, which the site no
 *  longer has (HTTP 404): a page opened before a redeploy holds the old
 *  deployment's URLs, whose digests the new one does not serve. Without one,
 *  the error says what the visitor can do. */
export async function moduleAfterRedeploy<
  Module extends string | BrowserModule,
>(goneUrl: string, currentModule: () => Promise<Module | null>) {
  const current = await currentModule().catch(() => null);
  if (!current)
    throw new Error(
      "a newer engine was deployed; reload the page to run it in the browser",
    );
  if ((typeof current === "string" ? current : current.url) === goneUrl)
    throw new Error("this version's browser engine is missing from the site");
  return current;
}

/** Run `request` on the module at `moduleUrl`, and once more on the module
 *  `currentModuleUrl` names when the first is gone (`moduleAfterRedeploy`). */
export async function runWithRedeployRetry(
  engine: Pick<BrowserEngine, "run">,
  module: string | BrowserModule,
  request: WasmRunRequest,
  options: RunHooks & {
    currentModuleUrl: () => Promise<string | BrowserModule | null>;
  },
): Promise<Record<string, unknown>> {
  const { currentModuleUrl: _, ...hooks } = options;
  const moduleUrl = typeof module === "string" ? module : module.url;
  try {
    return await engine.run(module, request, hooks);
  } catch (error) {
    const gone =
      error instanceof BrowserRunError &&
      error.cause instanceof ModuleNotLoaded &&
      error.cause.status === 404;
    if (!gone) throw error;
    const current = await moduleAfterRedeploy(
      moduleUrl,
      options.currentModuleUrl,
    ).catch((error) => {
      throw new BrowserRunError(error, false);
    });
    return await engine.run(current, request, hooks);
  }
}

/** The browser engine this deployment serves for `version`, read from
 *  `/api/versions`, or `null`. */
export async function fetchDeployedBrowserEngine(
  version: string,
): Promise<BrowserEngineEntry | null> {
  const response = await fetch("/api/versions", {
    cache: "no-store",
    signal: AbortSignal.timeout(LOOKUP_LIMIT_MS),
  });
  if (!response.ok) return null;
  const data = (await response.json()) as {
    browserEngines?: Record<string, BrowserEngineEntry>;
  };
  const entry = data.browserEngines?.[version];
  return typeof entry?.modules?.loader === "string" &&
    typeof entry.modules.testRunner === "string"
    ? entry
    : null;
}

/** Where this deployment has the engine for `version`, or `null`. */
export async function fetchDeployedBrowserModule(
  version: string,
): Promise<BrowserModule | null> {
  const deployed = await fetchDeployedBrowserEngine(version);
  return (
    deployed && {
      url: deployed.modules.loader,
      icuDataUrl: deployed.modules.icuData,
    }
  );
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
