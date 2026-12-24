/**
 * `run` and `runFile` over a host's workers. A run blocks its thread, so each
 * has a worker of its own; a worker that finished a run takes the next one, as
 * starting one costs more than the module's own start.
 */

import {
  type RunOutput,
  resolvePath,
  timeoutOf,
  toRequest,
  toResult,
} from "./run-request";
import type { RunOptions, RunResult, RunSourceOptions } from "./types";
import {
  CELL,
  type Cells,
  type Question,
  type RunMessage,
  type WorkerMessage,
} from "./worker-messages";

/** How long past its time limit a run may take to end by itself: the engine
 *  stops the script at the limit, and then writes out what it left. */
const GRACE_MS = 2000;
/** How long an idle worker is kept. */
const IDLE_MS = 10_000;

export type WorkerHandle = {
  post(message: RunMessage): void;
  /** Hand the worker the answer to its question. */
  answer(bytes: Uint8Array | null, cells: Cells): void;
  /** Whether the worker keeps the process alive. */
  hold(held: boolean): void;
  terminate(): void;
  onMessage: (message: WorkerMessage) => void;
  onError: (error: Error) => void;
};

export type RunnerHost = {
  maxWorkers: number;
  startWorker(): WorkerHandle;
  loadModule(): Promise<WebAssembly.Module>;
  icuUrl: string | null;
  createCells(): Cells | null;
  /** Answers a worker's question, before `signal` aborts. */
  answer(
    question: Question,
    options: RunOptions,
    signal: AbortSignal,
  ): Promise<Uint8Array | null>;
};

const NOTHING: RunOutput = {
  stdout: new Uint8Array(0),
  stderr: new Uint8Array(0),
  truncated: false,
  exitCode: null,
  diff: null,
  note: null,
};

export function createRunner(host: RunnerHost) {
  const idle: { worker: WorkerHandle; end: ReturnType<typeof setTimeout> }[] =
    [];
  const queue: (() => void)[] = [];
  let running = 0;

  const enter = async () => {
    if (running < host.maxWorkers) running++;
    else await new Promise<void>((resolve) => queue.push(resolve));
  };
  const leave = () => {
    const next = queue.shift();
    if (next) next();
    else running--;
  };

  const takeWorker = () => {
    const kept = idle.pop();
    if (!kept) return host.startWorker();
    clearTimeout(kept.end);
    kept.worker.hold(true);
    return kept.worker;
  };
  const keepWorker = (worker: WorkerHandle) => {
    worker.hold(false);
    const entry = {
      worker,
      end: setTimeout(() => {
        idle.splice(idle.indexOf(entry), 1);
        worker.terminate();
      }, IDLE_MS),
    };
    // On Node a timer keeps the process alive too.
    (entry.end as { unref?: () => void }).unref?.();
    idle.push(entry);
  };

  const runOn = (
    worker: WorkerHandle,
    message: RunMessage,
    options: RunOptions,
  ) =>
    new Promise<RunResult>((resolve, reject) => {
      const { signal } = options;
      const { cells } = message;
      const limit = timeoutOf(options) + GRACE_MS;
      const ended = new AbortController();
      let timer: ReturnType<typeof setTimeout> | undefined;
      let aborted = false;

      const finish = (settle: () => void) => {
        clearTimeout(timer);
        signal?.removeEventListener("abort", abort);
        ended.abort();
        settle();
      };
      /** End a run that does not end by itself: its files are lost. */
      const terminate = (reason: string) => {
        worker.terminate();
        const stderr = new TextEncoder().encode(reason);
        finish(() => resolve(toResult({ ...NOTHING, stderr }, aborted)));
      };
      const expire = () =>
        terminate(
          "gocciascript: the script did not stop at its time limit, and its output and files are lost\n",
        );
      const abort = () => {
        aborted = true;
        if (!cells) return terminate("");
        ended.abort();
        Atomics.store(cells, CELL.STOP, 1);
        Atomics.notify(cells, CELL.STOP);
        clearTimeout(timer);
        timer = setTimeout(() => terminate(""), GRACE_MS);
      };

      worker.onError = (error) => {
        worker.terminate();
        finish(() => reject(error));
      };
      worker.onMessage = (event) => {
        if (event.type === "started" || event.type === "waiting") {
          if (aborted) return;
          clearTimeout(timer);
          if (event.type === "started" || !event.waiting)
            timer = setTimeout(expire, limit);
        } else if (event.type === "question") {
          host.answer(event.question, options, ended.signal).then(
            (bytes) => cells && worker.answer(bytes, cells),
            () => cells && worker.answer(null, cells),
          );
        } else if (event.type === "output") {
          const result = toResult(event.output, aborted);
          // An aborted run ends as one at its time limit does, which the
          // engine says; nobody's limit was reached.
          if (aborted)
            result.stderr = result.stderr.replace(
              /file timed out after \d+ms\n?$/,
              "",
            );
          keepWorker(worker);
          finish(() => resolve(result));
        } else {
          worker.terminate();
          finish(() => reject(new Error(event.message)));
        }
      };
      signal?.addEventListener("abort", abort);
      worker.post(message);
    });

  const runFile = async (
    path: string,
    options: RunOptions = {},
  ): Promise<RunResult> => {
    const request = toRequest(path, options);
    const stopped = () => options.signal?.aborted === true;
    if (stopped()) return toResult(NOTHING, true);
    const module = await host.loadModule();
    await enter();
    try {
      if (stopped()) return toResult(NOTHING, true);
      return await runOn(
        takeWorker(),
        { module, request, cells: host.createCells(), icuUrl: host.icuUrl },
        options,
      );
    } finally {
      leave();
    }
  };

  const run = async (
    source: string,
    { path = "script.ts", ...options }: RunSourceOptions = {},
  ): Promise<RunResult> => {
    const at = resolvePath(resolvePath("/", options.cwd ?? "/"), path);
    return await runFile(at, {
      ...options,
      files: { ...options.files, [at]: source },
    });
  };

  return { run, runFile };
}
