/**
 * `run` and `runFile` over a host's workers. A run blocks its thread, so each
 * has a worker of its own; a worker that finished a run takes the next one, as
 * starting one costs more than the module's own start.
 */

import {
  type RunOutput,
  type RunRequest,
  resolvePath,
  timeoutOf,
  toRequest,
  toResult,
} from "./run-request";
import type { RunOptions, RunResult, RunSourceOptions } from "./types";
import {
  CELL,
  type Cells,
  type IcuFile,
  type Question,
  type RunMessage,
  type WorkerMessage,
} from "./worker-messages";

/** How long past its time limit a run may take to end by itself: the engine
 *  stops the script at the limit, and then writes out what it left. */
const GRACE_MS = 2000;
/** How long a worker may take to start the module: a page may have to load the
 *  worker's script, which is no time of the run's. */
const START_LIMIT_MS = 30_000;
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
  icu: IcuFile | null;
  createCells(): Cells | null;
  /** Answers a worker's question, before `signal` aborts. */
  answer(
    question: Question,
    request: RunRequest,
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

/** What `loading` gives, or `null` as soon as `signal` aborts. */
async function orAborted<T>(
  loading: Promise<T>,
  signal: AbortSignal | undefined,
): Promise<T | null> {
  if (!signal) return await loading;
  let giveUp = () => {};
  const aborted = new Promise<null>((resolve) => {
    giveUp = () => resolve(null);
    signal.addEventListener("abort", giveUp);
  });
  try {
    return await Promise.race([loading, aborted]);
  } finally {
    signal.removeEventListener("abort", giveUp);
  }
}

export function createRunner(host: RunnerHost) {
  const idle: { worker: WorkerHandle; end: ReturnType<typeof setTimeout> }[] =
    [];
  const queue: (() => void)[] = [];
  let running = 0;

  /** Take a place among the running, or `false` once `signal` aborts. */
  const enter = async (signal: AbortSignal | undefined): Promise<boolean> => {
    if (signal?.aborted) return false;
    if (running < host.maxWorkers) {
      running++;
      return true;
    }
    return await new Promise<boolean>((resolve) => {
      const go = () => {
        signal?.removeEventListener("abort", giveUp);
        resolve(true);
      };
      const giveUp = () => {
        queue.splice(queue.indexOf(go), 1);
        resolve(false);
      };
      signal?.addEventListener("abort", giveUp, { once: true });
      queue.push(go);
    });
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
    const end = () => {
      clearTimeout(entry.end);
      idle.splice(idle.indexOf(entry), 1);
      worker.terminate();
    };
    const entry = { worker, end: setTimeout(end, IDLE_MS) };
    worker.onError = end;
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
        // What a worker posted before it was terminated can still arrive.
        worker.onMessage = () => {};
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
      const fail = (error: Error) => {
        worker.terminate();
        finish(() => reject(error));
      };
      const abort = () => {
        aborted = true;
        if (!cells) return terminate("");
        ended.abort();
        Atomics.store(cells, CELL.STOP, 1);
        Atomics.notify(cells, CELL.STOP);
        clearTimeout(timer);
        timer = setTimeout(() => terminate(""), GRACE_MS);
      };

      worker.onError = fail;
      worker.onMessage = (event) => {
        if (event.type === "started" || event.type === "waiting") {
          if (aborted) return;
          clearTimeout(timer);
          if (event.type === "started" || !event.waiting)
            timer = setTimeout(expire, limit);
        } else if (event.type === "question") {
          host.answer(event.question, message.request, ended.signal).then(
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
          fail(new Error(event.message));
        }
      };
      signal?.addEventListener("abort", abort);
      timer = setTimeout(
        () =>
          fail(
            new Error(`the worker did not start in ${START_LIMIT_MS / 1000} s`),
          ),
        START_LIMIT_MS,
      );
      worker.post(message);
    });

  const runFile = async (
    path: string,
    options: RunOptions = {},
  ): Promise<RunResult> => {
    const request = toRequest(path, options);
    if (options.signal?.aborted) return toResult(NOTHING, true);
    const module = await orAborted(host.loadModule(), options.signal);
    if (!module || !(await enter(options.signal)))
      return toResult(NOTHING, true);
    try {
      return await runOn(
        takeWorker(),
        { module, request, cells: host.createCells(), icu: host.icu },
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
