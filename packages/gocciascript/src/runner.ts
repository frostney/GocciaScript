/**
 * `run` and `runFile` over a host's workers. A run blocks its thread, so each
 * has a worker of its own; a worker that finished a run takes the next one, as
 * starting one costs more than the module's own start.
 */

import { createHostCaller, hostFunctionsOf } from "./host-functions";
import {
  GRACE_MS,
  type RunOutput,
  type RunRequest,
  resolvePath,
  timeoutOf,
  toRequest,
  toResult,
} from "./run-request";
import type {
  HostFunction,
  RunOptions,
  RunResult,
  RunSourceOptions,
} from "./types";
import { toBytes } from "./value-copy";
import {
  type Answer,
  CELL,
  type Cells,
  type IcuFile,
  type Question,
  type RunMessage,
  type WorkerMessage,
} from "./worker-messages";

/** How long a worker may take to start the module: a page may have to load the
 *  worker's script, which is no time of the run's. */
const START_LIMIT_MS = 30_000;
/** How long the messages that wait have to arrive once a run is out of time. */
const LAST_LOOK_MS = 50;
const TOO_LATE =
  "gocciascript: the script did not stop at its time limit, and its output and files are lost\n";
/** The device's answer for a call that is not made. */
const LATE = toBytes("l");
/** How long an idle worker is kept. */
const IDLE_MS = 10_000;

export type WorkerHandle = {
  post(message: RunMessage): void;
  /** Hand the worker the answer to a question. */
  answer(answer: Answer, cells: Cells | null): void;
  /** Whether the worker keeps the process alive. */
  hold(held: boolean): void;
  terminate(): void;
  onMessage: (message: WorkerMessage) => void;
  onError: (error: Error) => void;
};

/** A run's place among those that go at once. While a run waits for a function
 *  that starts another run, which would wait for a place, it lends its own: two
 *  runs that wait for each other would never end. */
export type Place = {
  /** The run whose function started this one. */
  around: Place | undefined;
  /** Whose place this is, when it is lent. */
  from: Place | null;
  lentTo: Place | null;
  over: boolean;
};

export type RunnerHost = {
  maxWorkers: number;
  startWorker(): WorkerHandle;
  loadModule(): Promise<WebAssembly.Module>;
  icu: IcuFile | null;
  createCells(): Cells | null;
  /** `call`, which then runs in the asynchronous context this is called in,
   *  and with `place` as the one around it. */
  inContext<Args extends unknown[]>(
    place: Place,
    call: (...args: Args) => void,
  ): (...args: Args) => void;
  /** The place of the run whose function is running, where that is known. */
  placeAround(): Place | undefined;
  /** Throws where a script cannot get functions. */
  checkFunctions(): void;
  /** Answers a worker's question, before `signal` aborts. */
  answer(
    question: Exclude<Question, { about: "call" }>,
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
  value: null,
  refusal: null,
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
  const queue: { around?: Place; go: (place: Place) => void }[] = [];
  let running = 0;

  /** `place`, or the nearest one around it whose run goes on. */
  const stillThere = (place: Place | undefined): Place | undefined => {
    while (place?.over) place = place.around;
    return place;
  };
  const placeFrom = (from: Place | null, around: Place | undefined): Place => {
    const place = {
      around: stillThere(around),
      from,
      lentTo: null,
      over: false,
    };
    if (from) from.lentTo = place;
    return place;
  };
  /** Gives a place to the first run that waits for it, and says whether there
   *  is one: a lent place goes to runs its owner's functions started. */
  const hand = (from: Place | null): boolean => {
    const next = queue.findIndex(
      ({ around }) => !from || stillThere(around) === from,
    );
    if (next < 0) return false;
    const [{ around, go }] = queue.splice(next, 1);
    go(placeFrom(from, around));
    return true;
  };
  /** Take a place among the running, or `null` once `signal` aborts. */
  const enter = async (
    around: Place | undefined,
    signal: AbortSignal | undefined,
  ): Promise<Place | null> => {
    if (signal?.aborted) return null;
    if (running < host.maxWorkers) {
      running++;
      return placeFrom(null, around);
    }
    const lender = stillThere(around);
    if (lender && !lender.lentTo) return placeFrom(lender, around);
    return await new Promise((resolve) => {
      const waiting = {
        around,
        go(place: Place) {
          signal?.removeEventListener("abort", giveUp);
          resolve(place);
        },
      };
      const giveUp = () => {
        queue.splice(queue.indexOf(waiting), 1);
        resolve(null);
      };
      signal?.addEventListener("abort", giveUp, { once: true });
      queue.push(waiting);
    });
  };
  const leave = (place: Place) => {
    const { from, lentTo } = place;
    place.over = true;
    if (lentTo) {
      // the run it was lent to keeps it
      lentTo.from = from;
      if (from) from.lentTo = lentTo;
    } else if (from) from.lentTo = null;
    else if (!hand(null)) running--;
    // Runs that this one's functions started may have the place around it.
    const around = stillThere(place.around);
    if (around && !around.lentTo) hand(around);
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
    place: Place,
    functions: HostFunction[],
    options: RunOptions,
  ) =>
    new Promise<RunResult>((resolve, reject) => {
      const { signal } = options;
      const { cells } = message;
      const caller = createHostCaller(functions);
      const call = host.inContext(place, caller.call);
      const limit = timeoutOf(options) + GRACE_MS;
      const ended = new AbortController();
      let timer: ReturnType<typeof setTimeout> | undefined;
      let aborted = false;
      let over = false;

      const finish = (settle: () => void) => {
        // What a worker posted before it was terminated can still arrive.
        worker.onMessage = () => {};
        over = true;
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
      /** Where a function kept this thread past the limit, the worker's result
       *  waits behind this timer: take what is there first. */
      const expire = (reason: string) => {
        timer = setTimeout(terminate, LAST_LOOK_MS, reason);
      };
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
        timer = setTimeout(expire, GRACE_MS, "");
      };

      worker.onError = fail;
      worker.onMessage = (event) => {
        if (event.type === "started" || event.type === "waiting") {
          if (aborted) return;
          clearTimeout(timer);
          if (event.type === "started" || !event.waiting)
            timer = setTimeout(expire, limit, TOO_LATE);
        } else if (event.type === "question") {
          const { id, question } = event;
          const answer = (bytes: Uint8Array | null) => {
            // the worker may have another run by now
            if (!over) worker.answer({ id, bytes }, cells);
          };
          if (question.about === "call" && aborted) answer(LATE);
          else if (question.about === "call")
            call(id, question.request, answer);
          else
            host
              .answer(question, message.request, ended.signal)
              .then(answer, () => answer(null));
        } else if (event.type === "taken") {
          caller.taken(event.id);
        } else if (event.type === "output" && event.output.refusal !== null) {
          const { refusal } = event.output;
          keepWorker(worker);
          finish(() => reject(new TypeError(refusal)));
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
    const around = host.placeAround();
    const request = toRequest(path, options);
    const { functions } = hostFunctionsOf(options);
    if (functions.length > 0) host.checkFunctions();
    if (options.signal?.aborted) return toResult(NOTHING, true);
    const module = await orAborted(host.loadModule(), options.signal);
    const place = module && (await enter(around, options.signal));
    if (!place) return toResult(NOTHING, true);
    try {
      // it can have come between the wait for the place and here
      if (options.signal?.aborted) return toResult(NOTHING, true);
      return await runOn(
        takeWorker(),
        { module, request, cells: host.createCells(), icu: host.icu },
        place,
        functions,
        options,
      );
    } finally {
      leave(place);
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
