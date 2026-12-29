/** The pool of workers, with workers that do what the test says. */

import { expect, jest, test } from "bun:test";
import type { RunOutput } from "../src/run-request";
import { createRunner, type Place, type WorkerHandle } from "../src/runner";
import { encodeValue, toBytes } from "../src/value-copy";
import type { Answer, Cells } from "../src/worker-messages";

const output: RunOutput = {
  stdout: new TextEncoder().encode("ran\n"),
  stderr: new Uint8Array(0),
  truncated: false,
  exitCode: 0,
  diff: null,
  note: null,
  value: null,
  refusal: null,
};

/** A runner whose workers answer unless `silent` says otherwise, and end for
 *  good when they are terminated. */
function pool(maxWorkers = 1, cells: Cells | null = null) {
  const workers: (WorkerHandle & { ended: boolean; answers: Answer[] })[] = [];
  const state = {
    silent: false,
    refuses: false,
    module: Promise.resolve({} as WebAssembly.Module),
    /** The place of the run whose function was called last. */
    place: undefined as Place | undefined,
  };
  const runner = createRunner({
    maxWorkers,
    startWorker() {
      const worker = {
        ended: false,
        answers: [] as Answer[],
        post() {
          if (!worker.ended && !state.silent)
            queueMicrotask(() => worker.onMessage({ type: "output", output }));
        },
        answer: (answer: Answer) => void worker.answers.push(answer),
        hold() {},
        terminate() {
          worker.ended = true;
        },
        onMessage() {},
        onError() {},
      } as WorkerHandle & { ended: boolean; answers: Answer[] };
      workers.push(worker);
      return worker;
    },
    loadModule: () => state.module,
    icu: null,
    createCells: () => cells,
    inContext:
      (place, call) =>
      (...args) => {
        state.place = place;
        call(...args);
      },
    placeAround: () => state.place,
    checkFunctions() {
      if (state.refuses) throw new Error("no functions here");
    },
    answer: async () => null,
  });
  return { ...runner, workers, state };
}

test("a worker takes the next run", async () => {
  const { run, workers } = pool();
  for (const _ of [1, 2, 3]) expect((await run("1;")).stdout).toBe("ran\n");
  expect(workers.length).toBe(1);
});

test("an answer after the run was stopped does not bring its worker back", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const controller = new AbortController();
  const stopped = run("1;", { signal: controller.signal });
  await Bun.sleep(1);
  controller.abort();
  expect((await stopped).aborted).toBe(true);
  workers[0].onMessage({ type: "output", output });
  state.silent = false;
  expect((await run("1;")).stdout).toBe("ran\n");
  expect(workers.map(({ ended }) => ended)).toEqual([true, false]);
});

test("a worker that dies while idle is not used again", async () => {
  const { run, workers } = pool();
  await run("1;");
  workers[0].onError(new Error("died"));
  expect((await run("1;")).stdout).toBe("ran\n");
  expect(workers.length).toBe(2);
});

test("a run that does not stop ends soon after its time", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const running = run("1;", { timeoutMs: 1 });
  await Bun.sleep(1);
  workers[0].onMessage({ type: "started" });
  const { exitCode, stderr } = await running;
  expect(exitCode).toBe(1);
  expect(stderr).toContain("did not stop at its time limit");
});

test("a time limit is one the host can set a timer for", async () => {
  const { run } = pool();
  const longest = 2 ** 31 - 1 - 2000;
  expect((await run("1;", { timeoutMs: longest })).stdout).toBe("ran\n");
  for (const timeoutMs of [longest + 1, 2 ** 31, Number.MAX_SAFE_INTEGER])
    await expect(run("1;", { timeoutMs })).rejects.toThrow(
      new TypeError(`timeoutMs must be at most ${longest}`),
    );
});

/** Starts a run of 1 ms on a worker that says nothing, and lets `ms` pass. */
async function unstarted(ms: number) {
  const { run, workers, state } = pool();
  state.silent = true;
  jest.useFakeTimers();
  try {
    const running = run("1;", { timeoutMs: 1 });
    while (workers.length === 0) await Promise.resolve();
    await Promise.resolve();
    jest.advanceTimersByTime(ms);
    return { running, worker: workers[0] };
  } finally {
    jest.useRealTimers();
  }
}

test("the time a worker needs to start is not the run's", async () => {
  const { running, worker } = await unstarted(20_000);
  worker.onMessage({ type: "output", output });
  expect((await running).stdout).toBe("ran\n");
});

test("a worker that never starts fails its run", async () => {
  const { running, worker } = await unstarted(30_000);
  await expect(running).rejects.toThrow("the worker did not start in 30 s");
  expect(worker.ended).toBe(true);
});

test("a run that is stopped does not wait for the module", async () => {
  const { run, workers, state } = pool();
  state.module = new Promise(() => {});
  const { aborted } = await run("1;", { signal: AbortSignal.timeout(1) });
  expect(aborted).toBe(true);
  expect(workers).toEqual([]);
});

const call = (id: number) =>
  ({
    type: "question",
    id,
    question: { about: "call", request: toBytes("c0:0:1000:a0:") },
  }) as const;

test("a worker's call is answered, and not once its run is over", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  let settle = (_: string) => {};
  const later = () =>
    new Promise<string>((resolve) => {
      settle = resolve;
    });
  const running = run("later();", { functions: { later } });
  await Bun.sleep(1);
  const [worker] = workers;
  worker.onMessage(call(1));
  expect(worker.answers.map(({ id }) => id)).toEqual([1]);
  worker.onMessage({ type: "output", output });
  await running;
  const next = run("1;");
  await Bun.sleep(1);
  settle("for the first run");
  await Bun.sleep(1);
  expect(worker.answers.length).toBe(1);
  worker.onMessage({ type: "output", output });
  expect((await next).stdout).toBe("ran\n");
  expect(workers.length).toBe(1);
});

test("the script's value is the result's", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const running = run("6 * 7;");
  await Bun.sleep(1);
  const value = toBytes(encodeValue({ n: 42 }, 999));
  workers[0].onMessage({ type: "output", output: { ...output, value } });
  expect((await running).value).toEqual({ n: 42 });
});

test("a function the engine refuses fails the run, and not its worker", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const running = run("1;", { functions: { print() {} } });
  await Bun.sleep(1);
  workers[0].onMessage({
    type: "output",
    output: { ...output, refusal: "functions: no" },
  });
  await expect(running).rejects.toThrow(new TypeError("functions: no"));
  expect(workers[0].ended).toBe(false);
});

test("a host that cannot give functions refuses them alone", async () => {
  const { run, state } = pool();
  state.refuses = true;
  await expect(run("1;", { functions: { say() {} } })).rejects.toThrow(
    "no functions here",
  );
  expect((await run("1;")).stdout).toBe("ran\n");
});

test("a function that blocks the host past the limit does not lose the result", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const running = run("1;", { timeoutMs: 1 });
  while (workers.length === 0) await Bun.sleep(0);
  jest.useFakeTimers();
  try {
    workers[0].onMessage({ type: "started" });
    jest.advanceTimersByTime(2001);
    workers[0].onMessage({ type: "output", output });
  } finally {
    jest.useRealTimers();
  }
  expect((await running).stdout).toBe("ran\n");
});

test("a run lends its place to the runs its functions start, one at a time", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const end = (index: number) =>
    workers[index].onMessage({ type: "output", output });
  const inner: Promise<unknown>[] = [];
  const start = () => void inner.push(run("inner"));
  const outer = run("outer", { functions: { start } });
  const other = run("other");
  await Bun.sleep(1);
  expect(workers.length).toBe(1);
  workers[0].onMessage(call(1));
  workers[0].onMessage(call(2));
  state.place = undefined;
  await Bun.sleep(1);
  expect(workers.length).toBe(2);
  end(1);
  await inner[0];
  await Bun.sleep(1);
  // the second inner run has the first one's worker, and `other` still waits
  end(0);
  await outer;
  await Bun.sleep(1);
  expect(workers.length).toBe(2);
  end(1);
  await inner[1];
  await Bun.sleep(1);
  end(1);
  await other;
  // no place is left in use
  state.silent = false;
  expect((await run("1;")).stdout).toBe("ran\n");
  expect(workers.length).toBe(2);
});

test("a run that waits behind others can still be stopped", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const first = run("1;");
  await Bun.sleep(1);
  const waiting = await run("2;", { signal: AbortSignal.timeout(1) });
  expect(waiting.aborted).toBe(true);
  workers[0].onMessage({ type: "output", output });
  await first;
  state.silent = false;
  expect((await run("3;")).stdout).toBe("ran\n");
  expect(workers.length).toBe(1);
});

test("a run waits for the place around the run that started it, once that ended", async () => {
  const { run, workers, state } = pool();
  state.silent = true;
  const end = async (index: number) => {
    workers[index].onMessage({ type: "output", output });
    await Bun.sleep(1);
  };
  const last: Promise<unknown>[] = [];
  const functions = {
    middle: () => void run("middle", { functions: { start } }),
  };
  const start = () => void last.push(run("last"));
  const outer = run("outer", { functions });
  await Bun.sleep(1);
  workers[0].onMessage(call(1));
  await Bun.sleep(1);
  workers[1].onMessage(call(1));
  workers[1].onMessage(call(2));
  await Bun.sleep(1);
  // the first of them has the middle run's place, and the second waits
  expect(workers.length).toBe(3);
  await end(1);
  await end(2);
  await last[0];
  // the outer run, which waits for both, did not have to end first
  await end(2);
  await last[1];
  await end(0);
  await outer;
});

test("a run that is stopped as it gets its place does not start", async () => {
  const { runFile, workers } = pool();
  const controller = new AbortController();
  const { signal } = controller;
  const first = runFile("/a.js").then(() => controller.abort());
  const second = runFile("/b.js", { signal });
  await first;
  expect((await second).aborted).toBe(true);
  expect(workers.length).toBe(1);
  // and wherever else between its call and its start
  for (let ticks = 0; ticks < 8; ticks++) {
    const controller = new AbortController();
    const { runFile, workers, state } = pool();
    state.silent = true;
    const running = runFile("/a.js", { signal: controller.signal });
    for (let tick = 0; tick < ticks; tick++) await null;
    controller.abort();
    expect((await running).aborted).toBe(true);
    expect(workers.every(({ ended }) => ended)).toBe(true);
  }
});

test("a function is not called once its run was stopped", async () => {
  const { run, workers, state } = pool(1, new Int32Array(2));
  state.silent = true;
  let calls = 0;
  const controller = new AbortController();
  const running = run("count();", {
    signal: controller.signal,
    functions: { count: () => ++calls },
  });
  await Bun.sleep(1);
  workers[0].onMessage(call(1));
  controller.abort();
  workers[0].onMessage(call(2));
  expect(calls).toBe(1);
  expect(workers[0].answers.at(-1)).toEqual({ id: 2, bytes: toBytes("l") });
  workers[0].onMessage({ type: "output", output });
  expect((await running).aborted).toBe(true);
});

test("a function that blocks the host after an abort does not lose the result", async () => {
  const { run, workers, state } = pool(1, new Int32Array(2));
  state.silent = true;
  const controller = new AbortController();
  const running = run("1;", { signal: controller.signal });
  while (workers.length === 0) await Bun.sleep(0);
  jest.useFakeTimers();
  try {
    workers[0].onMessage({ type: "started" });
    controller.abort();
    jest.advanceTimersByTime(2001);
    workers[0].onMessage({ type: "output", output });
  } finally {
    jest.useRealTimers();
  }
  expect((await running).stdout).toBe("ran\n");
});
