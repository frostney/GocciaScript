/** The pool of workers, with workers that do what the test says. */

import { expect, jest, test } from "bun:test";
import type { RunOutput } from "../src/run-request";
import { createRunner, type WorkerHandle } from "../src/runner";

const output: RunOutput = {
  stdout: new TextEncoder().encode("ran\n"),
  stderr: new Uint8Array(0),
  truncated: false,
  exitCode: 0,
  diff: null,
  note: null,
};

/** A runner whose workers answer unless `silent` says otherwise, and end for
 *  good when they are terminated. */
function pool() {
  const workers: (WorkerHandle & { ended: boolean })[] = [];
  const state = {
    silent: false,
    module: Promise.resolve({} as WebAssembly.Module),
  };
  const runner = createRunner({
    maxWorkers: 1,
    startWorker() {
      const worker = {
        ended: false,
        post() {
          if (!worker.ended && !state.silent)
            queueMicrotask(() => worker.onMessage({ type: "output", output }));
        },
        answer() {},
        hold() {},
        terminate() {
          worker.ended = true;
        },
        onMessage() {},
        onError() {},
      } as WorkerHandle & { ended: boolean };
      workers.push(worker);
      return worker;
    },
    loadModule: () => state.module,
    icu: null,
    createCells: () => null,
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
