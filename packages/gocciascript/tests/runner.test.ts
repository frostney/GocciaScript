/** The pool of workers, with workers that do what the test says. */

import { expect, test } from "bun:test";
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
  const state = { silent: false };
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
    loadModule: async () => ({}) as WebAssembly.Module,
    icuUrl: null,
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

test("a worker that never says a word ends with its run's time", async () => {
  const { run, state } = pool();
  state.silent = true;
  const { exitCode, stderr } = await run("1;", { timeoutMs: 1 });
  expect(exitCode).toBe(1);
  expect(stderr).toContain("did not stop at its time limit");
});
