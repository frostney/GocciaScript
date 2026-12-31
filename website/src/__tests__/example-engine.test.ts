import { afterEach, beforeEach, expect, jest, test } from "bun:test";
import { executeOn } from "@/lib/example-engine";
import type { SandboxEngine } from "@/lib/sandbox-engine";
import type { SandboxRunRequest } from "@/lib/wasm-worker-protocol";
import { FakeWorker } from "./fake-worker";

// How the Examples page runs commands: in turns, with a limit that leaves
// downloads out. The worker is scripted.

const ENGINE: SandboxEngine = {
  version: "0.23.0",
  module: { url: "/GocciaRunner.wasm" },
  testModule: { url: "/GocciaTestRunner.wasm" },
};
const REQUEST: SandboxRunRequest = {
  kind: "sandbox",
  args: ["a.ts"],
  files: { "a.ts": "1;" },
  allowNet: ["esm.sh"],
  hasFreeDownloads: true,
};

const realWorker = globalThis.Worker;
/** Every run a worker was given, oldest first. */
let runs: { worker: FakeWorker; id: number }[] = [];

beforeEach(() => {
  runs = [];
  jest.useFakeTimers();
  globalThis.Worker = class extends FakeWorker {
    override postMessage(message: FakeWorker["posted"][number]): void {
      super.postMessage(message);
      runs.push({ worker: this, id: message.id });
    }
  } as unknown as typeof Worker;
});
afterEach(() => {
  jest.useRealTimers();
  globalThis.Worker = realWorker;
});

/** Lets all that is ready to go on do so. */
const settle = async () => {
  for (let turn = 0; turn < 20; turn++) await Promise.resolve();
};
const start = (request = REQUEST) => {
  const controller = new AbortController();
  const said: unknown[] = [];
  const execute = executeOn(ENGINE, controller.signal, {
    onTurn: (isMine) => said.push(isMine ? "my turn" : "queued"),
    onStarted: () => said.push("started"),
    onWait: (file) => said.push(file),
  });
  return { said, controller, output: execute(request) };
};
const end = ({ worker, id }: (typeof runs)[number], stdout: string) =>
  worker.reply({
    type: "result",
    id,
    body: { stdout, stderr: "", exitCode: 0, signal: null, files: {} },
  });

test("a second example waits until the first has ended", async () => {
  const first = start();
  const second = start();
  await settle();
  expect(runs).toHaveLength(1);
  expect(second.said).toEqual(["queued"]);

  runs[0].worker.reply({ type: "started", id: runs[0].id });
  end(runs[0], "first\n");
  expect((await first.output)?.stdout).toBe("first\n");
  expect(first.said).toEqual(["started"]);
  await settle();
  expect(runs).toHaveLength(2);
  expect(second.said).toEqual(["queued", "my turn"]);
  end(runs[1], "second\n");
  expect((await second.output)?.stdout).toBe("second\n");
});

test("an example that is stopped lets the next one run", async () => {
  const first = start();
  const second = start();
  await settle();
  first.controller.abort();
  expect(await first.output).toBeNull();
  await settle();
  end(runs[1], "second\n");
  expect((await second.output)?.stdout).toBe("second\n");
});

test("a run ends after 30 seconds, without the time of its downloads", async () => {
  const { said, output } = start();
  await settle();
  const [{ worker, id }] = runs;
  worker.reply({ type: "started", id });
  jest.advanceTimersByTime(20_000);
  const url = "https://esm.sh/yaml";
  worker.reply({ type: "waiting", id, waiting: true, url });
  jest.advanceTimersByTime(25_000);
  worker.reply({ type: "waiting", id, waiting: false });
  worker.reply({ type: "waiting", id, waiting: true });
  jest.advanceTimersByTime(25_000);
  worker.reply({ type: "waiting", id, waiting: false });
  jest.advanceTimersByTime(9_000);
  expect(worker.terminated).toBeFalse();
  jest.advanceTimersByTime(1_000);
  expect(worker.terminated).toBeTrue();
  expect(await output).toEqual({
    stdout: "",
    stderr: "This page stopped the run after 30 s.\n",
    exitCode: 1,
    isStopped: true,
  });
  expect(said).toEqual(["started", { url }, null, { url: undefined }, null]);
});

test("a run that prints too much says so", async () => {
  const { output } = start({ ...REQUEST, outputLimit: 1024 * 1024 });
  await settle();
  const [{ worker, id }] = runs;
  worker.reply({
    type: "result",
    id,
    body: {
      stdout: "a",
      stderr: "",
      exitCode: null,
      signal: "SIGKILL",
      files: {},
    },
  });
  expect(await output).toEqual({
    stdout: "a",
    stderr: "This page stopped the run because it printed more than 1024 KB.\n",
    exitCode: 1,
    files: {},
    isStopped: true,
  });
});

test("tests run on GocciaTestRunner's module, also after a new deployment", async () => {
  const realFetch = globalThis.fetch;
  const modules = { loader: "/new/runner.wasm", testRunner: "/new/tests.wasm" };
  globalThis.fetch = (async () =>
    Response.json({
      browserEngines: { [ENGINE.version]: { modules } },
    })) as unknown as typeof fetch;
  try {
    const { output } = start({ ...REQUEST, program: "GocciaTestRunner" });
    await settle();
    const [{ worker, id }] = runs;
    worker.reply({ type: "failed", id, message: "HTTP 404", status: 404 });
    for (let turn = 0; runs.length < 2 && turn < 50; turn++) await settle();
    end(runs[1], "passed\n");
    expect((await output)?.stdout).toBe("passed\n");
    // The worker is the one of the tests before.
    const urls = worker.posted.slice(-2).map(({ moduleUrl }) => moduleUrl);
    expect(urls).toEqual(["/GocciaTestRunner.wasm", "/new/tests.wasm"]);
  } finally {
    globalThis.fetch = realFetch;
  }
});
