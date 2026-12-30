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
const start = (controller = new AbortController()) => {
  const said: unknown[] = [];
  const execute = executeOn(ENGINE, controller.signal, {
    onTurn: (isMine) => said.push(isMine ? "my turn" : "queued"),
    onStarted: () => said.push("started"),
    onWait: (file) => said.push(file),
  });
  return { said, controller, output: execute(REQUEST) };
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
  const result = await output;
  expect(result?.stderr).toBe("This page stopped the run after 30 s.\n");
  expect(result?.files).toBeUndefined();
  expect(said).toEqual(["started", { url }, null, { url: undefined }, null]);
});

test("a run that prints too much says so", async () => {
  const { output } = start();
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
  expect((await output)?.stderr).toBe(
    "This page stopped the run because it printed more than 256 KB.\n",
  );
});
