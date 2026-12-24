import { afterEach, beforeEach, expect, test } from "bun:test";
import { runSandbox, type SandboxEngine } from "@/lib/sandbox-engine";
import type { SandboxRunRequest } from "@/lib/wasm-worker-protocol";
import { FakeWorker } from "./fake-worker";

// The Sandbox page's runs, on the engine they share, with a scripted worker.

const ENGINE: SandboxEngine = {
  version: "0.21.0",
  module: { url: "/old/GocciaRunner.wasm" },
};
const REQUEST: SandboxRunRequest = {
  kind: "sandbox",
  args: ["task.ts"],
  files: { "task.ts": "1;" },
  allowNet: [],
};
const DEPLOYED = {
  browserEngines: {
    "0.21.0": {
      modules: { loader: "/new/GocciaRunner.wasm", testRunner: "/t.wasm" },
      features: { loader: [], testRunner: [] },
    },
  },
};

const real = { Worker: globalThis.Worker, fetch: globalThis.fetch };
/** Every run posted to a worker, oldest first, with its worker. */
let runs: { worker: FakeWorker; id: number; url: string }[] = [];

beforeEach(() => {
  runs = [];
  globalThis.Worker = class extends FakeWorker {
    override postMessage(message: FakeWorker["posted"][number]): void {
      super.postMessage(message);
      runs.push({ worker: this, id: message.id, url: message.moduleUrl });
    }
  } as unknown as typeof Worker;
});
afterEach(() => {
  Object.assign(globalThis, real);
});

const start = (controller = new AbortController()) => ({
  controller,
  output: runSandbox(ENGINE, REQUEST, controller.signal, () => {}),
});
const succeed = ({ worker, id }: (typeof runs)[number], stdout: string) => {
  worker.reply({ type: "started", id });
  worker.reply({
    type: "result",
    id,
    body: { stdout, stderr: "", exitCode: 0, signal: null },
  });
};
const missing = ({ worker, id }: (typeof runs)[number]) =>
  worker.reply({ type: "failed", id, message: "HTTP 404", status: 404 });

test("a run that another one replaces has no output, and no error", async () => {
  const first = start();
  const second = start();
  expect(await first.output).toBeNull();
  succeed(runs[1], "second\n");
  expect(await second.output).toEqual({
    stdout: "second\n",
    stderr: "",
    exitCode: 0,
  });
});

test("a run that its panel ends while the module loads has no output", async () => {
  const { controller, output } = start();
  controller.abort();
  expect(await output).toBeNull();
});

test("a run goes on with the module of a newer deployment", async () => {
  globalThis.fetch = (async () =>
    Response.json(DEPLOYED)) as unknown as typeof fetch;
  const { output } = start();
  missing(runs[0]);
  while (runs.length < 2) await Bun.sleep(1);
  expect(runs[1].url).toBe("/new/GocciaRunner.wasm");
  succeed(runs[1], "new\n");
  expect((await output)?.stdout).toBe("new\n");
});

test("a run that ends while it looks for a newer deployment does not start again", async () => {
  const lookup = Promise.withResolvers<Response>();
  let asked = false;
  globalThis.fetch = (() => {
    asked = true;
    return lookup.promise;
  }) as unknown as typeof fetch;
  const { controller, output } = start();
  missing(runs[0]);
  while (!asked) await Bun.sleep(1);
  controller.abort();
  lookup.resolve(Response.json(DEPLOYED));
  expect(await output).toBeNull();
  expect(runs).toHaveLength(1);
});
