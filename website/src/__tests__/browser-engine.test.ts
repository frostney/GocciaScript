import { describe, expect, test } from "bun:test";
import {
  BrowserEngine,
  browserRunOutcome,
  type WorkerLike,
} from "@/lib/browser-engine";
import {
  killedRunBody,
  type WasmWorkerRequest,
  type WasmWorkerResponse,
} from "@/lib/wasm-worker-protocol";

/** A worker whose replies the test scripts. */
class FakeWorker implements WorkerLike {
  onmessage: ((event: MessageEvent<WasmWorkerResponse>) => void) | null = null;
  onerror: ((event: Event) => void) | null = null;
  posted: WasmWorkerRequest[] = [];
  terminated = false;

  postMessage(message: WasmWorkerRequest): void {
    this.posted.push(message);
  }

  terminate(): void {
    this.terminated = true;
  }

  reply(message: WasmWorkerResponse): void {
    this.onmessage?.({ data: message } as MessageEvent<WasmWorkerResponse>);
  }

  /** The id of the last run posted to this worker. */
  get id(): number {
    return this.posted[this.posted.length - 1].id;
  }
}

const REQUEST = {
  kind: "execute" as const,
  code: "1",
  options: { asi: false, compatVar: false, compatFunction: false },
  features: undefined,
};

function engineWith(workers: FakeWorker[], wallClockMs = 50, loadMs = 1_000) {
  return new BrowserEngine(
    () => {
      const worker = new FakeWorker();
      workers.push(worker);
      return worker;
    },
    { wallClockMs, loadMs },
  );
}

const encode = (text: string) => new TextEncoder().encode(text);

describe("BrowserEngine", () => {
  test("resolves with the worker's response body and reuses the worker", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    for (const value of [1, 2]) {
      const pending = engine.run("/engines/x/GocciaRunner.wasm", REQUEST);
      const worker = workers[0];
      const { id, moduleUrl, request } = worker.posted[value - 1];
      expect(moduleUrl).toBe("/engines/x/GocciaRunner.wasm");
      expect(request).toEqual(REQUEST);
      worker.reply({ type: "started", id });
      worker.reply({ type: "result", id, body: { ok: true, value } });
      expect(await pending).toEqual({ ok: true, value });
    }
    expect(workers).toHaveLength(1);
    expect(workers[0].terminated).toBe(false);
  });

  test("ignores messages for another run", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const pending = engine.run("/m.wasm", REQUEST);
    const worker = workers[0];
    worker.reply({ type: "started", id: worker.id });
    worker.reply({ type: "result", id: worker.id + 1, body: { stale: true } });
    worker.reply({ type: "failed", id: worker.id - 1, message: "stale" });
    worker.reply({ type: "result", id: worker.id, body: { ok: true } });
    expect(await pending).toEqual({ ok: true });
  });

  test("ends a run past the wall-clock limit as the API's kill timer does, keeping its output", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 30);
    const request = { ...REQUEST, code: "while (true) {}" };
    const pending = engine.run("/m.wasm", request);
    const worker = workers[0];
    worker.reply({ type: "started", id: worker.id });
    worker.reply({
      type: "output",
      id: worker.id,
      stream: "stderr",
      data: encode("warn"),
    });
    worker.reply({
      type: "output",
      id: worker.id,
      stream: "stderr",
      data: encode("ing\n"),
    });
    worker.reply({
      type: "output",
      id: worker.id + 1,
      stream: "stderr",
      data: encode("not this run"),
    });
    const body = await pending;
    expect(body).toEqual(killedRunBody(request, "", "warning\n"));
    expect(body).toMatchObject({
      ok: false,
      exitCode: null,
      signal: "SIGKILL",
      truncated: true,
      stderr: "warning\n",
    });
    expect(browserRunOutcome(body)).toBe("killed");
    expect(worker.terminated).toBe(true);

    // The next run gets a new worker.
    const next = engine.run("/m.wasm", REQUEST);
    expect(workers).toHaveLength(2);
    workers[1].reply({ type: "started", id: workers[1].id });
    workers[1].reply({ type: "result", id: workers[1].id, body: { ok: true } });
    expect(await next).toEqual({ ok: true });
  });

  test("the run limit starts when the module starts, not while it loads", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 30);
    const pending = engine.run("/m.wasm", REQUEST);
    const worker = workers[0];
    await new Promise((resolve) => setTimeout(resolve, 60));
    worker.reply({ type: "started", id: worker.id });
    worker.reply({ type: "result", id: worker.id, body: { ok: true } });
    expect(await pending).toEqual({ ok: true });
    expect(worker.terminated).toBe(false);
  });

  test("a module that does not load in time fails the run and replaces the worker", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 30, 40);
    const pending = engine.run("/slow.wasm", REQUEST);
    await expect(pending).rejects.toThrow("did not load within");
    expect(workers[0].terminated).toBe(true);
    engine.run("/slow.wasm", REQUEST).catch(() => {});
    expect(workers).toHaveLength(2);
  });

  test("rejects when the module cannot be loaded, keeping the worker", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const pending = engine.run("/missing.wasm", REQUEST);
    workers[0].reply({
      type: "failed",
      id: workers[0].id,
      message: "loading /missing.wasm failed: HTTP 404",
    });
    await expect(pending).rejects.toThrow("HTTP 404");
    expect(workers[0].terminated).toBe(false);
  });

  test("a worker error rejects and replaces the worker", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const pending = engine.run("/m.wasm", REQUEST);
    workers[0].onerror?.(new Event("error"));
    await expect(pending).rejects.toThrow("worker failed");
    expect(workers[0].terminated).toBe(true);
    engine.run("/m.wasm", REQUEST).catch(() => {});
    expect(workers).toHaveLength(2);
  });

  test("a worker that cannot be created rejects without wedging the engine", async () => {
    let attempts = 0;
    const engine = new BrowserEngine(() => {
      attempts++;
      if (attempts === 1) throw new Error("workers are blocked");
      return new FakeWorker();
    });
    await expect(engine.run("/m.wasm", REQUEST)).rejects.toThrow(
      "workers are blocked",
    );
    engine.run("/m.wasm", REQUEST).catch(() => {});
    expect(attempts).toBe(2);
  });

  test("dispose rejects the run in progress and frees the engine", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const pending = engine.run("/m.wasm", REQUEST);
    engine.dispose();
    await expect(pending).rejects.toThrow("stopped");
    expect(workers[0].terminated).toBe(true);
    engine.run("/m.wasm", REQUEST).catch(() => {});
    expect(workers).toHaveLength(2);
  });

  test("refuses a second run while one is in progress", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    engine.run("/m.wasm", REQUEST).catch(() => {});
    await expect(engine.run("/m.wasm", REQUEST)).rejects.toThrow(
      "already in progress",
    );
  });
});

describe("browserRunOutcome", () => {
  test("names how a run ended", () => {
    expect(browserRunOutcome({ exitCode: 0, signal: null })).toBe("ok");
    expect(browserRunOutcome({ exitCode: 1, signal: null })).toBe("ok");
    expect(browserRunOutcome({ exitCode: null, signal: "SIGKILL" })).toBe(
      "killed",
    );
    expect(browserRunOutcome({ exitCode: null, signal: null })).toBe("trap");
  });
});

describe("killedRunBody", () => {
  test("reads a report from partial stdout where the API would", () => {
    const report = JSON.stringify({ ok: true, output: ["a"] });
    expect(killedRunBody(REQUEST, report, "")).toMatchObject({
      ok: true,
      output: "a",
      signal: "SIGKILL",
      truncated: true,
    });
  });

  test("hides a test run's private paths", () => {
    const body = killedRunBody(
      { ...REQUEST, kind: "test" },
      "",
      "at /tmp/goccia-playground/inline-test.js:1",
    );
    expect(body.stderr).toBe("at <inline-test.js>:1");
  });
});
