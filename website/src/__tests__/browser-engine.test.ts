import { describe, expect, test } from "bun:test";
import {
  BrowserEngine,
  type WorkerLike,
  wallClockTimeoutBody,
} from "@/lib/browser-engine";
import type {
  WasmWorkerRequest,
  WasmWorkerResponse,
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
}

const REQUEST = {
  kind: "execute" as const,
  code: "1",
  options: { asi: false, compatVar: false, compatFunction: false },
  features: undefined,
};

function engineWith(workers: FakeWorker[], limitMs = 50) {
  return new BrowserEngine(() => {
    const worker = new FakeWorker();
    workers.push(worker);
    return worker;
  }, limitMs);
}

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

  test("ends a run past the wall-clock limit as the API's kill timer does", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 30);
    const pending = engine.run("/m.wasm", { ...REQUEST, kind: "test" });
    workers[0].reply({ type: "started", id: workers[0].posted[0].id });
    const body = await pending;
    expect(body).toEqual(wallClockTimeoutBody("test"));
    expect(body).toMatchObject({
      ok: false,
      exitCode: null,
      signal: "SIGKILL",
      truncated: true,
    });
    expect(workers[0].terminated).toBe(true);

    // The next run gets a new worker.
    const next = engine.run("/m.wasm", REQUEST);
    expect(workers).toHaveLength(2);
    const id = workers[1].posted[0].id;
    workers[1].reply({ type: "started", id });
    workers[1].reply({ type: "result", id, body: { ok: true } });
    expect(await next).toEqual({ ok: true });
  });

  test("the limit starts when the module starts, not while it loads", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 30);
    const pending = engine.run("/m.wasm", REQUEST);
    const id = workers[0].posted[0].id;
    await new Promise((resolve) => setTimeout(resolve, 60));
    workers[0].reply({ type: "started", id });
    workers[0].reply({ type: "result", id, body: { ok: true } });
    expect(await pending).toEqual({ ok: true });
    expect(workers[0].terminated).toBe(false);
  });

  test("rejects when the module cannot be loaded, keeping the worker", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const pending = engine.run("/missing.wasm", REQUEST);
    workers[0].reply({
      type: "failed",
      id: workers[0].posted[0].id,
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
    void engine.run("/m.wasm", REQUEST);
    expect(workers).toHaveLength(2);
  });

  test("refuses a second run while one is in progress", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    void engine.run("/m.wasm", REQUEST);
    await expect(engine.run("/m.wasm", REQUEST)).rejects.toThrow(
      "already in progress",
    );
  });
});
