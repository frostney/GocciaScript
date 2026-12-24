import { afterEach, describe, expect, test } from "bun:test";
import {
  BrowserEngine,
  BrowserEngineStopped,
  BrowserRunError,
  browserRunFailureOutcome,
  browserRunOutcome,
  fetchDeployedBrowserEngine,
  runWithRedeployRetry,
  type WorkerLike,
} from "@/lib/browser-engine";
import {
  killedRunBody,
  ModuleLoadError,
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

  test("stop ends a run in progress, and keeps a worker that has none", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const first = engine.run("/m.wasm", REQUEST);
    workers[0].reply({ type: "started", id: workers[0].id });
    workers[0].reply({ type: "result", id: workers[0].id, body: { ok: true } });
    await first;
    engine.stop();
    const second = engine.run("/m.wasm", REQUEST);
    expect(workers).toHaveLength(1);
    engine.stop();
    await expect(second).rejects.toBeInstanceOf(BrowserEngineStopped);
    expect(workers[0].terminated).toBe(true);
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
      status: 404,
    });
    const error = await pending.catch((e) => e);
    expect(error).toBeInstanceOf(BrowserRunError);
    expect(error.started).toBe(false);
    expect(error.cause).toBeInstanceOf(ModuleLoadError);
    expect(error.cause.status).toBe(404);
    expect(error.message).toContain("HTTP 404");
    expect(workers[0].terminated).toBe(false);
  });

  test("tells a failure after the module started from a load failure", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    let started = 0;
    const pending = engine.run("/m.wasm", REQUEST, {
      onStarted: () => started++,
    });
    workers[0].reply({ type: "started", id: workers[0].id });
    expect(started).toBe(1);
    workers[0].reply({ type: "failed", id: workers[0].id, message: "boom" });
    const error = await pending.catch((e) => e);
    expect(error).toBeInstanceOf(BrowserRunError);
    expect(error.started).toBe(true);
    expect(error.cause).not.toBeInstanceOf(ModuleLoadError);

    const crashed = engine.run("/m.wasm", REQUEST);
    workers[0].reply({ type: "started", id: workers[0].id });
    workers[0].onerror?.(new Event("error"));
    expect((await crashed.catch((e) => e)).started).toBe(true);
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
    await expect(pending).rejects.toBeInstanceOf(BrowserEngineStopped);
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

describe("browserRunFailureOutcome", () => {
  test("names a rejected run by whether its module had started", () => {
    expect(
      browserRunFailureOutcome(new BrowserRunError(new Error("x"), false)),
    ).toBe("loadFailed");
    expect(
      browserRunFailureOutcome(new BrowserRunError(new Error("x"), true)),
    ).toBe("failed");
    expect(browserRunFailureOutcome(new BrowserEngineStopped())).toBeNull();
    expect(browserRunFailureOutcome(new Error("other"))).toBe("loadFailed");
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

describe("ICU's data for a browser run", () => {
  test("the kill timer stands still while the worker loads data", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 100, 1_000);
    const pending = engine.run("/m.wasm", REQUEST);
    const worker = workers[0];
    const { id } = worker;
    worker.reply({ type: "started", id });
    await Bun.sleep(40);
    worker.reply({ type: "waiting", id, waiting: true });
    await Bun.sleep(300);
    worker.reply({ type: "waiting", id, waiting: false });
    await Bun.sleep(30);
    worker.reply({ type: "result", id, body: { ok: true } });
    expect(await pending).toEqual({ ok: true });
    expect(worker.terminated).toBe(false);
  });

  test("the kill timer goes on after the wait and ends a run that overruns it", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 100, 1_000);
    const pending = engine.run("/m.wasm", REQUEST);
    const worker = workers[0];
    const { id } = worker;
    worker.reply({ type: "started", id });
    worker.reply({ type: "waiting", id, waiting: true });
    await Bun.sleep(150);
    worker.reply({ type: "waiting", id, waiting: false });
    expect(await pending).toEqual(killedRunBody(REQUEST, "", ""));
    expect(worker.terminated).toBe(true);
  });

  test("a wait past the loading limit fails the run", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers, 100, 200);
    const pending = engine.run("/m.wasm", REQUEST);
    const worker = workers[0];
    worker.reply({ type: "started", id: worker.id });
    worker.reply({ type: "waiting", id: worker.id, waiting: true });
    const error = await pending.catch((e) => e);
    expect(error).toBeInstanceOf(BrowserRunError);
    expect(error.message).toContain("did not load within");
    expect(worker.terminated).toBe(true);
  });

  test("goes to the worker with the module, and only when the version has it", async () => {
    const workers: FakeWorker[] = [];
    const engine = engineWith(workers);
    const runs = [
      {
        url: "/engines/x/GocciaRunner.wasm",
        icuDataUrl: "/engines/x/icu/icudt79l.dat",
      },
      "/engines/x/GocciaRunner.wasm",
    ];
    for (const module of runs) {
      const pending = engine.run(module, REQUEST);
      const worker = workers[0];
      worker.reply({ type: "started", id: worker.id });
      worker.reply({ type: "result", id: worker.id, body: { ok: true } });
      await pending;
    }
    const [withData, without] = workers[0].posted;
    expect(withData.moduleUrl).toBe("/engines/x/GocciaRunner.wasm");
    expect(withData.icuDataUrl).toBe("/engines/x/icu/icudt79l.dat");
    expect("icuDataUrl" in without).toBe(false);
  });

  test("a run after a redeploy takes the new deployment's data with its module", async () => {
    const runs: unknown[] = [];
    const engine = {
      run: (module: unknown) => {
        runs.push(module);
        return runs.length === 1
          ? Promise.reject(
              new BrowserRunError(new ModuleLoadError("HTTP 404", 404), false),
            )
          : Promise.resolve({ ok: true });
      },
    };
    await runWithRedeployRetry(
      engine,
      { url: "/engines/n/old/R.wasm", icuDataUrl: "/engines/n/old/icu/d.dat" },
      REQUEST,
      {
        currentModuleUrl: async () => ({
          url: "/engines/n/new/R.wasm",
          icuDataUrl: "/engines/n/new/icu/d.dat",
        }),
      },
    );
    expect(runs[1]).toEqual({
      url: "/engines/n/new/R.wasm",
      icuDataUrl: "/engines/n/new/icu/d.dat",
    });
  });
});

describe("runWithRedeployRetry", () => {
  const gone = () =>
    Promise.reject(
      new BrowserRunError(new ModuleLoadError("HTTP 404", 404), false),
    );

  test("runs once more on the module the deployment serves now", async () => {
    const urls: string[] = [];
    const engine = {
      run: (url: string) => {
        urls.push(url);
        return url === "/engines/nightly/old/GocciaRunner.wasm"
          ? gone()
          : Promise.resolve({ ok: true });
      },
    };
    const body = await runWithRedeployRetry(
      engine,
      "/engines/nightly/old/GocciaRunner.wasm",
      REQUEST,
      {
        currentModuleUrl: async () => "/engines/nightly/new/GocciaRunner.wasm",
      },
    );
    expect(body).toEqual({ ok: true });
    expect(urls).toEqual([
      "/engines/nightly/old/GocciaRunner.wasm",
      "/engines/nightly/new/GocciaRunner.wasm",
    ]);
  });

  test("asks for a reload when the deployment serves no module for the version", async () => {
    const error = await runWithRedeployRetry(
      { run: gone },
      "/same.wasm",
      REQUEST,
      { currentModuleUrl: async () => null },
    ).catch((e) => e);
    expect(error).toBeInstanceOf(BrowserRunError);
    expect(error.message).toContain("reload the page");
  });

  test("says the module is missing when the deployment still names it", async () => {
    const error = await runWithRedeployRetry(
      { run: gone },
      "/same.wasm",
      REQUEST,
      { currentModuleUrl: async () => "/same.wasm" },
    ).catch((e) => e);
    expect(error).toBeInstanceOf(BrowserRunError);
    expect(error.message).toContain("missing from the site");
  });

  test("passes any other failure through without asking again", async () => {
    let asked = 0;
    const failure = new BrowserRunError(new Error("boom"), true);
    const error = await runWithRedeployRetry(
      { run: () => Promise.reject(failure) },
      "/m.wasm",
      REQUEST,
      {
        currentModuleUrl: async () => {
          asked++;
          return "/other.wasm";
        },
      },
    ).catch((e) => e);
    expect(error).toBe(failure);
    expect(asked).toBe(0);
  });
});

describe("fetchDeployedBrowserEngine", () => {
  const realFetch = globalThis.fetch;
  afterEach(() => {
    globalThis.fetch = realFetch;
  });

  test("reads the version's engine from /api/versions", async () => {
    const entry = {
      modules: { loader: "/a.wasm", testRunner: "/b.wasm" },
      features: { loader: [], testRunner: [] },
    };
    let requested = "";
    globalThis.fetch = (async (url: string) => {
      requested = url;
      return Response.json({ browserEngines: { nightly: entry } });
    }) as unknown as typeof fetch;
    expect(await fetchDeployedBrowserEngine("nightly")).toEqual(entry);
    expect(requested).toBe("/api/versions");
    expect(await fetchDeployedBrowserEngine("0.18.0")).toBeNull();
  });
});
