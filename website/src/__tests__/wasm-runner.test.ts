/**
 * End-to-end runs of the browser runner on real WebAssembly modules. They
 * need the two modules, which a website checkout does not have: build them
 * (docs/webassembly.md) or extract a `wasm32-wasip1` release archive, then
 *
 *   GOCCIA_WASM_MODULES=<dir with GocciaRunner.wasm and GocciaTestRunner.wasm> bun test wasm-runner
 *
 * Without the variable the tests are skipped. The Intl tests also need ICU's
 * data file (scripts/build-wasm-icu.sh, or `icu/` of a release archive):
 *
 *   GOCCIA_WASM_ICU_DATA=<path to icudt<major>l.dat>
 */

import { afterAll, beforeAll, describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { BrowserEngine, createWasmRunnerWorker } from "@/lib/browser-engine";
import { TIMEOUT_MS, WALL_CLOCK_LIMIT_MS } from "@/lib/engine-args";
import { formatMemorySegments, type MemoryJson } from "@/lib/format-memory";
import { scriptDurationMs, type TimingJson } from "@/lib/runner-protocol";
import { runWasmRequest } from "@/lib/wasm-runner";
import { killedRunBody } from "@/lib/wasm-worker-protocol";
import { FETCH_DEVICE_DEADLINE_SLACK_MS } from "../../../packages/gocciascript/src/fetch-device";
import { WASI_IMPORTS } from "../../../packages/gocciascript/src/wasi-shim";
import { type StubRoute, stubXhr } from "./fetch-device-xhr";
import {
  WASM_MODULES_AVAILABLE as available,
  WASM_CURRENT_FEATURES as FEATURES,
  WASM_ICU_DATA_PATH as ICU_DATA,
  WASM_ICU_DATA_AVAILABLE as icuDataAvailable,
  WASM_MODULES_DIR as MODULES_DIR,
  WASM_RUNNER_PATH as RUNNER,
  WASM_TEST_RUNNER_PATH as TEST_RUNNER,
} from "./wasm-test-env";

const OPTIONS = { asi: true, compatVar: false, compatFunction: false };

/** A script that waits past the worker's wall-clock limit without hitting
 *  the playground's 50M instruction cap first (under fpc-toolchain 3.3.1+14,
 *  a tight JS loop reaches 50M instructions well under 1 s). */
const NEVER_ENDS =
  "Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, 60_000);\n";

/** A lookup around a prototype cycle closed through a Proxy recurses with
 *  no limit of its own, overflowing the host's stack (docs/webassembly.md). */
const OVERFLOWS_HOST_STACK =
  "const object = {};\nconst proxy = new Proxy(Object.create(object), {});\nObject.setPrototypeOf(object, proxy);\nconsole.log(object.missing);\n";

describe.skipIf(!available)("runWasmRequest on real modules", () => {
  let runner: WebAssembly.Module;
  let testRunner: WebAssembly.Module;

  beforeAll(() => {
    runner = new WebAssembly.Module(readFileSync(RUNNER as string));
    testRunner = new WebAssembly.Module(readFileSync(TEST_RUNNER as string));
  });

  test("the host provides every import the modules use", () => {
    for (const module of [runner, testRunner]) {
      for (const entry of WebAssembly.Module.imports(module)) {
        expect(entry.module).toBe("wasi_snapshot_preview1");
        expect(WASI_IMPORTS as readonly string[]).toContain(entry.name);
      }
    }
  });

  test("runs a TypeScript script from stdin", async () => {
    const body = await runWasmRequest(runner, {
      kind: "execute",
      code: 'const n: number = 21;\nconsole.log("double", n * 2);\nn * 2',
      options: OPTIONS,
      features: FEATURES,
    });
    expect(body).toMatchObject({
      ok: true,
      value: 42,
      output: "double 42",
      error: null,
      exitCode: 0,
      signal: null,
      truncated: false,
    });
  });

  test("runs a test file through GocciaTestRunner, passing on its output as written", async () => {
    const written: string[] = [];
    const body = await runWasmRequest(
      testRunner,
      {
        kind: "test",
        code: 'describe("math", () => {\n  test("adds", () => { expect(1 + 1).toBe(2); });\n  test("fails", () => { expect(1).toBe(2); });\n});\n',
        options: OPTIONS,
        features: FEATURES,
      },
      {
        onOutput: (stream, data) =>
          written.push(`${stream}:${new TextDecoder().decode(data)}`),
      },
    );
    expect(written.join("")).toContain("stdout:");
    expect(written.join("")).toContain("Expected 1 to be 2");
    expect(body).toMatchObject({
      ok: false,
      totalTests: 2,
      passed: 1,
      failed: 1,
      exitCode: 1,
    });
    // The private path is hidden as the API hides its temporary file.
    expect(JSON.stringify(body)).not.toContain("/tmp/goccia-playground");
    expect(JSON.stringify(body)).toContain("<inline-test.js>");
  });

  test("reports script-level timing and post-Create heap figures on execute and test", async () => {
    const execBody = await runWasmRequest(runner, {
      kind: "execute",
      code: "const xs = [1, 2, 3].map((n) => n * 2);\nconsole.log(xs.length);",
      options: OPTIONS,
      features: FEATURES,
    });
    const execTiming = execBody.timing as TimingJson;
    const execMemory = execBody.memory as MemoryJson;
    const execScriptMs = scriptDurationMs(execTiming);
    expect(execScriptMs).toBeDefined();
    expect(execTiming.total_ms).toBeDefined();
    expect(execScriptMs as number).toBeGreaterThanOrEqual(0);
    expect(execScriptMs as number).toBeLessThan(execTiming.total_ms as number);
    expect(execMemory.gc?.peakLiveBytes).toBeGreaterThan(0);
    expect(execMemory.gc?.allocatedDuringRunBytes).toBeGreaterThan(0);
    // Post-Create heap delta excludes the 32+ MiB engine startup reservations.
    expect(execMemory.heap?.deltaAllocatedBytes).toBeDefined();
    expect(execMemory.heap?.deltaAllocatedBytes as number).toBeLessThan(
      8 * 1024 * 1024,
    );
    const execTail = formatMemorySegments(execMemory);
    expect(execTail).toContain("GC peak");
    expect(execTail).toContain("GC allocated");
    expect(execTail).not.toContain("heap allocated");

    const testBody = await runWasmRequest(testRunner, {
      kind: "test",
      code: 'test("adds", () => { expect(1 + 1).toBe(2); });\n',
      options: OPTIONS,
      features: FEATURES,
    });
    const testTiming = testBody.timing as TimingJson;
    const testMemory = testBody.memory as MemoryJson;
    const testScriptMs = scriptDurationMs(testTiming);
    expect(testScriptMs).toBeDefined();
    expect(testTiming.total_ms).toBeDefined();
    expect(testScriptMs as number).toBeGreaterThanOrEqual(0);
    expect(testScriptMs as number).toBeLessThan(testTiming.total_ms as number);
    expect(testMemory.gc?.peakLiveBytes).toBeGreaterThan(0);
    expect(testMemory.gc?.allocatedDuringRunBytes).toBeGreaterThan(0);
    expect(testMemory.heap?.deltaAllocatedBytes).toBeDefined();
    expect(testMemory.heap?.deltaAllocatedBytes as number).toBeLessThan(
      8 * 1024 * 1024,
    );
    const testTail = formatMemorySegments(testMemory);
    expect(testTail).toContain("GC peak");
    expect(testTail).toContain("GC allocated");
    expect(testTail).not.toContain("heap allocated");
  });

  test("stops at the stdout cap and reports the run truncated", async () => {
    const body = await runWasmRequest(runner, {
      kind: "execute",
      code: 'console.log("x".repeat(300000));',
      options: OPTIONS,
      features: FEATURES,
    });
    expect(body).toMatchObject({
      ok: false,
      exitCode: null,
      signal: "SIGKILL",
      truncated: true,
    });
  });

  test("stdout cap unwinds past native WebAssembly try_table handlers", async () => {
    // Omit --output so GocciaRunner streams stdout and stderr directly during
    // Engine.Run instead of buffering them until after the guest's try/catch.
    const streamingFeatures = {
      ...FEATURES,
      loader: FEATURES.loader.filter((flag) => flag !== "--output"),
    };
    const controlStderr: string[] = [];
    await runWasmRequest(
      runner,
      {
        kind: "execute",
        code: 'try { throw new Error("control"); } catch (e) { console.error("swallowed"); }',
        options: OPTIONS,
        features: streamingFeatures,
      },
      {
        onOutput: (stream, data) => {
          if (stream === "stderr") {
            controlStderr.push(new TextDecoder().decode(data));
          }
        },
      },
    );
    expect(controlStderr.join("")).toContain("swallowed");

    const stderr: string[] = [];
    const body = await runWasmRequest(
      runner,
      {
        kind: "execute",
        code: 'try { console.log("x".repeat(300000)); } catch (e) { console.error("swallowed"); }',
        options: OPTIONS,
        features: streamingFeatures,
      },
      {
        onOutput: (stream, data) => {
          if (stream === "stderr") stderr.push(new TextDecoder().decode(data));
        },
      },
    );
    expect(stderr.join("")).not.toContain("swallowed");
    expect(body).toMatchObject({
      ok: false,
      exitCode: null,
      signal: "SIGKILL",
      truncated: true,
    });
  });

  test("reports a host stack overflow as the run's error; the next run works", async () => {
    const trapped = await runWasmRequest(runner, {
      kind: "execute",
      code: OVERFLOWS_HOST_STACK,
      options: OPTIONS,
      features: FEATURES,
    });
    expect(trapped.exitCode).toBeNull();
    expect(trapped.error).toMatchObject({ name: "RangeError" });
    expect((trapped.error as { message: string }).message).toContain("trapped");

    const next = await runWasmRequest(runner, {
      kind: "execute",
      code: 'console.log("fresh")',
      options: OPTIONS,
      features: FEATURES,
    });
    expect(next).toMatchObject({ ok: true, output: "fresh", exitCode: 0 });
  });
});

describe.skipIf(!available)("fetch through the device on real modules", () => {
  let runner: WebAssembly.Module;

  beforeAll(() => {
    runner = new WebAssembly.Module(readFileSync(RUNNER as string));
  });

  /** Runs `code` with the device's XMLHttpRequest answering from `routes`. */
  async function run(code: string, routes: Record<string, StubRoute>) {
    const stub = stubXhr(routes);
    const body = await runWasmRequest(
      runner,
      { kind: "execute", code, options: OPTIONS, features: FEATURES },
      { XMLHttpRequest: stub.XMLHttpRequest },
    );
    return { body, calls: stub.calls };
  }

  const JOKE = "https://icanhazdadjoke.com/";
  const DESCRIBE =
    'const describe = async (p) => { try { const r = await p; console.log(r.status, r.statusText, r.url, r.redirected, r.headers.get("content-type"), await r.text()); } catch (e) { console.log(e.name, e.message); } };\n';

  test("a 200 reaches the script with its status, headers and body", async () => {
    const { body, calls } = await run(
      `${DESCRIBE}await describe(fetch("${JOKE}", { headers: { Accept: "application/json" } }));`,
      {
        [JOKE]: {
          status: 200,
          statusText: "OK",
          headers: { "Content-Type": "application/json" },
          body: '{"joke":"ha"}',
        },
      },
    );
    expect(body).toMatchObject({
      ok: true,
      output: `200 OK ${JOKE} false application/json {"joke":"ha"}`,
      exitCode: 0,
    });
    expect(calls).toHaveLength(1);
    expect(calls[0]).toMatchObject({
      method: "GET",
      url: JOKE,
      async: false,
      headers: [["accept", "application/json"]],
    });
    // The run's --timeout bounds the request, with the device's slack.
    expect(calls[0].timeout).toBeGreaterThan(TIMEOUT_MS - 1_000);
    expect(calls[0].timeout).toBeLessThanOrEqual(
      TIMEOUT_MS + FETCH_DEVICE_DEADLINE_SLACK_MS,
    );
  });

  test("a 404 is a response, a followed redirect reports its final URL", async () => {
    const { body } = await run(
      `${DESCRIBE}await describe(fetch("${JOKE}missing"));\nawait describe(fetch("${JOKE}moved"));`,
      {
        [`${JOKE}missing`]: {
          status: 404,
          statusText: "Not Found",
          body: "nope",
        },
        [`${JOKE}moved`]: {
          status: 200,
          statusText: "OK",
          finalUrl: `${JOKE}final`,
          body: "here",
        },
      },
    );
    expect(body.output).toBe(
      `404 Not Found ${JOKE}missing false null nope\n200 OK ${JOKE}final true null here`,
    );
  });

  test('redirect "error", a body over the ceiling and a timeout reject with TypeError', async () => {
    const { body } = await run(
      `${DESCRIBE}await describe(fetch("${JOKE}moved", { redirect: "error" }));\nawait describe(fetch("${JOKE}big"));\nawait describe(fetch("${JOKE}slow"));`,
      {
        [`${JOKE}moved`]: { status: 200, finalUrl: `${JOKE}final` },
        [`${JOKE}big`]: {
          status: 200,
          body: new Uint8Array(8 * 1024 * 1024 + 1),
        },
        [`${JOKE}slow`]: { throws: "TimeoutError" },
      },
    );
    expect(body.output).toBe(
      [
        'TypeError redirect refused: the request\'s redirect mode is "error"',
        "TypeError HTTP response body exceeds 8388608 byte limit",
        "TypeError HTTP request timed out",
      ].join("\n"),
    );
  });

  test("a request the device never answers ends at the run's --timeout, before the page's kill timer", async () => {
    const stub = stubXhr({ [`${JOKE}hang`]: { hangs: true } });
    let started = 0;
    const body = await runWasmRequest(
      runner,
      {
        kind: "execute",
        code: `await fetch("${JOKE}hang");\nconsole.log("answered");`,
        options: OPTIONS,
        features: FEATURES,
      },
      {
        XMLHttpRequest: stub.XMLHttpRequest,
        onStart: () => {
          started = Date.now();
        },
      },
    );
    const elapsed = Date.now() - started;
    expect(body.output).toBe("");
    expect((body.error as { message: string }).message).toContain(
      `timed out after ${TIMEOUT_MS}ms`,
    );
    expect(stub.calls[0].timeout).toBeGreaterThan(TIMEOUT_MS - 1_000);
    expect(stub.calls[0].timeout).toBeLessThanOrEqual(
      TIMEOUT_MS + FETCH_DEVICE_DEADLINE_SLACK_MS,
    );
    // The page would have terminated the worker at WALL_CLOCK_LIMIT_MS.
    expect(elapsed).toBeLessThan(WALL_CLOCK_LIMIT_MS);
  }, 30_000);

  test("a host off the allowlist is refused by the engine before the device sees it", async () => {
    const { body, calls } = await run(
      `${DESCRIBE}await describe(fetch("https://elsewhere.example/"));`,
      {},
    );
    expect(body.output).toContain("PermissionDenied");
    expect(calls).toEqual([]);
  });

  test("a redirect that ends off the allowlist is refused", async () => {
    const { body } = await run(
      `${DESCRIBE}await describe(fetch("${JOKE}away"));`,
      {
        [`${JOKE}away`]: {
          status: 200,
          finalUrl: "https://elsewhere.example/",
        },
      },
    );
    expect(body.output).toContain("PermissionDenied");
    expect(body.output).toContain("elsewhere.example");
  });
});

describe.skipIf(!available)("the worker on real modules", () => {
  let server: ReturnType<typeof Bun.serve>;
  let base: string;

  beforeAll(() => {
    server = Bun.serve({
      port: 0,
      fetch(req) {
        const name = new URL(req.url).pathname.slice(1);
        if (name !== "GocciaRunner.wasm" && name !== "GocciaTestRunner.wasm") {
          return new Response("not found", { status: 404 });
        }
        return new Response(Bun.file(path.join(MODULES_DIR as string, name)), {
          headers: { "content-type": "application/wasm" },
        });
      },
    });
    base = `http://localhost:${server.port}`;
  });

  afterAll(() => {
    server.stop(true);
  });

  test("ends a script that never stops at the wall-clock limit, then runs the next in a new worker", async () => {
    let workers = 0;
    const engine = new BrowserEngine(
      () => {
        workers++;
        return createWasmRunnerWorker();
      },
      { wallClockMs: 1_000 },
    );
    try {
      const started = Date.now();
      const request = {
        kind: "execute" as const,
        code: NEVER_ENDS,
        options: OPTIONS,
        features: FEATURES,
      };
      const timedOut = await engine.run(`${base}/GocciaRunner.wasm`, request);
      expect(timedOut).toEqual(killedRunBody(request, "", ""));
      // The module's own --timeout is 5 s; the 1 s limit ended it first.
      expect(Date.now() - started).toBeLessThan(5_000);

      const next = await engine.run(`${base}/GocciaTestRunner.wasm`, {
        kind: "test",
        code: 'test("ok", () => { expect(2 * 2).toBe(4); });\n',
        options: OPTIONS,
        features: FEATURES,
      });
      expect(next).toMatchObject({ ok: true, passed: 1, exitCode: 0 });
      expect(workers).toBe(2);
    } finally {
      engine.dispose();
    }
  }, 60_000);

  test("reports a module that cannot be loaded", async () => {
    const engine = new BrowserEngine(createWasmRunnerWorker);
    try {
      await expect(
        engine.run(`${base}/missing.wasm`, {
          kind: "execute",
          code: "1",
          options: OPTIONS,
          features: FEATURES,
        }),
      ).rejects.toThrow("HTTP 404");
    } finally {
      engine.dispose();
    }
  }, 60_000);
});

describe.skipIf(!icuDataAvailable)("Intl on real modules", () => {
  let runner: WebAssembly.Module;
  let data: Uint8Array;

  beforeAll(() => {
    runner = new WebAssembly.Module(readFileSync(RUNNER as string));
    data = new Uint8Array(readFileSync(ICU_DATA as string));
  });

  const execute = (code: string) => ({
    kind: "execute" as const,
    code,
    options: OPTIONS,
    features: FEATURES,
  });
  const offering = () => {
    let loads = 0;
    return {
      loads: () => loads,
      icuData: {
        name: path.basename(ICU_DATA as string),
        load: () => {
          loads++;
          return data;
        },
      },
    };
  };
  const FORMATS =
    'console.log(new Intl.NumberFormat("de-DE").format(1234567.891));\nconsole.log(new Intl.DateTimeFormat("ja-JP", { timeZone: "UTC", dateStyle: "long" }).format(new Date(0)));';

  test("formats with a locale's data, reading the file once, on the first use of ICU", async () => {
    const host = offering();
    const body = await runWasmRequest(runner, execute(FORMATS), {
      icuData: host.icuData,
    });
    expect(body).toMatchObject({
      ok: true,
      output: "1.234.567,891\n1970年1月1日",
      exitCode: 0,
    });
    expect(host.loads()).toBe(1);
  });

  test("a non-ISO Temporal calendar reads the file too: it is ICU's", async () => {
    const host = offering();
    const body = await runWasmRequest(
      runner,
      execute(
        'console.log(Temporal.PlainDate.from({ year: 5785, monthCode: "M01", day: 1, calendar: "hebrew" }).toString());',
      ),
      { icuData: host.icuData },
    );
    expect(body).toMatchObject({
      ok: true,
      output: "2024-10-03[u-ca=hebrew]",
    });
    expect(host.loads()).toBe(1);
  });

  test("a run that never uses ICU never reads the file", async () => {
    const host = offering();
    const body = await runWasmRequest(runner, execute("console.log(1 + 1);"), {
      icuData: host.icuData,
    });
    expect(body).toMatchObject({ ok: true, output: "2" });
    expect(host.loads()).toBe(0);
  });

  test("without the file, Intl runs without locale data", async () => {
    const missing = await runWasmRequest(runner, execute(FORMATS), {
      icuData: { name: "icudt79l.dat", load: () => null },
    });
    const none = await runWasmRequest(runner, execute(FORMATS));
    for (const body of [missing, none]) {
      expect(body).toMatchObject({ ok: true, exitCode: 0 });
      expect(String(body.output)).toStartWith("1234567.891\n");
    }
  });
});
