import { describe, expect, test } from "bun:test";
import { createModuleCache } from "@/lib/wasm-module-cache";
import { runWasmRequest } from "@/lib/wasm-runner";
import { guestRunBody, killedRunBody } from "@/lib/wasm-worker-protocol";
import { exitingCommand, trappingCommand } from "./wasm-fixtures";

const REQUEST = {
  kind: "execute" as const,
  code: "1",
  options: { asi: false, compatVar: false, compatFunction: false },
  features: undefined,
};

describe("runWasmRequest on hand-built modules", () => {
  test("a module that traps reports the trap as the run's error", async () => {
    const body = await runWasmRequest(
      new WebAssembly.Module(trappingCommand()),
      REQUEST,
    );
    expect(body.exitCode).toBeNull();
    expect(body.signal).toBeNull();
    expect(body.error).toMatchObject({ name: "RuntimeError" });
    expect((body.error as { message: string }).message).toContain(
      "the WebAssembly module trapped",
    );
  });

  test("a module that exits reports its exit code and no error", async () => {
    let started = 0;
    const body = await runWasmRequest(
      new WebAssembly.Module(exitingCommand(3)),
      REQUEST,
      { onStart: () => started++ },
    );
    expect(started).toBe(1);
    expect(body).toMatchObject({ exitCode: 3, signal: null, error: null });
  });
});

describe("guestRunBody", () => {
  test("keeps the runner's own error over a trap", () => {
    const report = JSON.stringify({ ok: false, error: { name: "TypeError" } });
    const body = guestRunBody(REQUEST, {
      report,
      stdout: report,
      stderr: "",
      exitCode: null,
      signal: null,
      truncated: false,
      trap: { name: "RuntimeError", message: "unreachable" },
    });
    expect(body.error).toEqual({ name: "TypeError" });
  });
});

describe("killedRunBody", () => {
  test("reads an execute run's report from partial stdout", () => {
    const report = JSON.stringify({ ok: true, output: ["a"] });
    expect(killedRunBody(REQUEST, report, "")).toMatchObject({
      ok: true,
      output: "a",
      signal: "SIGKILL",
      truncated: true,
    });
  });

  test("keeps a test run's partial stdout and hides its private paths", () => {
    const body = killedRunBody(
      { ...REQUEST, kind: "test" },
      "❌ a",
      "at /tmp/goccia-playground/inline-test.js:1",
    );
    expect(body).toMatchObject({
      ok: false,
      rawStdout: "❌ a",
      stderr: "at <inline-test.js>:1",
      signal: "SIGKILL",
    });
  });
});

describe("createModuleCache", () => {
  const module = new WebAssembly.Module(exitingCommand(0));

  test("compiles each URL once and shares it", async () => {
    let compiles = 0;
    const load = createModuleCache(async () => {
      compiles++;
      return module;
    });
    expect(await load("/a.wasm")).toBe(module);
    expect(await load("/a.wasm")).toBe(module);
    await load("/b.wasm");
    expect(compiles).toBe(2);
  });

  test("forgets a failed load, so the next run tries again", async () => {
    let compiles = 0;
    const load = createModuleCache(async () => {
      compiles++;
      if (compiles === 1) throw new Error("network down");
      return module;
    });
    await expect(load("/a.wasm")).rejects.toThrow("network down");
    expect(await load("/a.wasm")).toBe(module);
    expect(compiles).toBe(2);
  });
});
