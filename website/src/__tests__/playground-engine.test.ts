import { afterEach, describe, expect, test } from "bun:test";
import { BrowserEngineStopped, BrowserRunError } from "@/lib/browser-engine";
import {
  browserCanRunModules,
  browserSupportsWasmExceptions,
  fallsBackToServer,
  loadEngineChoice,
  runsInBrowser,
  saveEngineChoice,
  WASM_EXNREF_PROBE,
} from "@/lib/playground-engine";
import { ModuleNotLoaded } from "../../../packages/gocciascript/src/load-module";

describe("runsInBrowser", () => {
  const base = {
    offered: true,
    supported: true,
    choice: null,
    unavailable: false,
  } as const;

  test("a version with modules runs in the browser by default", () => {
    expect(runsInBrowser(base)).toBe(true);
  });

  test("a version without modules runs on the server", () => {
    expect(runsInBrowser({ ...base, offered: false })).toBe(false);
    expect(runsInBrowser({ ...base, offered: false, choice: "browser" })).toBe(
      false,
    );
  });

  test("a browser that cannot run modules runs on the server", () => {
    expect(runsInBrowser({ ...base, supported: false })).toBe(false);
    expect(
      runsInBrowser({ ...base, supported: false, choice: "browser" }),
    ).toBe(false);
  });

  test("a saved choice wins over the default", () => {
    expect(runsInBrowser({ ...base, choice: "server" })).toBe(false);
    expect(runsInBrowser({ ...base, choice: "browser" })).toBe(true);
  });

  test("a version whose module did not load stays on the server by default", () => {
    expect(runsInBrowser({ ...base, unavailable: true })).toBe(false);
  });

  test("an explicit browser choice is kept after a failed load", () => {
    expect(
      runsInBrowser({ ...base, unavailable: true, choice: "browser" }),
    ).toBe(true);
  });
});

describe("fallsBackToServer", () => {
  const loadFailure = new BrowserRunError(
    new ModuleNotLoaded("HTTP 404", 404),
    false,
  );
  const midRunFailure = new BrowserRunError(new Error("worker died"), true);

  test("a default run whose module never started goes to the server", () => {
    expect(fallsBackToServer(loadFailure, null)).toBe(true);
    // A worker that could not be created, or one that says nothing, also rejects
    // before the module started.
    expect(fallsBackToServer(new Error("no worker"), null)).toBe(true);
  });

  test("a run the visitor sent to the browser does not move", () => {
    expect(fallsBackToServer(loadFailure, "browser")).toBe(false);
  });

  test("a run that failed after its module started is not repeated", () => {
    expect(fallsBackToServer(midRunFailure, null)).toBe(false);
  });

  test("a run the page stopped is not repeated", () => {
    expect(fallsBackToServer(new BrowserEngineStopped(), null)).toBe(false);
  });
});

describe("browserSupportsWasmExceptions", () => {
  test("validates the real exnref probe module on this runtime", () => {
    expect(browserSupportsWasmExceptions()).toBe(true);
    expect(WebAssembly.validate(WASM_EXNREF_PROBE)).toBe(true);
  });

  test("returns false when WebAssembly or validate is missing, rejects, or throws", () => {
    expect(browserSupportsWasmExceptions({})).toBe(false);
    expect(browserSupportsWasmExceptions({ WebAssembly: null })).toBe(false);
    expect(browserSupportsWasmExceptions({ WebAssembly: {} })).toBe(false);
    expect(
      browserSupportsWasmExceptions({
        WebAssembly: { validate: () => false },
      }),
    ).toBe(false);
    expect(
      browserSupportsWasmExceptions({
        WebAssembly: {
          validate: () => {
            throw new Error("unsupported");
          },
        },
      }),
    ).toBe(false);
  });
});

describe("browserCanRunModules", () => {
  test("needs WebAssembly with exnref support and a worker", () => {
    const Worker = function Worker() {};
    const validWasm = { validate: () => true };
    const noExnrefWasm = { validate: () => false };
    expect(browserCanRunModules({ WebAssembly: validWasm, Worker })).toBe(true);
    expect(browserCanRunModules({ WebAssembly: noExnrefWasm, Worker })).toBe(
      false,
    );
    expect(browserCanRunModules({ WebAssembly: {}, Worker })).toBe(false);
    expect(browserCanRunModules({ Worker })).toBe(false);
    expect(browserCanRunModules({ WebAssembly: validWasm })).toBe(false);
    expect(browserCanRunModules({})).toBe(false);
  });
});

describe("the saved engine choice", () => {
  const original = (globalThis as { window?: unknown }).window;

  afterEach(() => {
    (globalThis as { window?: unknown }).window = original;
  });

  function withStorage(storage: Partial<Storage>) {
    (globalThis as { window?: unknown }).window = { localStorage: storage };
  }

  test("is none until the visitor chooses, then what they chose", () => {
    const values = new Map<string, string>();
    withStorage({
      getItem: (key: string) => values.get(key) ?? null,
      setItem: (key: string, value: string) => {
        values.set(key, value);
      },
    });
    expect(loadEngineChoice()).toBeNull();
    saveEngineChoice("server");
    expect(loadEngineChoice()).toBe("server");
    saveEngineChoice("browser");
    expect(loadEngineChoice()).toBe("browser");
  });

  test("ignores an unknown value and storage that throws", () => {
    withStorage({ getItem: () => "wasm" });
    expect(loadEngineChoice()).toBeNull();
    withStorage({
      getItem: () => {
        throw new Error("blocked");
      },
      setItem: () => {
        throw new Error("blocked");
      },
    });
    expect(loadEngineChoice()).toBeNull();
    expect(() => saveEngineChoice("server")).not.toThrow();
  });

  test("is none on the server", () => {
    (globalThis as { window?: unknown }).window = undefined;
    expect(loadEngineChoice()).toBeNull();
  });
});
