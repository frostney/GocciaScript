import { beforeAll, describe, expect, test } from "bun:test";
import { existsSync, readFileSync } from "node:fs";
import path from "node:path";
import { buildAutocompleteTokens, EXAMPLES } from "@/lib/examples";
import type { VendorFeatureSet } from "@/lib/vendor-manifest";
import { runWasmRequest } from "@/lib/wasm-runner";
import { stubXhr } from "./fetch-device-xhr";

const MODULES_DIR = process.env.GOCCIA_WASM_MODULES;
const RUNNER = MODULES_DIR && path.join(MODULES_DIR, "GocciaRunner.wasm");
const TEST_RUNNER =
  MODULES_DIR && path.join(MODULES_DIR, "GocciaTestRunner.wasm");
const available = Boolean(
  RUNNER && TEST_RUNNER && existsSync(RUNNER) && existsSync(TEST_RUNNER),
);
const ICU_DATA = process.env.GOCCIA_WASM_ICU_DATA;

const FEATURES: VendorFeatureSet = {
  loader: [
    "--allow-net",
    "--compat-asi",
    "--deny-read",
    "--ignore-config-permissions",
    "--max-instructions",
    "--max-memory",
    "--max-stack",
    "--output",
    "--timeout",
  ],
  testRunner: [
    "--allow-net",
    "--compat-asi",
    "--deny-read",
    "--ignore-config-permissions",
    "--max-instructions",
    "--max-memory",
    "--max-stack",
    "--no-progress",
    "--no-results",
    "--output",
    "--timeout",
  ],
};

describe("playground examples", () => {
  test("every example has a unique id, non-empty metadata, and valid runner", () => {
    const ids = new Set<string>();
    for (const ex of EXAMPLES) {
      expect(ex.id.trim().length).toBeGreaterThan(0);
      expect(ids.has(ex.id)).toBe(false);
      ids.add(ex.id);
      expect(ex.label.trim().length).toBeGreaterThan(0);
      expect(ex.desc.trim().length).toBeGreaterThan(0);
      expect(ex.code.trim().length).toBeGreaterThan(0);
      expect(
        ex.runner === undefined ||
          ex.runner === "execute" ||
          ex.runner === "test",
      ).toBe(true);
    }
  });

  test("autocomplete defaults match the recommended language profile", () => {
    const defaults = buildAutocompleteTokens({
      runner: "execute",
      compatVar: false,
      compatFunction: false,
    });
    expect(defaults).toContain("using");
    expect(defaults).not.toContain("while");
    expect(defaults).not.toContain("var");
    expect(defaults).not.toContain("function");
    expect(defaults).not.toContain("function*");
  });
});

describe.skipIf(!available)("playground examples on real wasm modules", () => {
  let runnerModule: WebAssembly.Module;
  let testRunnerModule: WebAssembly.Module;
  let icuData: Uint8Array | null = null;

  beforeAll(async () => {
    [runnerModule, testRunnerModule] = await Promise.all([
      WebAssembly.compile(readFileSync(RUNNER as string)),
      WebAssembly.compile(readFileSync(TEST_RUNNER as string)),
    ]);
    if (ICU_DATA && existsSync(ICU_DATA)) {
      icuData = new Uint8Array(readFileSync(ICU_DATA));
    }
  });

  for (const ex of EXAMPLES) {
    test(`runs "${ex.id}" cleanly through the browser wasm runner`, async () => {
      const isTest = ex.runner === "test";
      const mod = isTest ? testRunnerModule : runnerModule;
      const body = await runWasmRequest(
        mod,
        {
          kind: isTest ? "test" : "execute",
          code: ex.code,
          options: { asi: false, compatVar: false, compatFunction: false },
          features: FEATURES,
        },
        {
          ...(icuData
            ? {
                icuData: {
                  name: path.basename(ICU_DATA as string),
                  load: () => icuData,
                },
              }
            : {}),
          ...(ex.id === "fetch"
            ? {
                XMLHttpRequest: stubXhr({
                  "https://icanhazdadjoke.com/": {
                    status: 200,
                    statusText: "OK",
                    headers: { "content-type": "application/json" },
                    body: JSON.stringify({
                      id: "test",
                      joke: "Why do coffee beans never argue? They stay grounded.",
                      status: 200,
                    }),
                  },
                }).XMLHttpRequest,
              }
            : {}),
        },
      );

      expect(body.ok).toBe(true);
      expect(body.exitCode).toBe(0);

      if (ex.id === "enums") {
        const output = "output" in body ? (body.output ?? "") : "";
        expect(output).toContain("1 → in the portafilter");
        expect(output).toContain("Entries:");
        expect(output).toContain("Frozen: true");
        expect(output).toContain("Null prototype: true");
        expect(output).not.toContain("undefined");
      } else if (ex.id === "data") {
        const output = "output" in body ? (body.output ?? "") : "";
        expect(output).toContain("TOML host: www.gocciascript.dev");
        expect(output).toContain("YAML recipe:");
        expect(output).toContain("CSV rows:");
      } else if (ex.id === "fibfizz") {
        const output = "output" in body ? (body.output ?? "") : "";
        expect(output).toContain(
          "1 2 Fizz 4 Buzz Fizz 7 8 Fizz Buzz 11 Fizz 13 14 FizzBuzz",
        );
        expect(output).toContain(
          "First 10 fib: [ 0, 1, 1, 2, 3, 5, 8, 13, 21, 34 ]",
        );
      } else if (ex.id === "test-runner") {
        expect("passed" in body ? body.passed : 0).toBe(3);
        expect("failed" in body ? body.failed : -1).toBe(0);
      }
    });
  }
});
