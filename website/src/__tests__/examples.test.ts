import { beforeAll, describe, expect, test } from "bun:test";
import { existsSync, readFileSync } from "node:fs";
import path from "node:path";
import { buildAutocompleteTokens, EXAMPLES } from "@/lib/examples";
import { runWasmRequest } from "@/lib/wasm-runner";
import { stubXhr } from "./fetch-device-xhr";
import {
  WASM_CURRENT_FEATURES,
  WASM_ICU_DATA_PATH,
  WASM_MODULES_AVAILABLE,
  WASM_RUNNER_PATH,
  WASM_TEST_RUNNER_PATH,
} from "./wasm-test-env";

const EXPECTED_OUTPUT_MARKERS: Record<string, readonly string[]> = {
  types: ["Items: 2", "Total: €9.00"],
  enums: [
    "1 → in the portafilter",
    "Entries:",
    "Paid with: card",
    "Frozen: true",
    "Null prototype: true",
  ],
  "generator-style": [
    "First filtered squares: [ 4, 16, 64, 100, 196 ]",
    "Range sum: 15",
  ],
  "pattern-matching": [
    "order: 2 x espresso",
    "error: beans unavailable",
    "Large order: Lin 14",
  ],
  resources: [
    "← wand: purged",
    "← grinder: cleaned",
    "← mill: espresso: cleaned",
  ],
  coffee: ["Welcome to Goccia Coffee!", "Your order total: $6.50"],
  "coffee-typed": ["Welcome to Goccia Coffee!", "Your total: €7.15"],
  fetch: [
    "Why do coffee beans never argue? They stay grounded.",
    "Brew queue:",
  ],
  temporal: ["[Europe/Rome]", "Time to ship: P2M29D"],
  data: ["TOML host: www.gocciascript.dev", "YAML recipe:", "CSV rows:"],
  binary: ["decoded: Goccia ☕"],
  decorators: ["fib(6) = 8"],
  fibfizz: [
    "1 2 Fizz 4 Buzz Fizz 7 8 Fizz Buzz 11 Fizz 13 14 FizzBuzz",
    "First 10 fib: [ 0, 1, 1, 2, 3, 5, 8, 13, 21, 34 ]",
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
    expect(defaults).toContain("not");
    expect(defaults).not.toContain("while");
    expect(defaults).not.toContain("when");
    expect(defaults).not.toContain("var");
    expect(defaults).not.toContain("function");
    expect(defaults).not.toContain("function*");
  });
});

describe.skipIf(!WASM_MODULES_AVAILABLE)(
  "playground examples on real wasm modules",
  () => {
    let runnerModule: WebAssembly.Module;
    let testRunnerModule: WebAssembly.Module;
    let icuData: Uint8Array | null = null;

    beforeAll(async () => {
      [runnerModule, testRunnerModule] = await Promise.all([
        WebAssembly.compile(readFileSync(WASM_RUNNER_PATH as string)),
        WebAssembly.compile(readFileSync(WASM_TEST_RUNNER_PATH as string)),
      ]);
      if (WASM_ICU_DATA_PATH && existsSync(WASM_ICU_DATA_PATH)) {
        icuData = new Uint8Array(readFileSync(WASM_ICU_DATA_PATH));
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
            features: WASM_CURRENT_FEATURES,
          },
          {
            ...(icuData
              ? {
                  icuData: {
                    name: path.basename(WASM_ICU_DATA_PATH as string),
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

        if (isTest) {
          expect("passed" in body ? body.passed : 0).toBe(3);
          expect("failed" in body ? body.failed : -1).toBe(0);
          return;
        }

        if (ex.id === "blank") return;

        const output =
          "output" in body && typeof body.output === "string"
            ? body.output
            : "";
        expect(output.trim().length).toBeGreaterThan(0);
        expect(output).not.toContain("undefined");
        for (const marker of EXPECTED_OUTPUT_MARKERS[ex.id] ?? []) {
          expect(output).toContain(marker);
        }
      });
    }
  },
);
