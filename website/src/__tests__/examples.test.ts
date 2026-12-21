import { beforeAll, describe, expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import path from "node:path";
import { buildAutocompleteTokens, EXAMPLES } from "@/lib/examples";
import { runWasmRequest } from "@/lib/wasm-runner";
import { stubXhr } from "./fetch-device-xhr";
import {
  WASM_CURRENT_FEATURES,
  WASM_ICU_DATA_AVAILABLE,
  WASM_ICU_DATA_PATH,
  WASM_MODULES_AVAILABLE,
  WASM_RUNNER_PATH,
  WASM_TEST_RUNNER_PATH,
} from "./wasm-test-env";

const EXPECTED_OUTPUT_MARKERS: Record<string, readonly string[]> = {
  types: ["Items: 2", "Total: €9.00"],
  enums: [
    "1 → in the portafilter",
    "[ 'Pending', 0 ]",
    "[ 'Delivered', 3 ]",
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
    "← mill: cortado: cleaned",
    "← mill: espresso: cleaned",
  ],
  coffee: ["Welcome to Goccia Coffee!", "Your order total: $6.50"],
  "coffee-typed": ["Welcome to Goccia Coffee!", "Your total: €7.15"],
  fetch: [
    "Why do coffee beans never argue? They stay grounded.",
    "[ 'espresso', 'latte', 'cortado' ]",
  ],
  temporal: ["[Europe/Rome]", "Time to ship: P2M29D"],
  data: [
    "TOML host: www.gocciascript.dev",
    "drink: 'cortado'",
    "espresso: 1",
    "name: 'espresso'",
    "price: '4.0'",
  ],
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

  test("expected output markers cover every non-blank execute example", () => {
    const expectedIds = EXAMPLES.filter(
      (ex) => ex.id !== "blank" && ex.runner !== "test",
    )
      .map((ex) => ex.id)
      .sort();
    expect(Object.keys(EXPECTED_OUTPUT_MARKERS).sort()).toEqual(expectedIds);
    for (const id of expectedIds) {
      expect(EXPECTED_OUTPUT_MARKERS[id].length).toBeGreaterThan(0);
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
      if (WASM_ICU_DATA_AVAILABLE && WASM_ICU_DATA_PATH) {
        icuData = new Uint8Array(readFileSync(WASM_ICU_DATA_PATH));
      }
    });

    for (const ex of EXAMPLES) {
      test(`runs "${ex.id}" cleanly through the browser wasm runner`, async () => {
        const isTest = ex.runner === "test";
        const mod = isTest ? testRunnerModule : runnerModule;
        const fetchStub =
          ex.id === "fetch"
            ? stubXhr({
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
              })
            : null;
        const body = await runWasmRequest(
          mod,
          {
            kind: isTest ? "test" : "execute",
            code: ex.code,
            options: { asi: false, compatVar: false, compatFunction: false },
            features: WASM_CURRENT_FEATURES,
          },
          {
            ...(icuData && WASM_ICU_DATA_PATH
              ? {
                  icuData: {
                    name: path.basename(WASM_ICU_DATA_PATH),
                    load: () => icuData,
                  },
                }
              : {}),
            ...(fetchStub ? { XMLHttpRequest: fetchStub.XMLHttpRequest } : {}),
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
        const markers = EXPECTED_OUTPUT_MARKERS[ex.id];
        expect(markers?.length).toBeGreaterThan(0);
        for (const marker of markers) {
          expect(output).toContain(marker);
        }

        if (ex.id === "resources") {
          expect(output.indexOf("← wand: purged")).toBeLessThan(
            output.indexOf("← grinder: cleaned"),
          );
          expect(output.indexOf("← mill: cortado: cleaned")).toBeLessThan(
            output.indexOf("← mill: espresso: cleaned"),
          );
        }
        if (fetchStub) {
          expect(fetchStub.calls).toHaveLength(1);
          expect(fetchStub.calls[0].method).toBe("GET");
          expect(fetchStub.calls[0].url).toBe("https://icanhazdadjoke.com/");
          expect(fetchStub.calls[0].headers).toContainEqual([
            "accept",
            "application/json",
          ]);
        }
      });
    }
  },
);
