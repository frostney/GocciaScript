import { afterEach, describe, expect, test } from "bun:test";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";
import {
  readApiTraces,
  traceViolations,
} from "../../scripts/check-function-traces";

const MB = 1000 * 1000;

describe("traceViolations", () => {
  test("a route that carries only its build output, dependencies, vendored engines and the docs index passes", () => {
    expect(
      traceViolations([
        {
          route: "/api/execute",
          files: [
            { path: ".next/server/app/api/execute/route.js", bytes: 1 * MB },
            { path: "node_modules/next/package.json", bytes: 1 },
            { path: "node_modules/some-pkg/public/asset.js", bytes: 1 },
            { path: "vendor/0.20.0/GocciaRunner", bytes: 17 * MB },
            { path: "src/generated/docs-search.json", bytes: 6 * MB },
          ],
        },
      ]),
    ).toEqual([]);
  });

  test.each([
    "public/engines/nightly/x/GocciaRunner.wasm",
    "next.config.mjs",
    "next.config.ts",
    "next.config.cjs",
    "src/lib/goccia-api.ts",
    "scripts/fetch-binaries.ts",
    "package.json",
    "../docs/index.md",
  ])("a trace that reaches %s is a whole-project trace", (stray) => {
    const problems = traceViolations([
      {
        route: "/api/execute",
        files: [
          { path: ".next/server/app/api/execute/route.js", bytes: 1 },
          { path: stray, bytes: 1 },
        ],
      },
    ]);
    expect(problems).toHaveLength(1);
    expect(problems[0]).toContain("/api/execute");
    expect(problems[0]).toContain(stray);
    expect(problems[0]).toContain("whole project was traced");
  });

  test("a route over the budget fails, whatever it traced", () => {
    const problems = traceViolations(
      [{ route: "/api/test", files: [{ path: "vendor/a", bytes: 201 * MB }] }],
      200 * MB,
    );
    expect(problems).toHaveLength(1);
    expect(problems[0]).toContain("201.0 MB");
  });

  test("a traced file missing on disk fails", () => {
    const problems = traceViolations([
      { route: "/api/test", files: [{ path: "vendor/a", bytes: null }] },
    ]);
    expect(problems).toHaveLength(1);
    expect(problems[0]).toContain("missing on disk");
  });

  test("finding no API route to check fails", () => {
    const problems = traceViolations([]);
    expect(problems).toHaveLength(1);
    expect(problems[0]).toContain("nothing was checked");
  });
});

describe("readApiTraces", () => {
  let root = "";
  afterEach(() => {
    if (root) rmSync(root, { recursive: true, force: true });
    root = "";
  });

  test("names each route by its directory and resolves its files against the .nft.json", () => {
    root = mkdtempSync(path.join(tmpdir(), "check-function-traces-"));
    const routeDir = path.join(
      root,
      ".next/server/app/api/test262/results/[artifactId]",
    );
    mkdirSync(routeDir, { recursive: true });
    mkdirSync(path.join(root, "vendor"), { recursive: true });
    writeFileSync(path.join(root, "vendor/engine"), "12345");
    writeFileSync(path.join(routeDir, "route.js"), "x");
    writeFileSync(
      path.join(routeDir, "route.js.nft.json"),
      JSON.stringify({
        version: 1,
        files: ["route.js", "../../../../../../../vendor/engine", "gone.js"],
      }),
    );

    expect(readApiTraces(root)).toEqual([
      {
        route: "/api/test262/results/[artifactId]",
        files: [
          {
            path: ".next/server/app/api/test262/results/[artifactId]/route.js",
            bytes: 1,
          },
          { path: "vendor/engine", bytes: 5 },
          {
            path: ".next/server/app/api/test262/results/[artifactId]/gone.js",
            bytes: null,
          },
        ],
      },
    ]);
  });

  test("a project with no API build output has no traces", () => {
    root = mkdtempSync(path.join(tmpdir(), "check-function-traces-"));
    expect(readApiTraces(root)).toEqual([]);
  });
});
