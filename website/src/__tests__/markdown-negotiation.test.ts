import { describe, expect, test } from "bun:test";
import {
  acceptsMarkdown,
  estimateMarkdownTokens,
  MARKDOWN_CONTENT_TYPE,
  markdownResponseHeaders,
} from "@/lib/markdown-negotiation";
import type {
  PerformanceDashboardData,
  PerformanceSuiteData,
} from "@/lib/performance-dashboard";
import {
  NATIVE_PLATFORM_DESCRIPTION,
  PRODUCTION_READY_ANSWER,
} from "@/lib/positioning";
import {
  createSiteMarkdown,
  renderCompatibilityMarkdown,
  renderHomeMarkdown,
  renderPerformanceMarkdown,
  resolveMarkdownRoute,
  yamlScalar,
} from "@/lib/site-markdown";
import type { Test262DashboardData } from "@/lib/test262-dashboard";
import { compatibilityPercent } from "@/lib/test262-percent";

const emptyPerformanceSuite: PerformanceSuiteData = {
  latest: null,
  latestComplete: null,
  timeline: [],
  targets: [],
};

const awfyPoint = {
  suite: "awfy" as const,
  runId: 200,
  runNumber: 912,
  artifactId: 200,
  runUrl: "https://github.com/frostney/GocciaScript/actions/runs/200",
  headSha: "1234567890abcdef1234567890abcdef12345678",
  shortSha: "12345678",
  createdAt: "2026-09-20T04:00:00.000Z",
  complete: true,
  stale: false,
  gocciaJitOverQuickjs: 0.25,
  gocciaInterpreterOverQuickjs: 1.5,
  nodeJitlessOverQuickjs: 0.6,
  jscOverQuickjs: 0.7,
  nodeOverQuickjs: 0.08,
  jscJitOverQuickjs: 0.05,
  failedWorkloadCount: 0,
  workloadCount: 14,
  repetitions: 3,
  engineVersions: {},
  corpusCommit: "abc",
  driverVersion: 1,
  hardware: {
    os: "linux",
    arch: "x64",
    cpus: 4,
    cpuModel: "AMD EPYC 7763 64-Core Processor",
    cloud: "azure",
  },
  hardwareClassKey: "epyc-7763",
  hardwareLabel: "AMD EPYC 7763 64-Core Processor · 4 vCPU · Azure",
  compatibilityKey: "k",
};

const performanceSource = {
  repositoryUrl: "https://github.com/frostney/GocciaScript",
  workflowUrl:
    "https://github.com/frostney/GocciaScript/actions/workflows/ci.yml",
};

const performanceData: PerformanceDashboardData = {
  status: "ready",
  generatedAt: "2026-09-20T05:00:00.000Z",
  source: performanceSource,
  awfy: {
    latest: awfyPoint,
    latestComplete: awfyPoint,
    timeline: [awfyPoint],
    targets: [
      {
        name: "Richards",
        status: "degraded",
        failure: "goccia: timeout",
        unit: "microseconds",
        goccia: null,
        gocciaInterpreter: null,
        quickjs: 10,
        node: 1,
        nodeJitless: null,
        jsc: null,
        jscJit: null,
        quickjsRatio: null,
        nodeRatio: null,
        nodeJitlessRatio: null,
        jscRatio: null,
        jscJitRatio: null,
        gocciaInterpreterQuickjsRatio: null,
      },
    ],
  },
  jetstream: emptyPerformanceSuite,
};

const compatibilityData = {
  status: "ready",
  generatedAt: "2026-07-16T06:44:17.371Z",
  source: {
    repositoryUrl: "https://github.com/frostney/GocciaScript",
    workflowUrl:
      "https://github.com/frostney/GocciaScript/actions/workflows/ci.yml",
    artifactName: "test262-results",
    reportName: "test262-results.json",
    minGroupTests: 25,
  },
  latest: {
    runId: 100,
    runNumber: 829,
    title: "CI",
    headSha: "0466e9bc9dbe787f3846c783ad823eacf879f186",
    shortSha: "0466e9bc",
    runUrl: "https://github.com/frostney/GocciaScript/actions/runs/100",
    createdAt: "2026-07-16T05:48:46.000Z",
    updatedAt: "2026-07-16T06:18:39.420Z",
    artifactId: 100,
    artifactCreatedAt: "2026-07-16T06:18:39.420Z",
    jsonUrl: "/api/test262/results/100",
    summary: {
      totalDiscovered: 100,
      totalRun: 100,
      passed: 99,
      failed: 1,
      wrapperInfraFailures: 0,
      timeouts: 0,
      durationSeconds: 10,
      byCategory: [
        {
          category: "language",
          run: 50,
          passed: 50,
          failed: 0,
          wrapperInfra: 0,
          timeouts: 0,
        },
        {
          category: "staging",
          run: 50,
          passed: 49,
          failed: 1,
          wrapperInfra: 0,
          timeouts: 0,
        },
      ],
    },
  },
  timeline: [],
  leastCovered: [],
  mostCovered: [],
} satisfies Test262DashboardData;

describe("acceptsMarkdown", () => {
  test("requires an explicit text/markdown accept entry", () => {
    expect(acceptsMarkdown(null)).toBe(false);
    expect(acceptsMarkdown("")).toBe(false);
    expect(
      acceptsMarkdown(
        "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
      ),
    ).toBe(false);
    expect(acceptsMarkdown("*/*")).toBe(false);
  });

  test("accepts text/markdown with optional parameters", () => {
    expect(acceptsMarkdown("text/markdown")).toBe(true);
    expect(acceptsMarkdown("text/html, text/markdown;q=0.7")).toBe(true);
    expect(acceptsMarkdown("TEXT/MARKDOWN; charset=utf-8")).toBe(true);
  });

  test("ignores text/markdown when q=0", () => {
    expect(acceptsMarkdown("text/markdown;q=0")).toBe(false);
  });

  test("normalizes text/markdown quality values", () => {
    expect(acceptsMarkdown("text/markdown;q=1.5")).toBe(true);
    expect(acceptsMarkdown("text/markdown;q=-1")).toBe(false);
    expect(acceptsMarkdown("text/markdown;q=abc")).toBe(false);
  });
});

describe("markdown response headers", () => {
  test("set markdown content type, vary, and token count", () => {
    const markdown = "# Title\n\nSome markdown content.";
    const headers = markdownResponseHeaders(markdown);

    expect(headers.get("content-type")).toBe(MARKDOWN_CONTENT_TYPE);
    expect(headers.get("vary")).toBe("Accept");
    expect(headers.get("x-markdown-tokens")).toBe(
      String(estimateMarkdownTokens(markdown)),
    );
  });
});

describe("resolveMarkdownRoute", () => {
  test("maps HTML page paths to markdown routes", () => {
    expect(resolveMarkdownRoute(undefined)).toEqual({ kind: "home" });
    expect(resolveMarkdownRoute([])).toEqual({ kind: "home" });
    expect(resolveMarkdownRoute(["docs"])).toEqual({
      kind: "docs",
      id: "readme",
    });
    expect(resolveMarkdownRoute(["docs", "language"])).toEqual({
      kind: "docs",
      id: "language",
    });
    expect(resolveMarkdownRoute(["installation"])).toEqual({
      kind: "installation",
    });
    expect(resolveMarkdownRoute(["compatibility"])).toEqual({
      kind: "compatibility",
    });
    expect(resolveMarkdownRoute(["performance"])).toEqual({
      kind: "performance",
    });
    expect(resolveMarkdownRoute(["playground"])).toEqual({
      kind: "playground",
    });
    expect(resolveMarkdownRoute(["sandbox"])).toEqual({ kind: "sandbox" });
  });

  test("does not invent markdown for unknown routes", () => {
    expect(resolveMarkdownRoute(["api", "execute"])).toBeNull();
    expect(resolveMarkdownRoute(["missing"])).toBeNull();
    expect(resolveMarkdownRoute(["docs", "missing"])).toBeNull();
  });
});

describe("createSiteMarkdown", () => {
  test("serializes frontmatter scalars with YAML-safe quoting", () => {
    expect(yamlScalar('Title: "quoted"\nnext')).toBe(
      '"Title: \\"quoted\\"\\nnext"',
    );
  });

  test("returns markdown for the playground selected example", async () => {
    const markdown = await createSiteMarkdown(
      ["playground"],
      new URLSearchParams("example=coffee"),
    );

    expect(markdown).toContain("# Playground");
    expect(markdown).toContain("CoffeeShop");
    expect(markdown).toContain("```js");
  });

  test("describes the sandbox flow with the inputs sandbox mode accepts", async () => {
    const markdown = (await createSiteMarkdown(["sandbox"])) ?? "";
    const flow = markdown.slice(
      markdown.indexOf("## Agent flow"),
      markdown.indexOf("## Virtual filesystem runner"),
    );

    expect(flow).toContain("`--copy` inputs");
    expect(flow).toContain("`--modules`");
    // Sandbox mode rejects --globals and ignores config globals.
    expect(flow).not.toMatch(/globals/i);
  });

  test("home Markdown leads with live evidence and production guidance", () => {
    const markdown = renderHomeMarkdown(
      {
        tagName: "v0.15.0",
        htmlUrl:
          "https://github.com/frostney/GocciaScript/releases/tag/v0.15.0",
        publishedAt: "2026-10-01T00:00:00Z",
        name: "GocciaScript 0.15.0",
      },
      compatibilityData,
    );
    const { passed, totalRun } = compatibilityData.latest.summary;

    expect(markdown.indexOf("## Evidence")).toBeLessThan(
      markdown.indexOf("## Quick install"),
    );
    expect(markdown).toContain(
      `${passed} of ${totalRun} runs passing (${compatibilityPercent(passed, totalRun)})`,
    );
    expect(markdown).toContain(
      "The latest published report, Annex B excluded, has",
    );
    expect(markdown).toContain(
      "by area on the compatibility dashboard](/compatibility)",
    );
    expect(markdown).toContain(
      "40,000+ JavaScript tests run on every pull request that changes the engine",
    );
    expect(markdown).toContain("checked against Bun and Vitest");
    expect(markdown).toContain("/actions/workflows/fuzz.yml");
    expect(markdown).toContain("/actions/workflows/gc-stress.yml");
    expect(markdown).toContain(
      "Shotcup's hosted sandboxes](https://shotcup.dev)",
    );
    expect(markdown).toContain("**Prebuilt for six targets.**");
    expect(markdown).toContain(PRODUCTION_READY_ANSWER);
    expect(markdown).toContain(NATIVE_PLATFORM_DESCRIPTION);
    expect(markdown).toContain(
      "Pre-1.0: the host API and flags may change between releases; pin a version.",
    );
  });

  test("home Markdown names the Annex B exclusion only while the run leaves annexB out", () => {
    const summary = compatibilityData.latest.summary;
    const markdown = renderHomeMarkdown(null, {
      ...compatibilityData,
      latest: {
        ...compatibilityData.latest,
        summary: {
          ...summary,
          byCategory: [
            ...summary.byCategory,
            {
              category: "annexB",
              run: 10,
              passed: 10,
              failed: 0,
              wrapperInfra: 0,
              timeouts: 0,
            },
          ],
        },
      },
    });

    expect(markdown).toContain("The latest published report has ");
    expect(markdown).not.toContain("Annex B excluded");
  });

  test("home Markdown links to conformance evidence without inventing a result", () => {
    const markdown = renderHomeMarkdown(null, {
      ...compatibilityData,
      status: "empty",
      latest: null,
    });

    expect(markdown).toContain(
      "by area on the compatibility dashboard](/compatibility)",
    );
    expect(markdown).not.toContain("runs passing (");
    expect(markdown).not.toContain("undefined");
  });

  test("renders a concise live compatibility alternate from dashboard data", () => {
    const markdown = renderCompatibilityMarkdown(compatibilityData);

    expect(markdown).toContain(
      "concise Markdown representation of the authoritative GocciaScript compatibility page",
    );
    expect(markdown).toContain(
      "Overall test262 corpus pass rate: **99.0%** (99 passed / 100 runs)",
    );
    expect(markdown).toContain("| language | 100.0% | 50 / 50 | n/a | n/a |");
    expect(markdown).toContain("- Test files discovered: 100");
    expect(markdown).toContain(
      "Every pass and fail count is a count of runs, not of test files",
    );
    // A report without modes must not show a guessed split.
    expect(markdown).toContain("Per-mode figures are not available");
    expect(markdown).not.toContain("| Mode |");
    expect(markdown).toContain("- Commit: `0466e9bc`");
    expect(markdown).toContain(
      "- CI run: [#829](https://github.com/frostney/GocciaScript/actions/runs/100)",
    );
    expect(markdown).not.toContain("/api/test262/latest");
  });

  test("renders strict and non-strict figures when the report records modes", () => {
    const counts = { failed: 0, wrapperInfra: 0, timeouts: 0 };
    const summary = compatibilityData.latest.summary;
    const withModes = {
      ...compatibilityData,
      latest: {
        ...compatibilityData.latest,
        summary: {
          ...summary,
          byMode: {
            "non-strict": { run: 60, passed: 60, ...counts },
            strict: { run: 40, passed: 39, ...counts, failed: 1 },
          },
          byCategory: summary.byCategory.map((category) => ({
            ...category,
            byMode: {
              "non-strict": { run: 25, passed: 25, ...counts },
              strict: { run: 25, passed: category.passed - 25, ...counts },
            },
          })),
        },
      },
    };
    const markdown = renderCompatibilityMarkdown(withModes);

    expect(markdown).toContain("| Non-strict | 100.0% | 60 / 60 | 0 | 0 |");
    expect(markdown).toContain("| Strict | 97.5% | 39 / 40 | 1 | 0 |");
    expect(markdown).toContain(
      "| language | 100.0% | 50 / 50 | 100.0% | 100.0% |",
    );
    expect(markdown).toContain(
      "| staging | 98.0% | 49 / 50 | 100.0% | 96.0% |",
    );
    expect(markdown).not.toContain("Per-mode figures are not available");
    expect(renderHomeMarkdown(null, withModes)).toContain(
      "(99.0%; non-strict 100.0%, strict 97.5%)",
    );
  });

  test("renders a performance alternate from dashboard data", () => {
    const markdown = renderPerformanceMarkdown(performanceData);

    expect(markdown).toContain("# Performance Barometer");
    expect(markdown).toContain("## Are We Fast Yet");
    expect(markdown).toContain(
      "- Goccia interpreter (the target: below 1.00x): **1.50x**",
    );
    expect(markdown).toContain("- Goccia with JIT: **0.25x**");
    expect(markdown).toContain(
      "- Node.js --jitless, interpreter-class context: **0.60x**",
    );
    expect(markdown).toContain(
      "- JSC (no JIT), interpreter-class context: **0.70x**",
    );
    expect(markdown).toContain("- Node.js with JIT (for scale): **0.08x**");
    expect(markdown).toContain("- JSC with JIT (for scale): **0.05x**");
    expect(markdown).toContain(
      "Node.js and JSC, each with its JIT, are shown for scale",
    );
    expect(markdown).toContain(
      "Node.js with --jitless and JavaScriptCore (JSC) with its JIT off are interpreter-class context comparators that the target does not count",
    );
    expect(markdown).toContain("- Workloads: 14 (0 failed)");
    expect(markdown).toContain(
      "- Runner: AMD EPYC 7763 64-Core Processor · 4 vCPU · Azure",
    );
    expect(markdown).toContain(
      "- CI run: [#912](https://github.com/frostney/GocciaScript/actions/runs/200)",
    );
    expect(markdown).toContain(
      "- Degraded workloads in the latest report: Richards",
    );
    expect(markdown).toContain("## JetStream 3");
    expect(markdown).toContain("No complete report has been retained yet.");
  });

  test("names the run degraded workloads come from when it is incomplete", () => {
    const incomplete = {
      ...awfyPoint,
      runId: 201,
      runNumber: 913,
      runUrl: "https://github.com/frostney/GocciaScript/actions/runs/201",
      createdAt: "2026-09-21T04:00:00.000Z",
      complete: false,
    };
    const markdown = renderPerformanceMarkdown({
      ...performanceData,
      awfy: {
        ...performanceData.awfy,
        latest: incomplete,
        latestComplete: { ...awfyPoint, stale: true },
      },
    });

    expect(markdown).toContain(
      "- CI run: [#912](https://github.com/frostney/GocciaScript/actions/runs/200)",
    );
    expect(markdown).toContain(
      "- Degraded workloads in the latest report ([#913](https://github.com/frostney/GocciaScript/actions/runs/201),",
    );
    expect(markdown).toContain("): Richards");
  });

  test.each([
    [
      "needs-blob-credentials",
      "Failed to read performance reports: No blob credentials found.",
    ],
    ["empty", "No performance barometer reports were found."],
    ["error", "Failed to read performance reports: fetch failed"],
  ] as const)("keeps the performance alternate and the dashboard's diagnosis when %s", (status, message) => {
    const markdown = renderPerformanceMarkdown({
      status,
      message,
      generatedAt: "2026-09-20T05:00:00.000Z",
      source: performanceSource,
      awfy: emptyPerformanceSuite,
      jetstream: emptyPerformanceSuite,
    });

    // The HTML dashboard shows the loader's message; so does the Markdown.
    expect(markdown).toContain(message);
    expect(markdown).toContain("[Open the dashboard](/performance)");
  });

  test("keeps a generic diagnosis when the unavailable data has no message", () => {
    const markdown = renderPerformanceMarkdown({
      status: "error",
      generatedAt: "2026-09-20T05:00:00.000Z",
      source: performanceSource,
      awfy: emptyPerformanceSuite,
      jetstream: emptyPerformanceSuite,
    });

    expect(markdown).toContain("temporarily unavailable");
    expect(markdown).not.toContain("undefined");
  });

  test("carries the test262 dashboard's diagnosis when no result is available", () => {
    const message =
      "Failed to read test262 reports from Vercel Blob: fetch failed";
    const markdown = renderCompatibilityMarkdown({
      ...compatibilityData,
      status: "error",
      message,
      latest: null,
    } as Parameters<typeof renderCompatibilityMarkdown>[0]);

    expect(markdown).toContain(message);
    expect(markdown).toContain("Open the HTML dashboard or CI workflow");
  });

  test("keeps a generic test262 diagnosis when there is no message", () => {
    const markdown = renderCompatibilityMarkdown({
      ...compatibilityData,
      status: "error",
      latest: null,
    } as Parameters<typeof renderCompatibilityMarkdown>[0]);

    expect(markdown).toContain("temporarily unavailable");
    expect(markdown).not.toContain("undefined");
  });
});
