import { afterEach, describe, expect, mock, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { Results } from "@/components/results";
import {
  CHECKS,
  type CheckResult,
  loadUncachedCheckRun,
} from "@/lib/check-runs";
import { performanceView } from "@/lib/performance-view";
import { checksSummary, performanceRange } from "@/lib/results-text";
import { renderResultsMarkdown } from "@/lib/site-markdown";
import type { Test262DashboardData } from "@/lib/test262-dashboard";
import { EPYC, performanceData, run, suite, XEON } from "./performance-fixture";

const test262 = {
  status: "ready",
  latest: {
    runUrl: "https://example.test/runs/262",
    createdAt: "2026-12-23T22:48:11.000Z",
    summary: {
      totalDiscovered: 4,
      totalRun: 6,
      passed: 5,
      tests: { passed: 3, total: 4 },
      byCategory: [],
    },
  },
} as unknown as Test262DashboardData;

const performance = performanceView(
  performanceData(
    suite([
      run("2026-12-22T14:00:00Z", XEON, 0.2, 0.8),
      run("2026-12-23T14:00:00Z", EPYC, 0.17, 0.61),
    ]),
    suite([run("2026-12-23T14:00:00Z", EPYC, 0.1, 0.6)]),
  ),
);

/** The checks, with `passed` for each in turn: null when nothing is known. */
const checks = (...passed: (boolean | null)[]): CheckResult[] =>
  CHECKS.map((check, index) => ({
    ...check,
    runsUrl: `https://example.test/${check.workflow}`,
    latest:
      passed[index] === null
        ? null
        : {
            passed: passed[index],
            at: "2026-12-23T09:41:19Z",
            url: `https://example.test/runs/${index}`,
          },
  }));

const allPassed = checks(true, true, true, true);

describe("results page", () => {
  const page = (props: Partial<Parameters<typeof Results>[0]> = {}) =>
    renderToStaticMarkup(
      <Results
        test262={test262}
        performance={performance}
        checks={allPassed}
        {...props}
      />,
    );

  test("shows each result with its figure and where to read on", () => {
    const html = page();
    expect(html).toContain("3 of 4 tests of test262 pass</h2>");
    expect(html).toContain("The latest run was on 23 December.");
    expect(html).toContain("Faster than QuickJS on every CPU we measure</h2>");
    expect(html).toContain("0.17× to 0.20× with the JIT");
    expect(html).toContain("All 4 checks passed when they last ran.");
    expect(html.match(/Passed on 23 December/g)).toHaveLength(4);
    for (const href of [
      "/compatibility",
      "https://example.test/runs/262",
      "/performance",
      "https://example.test/runs/3",
      "/docs/testing",
    ]) {
      expect(html).toContain(`href="${href}"`);
    }
  });

  test("says which result it does not have", () => {
    const html = page({
      test262: { status: "error", latest: null } as Test262DashboardData,
      performance: { status: "error", suites: { awfy: null, jetstream: null } },
      checks: checks(null, null, null, null),
    });
    expect(html).toContain("test262, JavaScript&#x27;s own test suite</h2>");
    expect(html.match(/cannot be read right now/g)).toHaveLength(2);
    expect(html).toContain("GitHub did not say how it last went");
    expect(html).toContain('href="https://example.test/ci.yml"');
    expect(html).not.toMatch(/Faster than|passed when|undefined|null/);
  });

  test("has the same results as Markdown", () => {
    const markdown = renderResultsMarkdown(
      test262,
      performance,
      checks(true, false, true, true),
    );
    expect(markdown).toContain("## 3 of 4 tests of test262 pass");
    expect(markdown).toContain(
      "[Latest test262 run](https://example.test/runs/262), 23 December, 22:48 UTC.",
    );
    expect(markdown).toContain("One of these 4 checks failed");
    expect(markdown).toContain(
      "Failed on 23 December. [Latest fuzzing and memory run](https://example.test/runs/1)",
    );
  });
});

describe("results page texts", () => {
  test("counts the checks that failed, and says nothing it does not know", () => {
    expect(checksSummary(checks(true, false, true, false))).toBe(
      "Two of these 4 checks failed when they last ran.",
    );
    expect(checksSummary(checks(null, false, true, true))).toBe(
      "One of these 4 checks failed when it last ran.",
    );
    expect(checksSummary(checks(null, true, true, true))).toBe("");
  });

  test("gives one figure when there is one CPU", () => {
    const { awfy } = performanceView(
      performanceData(
        suite([run("2026-12-23T14:00:00Z", EPYC, 0.1, 0.6)]),
        suite([]),
      ),
    ).suites;
    expect(awfy && performanceRange(awfy)).toContain(
      "0.10× with the JIT, 0.60× with the interpreter alone. Lower is faster. Measured on one CPU",
    );
  });
});

describe("check runs", () => {
  const realFetch = globalThis.fetch;
  afterEach(() => {
    globalThis.fetch = realFetch;
  });
  const github = (runs: { success?: string; failure?: string }) => {
    globalThis.fetch = mock(async (input: string) => {
      const status = new URL(input).searchParams.get("status");
      const at = runs[status as keyof typeof runs];
      return Response.json({
        workflow_runs: at
          ? [{ created_at: at, html_url: `https://example.test/${status}` }]
          : [],
      });
    }) as unknown as typeof fetch;
  };

  test("takes the newer of the last run that passed and the last that failed", async () => {
    const older = "2026-12-22T09:55:36Z";
    const newer = "2026-12-23T09:41:19Z";
    github({ success: newer, failure: older });
    expect(await loadUncachedCheckRun("fuzz.yml")).toEqual({
      passed: true,
      at: newer,
      url: "https://example.test/success",
    });
    github({ success: older, failure: newer });
    expect((await loadUncachedCheckRun("fuzz.yml"))?.passed).toBe(false);
    github({ failure: newer });
    expect((await loadUncachedCheckRun("fuzz.yml"))?.passed).toBe(false);
    github({});
    expect(await loadUncachedCheckRun("fuzz.yml")).toBeNull();
  });

  test("throws when GitHub refuses, so that the refusal is not cached", async () => {
    globalThis.fetch = (async () =>
      new Response("", { status: 403 })) as unknown as typeof fetch;
    expect(loadUncachedCheckRun("fuzz.yml")).rejects.toThrow("403");
  });
});
