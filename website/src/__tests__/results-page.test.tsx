import { afterEach, describe, expect, mock, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { Results } from "@/components/results";
import {
  CHECKS,
  type CheckResult,
  loadUncachedCheckRun,
} from "@/lib/check-runs";
import { performanceView } from "@/lib/performance-view";
import {
  checkState,
  checksSummary,
  performanceRange,
} from "@/lib/results-text";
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

/** The checks, with the outcome of each in turn: null when it is not known. */
const checks = (
  ...outcomes: (NonNullable<CheckResult["latest"]>["outcome"] | null)[]
): CheckResult[] =>
  CHECKS.map((check, index) => {
    const outcome = outcomes[index];
    return {
      ...check,
      runsUrl: `https://example.test/${check.workflow}`,
      latest: outcome && {
        outcome,
        at: "2026-12-23T09:41:19Z",
        url: `https://example.test/runs/${index}`,
      },
    };
  });

const allPassed = checks("passed", "passed", "passed", "passed");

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
    expect(html).toContain("There is no result to show right now");
    expect(html).toContain('href="https://example.test/ci.yml"');
    expect(html).not.toMatch(/Faster than|passed when|undefined|null/);
  });

  test("has the same results and links as its Markdown", () => {
    const links = (text: string, pattern: RegExp) =>
      [...text.matchAll(pattern)].map(([, href]) => href);
    for (const states of [
      allPassed,
      checks("passed", "failed", null, "unfinished"),
    ]) {
      const html = page({ checks: states });
      const markdown = renderResultsMarkdown(test262, performance, states);
      expect(links(markdown, /\]\(([^)]+)\)/g)).toEqual(
        links(html, /href="([^"]+)"/g),
      );
      const said = [
        ...links(html, /<h[12][^>]*>([^<]+)</g),
        ...states.map(checkState),
        checksSummary(states),
        "The latest run was on 23 December.",
      ];
      for (const text of said) {
        expect(html).toContain(text);
        expect(markdown).toContain(text);
      }
    }
  });

  test("shows a check that failed, and one that did not finish", () => {
    const html = page({
      checks: checks("passed", "failed", null, "unfinished"),
    });
    expect(html).toContain("Two of these 4 checks did not pass when they");
    expect(html).toContain("Failed on 23 December");
    expect(html).toContain('aria-label="Failed"');
    expect(html).toContain("Did not finish on 23 December");
    expect(html).toContain('href="https://example.test/runs/1"');
  });
});

describe("results page texts", () => {
  test("counts the checks that did not pass, and says nothing it does not know", () => {
    expect(checksSummary(checks(null, "failed", "passed", "passed"))).toBe(
      "One of these 4 checks did not pass when it last ran.",
    );
    expect(checksSummary(checks(null, "passed", "passed", "passed"))).toBe("");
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
  /** Answers with runs that ended this way, newest first. */
  const github = (...conclusions: string[]) => {
    const asked: URLSearchParams[] = [];
    globalThis.fetch = mock(async (input: string) => {
      const query = new URL(input).searchParams;
      asked.push(query);
      return Response.json({
        workflow_runs: conclusions
          .slice(0, Number(query.get("per_page")))
          .map((conclusion, index) => ({
            conclusion,
            created_at: "2026-12-23T09:41:19Z",
            html_url: `https://example.test/${index}`,
          })),
      });
    }) as unknown as typeof fetch;
    return asked;
  };
  const [ci, fuzz] = CHECKS;

  test("takes the newest run on main that ended", async () => {
    const asked = github("success", "failure");
    expect(await loadUncachedCheckRun(fuzz)).toEqual({
      outcome: "passed",
      at: "2026-12-23T09:41:19Z",
      url: "https://example.test/0",
    });
    expect([asked[0].get("branch"), asked[0].get("status")]).toEqual([
      "main",
      "completed",
    ]);
    github();
    expect(await loadUncachedCheckRun(fuzz)).toBeNull();
  });

  test("never passes over a run that failed or did not finish", async () => {
    for (const [conclusion, outcome] of [
      ["failure", "failed"],
      ["startup_failure", "failed"],
      ["timed_out", "unfinished"],
      ["cancelled", "unfinished"],
    ]) {
      github(conclusion, "success");
      expect((await loadUncachedCheckRun(fuzz))?.outcome).toBe(
        outcome as "failed",
      );
    }
  });

  test("passes over a CI run that the next push cancelled", async () => {
    github("cancelled", "cancelled", "failure", "success");
    expect(await loadUncachedCheckRun(ci)).toMatchObject({
      outcome: "failed",
      url: "https://example.test/2",
    });
  });

  test("throws when GitHub refuses, so that the refusal is not cached", async () => {
    globalThis.fetch = (async () =>
      new Response("", { status: 403 })) as unknown as typeof fetch;
    expect(loadUncachedCheckRun(fuzz)).rejects.toThrow("403");
  });
});
