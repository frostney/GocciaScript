import {
  afterAll,
  afterEach,
  beforeAll,
  describe,
  expect,
  mock,
  setSystemTime,
  spyOn,
  test,
} from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { Results } from "@/components/results";
import { CHECKS, type CheckResult } from "@/lib/check-runs";
import { performanceView } from "@/lib/performance-view";
import {
  ABOUT_TEST262,
  checkState,
  checksSummary,
  conformanceDay,
  linkText,
  performanceRange,
  RESULT_UNREADABLE,
  RESULTS_READING,
} from "@/lib/results-text";
import { renderResultsMarkdown } from "@/lib/site-markdown";
import type { Test262DashboardData } from "@/lib/test262-dashboard";
import { EPYC, performanceData, run, suite, XEON } from "./performance-fixture";

// The cache works only inside Next.js.
mock.module("next/cache", () => ({ unstable_cache: (load: unknown) => load }));
const { loadCheckResults, loadUncachedCheckRun } = await import(
  "@/lib/check-runs"
);

beforeAll(() => {
  setSystemTime(new Date("2026-12-24T08:00:00Z"));
});
afterAll(() => {
  setSystemTime();
});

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

/** What the page gets when nothing can be read. */
const nothing = {
  test262: { status: "error", latest: null } as Test262DashboardData,
  performance: {
    status: "error",
    suites: { awfy: null, jetstream: null },
  } as typeof performance,
  checks: checks(null, null, null, null),
};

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
    const html = page(nothing);
    expect(html).toContain("test262, JavaScript&#x27;s own test suite</h2>");
    expect(html.match(/cannot be read right now/g)).toHaveLength(2);
    expect(html).toContain("There is no result to show right now");
    expect(html).toContain('href="https://example.test/ci.yml"');
    expect(html).not.toMatch(/Faster than|passed when|undefined|null/);
  });

  test("has the same results and links as its Markdown", () => {
    const links = (text: string, pattern: RegExp) =>
      [...text.matchAll(pattern)].map(([, href]) => href);
    const all = { test262, performance, checks: allPassed };
    const range = performance.suites.awfy;
    for (const { props, only } of [
      {
        props: all,
        only: [
          checksSummary(allPassed),
          conformanceDay("2026-12-23T22:48:11.000Z"),
          range ? performanceRange(range) : "",
        ],
      },
      {
        props: {
          ...all,
          checks: checks("passed", "failed", "passed", "unfinished"),
        },
        only: ["Two of these 4 checks did not pass when they last ran."],
      },
      { props: nothing, only: [RESULT_UNREADABLE] },
    ]) {
      const html = page(props).replaceAll("&#x27;", "'");
      const markdown = renderResultsMarkdown(
        props.test262,
        props.performance,
        props.checks,
      );
      expect(links(markdown, /\]\(([^)]+)\)/g)).toEqual(
        links(html, /href="([^"]+)"/g),
      );
      const said = [
        ...links(html, /<h[12][^>]*>([^<]+)</g),
        RESULTS_READING,
        ABOUT_TEST262,
        ...props.checks.flatMap((check) => [
          check.when,
          check.what,
          checkState(check),
          linkText(check),
        ]),
        ...only,
      ];
      for (const text of said) {
        expect(text).not.toBe("");
        expect(html).toContain(text);
        expect(markdown).toContain(text);
      }
      expect(markdown).not.toContain("\n\n\n");
    }
  });

  test("shows a check that failed, and one that did not finish", () => {
    const html = page({
      checks: checks("passed", "failed", "passed", "unfinished"),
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
    expect(checksSummary(checks("passed", "failed", "passed", "passed"))).toBe(
      "One of these 4 checks did not pass when it last ran.",
    );
    expect(checksSummary(checks(null, "passed", "passed", "passed"))).toBe("");
    expect(checksSummary(checks(null, "failed", "passed", "passed"))).toBe("");
  });

  test("names the year of a result from another one", () => {
    expect(conformanceDay("2025-12-23T22:48:11Z")).toBe(
      "The latest run was on 23 December 2025.",
    );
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
  const github = (...conclusions: (string | null)[]) => {
    const asked: URL[] = [];
    globalThis.fetch = mock(async (input: string) => {
      const url = new URL(input);
      asked.push(url);
      return Response.json({
        workflow_runs: conclusions
          .slice(0, Number(url.searchParams.get("per_page")))
          .map((conclusion, index) => ({
            conclusion,
            created_at: "2026-12-22T09:41:19Z",
            run_started_at: "2026-12-23T09:41:19Z",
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
    expect(asked[0].pathname).toEndWith("/actions/workflows/fuzz.yml/runs");
    expect(Object.fromEntries(asked[0].searchParams)).toEqual({
      branch: "main",
      status: "completed",
      exclude_pull_requests: "true",
      per_page: "1",
    });
    github();
    expect(await loadUncachedCheckRun(fuzz)).toBeNull();
  });

  test("never passes over a run that failed or did not finish", async () => {
    for (const [conclusion, outcome] of [
      ["failure", "failed"],
      ["startup_failure", "failed"],
      ["timed_out", "unfinished"],
      ["cancelled", "unfinished"],
      [null, "unfinished"],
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
    await expect(loadUncachedCheckRun(fuzz)).rejects.toThrow("403");
  });

  test("has no result for a check that GitHub does not answer for", async () => {
    const logged = spyOn(console, "error").mockImplementation(() => {});
    globalThis.fetch = (async () =>
      new Response("", { status: 500 })) as unknown as typeof fetch;
    const results = await loadCheckResults();
    expect(results.map(({ latest }) => latest)).toEqual([
      null,
      null,
      null,
      null,
    ]);
    expect(results[0].runsUrl).toBe(
      "https://github.com/frostney/GocciaScript/actions/workflows/ci.yml?query=branch%3Amain",
    );
    expect(logged).toHaveBeenCalledTimes(4);
    logged.mockRestore();
  });
});
