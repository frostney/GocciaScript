import { describe, expect, test } from "bun:test";
import {
  AppRouterContext,
  type AppRouterInstance,
} from "next/dist/shared/lib/app-router-context.shared-runtime";
import { renderToStaticMarkup } from "react-dom/server";
import { Compatibility, compatibilityHref } from "@/components/compatibility";
import {
  compatibilityFigures,
  compatibilityTimeline,
} from "@/lib/compatibility-view";
import {
  createTest262DashboardData,
  createTest262DashboardFallback,
  type Test262Record,
  type Test262SuiteSummary,
  type Test262TimelinePoint,
} from "@/lib/test262-dashboard";
import { onTheDayOfTheFixtures } from "./today-fixture";

onTheDayOfTheFixtures();

type Category = Test262SuiteSummary["byCategory"][number];

const runs = (run: number, passed: number) => ({
  run,
  passed,
  failed: run - passed,
  wrapperInfra: 0,
  timeouts: 0,
});

/** A run's summary: each area once, with its tests as [passed, total]. */
function summary(
  areas: Record<string, [number, number]>,
  { modes = true, tests = true } = {},
): Test262SuiteSummary {
  const twice = modes ? 2 : 1;
  const counted = (passed: number, total: number) => ({
    ...(tests && { tests: { passed, total } }),
    ...(modes && {
      byMode: { "non-strict": runs(total, total), strict: runs(total, passed) },
    }),
  });
  const passed = Object.values(areas).reduce((sum, [one]) => sum + one, 0);
  const total = Object.values(areas).reduce((sum, [, one]) => sum + one, 0);
  return {
    totalDiscovered: total,
    totalRun: total * twice,
    passed: passed + (modes ? total : 0),
    failed: total - passed,
    wrapperInfraFailures: 0,
    timeouts: 0,
    durationSeconds: 222,
    ...counted(passed, total),
    byCategory: Object.entries(areas).map(
      ([category, [passed, total]]): Category => ({
        category,
        ...runs(total * twice, passed + (modes ? total : 0)),
        ...counted(passed, total),
      }),
    ),
  };
}

const point = (
  createdAt: string,
  summary: Test262SuiteSummary,
): Test262TimelinePoint => ({
  runId: Date.parse(createdAt),
  runNumber: 7,
  title: "CI",
  headSha: "abc1234",
  shortSha: "abc1234",
  runUrl: "https://example.test/runs/1",
  createdAt,
  updatedAt: createdAt,
  artifactId: 1,
  artifactCreatedAt: createdAt,
  jsonUrl: "/api/test262/results/1",
  summary,
});

const latest = summary({
  annexB: [10, 10],
  "built-ins": [50, 50],
  language: [40, 40],
});

const dataOf = (
  timeline: Test262TimelinePoint[],
  results: Test262Record[] = [],
) =>
  createTest262DashboardData({
    generatedAt: "2026-12-23T12:00:00.000Z",
    timeline,
    latestReport: {
      summary: timeline.at(-1)?.summary ?? latest,
      results,
    },
  });

const data = dataOf([
  point(
    "2026-05-01T10:00:00Z",
    summary({ language: [10, 40] }, { modes: false, tests: false }),
  ),
  point(
    "2026-12-01T10:00:00Z",
    summary({ language: [30, 40] }, { tests: false }),
  ),
  point("2026-12-22T10:00:00Z", summary({ language: [39, 40] })),
  point("2026-12-23T10:00:00Z", latest),
]);

describe("compatibility timeline", () => {
  test("starts a new line where the tests were counted in another way", () => {
    const points = compatibilityTimeline(data, undefined, "all");
    expect(
      points.map(({ line, count }) => [line, count.unit, count.total]),
    ).toEqual([
      [1, "tests", 40],
      [2, "runs", 80],
      [3, "tests", 40],
      [3, "tests", 100],
    ]);
    expect(points[2].share).toBe(0.975);
    expect(points[0].minutes).toBe(3.7);
  });

  test("starts an area's line at the first run that has it", () => {
    expect(
      compatibilityTimeline(data, "annexB", "all").map(({ at }) => at),
    ).toEqual(["2026-12-23T10:00:00Z"]);
  });

  test("breaks the line at a run without the area, or without a result", () => {
    const language = summary({ language: [40, 40] });
    const gaps = dataOf([
      point("2026-12-20T10:00:00Z", language),
      point("2026-12-21T10:00:00Z", summary({ annexB: [10, 10] })),
      point("2026-12-22T10:00:00Z", language),
      point("2026-12-23T10:00:00Z", summary({ language: [0, 0] })),
      point("2026-12-24T10:00:00Z", language),
    ]);
    const lines = compatibilityTimeline(gaps, "language", "all");
    expect(lines.map(({ line }) => line)).toEqual([1, 2, 3]);
  });

  test("counts the days of a range back from the last run's", () => {
    const days = dataOf(
      ["2026-12-09", "2026-12-10", "2026-12-11", "2026-12-23"].map((day) =>
        point(`${day}T10:00:00Z`, latest),
      ),
    );
    // 14 days, with 23 December as the last.
    expect(
      compatibilityTimeline(days, undefined, "14d").map(({ at }) =>
        at.slice(0, 10),
      ),
    ).toEqual(["2026-12-10", "2026-12-11", "2026-12-23"]);
    expect(compatibilityTimeline(data, "language", "30d")).toHaveLength(3);
  });
});

describe("compatibility page", () => {
  const page = (props: Partial<Parameters<typeof Compatibility>[0]> = {}) =>
    renderToStaticMarkup(
      <AppRouterContext value={{} as AppRouterInstance}>
        <Compatibility data={data} {...props} />
      </AppRouterContext>,
    );

  test("leads with the count, each area, and what is not covered", () => {
    const html = page();
    expect(html).toContain("100 of 100 tests of test262 pass</h1>");
    expect(html).toContain("Latest run: 23 December.");
    expect(html).not.toContain("did not pass");
    // Language is first, whatever the report's order.
    expect(html.indexOf(">Language</h3>")).toBeLessThan(
      html.indexOf(">Annex B</h3>"),
    );
    expect(html).toContain("40 of 40 tests<");
    expect(html).toContain("What the count does not tell you</h2>");
    expect(html).toContain('href="/docs/language-tables#tc39-proposals"');
    expect(html).toContain(
      "Counted as runs, 100 of 100 non-strict and 100 of 100 strict runs pass.",
    );
  });

  test("says how many runs fail, and never rounds a share up to 100%", () => {
    const html = page({
      data: dataOf([
        point("2026-12-23T10:00:00Z", summary({ language: [3999, 4000] })),
      ]),
    });
    expect(html).toContain("3,999 of 4,000 tests of test262 pass</h1>");
    expect(html).toContain("1 test did not pass");
    expect(html).toContain("3,999 of 4,000 tests, &gt;99.9%");
  });

  test("shows the area and the days the address names", () => {
    const html = page({ area: "language", range: "14d" });
    expect(html).toContain(
      "Language, in the last run of each day since 22 December.",
    );
    expect(html).toContain('aria-valuemax="2"');
    expect(html).toContain(
      'aria-valuetext="23 December, 10:00 UTC: 100.0%, 40 of 40 tests pass"',
    );
    expect(html).toContain('href="/compatibility?area=language&amp;range=30d"');
    // Neither names one the page has.
    expect(page({ area: "gone", range: "x" })).toBe(page());
    expect(compatibilityHref("all")).toBe("/compatibility");
  });

  test("shows how long the whole suite took on days without the area", () => {
    const html = page({ area: "annexB" });
    // The runs of each chart: the share's, and the duration's.
    expect(
      [...html.matchAll(/aria-valuemax="(\d+)"/g)].map(([, runs]) => runs),
    ).toEqual(["1", "4"]);
  });

  test("offers no area without a test", () => {
    const html = page({
      data: dataOf([
        ...data.timeline.slice(0, -1),
        point(
          "2026-12-23T10:00:00Z",
          summary({ language: [40, 40], b: [0, 0] }),
        ),
      ]),
      area: "b",
    });
    expect(html).toContain("All tests, in the last run of each day");
    expect(html).not.toContain("0 of 0");
  });

  test("shows a report without modes or test counts, and names its year", () => {
    const html = page({
      data: dataOf([
        point("2026-12-30T10:00:00Z", latest),
        point(
          "2027-01-02T10:00:00Z",
          summary({ language: [39, 40] }, { modes: false, tests: false }),
        ),
      ]),
    });
    expect(html).toContain("39 of 40 tests of test262 pass</h1>");
    expect(html).toContain("does not say which mode each test ran in");
    expect(html).toContain("Latest run: 2 January 2027.");
    expect(html).toContain("since 30 December 2026.");
    expect(html).not.toContain("undefined");
  });

  test("keeps the old page's anchors", () => {
    const html = page();
    for (const id of [
      "test262-categories",
      "test262-timeline",
      "test262-duration",
      "test262-modes",
      "least-covered-groups",
    ]) {
      expect(html).toContain(`id="${id}"`);
    }
  });

  test("says why there is nothing to show, and still what is not covered", () => {
    const html = page({
      data: createTest262DashboardFallback("error", "Failed to read: 503"),
    });
    expect(html).toContain("test262, JavaScript&#x27;s own test suite</h1>");
    expect(html).toContain("Failed to read: 503");
    expect(html).toContain("What the count does not tell you");
    expect(html).not.toContain("Over time");
    expect(html).not.toContain("undefined");
  });

  test("has the areas, the lowest path groups and every day as tables", () => {
    const rec = (id: string, mode: Test262Record["mode"], pass: boolean) =>
      ({ id, mode, status: pass ? "PASS" : "FAIL" }) as Test262Record;
    // Strict fails 5 of the first group. The second has no non-strict run.
    const results = [
      ...Array.from({ length: 25 }, (_, i) => [
        rec(`language/both/t-${i}.js`, "non-strict", true),
        rec(`language/both/t-${i}.js`, "strict", i >= 5),
      ]).flat(),
      ...Array.from({ length: 25 }, (_, i) =>
        rec(`language/strictonly/t-${i}.js`, "strict", true),
      ),
    ];
    const withGroups = dataOf(data.timeline, results);
    if (!withGroups.latest) throw new Error("no latest run");
    const [areas, groups, days] = compatibilityFigures(
      withGroups,
      withGroups.latest,
      compatibilityTimeline(withGroups, "annexB", "all"),
      compatibilityTimeline(withGroups, undefined, "all"),
      "Annex B",
    );
    expect(areas.rows[0]).toEqual([
      "Language",
      "40 of 40 tests",
      "100.0%",
      "100.0%",
      "100.0%",
    ]);
    expect(groups.rows).toEqual([
      ["language/both", "20 of 25 tests", "80.0%", "100.0%", "80.0%"],
      ["language/strictonly", "25 of 25 tests", "100.0%", "n/a", "100.0%"],
    ]);
    // Each day a chart shows, the area's or the whole suite's.
    expect(days.rows).toEqual([
      ["23 December", "10 of 10 tests", "100.0%", "3.7 min"],
      ["22 December", "n/a", "n/a", "3.7 min"],
      ["1 December", "n/a", "n/a", "3.7 min"],
      ["1 May", "n/a", "n/a", "3.7 min"],
    ]);
  });
});
