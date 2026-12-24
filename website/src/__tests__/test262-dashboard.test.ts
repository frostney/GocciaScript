import { describe, expect, test } from "bun:test";
import { deflateRawSync } from "node:zlib";
import type { Test262BlobRun } from "@/lib/test262-blob-store";
import { test262FigureText } from "@/lib/test262-counts";
import {
  createTest262DashboardData,
  createTest262DashboardFallback,
  extractJsonFromZip,
  groupCoverage,
  latestTest262Summary,
  normalizeTest262Report,
  rankGroupCoverage,
  readNewestValidTest262Report,
  type Test262DashboardData,
  type Test262SuiteSummary,
  test262RunIncludesAnnexB,
} from "@/lib/test262-dashboard";

const modeCounts = (run: number, passed: number) => ({
  run,
  passed,
  failed: run - passed,
  wrapperInfra: 0,
  timeouts: 0,
});

function buildZip(name: string, text: string): Uint8Array {
  const nameBytes = Buffer.from(name);
  const raw = Buffer.from(text);
  const compressed = deflateRawSync(raw);
  const local = Buffer.alloc(30 + nameBytes.length);
  local.writeUInt32LE(0x04034b50, 0);
  local.writeUInt16LE(20, 4);
  local.writeUInt16LE(8, 8);
  local.writeUInt32LE(compressed.length, 18);
  local.writeUInt32LE(raw.length, 22);
  local.writeUInt16LE(nameBytes.length, 26);
  nameBytes.copy(local, 30);

  const central = Buffer.alloc(46 + nameBytes.length);
  central.writeUInt32LE(0x02014b50, 0);
  central.writeUInt16LE(20, 4);
  central.writeUInt16LE(20, 6);
  central.writeUInt16LE(8, 10);
  central.writeUInt32LE(compressed.length, 20);
  central.writeUInt32LE(raw.length, 24);
  central.writeUInt16LE(nameBytes.length, 28);
  nameBytes.copy(central, 46);

  const eocd = Buffer.alloc(22);
  eocd.writeUInt32LE(0x06054b50, 0);
  eocd.writeUInt16LE(1, 8);
  eocd.writeUInt16LE(1, 10);
  eocd.writeUInt32LE(central.length, 12);
  eocd.writeUInt32LE(local.length + compressed.length, 16);

  return Buffer.concat([local, compressed, central, eocd]);
}

describe("latest test262 summary selection", () => {
  const latest = {
    runId: 1,
    runNumber: 1,
    title: "CI",
    headSha: "abc1234",
    shortSha: "abc1234",
    runUrl: "https://example.test/runs/1",
    createdAt: "2026-06-10T01:00:00.000Z",
    updatedAt: "2026-06-10T01:05:00.000Z",
    artifactId: 1001,
    artifactCreatedAt: "2026-06-10T01:05:00.000Z",
    jsonUrl: "/api/test262/results/1001",
    summary: {
      totalDiscovered: 3,
      totalRun: 3,
      passed: 2,
      failed: 1,
      wrapperInfraFailures: 0,
      timeouts: 0,
      durationSeconds: 1,
      byCategory: [],
    },
  };
  const data: Test262DashboardData = {
    ...createTest262DashboardFallback("empty", "No reports"),
    status: "ready",
    latest,
    timeline: [{ ...latest, summary: { ...latest.summary, passed: 3 } }],
  };

  test("uses the ready dashboard's readable latest report, not the timeline", () => {
    expect(latestTest262Summary(data)).toEqual(latest.summary);
  });

  test("returns null when ready data has no latest report", () => {
    expect(latestTest262Summary({ ...data, latest: null })).toBeNull();
  });

  test("reports whether the run covered the annexB category", () => {
    const category = {
      run: 1,
      passed: 1,
      failed: 0,
      wrapperInfra: 0,
      timeouts: 0,
    };
    expect(test262RunIncludesAnnexB(latest.summary)).toBe(false);
    expect(
      test262RunIncludesAnnexB({
        ...latest.summary,
        byCategory: [{ category: "language", ...category }],
      }),
    ).toBe(false);
    expect(
      test262RunIncludesAnnexB({
        ...latest.summary,
        byCategory: [
          { category: "language", ...category },
          { category: "annexB", ...category },
        ],
      }),
    ).toBe(true);
  });

  test.each([
    "error",
    "empty",
    "needs-blob-credentials",
  ] as const)("returns null for %s even if a latest report is present", (status) => {
    expect(latestTest262Summary({ ...data, status })).toBeNull();
  });
});

describe("test262 dashboard data helpers", () => {
  test("normalizes report JSON and ranks path groups", () => {
    const report = normalizeTest262Report({
      summary: {
        totalDiscovered: 100,
        totalRun: 100,
        passed: 75,
        failed: 25,
        wrapperInfraFailures: 0,
        timeouts: 0,
        durationSeconds: 12,
        byCategory: [
          {
            category: "built-ins",
            run: 50,
            passed: 40,
            failed: 10,
            wrapperInfra: 0,
            timeouts: 0,
          },
        ],
      },
      results: [
        ...Array.from({ length: 30 }, (_, i) => ({
          id: `built-ins/Array/test-${i}.js`,
          status: i < 30 ? "PASS" : "FAIL",
          durationMs: 1,
          message: "ok",
        })),
        ...Array.from({ length: 30 }, (_, i) => ({
          id: `language/statements/test-${i}.js`,
          status: i < 6 ? "PASS" : "FAIL",
          durationMs: 1,
          message: "ok",
        })),
      ],
    });

    expect(report).not.toBeNull();
    if (!report) throw new Error("expected normalized report");
    const ranked = rankGroupCoverage(report);
    expect(ranked.mostCovered[0]).toMatchObject({
      key: "built-ins/Array",
      tests: 30,
      passed: 30,
    });
    expect(ranked.leastCovered[0]).toMatchObject({
      key: "language/statements",
      tests: 30,
      passed: 6,
    });
  });

  test("keeps mode and byMode, and counts a file that ran in both modes as one test", () => {
    const report = normalizeTest262Report({
      summary: {
        totalDiscovered: 30,
        totalRun: 60,
        passed: 45,
        failed: 15,
        byMode: {
          "non-strict": modeCounts(30, 30),
          strict: modeCounts(30, 15),
        },
        byCategory: [
          {
            category: "language",
            run: 60,
            passed: 45,
            failed: 15,
            byMode: {
              "non-strict": modeCounts(30, 30),
              strict: modeCounts(30, 15),
            },
          },
        ],
      },
      results: Array.from({ length: 30 }, (_, i) => [
        { id: `language/types/t-${i}.js`, mode: "non-strict", status: "PASS" },
        {
          id: `language/types/t-${i}.js`,
          mode: "strict",
          status: i < 15 ? "PASS" : "FAIL",
        },
      ]).flat(),
    });
    if (!report) throw new Error("expected normalized report");

    expect(report.summary.totalDiscovered).toBe(30);
    expect(report.summary.totalRun).toBe(60);
    expect(report.summary.byMode?.strict).toEqual(modeCounts(30, 15));
    expect(report.summary.byCategory[0]?.byMode?.["non-strict"].passed).toBe(
      30,
    );
    expect(report.results.filter((r) => r.mode === "strict")).toHaveLength(30);

    // A test that failed in one of its two modes does not pass.
    expect(report.summary.tests).toEqual({ passed: 15, total: 30 });
    expect(report.summary.byCategory[0]?.tests).toEqual({
      passed: 15,
      total: 30,
    });
    const [group] = groupCoverage(report);
    expect(group).toMatchObject({
      key: "language/types",
      tests: 30,
      passed: 15,
      passRate: 0.5,
    });
    expect(group?.byMode?.["non-strict"]).toEqual(modeCounts(30, 30));
    expect(group?.byMode?.strict).toEqual(modeCounts(30, 15));
    expect(groupCoverage(report, 31)).toEqual([]);
  });

  test("does not invent modes for a report that predates them", () => {
    const report = normalizeTest262Report({
      summary: {
        totalDiscovered: 40,
        totalRun: 40,
        passed: 30,
        failed: 10,
        byCategory: [{ category: "language", run: 40, passed: 30, failed: 10 }],
      },
      results: Array.from({ length: 40 }, (_, i) => ({
        id: `language/types/t-${i}.js`,
        status: i < 30 ? "PASS" : "FAIL",
      })),
    });
    if (!report) throw new Error("expected normalized report");

    expect(report.summary.byMode).toBeUndefined();
    expect(report.summary.byCategory[0]?.byMode).toBeUndefined();
    expect("byMode" in report.summary).toBe(false);
    expect(report.results.every((r) => r.mode === undefined)).toBe(true);
    const [group] = groupCoverage(report);
    expect(group).toMatchObject({ tests: 40, passed: 30 });
    expect(group?.byMode).toBeUndefined();
    // The published (re-serialized) report must not gain a mode either.
    expect(JSON.stringify(report)).not.toContain("byMode");
    expect(JSON.stringify(report)).not.toContain('"mode"');
  });

  test("treats a partial byMode or an unknown mode as unavailable", () => {
    const report = normalizeTest262Report({
      summary: {
        totalRun: 2,
        passed: 2,
        byMode: { strict: modeCounts(1, 1) },
        byCategory: [
          { category: "language", run: 2, passed: 2, byMode: "strict" },
        ],
      },
      results: [
        { id: "language/a.js", mode: "module", status: "PASS" },
        { id: "language/b.js", mode: "strict", status: "PASS" },
      ],
    });
    if (!report) throw new Error("expected normalized report");

    expect(report.summary.byMode).toBeUndefined();
    expect(report.summary.byCategory[0]?.byMode).toBeUndefined();
    expect(report.results.map((r) => r.mode)).toEqual([undefined, "strict"]);
  });

  test("counts each category from its own results", () => {
    const report = normalizeTest262Report({
      summary: {
        totalDiscovered: 3,
        totalRun: 5,
        passed: 4,
        failed: 1,
        byCategory: [
          { category: "language", run: 3, passed: 2, failed: 1 },
          { category: "built-ins", run: 2, passed: 2, failed: 0 },
        ],
      },
      results: [
        { id: "language/a.js", mode: "non-strict", status: "PASS" },
        { id: "language/a.js", mode: "strict", status: "FAIL" },
        { id: "built-ins/b.js", mode: "non-strict", status: "PASS" },
        { id: "built-ins/b.js", mode: "strict", status: "PASS" },
        { id: "language/c.js", mode: "strict", status: "PASS" },
      ],
    });
    expect(report?.summary.tests).toEqual({ passed: 2, total: 3 });
    expect(report?.summary.byCategory.map((c) => c.tests)).toEqual([
      { passed: 1, total: 2 },
      { passed: 1, total: 1 },
    ]);
  });

  test("counts a discovered test without a result as not passing", () => {
    const report = normalizeTest262Report({
      summary: { totalDiscovered: 5, totalRun: 3, passed: 2 },
      results: [
        { id: "language/a.js", status: "PASS" },
        { id: "language/b.js", status: "PASS" },
        { id: "language/c.js", status: "TIMEOUT" },
      ],
    });
    expect(report?.summary.tests).toEqual({ passed: 2, total: 5 });
  });

  test("counts no tests from a result list that lacks some of the runs", () => {
    const report = normalizeTest262Report({
      summary: { totalDiscovered: 2, totalRun: 4, passed: 4 },
      results: [{ id: "language/a.js", mode: "strict", status: "PASS" }],
    });
    expect(report && "tests" in report.summary).toBe(false);
  });

  test("extracts the JSON report from a GitHub artifact ZIP", () => {
    const json = JSON.stringify({ summary: { totalRun: 1 }, results: [] });
    const zip = buildZip("test262-results.json", json);
    expect(extractJsonFromZip(zip, "test262-results.json")).toBe(json);
  });

  test("falls back to the newest readable report when the newest blob is bad", async () => {
    const older: Test262BlobRun = {
      runId: 1,
      runNumber: 1,
      title: "CI",
      headSha: "older",
      shortSha: "older",
      runUrl: "https://example.test/runs/1",
      createdAt: "2026-06-10T01:00:00.000Z",
      updatedAt: "2026-06-10T01:05:00.000Z",
      artifactId: 1001,
      artifactCreatedAt: "2026-06-10T01:05:00.000Z",
      jsonUrl: "/api/test262/results/1001",
      reportPath: "test262/runs/1001.json.gz",
      reportUrl: "https://blob.test/test262/runs/1001.json.gz",
      reportDownloadUrl:
        "https://blob.test/test262/runs/1001.json.gz?download=1",
      reportCompressedSize: 128,
      publishedAt: "2026-06-10T01:06:00.000Z",
      summary: {
        totalDiscovered: 1,
        totalRun: 1,
        passed: 1,
        failed: 0,
        wrapperInfraFailures: 0,
        timeouts: 0,
        durationSeconds: 1,
        byCategory: [],
      },
    };
    const newest: Test262BlobRun = {
      ...older,
      runId: 2,
      runNumber: 2,
      headSha: "newest",
      shortSha: "newest",
      runUrl: "https://example.test/runs/2",
      createdAt: "2026-06-11T01:00:00.000Z",
      updatedAt: "2026-06-11T01:05:00.000Z",
      artifactId: 1002,
      artifactCreatedAt: "2026-06-11T01:05:00.000Z",
      jsonUrl: "/api/test262/results/1002",
      reportPath: "test262/runs/1002.json.gz",
      reportUrl: "https://blob.test/test262/runs/1002.json.gz",
      reportDownloadUrl:
        "https://blob.test/test262/runs/1002.json.gz?download=1",
      publishedAt: "2026-06-11T01:06:00.000Z",
    };

    const result = await readNewestValidTest262Report(
      [older, newest],
      async (run) => {
        if (run.artifactId === 1002) {
          throw new Error("simulated blob read error");
        }
        return JSON.stringify({
          summary: older.summary,
          results: [{ id: "built-ins/Array/a.js", status: "PASS" }],
        });
      },
    );

    expect(result.latestReport?.summary.totalRun).toBe(1);
    expect(result.usableTimeline.map((run) => run.artifactId)).toEqual([1001]);
  });
});

describe("test262 dashboard test counts", () => {
  const counts = (run: number, passed: number) => ({
    run,
    passed,
    failed: run - passed,
    wrapperInfra: 0,
    timeouts: 0,
  });
  const summary = {
    totalDiscovered: 50,
    totalRun: 100,
    passed: 90,
    failed: 10,
    wrapperInfraFailures: 0,
    timeouts: 0,
    durationSeconds: 60,
    byCategory: [
      { category: "language", ...counts(100, 90) },
    ] as Test262SuiteSummary["byCategory"],
  };
  const point = (s: Test262SuiteSummary) => ({
    runId: 1,
    runNumber: 7,
    title: "CI",
    headSha: "abc1234",
    shortSha: "abc1234",
    runUrl: "https://example.test/runs/1",
    createdAt: "2026-06-10T01:00:00.000Z",
    updatedAt: "2026-06-10T01:05:00.000Z",
    artifactId: 1,
    artifactCreatedAt: "2026-06-10T01:05:00.000Z",
    jsonUrl: "/api/test262/results/1",
    summary: s,
  });

  test("the site header's figure names what it counts", () => {
    const count = { passed: 53998, total: 53999 };
    expect(test262FigureText({ ...count, unit: "tests" })).toBe(
      "53,998 of 53,999 tests",
    );
    expect(test262FigureText({ ...count, unit: "runs" })).toBe(
      "53,998 of 53,999 runs",
    );
  });

  test("the newest point takes the test counts of a report whose daily point has none", () => {
    const runsOnly: Test262SuiteSummary = {
      ...summary,
      byMode: { "non-strict": counts(50, 49), strict: counts(50, 41) },
    };
    const tests = { passed: 40, total: 50 };
    const data = createTest262DashboardData({
      generatedAt: "2026-06-10T02:00:00.000Z",
      timeline: [point(runsOnly), point(runsOnly)],
      latestReport: { summary: { ...runsOnly, tests }, results: [] },
    });
    expect(data.latest?.summary.tests).toEqual(tests);
    expect(data.timeline.map((day) => day.summary.tests)).toEqual([
      undefined,
      tests,
    ]);
  });
});
