import { expect, test } from "bun:test";
import { homeFigures } from "@/lib/home-figures";
import { performanceView } from "@/lib/performance-view";
import type { Test262SuiteSummary } from "@/lib/test262-dashboard";
import { EPYC, performanceData, run, suite, XEON } from "./performance-fixture";

const counts = { failed: 0, wrapperInfra: 0, timeouts: 0 };
const summary = (...categories: string[]): Test262SuiteSummary => ({
  totalDiscovered: 100,
  totalRun: 100,
  passed: 99,
  failed: 1,
  wrapperInfraFailures: 0,
  timeouts: 0,
  durationSeconds: 1,
  byCategory: categories.map((category) => ({
    category,
    run: 50,
    passed: 50,
    ...counts,
  })),
});

const awfy = (...runs: Parameters<typeof suite>[0]) =>
  performanceView(performanceData(suite(runs), suite([]))).suites.awfy;

test("the conformance figure counts, and never rounds", () => {
  const [figure] = homeFigures(
    {
      ...summary("language"),
      totalRun: 107_998,
      passed: 107_997,
      tests: { passed: 53_998, total: 53_999 },
    },
    null,
  );
  expect(figure.value).toBe("53,998");
  expect(figure.text).toStartWith("of 53,999 tests pass in test262");
  expect(figure.hasPassed).toBe(true);
});

test("a report without a count of tests counts runs, and says so", () => {
  const mode = { run: 50, passed: 50, ...counts };
  const byMode = { strict: mode, "non-strict": { ...mode, passed: 49 } };
  const [figure] = homeFigures({ ...summary("language"), byMode }, null);
  expect(figure.value).toBe("99");
  expect(figure.text).toStartWith("of 100 runs pass in test262");
});

test("it says that Annex B is left out while the run leaves it out", () => {
  const text = (...categories: string[]) =>
    homeFigures(summary(...categories), null)[0].text;
  expect(text("language")).toContain(", without Annex B.");
  expect(text("language", "annexB")).not.toContain("Annex B");
});

test("the performance figure spans the CPUs, slowest and fastest", () => {
  const at = "2026-12-23T14:00:00Z";
  const value = (...runs: Parameters<typeof suite>[0]) =>
    homeFigures(null, awfy(...runs))[1].value;
  expect(value(run(at, EPYC, 0.25, 0.76))).toBe("0.76×");
  expect(value(run(at, EPYC, 0.25, 0.76), run(at, XEON, 0.25, 0.91))).toBe(
    "0.76–0.91×",
  );
  const [, figure] = homeFigures(null, awfy(run(at, EPYC, 0.25, 0.76)));
  expect(figure.text).toContain("the interpreter on its own, on Linux x64.");
});

test("without results it makes no figure up", () => {
  const figures = homeFigures(null, null);
  expect(figures[0]).toMatchObject({ value: "test262", hasPassed: false });
  expect(figures[1].value).toBe("QuickJS");
  expect(homeFigures(null, awfy())[1].value).toBe("QuickJS");
});
