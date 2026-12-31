// Client-safe, like `test262-modes.ts`: no imports from `test262-dashboard.ts`.
import type { Test262ModeBreakdown } from "@/lib/test262-modes";
import { compatibilityPercent } from "@/lib/test262-percent";

/**
 * Tests, not runs. A test is one file of the suite; most run twice, once
 * non-strict and once strict. A test passes when every run it had passed, so a
 * failure, a timeout or a wrapper error in either mode leaves it out of
 * `passed`. The runner skips nothing: a test that needs a feature GocciaScript
 * lacks runs and fails. `total` is every test in the results; a report's
 * summary also counts the tests it discovered but has no result for, which did
 * not pass.
 */
export type Test262TestCounts = { passed: number; total: number };

/** What the figures count, as the dashboard and its Markdown view explain it. */
export const TEST262_COUNT_NOTE =
  "A test is one file of the suite. Most of them run twice, in non-strict and in strict mode, and a test only passes when all of its runs pass. Nothing is skipped, so a test that needs a feature GocciaScript doesn't have still runs and fails. A few tests contradict the current specification or expect an older Unicode version, so we apply upstream's corrections to them before a run.";

/** A count to show, with what it counts. `runs` only for a report that ran both
 *  modes and was published without its test counts. */
export type Test262Count = Test262TestCounts & { unit: "tests" | "runs" };

/** Counts the tests of a report's result list, which holds one entry per run. */
export function countTests(
  results: Iterable<{ id: string; status: string }>,
): Test262TestCounts {
  const passing = new Map<string, boolean>();
  for (const { id, status } of results) {
    passing.set(id, (passing.get(id) ?? true) && status === "PASS");
  }
  let passed = 0;
  for (const passes of passing.values()) if (passes) passed++;
  return { passed, total: passing.size };
}

type Counted = {
  tests?: Test262TestCounts;
  byMode?: Test262ModeBreakdown;
  passed: number;
};

function countOf(
  counted: Counted,
  runTotal: number,
  testTotal: number,
): Test262Count {
  if (counted.tests) return { ...counted.tests, unit: "tests" };
  // Without a mode split, the report is from when each test ran once.
  if (!counted.byMode) {
    return { passed: counted.passed, total: testTotal, unit: "tests" };
  }
  return { passed: counted.passed, total: runTotal, unit: "runs" };
}

/** What to show for a whole report. */
export function test262SummaryCount(
  summary: Counted & { totalRun: number; totalDiscovered: number },
): Test262Count {
  return countOf(
    summary,
    summary.totalRun,
    Math.max(summary.totalRun, summary.totalDiscovered),
  );
}

/** What to show for one top-level group of a report. */
export function test262CategoryCount(
  category: Counted & { run: number },
): Test262Count {
  return countOf(category, category.run, category.run);
}

/** `1,234 of 1,235`, for the unit to follow. */
export function test262CountText(
  { passed, total }: Test262TestCounts,
  locale = "en-US",
): string {
  return `${passed.toLocaleString(locale)} of ${total.toLocaleString(locale)}`;
}

/** `1,234 of 1,235 tests`, a count that says what it counts. */
export function test262FigureText(count: Test262Count): string {
  return `${test262CountText(count)} ${count.unit}`;
}

/** The share of a count that passed: `98.7%`, and never 100% while one fails. */
export const countShare = ({ passed, total }: Test262TestCounts) =>
  compatibilityPercent(passed, total);
