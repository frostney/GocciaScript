import type { CheckResult } from "@/lib/check-runs";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import { whatIsShown } from "@/lib/performance-text";
import type { PerformanceSuiteView } from "@/lib/performance-view";
import { times } from "@/lib/ratio";
import { test262FigureText, test262SummaryCount } from "@/lib/test262-counts";
import type {
  Test262SuiteSummary,
  Test262TimelinePoint,
} from "@/lib/test262-dashboard";
import { dayIn } from "@/lib/utc-date";

// The sentences the Results page and its Markdown alternate share. Each says
// what the results say at the moment.

export const RESULTS_TITLE = "What we test and how it went";

export const RESULTS_READING =
  "Every figure comes from a run on the `main` branch, and you can see the day of each run.";

export const RESULT_UNREADABLE = "The latest result can't be read right now.";

export const conformanceClaim = (summary: Test262SuiteSummary | null) =>
  summary
    ? `${test262FigureText(test262SummaryCount(summary))} in test262 pass`
    : "test262, the official JavaScript test suite";

export const conformanceRun = (
  run: Pick<Test262TimelinePoint, "createdAt" | "runUrl"> | null,
) =>
  run
    ? `The [latest run](${run.runUrl}) was on ${dayIn(run.createdAt)}. You can also see the [results by area](/compatibility).`
    : `${RESULT_UNREADABLE} You can see the [results by area](/compatibility).`;

export const ABOUT_TEST262 =
  "test262 is the official test suite for JavaScript. It also runs on every pull request that changes the engine, and CI looks for tests that passed on `main` and now fail.";

/** GocciaScript's times on Are We Fast Yet, from the fastest CPU to the
 *  slowest. */
export function performanceRange(suite: PerformanceSuiteView): string {
  const range = (series: "jit" | "interpreter") => {
    const ratios = suite.cpus
      .map(({ ratios }) => ratios[series])
      .filter((ratio) => ratio !== null);
    if (ratios.length === 0) return null;
    const [least, most] = [Math.min(...ratios), Math.max(...ratios)].map(times);
    return least === most ? least : `${least} to ${most}`;
  };
  const jit = range("jit");
  const interpreter = range("interpreter");
  const theSameWork = `the time QuickJS takes on ${PERFORMANCE_SUITE_LABELS.awfy}`;
  const figures = [
    jit && `With the JIT, GocciaScript takes ${jit} ${theSameWork}.`,
    interpreter &&
      (jit
        ? `With the interpreter alone, it takes ${interpreter}.`
        : `With the interpreter alone, GocciaScript takes ${interpreter} ${theSameWork}.`),
  ].filter(Boolean);
  if (figures.length === 0) return "";
  const cpus =
    suite.cpus.length === 1 ? "one CPU" : `${suite.cpus.length} CPUs`;
  return `${figures.join(" ")} That's on ${cpus}. ${whatIsShown(suite)}`;
}

/** What the page says about speed, and where the rest of it is. */
export const performanceRun = (suite: PerformanceSuiteView | null) => {
  const everything = "[every CPU, workload and engine](/performance)";
  return suite
    ? `${performanceRange(suite) || RESULT_UNREADABLE} You can also see ${everything} or the [latest benchmark run](${suite.latest.runUrl}).`
    : `${RESULT_UNREADABLE} You can see ${everything}.`;
};

export const CHECKS_TITLE = "The regular checks";
export const CHECKS_MORE =
  "The docs explain [how GocciaScript is tested](/docs/testing).";

const COUNT = ["", "One", "Two", "Three", "Four"];

/** How the checks went, in a sentence. Without every result it says nothing:
 *  the one that is missing may have failed. */
export function checksSummary(checks: CheckResult[]): string {
  if (checks.some(({ latest }) => !latest)) return "";
  const bad = checks.filter(({ latest }) => latest?.outcome !== "passed");
  if (bad.length > 0) {
    return `${COUNT[bad.length] ?? bad.length} of these ${(COUNT[checks.length] ?? String(checks.length)).toLowerCase()} checks didn't pass when ${bad.length === 1 ? "it" : "they"} last ran.`;
  }
  return `All ${(COUNT[checks.length] ?? String(checks.length)).toLowerCase()} checks passed when they last ran.`;
}

export const OUTCOME_TEXT = {
  passed: "Passed",
  failed: "Failed",
  unfinished: "Didn't finish",
};

export const checkState = ({ latest }: CheckResult) =>
  latest
    ? `${OUTCOME_TEXT[latest.outcome]} on ${dayIn(latest.at)}`
    : "There's no result to show right now";

/** What a check does, and its latest run. */
export const checkText = ({ what, latest, run, runsUrl }: CheckResult) =>
  `${what} You can open ${latest ? `the [latest ${run}](${latest.url})` : `[every ${run}](${runsUrl})`}.`;
