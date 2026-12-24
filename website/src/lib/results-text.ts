import type { CheckResult } from "@/lib/check-runs";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import { whatIsShown } from "@/lib/performance-text";
import type { PerformanceSuiteView } from "@/lib/performance-view";
import { times } from "@/lib/ratio";
import { test262FigureText, test262SummaryCount } from "@/lib/test262-counts";
import type { Test262SuiteSummary } from "@/lib/test262-dashboard";
import { dayAndMonth } from "@/lib/utc-date";

// The sentences the Results page and its Markdown alternate share. Each says
// what the results say at the moment.

export const RESULTS_TITLE = "What is tested, and how it went";

export const RESULTS_READING =
  "Every figure is from the latest finished runs on the main branch.";

export const RESULT_UNREADABLE = "The latest result cannot be read right now.";

export const conformanceClaim = (summary: Test262SuiteSummary | null) =>
  summary
    ? `${test262FigureText(test262SummaryCount(summary))} of test262 pass`
    : "test262, JavaScript's own test suite";

export const ABOUT_TEST262 =
  "test262 is the official test suite for JavaScript. Every pull request that changes the engine runs it too, and CI looks for tests that passed on main and now fail.";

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
  const figures = [
    jit && `${jit} with the JIT`,
    interpreter && `${interpreter} with the interpreter alone`,
  ].filter(Boolean);
  if (figures.length === 0) return "";
  const cpus =
    suite.cpus.length === 1 ? "one CPU" : `${suite.cpus.length} CPUs`;
  return `GocciaScript's time on ${PERFORMANCE_SUITE_LABELS.awfy}, with QuickJS as 1.00×: ${figures.join(", ")}. Lower is faster. Measured on ${cpus}: ${whatIsShown(suite)}`;
}

export const CHECKS_TITLE = "Every change, every night, every week";

const COUNT = ["None", "One", "Two", "Three", "Four"];

/** How the checks went, in a sentence. */
export function checksSummary(checks: CheckResult[]): string {
  const known = checks.filter(({ latest }) => latest);
  const failed = known.filter(({ latest }) => !latest?.passed);
  if (known.length === 0) return "";
  if (failed.length > 0) {
    return `${COUNT[failed.length]} of these ${checks.length} checks failed when ${failed.length === 1 ? "it" : "they"} last ran.`;
  }
  return known.length === checks.length
    ? `All ${checks.length} checks passed when they last ran.`
    : "";
}

export const checkState = ({ latest }: CheckResult) =>
  latest
    ? `${latest.passed ? "Passed" : "Failed"} on ${dayAndMonth(latest.at)}`
    : "GitHub did not say how it last went";

export const linkText = ({ latest, run }: CheckResult) =>
  latest ? `Latest ${run}` : `Every ${run}`;
