import type { PerformanceSuiteView } from "@/lib/performance-view";
import { times } from "@/lib/ratio";
import { test262SummaryCount } from "@/lib/test262-counts";
import {
  type Test262SuiteSummary,
  test262RunIncludesAnnexB,
} from "@/lib/test262-dashboard";

export type Figure = {
  value: string;
  text: string;
  link: { href: string; label: string };
  hasPassed?: boolean;
};

/** The interpreter's time on the CPUs with a result, from least to most. */
function interpreterRange(suite: PerformanceSuiteView | null): string | null {
  const ratios = (suite?.cpus ?? [])
    .map(({ ratios }) => ratios.interpreter)
    .filter((ratio) => ratio !== null);
  if (ratios.length === 0) return null;
  const least = times(Math.min(...ratios));
  const most = times(Math.max(...ratios));
  return least === most ? least : `${least.slice(0, -1)}–${most}`;
}

export function homeFigures(
  summary: Test262SuiteSummary | null,
  suite: PerformanceSuiteView | null,
): Figure[] {
  const count = summary && test262SummaryCount(summary);
  const range = interpreterRange(suite);
  return [
    {
      value: count ? count.passed.toLocaleString("en-US") : "test262",
      text: count
        ? `of ${count.total.toLocaleString("en-US")} ${count.unit} pass in test262, the official JavaScript suite${test262RunIncludesAnnexB(summary) ? "" : ", Annex B excluded"}`
        : "the official JavaScript suite, runs on every change to the engine",
      link: { href: "/compatibility", label: "Results by area" },
      hasPassed: count !== null,
    },
    {
      value: range ?? "QuickJS",
      text: range
        ? "the time QuickJS takes, depending on the CPU. Are We Fast Yet, interpreter only, Linux x64"
        : "is what every benchmark run is compared with, on Linux x64",
      link: { href: "/performance", label: "All benchmarks" },
    },
    {
      value: "40,000+",
      text: "tests on every change to the engine, some compared with Vitest and Bun. Fuzzing and memory checks run every night, stress tests of the garbage collector every week",
      link: { href: "/docs/testing", label: "How it is tested" },
    },
    {
      value: "6 + 1",
      text: "native builds for macOS, Linux and Windows, and one for WebAssembly",
      link: { href: "/installation", label: "Downloads" },
    },
  ];
}
