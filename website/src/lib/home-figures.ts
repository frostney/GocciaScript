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
        ? `of ${count.total.toLocaleString("en-US")} ${count.unit} pass in test262, the official JavaScript test suite${test262RunIncludesAnnexB(summary) ? "" : ", without Annex B"}. You can see the [results by area](/compatibility).`
        : "is the official JavaScript test suite. It runs on every change to the engine, and you can see the [results by area](/compatibility).",
      hasPassed: count !== null,
    },
    {
      value: range ?? "QuickJS",
      text: range
        ? "the time QuickJS takes on Are We Fast Yet, depending on the CPU. That's the interpreter on its own, on Linux x64. Here are [all the benchmarks](/performance)."
        : "is what every benchmark run is compared with, on Linux x64. Here are [all the benchmarks](/performance).",
    },
    {
      value: "40,000+",
      text: "tests run on every change to the engine, and some of them also run in Vitest and Bun to compare the results. The docs explain [how it's tested](/docs/testing), including the fuzzing and memory checks every night.",
    },
    {
      value: "7",
      text: "builds are ready to [download](/installation). Six are native, for macOS, Linux and Windows, and one is for WebAssembly.",
    },
  ];
}
