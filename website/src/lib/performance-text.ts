import type { PerformanceSuite } from "@/lib/performance-dashboard";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import {
  fasterOnEveryCpu,
  type PerformanceCpu,
  type PerformanceSuiteView,
  type PerformanceView,
} from "@/lib/performance-view";
import { isFaster, times } from "@/lib/ratio";
import type { Figures } from "@/lib/tables";
import { dayAndMonth, dayAndTime, daysFromTo } from "@/lib/utc-date";

// The sentences the Performance page and its Markdown alternate share. Each
// says what the results say at the moment, so none has to be edited when they
// change.

export function performanceClaim(view: PerformanceView): string {
  return fasterOnEveryCpu(view)
    ? "Faster than QuickJS on every CPU we measure"
    : "How fast GocciaScript is compared with QuickJS";
}

export const HOW_TO_READ =
  "Each figure is the time GocciaScript takes for the same work, with QuickJS as 1.00×. Lower is faster.";

/** The days it names say how old the figures are. */
export const whatIsShown = ({ since, until, latest }: PerformanceSuiteView) =>
  `The figures are medians of the runs from ${daysFromTo(since, until)} on Linux x64.${latest.complete ? "" : " The newest run isn't complete."}`;

const list = new Intl.ListFormat("en", { type: "conjunction" });

const aOrAn = (name: string) =>
  `${/^[aeiou]/i.test(name) ? "an" : "a"} ${name}`;

export function workloadsReading({
  latest,
  workloads,
}: PerformanceSuiteView): string {
  const run = latest.cpu
    ? `The latest run was on ${aOrAn(latest.cpu)}.`
    : "This is the latest run.";
  const measured = workloads.filter(
    ({ jit, interpreter }) => jit !== null && interpreter !== null,
  );
  const missing = workloads.length - measured.length;
  const jitSlow = measured.filter(({ jit }) => !isFaster(jit));
  const interpreterSlow = measured.filter(
    ({ jit, interpreter }) => isFaster(jit) && !isFaster(interpreter),
  );
  const names = (rows: { name: string }[]) =>
    list.format(rows.map(({ name }) => name));
  return [
    run,
    missing > 0 &&
      `${missing} of ${workloads.length} ${missing === 1 ? "has" : "have"} no complete result.`,
    jitSlow.length > 0 &&
      `GocciaScript isn't faster than QuickJS on ${names(jitSlow)}.`,
    interpreterSlow.length > 0 &&
      `The interpreter alone isn't faster than QuickJS on ${names(interpreterSlow)}.`,
    missing === 0 &&
      measured.length > 0 &&
      jitSlow.length + interpreterSlow.length === 0 &&
      `GocciaScript is faster on all ${measured.length}.`,
  ]
    .filter(Boolean)
    .join(" ");
}

export const HOW_MEASURED = [
  "Both suites run on the `main` branch, on hosted CI machines. Every engine runs the same programs on the same machine in alternating order. From JetStream 3 we run six fixed workloads, and Are We Fast Yet is timed after warm-up.",
  "We never mix results from different CPUs into one figure or one trend. A figure for Node.js or JavaScriptCore only covers the runs with its newest version.",
];

/** Where the results themselves are. */
export const performanceMore = (runUrl: string | null) =>
  `The docs have [the method and the commands](/docs/benchmarks). You can also open ${runUrl ? `the [raw results of the latest run](${runUrl}) or ` : ""}[every run as JSON](/api/performance/dashboard).`;

const cell = (ratio: number | null) => (ratio === null ? "–" : times(ratio));

/** The figures behind the charts, for the page's tables and the Markdown. A
 *  table without rows is left out. */
export function performanceFigures(
  data: PerformanceSuiteView,
  suite: PerformanceSuite,
  cpu: PerformanceCpu | null,
): Figures[] {
  return [
    {
      title: `${PERFORMANCE_SUITE_LABELS[suite]} on each CPU since ${dayAndMonth(data.since)}`,
      columns: [
        "CPU",
        "GocciaScript, JIT",
        "GocciaScript, interpreter",
        "Node.js, JIT",
        "Node.js, no JIT",
        "JavaScriptCore, JIT",
        "JavaScriptCore, no JIT",
        "GocciaScript runs",
      ],
      rows: data.cpus.map(({ name, runs, ratios }) => [
        name,
        cell(ratios.jit),
        cell(ratios.interpreter),
        cell(ratios.node),
        cell(ratios.nodeJitless),
        cell(ratios.jsc),
        cell(ratios.jscJitless),
        String(runs),
      ]),
    },
    {
      title: `Workloads of the latest run, ${dayAndTime(data.latest.at)}`,
      columns: ["Workload", "With the JIT", "Interpreter only"],
      rows: data.workloads.map(({ name, jit, interpreter }) => [
        name,
        cell(jit),
        cell(interpreter),
      ]),
    },
    {
      title: `Every run on ${cpu?.name}`,
      columns: ["Run", "With the JIT", "Interpreter only"],
      rows: (cpu?.trend ?? [])
        .map(({ at, jit, interpreter }) => [
          dayAndTime(at),
          cell(jit),
          cell(interpreter),
        ])
        .reverse(),
    },
  ].filter(({ rows }) => rows.length > 0);
}
