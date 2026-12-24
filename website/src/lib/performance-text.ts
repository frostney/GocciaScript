import type { PerformanceSuite } from "@/lib/performance-dashboard";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import {
  fasterOnEveryCpu,
  isFaster,
  type PerformanceCpu,
  type PerformanceSuiteView,
  type PerformanceView,
} from "@/lib/performance-view";
import { times } from "@/lib/ratio";
import { dayAndMonth, dayAndTime } from "@/lib/utc-date";

// The sentences the Performance page and its Markdown alternate share. Each
// says what the results say at the moment, so none has to be edited when they
// change.

export function performanceClaim(view: PerformanceView): string {
  return fasterOnEveryCpu(view)
    ? "Faster than QuickJS on every CPU we measure"
    : "GocciaScript's speed next to QuickJS";
}

export function performanceReading(suite: PerformanceSuiteView | null): string {
  const reading =
    "Each figure is the time GocciaScript takes for the same work, with QuickJS as 1.00×. Lower is faster.";
  return suite
    ? `${reading} Linux x64, median of the runs since ${dayAndMonth(suite.since)}.`
    : reading;
}

const list = new Intl.ListFormat("en", { type: "conjunction" });

const aOrAn = (name: string) =>
  `${/^[aeiou]/i.test(name) ? "an" : "a"} ${name}`;

export function workloadsReading({
  latest,
  workloads,
}: PerformanceSuiteView): string {
  const run = latest.cpu
    ? `The latest run, on ${aOrAn(latest.cpu)}.`
    : "The latest run.";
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
      `GocciaScript is not faster than QuickJS on ${names(jitSlow)}.`,
    interpreterSlow.length > 0 &&
      `The interpreter alone is not faster than QuickJS on ${names(interpreterSlow)}.`,
    missing === 0 &&
      measured.length > 0 &&
      jitSlow.length + interpreterSlow.length === 0 &&
      `GocciaScript is faster on all ${measured.length}.`,
  ]
    .filter(Boolean)
    .join(" ");
}

export const HOW_MEASURED = [
  "Both suites run on the main branch several times a day, on hosted CI machines. JetStream 3 is six fixed workloads from the full suite. Every engine runs the same programs on the same machine, in alternating order. Are We Fast Yet is timed after warm-up.",
  "Results from different CPUs are never mixed into one figure or one trend.",
];

export type Figures = {
  title: string;
  columns: string[];
  /** One text for each column; the first names the row. */
  rows: string[][];
};

const cell = (ratio: number | null) => (ratio === null ? "–" : times(ratio));

/** The figures behind the charts, for the page's tables and the Markdown. */
export function performanceFigures(
  data: PerformanceSuiteView,
  suite: PerformanceSuite,
  cpu: PerformanceCpu,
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
        "Runs",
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
      title: `Every run on ${cpu.name}`,
      columns: ["Run", "With the JIT", "Interpreter only"],
      rows: cpu.trend
        .map(({ at, jit, interpreter }) => [
          dayAndTime(at),
          cell(jit),
          cell(interpreter),
        ])
        .reverse(),
    },
  ];
}
