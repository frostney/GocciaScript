import { createHash } from "node:crypto";
import { unstable_cache } from "next/cache";
import {
  loadUncachedPerformanceDashboardData,
  PERFORMANCE_DASHBOARD_CACHE_SECONDS,
  type PerformanceDashboardData,
  type PerformanceSuite,
  type PerformanceSuiteData,
  type PerformanceTimelinePoint,
  performanceLoadFailure,
} from "@/lib/performance-dashboard";
import {
  hardwareClassLabel,
  hardwareClassShortLabel,
  isRecordedSingleHardware,
  shortCpuName,
} from "@/lib/performance-hardware";
import { isFaster } from "@/lib/ratio";
import { DAY_MS, isoDay } from "@/lib/utc-date";

// What the Performance page and its Markdown alternate show, worked out from
// the whole history once and cached on its own. The history itself is some
// 2 KB a run and grows with every push, so it never goes to the page.

/** Each engine's time for the same work, with QuickJS as 1. */
export type EngineRatios = {
  jit: number | null;
  interpreter: number | null;
  node: number | null;
  nodeJitless: number | null;
  jsc: number | null;
  jscJitless: number | null;
};

export type TrendPoint = {
  at: string;
  jit: number | null;
  interpreter: number | null;
  /** Points on the same line were measured the same way. */
  line: number;
};

export type PerformanceCpu = {
  name: string;
  /** Names the CPU in the page's address. It depends on that CPU alone, so a
   *  link keeps its meaning when another CPU turns up. */
  slug: string;
  runs: number;
  /** The median of each ratio over those runs. */
  ratios: EngineRatios;
  trend: TrendPoint[];
};

export type PerformanceWorkload = {
  name: string;
  jit: number | null;
  interpreter: number | null;
};

export type PerformanceSuiteView = {
  /** The CPUs with a complete run since `since`, fastest interpreter first. */
  cpus: PerformanceCpu[];
  /** The first and the last day the medians cover, as YYYY-MM-DD. */
  since: string;
  until: string;
  /** The first day any CPU was recorded, as YYYY-MM-DD. */
  trendSince: string;
  latest: {
    at: string;
    commit: string;
    runNumber: number;
    runUrl: string;
    /** Null when the report does not say which CPU it ran on. */
    cpu: string | null;
    complete: boolean;
  };
  /** The latest run's workloads, fastest interpreter first. */
  workloads: PerformanceWorkload[];
};

export type PerformanceView = {
  status: PerformanceDashboardData["status"];
  message?: string;
  suites: Record<PerformanceSuite, PerformanceSuiteView | null>;
};

// The medians cover the latest complete run's day and the three before it: long enough
// for every hosted CPU to come up, short enough to follow the engine.
const WINDOW_DAYS = 3;

function median(values: (number | null)[]): number | null {
  const sorted = values
    .filter((value): value is number => value !== null)
    .sort((left, right) => left - right);
  if (sorted.length === 0) return null;
  const middle = sorted.length >> 1;
  return sorted.length % 2 === 1
    ? sorted[middle]
    : (sorted[middle - 1] + sorted[middle]) / 2;
}

const bySpeed = (
  left: { interpreter: number | null; jit: number | null },
  right: { interpreter: number | null; jit: number | null },
) =>
  (left.interpreter ?? Infinity) - (right.interpreter ?? Infinity) ||
  (left.jit ?? Infinity) - (right.jit ?? Infinity) ||
  0;

function trendOf(points: PerformanceTimelinePoint[]): TrendPoint[] {
  let line = 0;
  let key: string | null = null;
  return points.flatMap((point) => {
    // A run that did not finish says nothing about the runs around it.
    if (!point.complete) {
      key = null;
      return [];
    }
    if (point.compatibilityKey !== key) line += 1;
    key = point.compatibilityKey;
    return [
      {
        at: point.createdAt,
        jit: point.gocciaJitOverQuickjs,
        interpreter: point.gocciaInterpreterOverQuickjs,
        line,
      },
    ];
  });
}

function suiteView(data: PerformanceSuiteData): PerformanceSuiteView | null {
  const { latest, timeline } = data;
  const newest = data.latestComplete ?? latest;
  if (!latest || !newest) return null;
  const until = isoDay(newest.createdAt);
  const since = isoDay(Date.parse(until) - WINDOW_DAYS * DAY_MS);

  // Only runs on one recorded CPU are grouped, so no figure mixes two.
  const byCpu = new Map<string, PerformanceTimelinePoint[]>();
  for (const point of timeline) {
    if (!isRecordedSingleHardware(point.hardware)) continue;
    const points = byCpu.get(point.hardwareClassKey);
    if (points) points.push(point);
    else byCpu.set(point.hardwareClassKey, [point]);
  }
  const classes = [...byCpu.values()].map(([first]) => first);
  const cpus = [...byCpu.values()]
    .flatMap((points): PerformanceCpu[] => {
      const inWindow = points.filter(
        (point) => point.complete && isoDay(point.createdAt) >= since,
      );
      const last = inWindow.at(-1);
      if (!last) return [];
      // A run from before the workloads or the protocol changed is not a
      // sample of the same figure.
      const recent = inWindow.filter(
        (point) => point.compatibilityKey === last.compatibilityKey,
      );
      // That key leaves out the version of an engine beside GocciaScript.
      const of = (field: RatioField, engine?: string) =>
        median(
          recent
            .filter(
              ({ engineVersions }) =>
                !engine ||
                engineVersions[engine] === last.engineVersions[engine],
            )
            .map((point) => point[field]),
        );
      return [
        {
          name: nameAmong(classes, last),
          slug: slugOf(last),
          runs: recent.length,
          ratios: {
            jit: of("gocciaJitOverQuickjs"),
            interpreter: of("gocciaInterpreterOverQuickjs"),
            node: of("nodeOverQuickjs", "node"),
            nodeJitless: of("nodeJitlessOverQuickjs", "node-jitless"),
            jsc: of("jscJitOverQuickjs", "jsc-jit"),
            jscJitless: of("jscOverQuickjs", "jsc"),
          },
          trend: trendOf(points),
        },
      ];
    })
    .sort((left, right) => bySpeed(left.ratios, right.ratios));

  const recorded = timeline.find((point) =>
    isRecordedSingleHardware(point.hardware),
  );
  return {
    cpus,
    since,
    until,
    trendSince: isoDay((recorded ?? newest).createdAt),
    latest: {
      at: latest.createdAt,
      commit: latest.shortSha,
      runNumber: latest.runNumber,
      runUrl: latest.runUrl,
      cpu: isRecordedSingleHardware(latest.hardware) ? cpuName(latest) : null,
      complete: latest.complete,
    },
    workloads: data.targets
      .map((target) => ({
        name: target.name,
        jit: target.status === "complete" ? target.quickjsRatio : null,
        interpreter:
          target.status === "complete"
            ? target.gocciaInterpreterQuickjsRatio
            : null,
      }))
      .sort(bySpeed),
  };
}

type RatioField = Extract<
  keyof PerformanceTimelinePoint,
  `${string}OverQuickjs`
>;

function cpuName(point: PerformanceTimelinePoint): string {
  return point.hardware?.cpuModel ? shortCpuName(point.hardware.cpuModel) : "";
}

const slugOf = (point: PerformanceTimelinePoint) =>
  [
    cpuName(point)
      .toLowerCase()
      .replace(/[^a-z0-9]+/g, "-"),
    createHash("sha256")
      .update(point.hardwareClassKey)
      .digest("hex")
      .slice(0, 6),
  ].join("-");

const modelName = ({ hardware }: PerformanceTimelinePoint) =>
  [
    hardwareClassLabel(hardware),
    hardware?.cpuFamily != null && `family ${hardware.cpuFamily}`,
    hardware?.cpuModelId != null && `model ${hardware.cpuModelId}`,
  ]
    .filter(Boolean)
    .join(" · ");

const NAMES: ((point: PerformanceTimelinePoint) => string)[] = [
  cpuName,
  ({ hardware }) => hardwareClassShortLabel(hardware),
  ({ hardware }) => hardwareClassLabel(hardware),
];

/** The shortest name no other class has: two can share a CPU and differ in the
 *  machine around it. */
function nameAmong(
  classes: PerformanceTimelinePoint[],
  one: PerformanceTimelinePoint,
): string {
  const nameOf = NAMES.find(
    (name) => classes.filter((other) => name(other) === name(one)).length === 1,
  );
  return (nameOf ?? modelName)(one);
}

export function performanceView(
  data: PerformanceDashboardData,
): PerformanceView {
  return {
    status: data.status,
    message: data.message,
    suites: {
      awfy: suiteView(data.awfy),
      jetstream: suiteView(data.jetstream),
    },
  };
}

/** The suite's CPU with this slug, or else the one with the longest history. */
export function selectedCpu(
  suite: PerformanceSuiteView,
  slug: string | undefined,
): PerformanceCpu | null {
  return (
    suite.cpus.find((cpu) => cpu.slug === slug) ??
    suite.cpus.reduce<PerformanceCpu | null>(
      (longest, cpu) =>
        longest && longest.trend.length >= cpu.trend.length ? longest : cpu,
      null,
    )
  );
}

/** Whether GocciaScript is faster on every CPU, in both suites, with and
 *  without its JIT. Without a figure for any of them there is no answer. */
export function fasterOnEveryCpu(view: PerformanceView): boolean {
  return Object.values(view.suites).every(
    (suite) =>
      suite !== null &&
      suite.cpus.length > 0 &&
      suite.cpus.every(
        ({ ratios }) => isFaster(ratios.jit) && isFaster(ratios.interpreter),
      ),
  );
}

// The entry outlives a deploy, so a change to PerformanceView's shape needs a
// new version. A failed read throws out of the cached function: the last good
// entry is then served until a read succeeds.
const loadCachedPerformanceView = unstable_cache(
  async () => performanceView(await loadUncachedPerformanceDashboardData()),
  ["performance-view", "1"],
  {
    revalidate: PERFORMANCE_DASHBOARD_CACHE_SECONDS,
    tags: ["performance-dashboard"],
  },
);

export async function loadPerformanceView(): Promise<PerformanceView> {
  try {
    return await loadCachedPerformanceView();
  } catch (error) {
    return performanceView(performanceLoadFailure(error));
  }
}
