"use client";

import {
  SegmentedControl,
  SegmentedControlItem,
} from "@astryxdesign/core/SegmentedControl";
import { Fragment, useMemo, useState } from "react";
import type {
  PerformanceDashboardData,
  PerformanceSuite,
  PerformanceSuiteData,
  PerformanceTarget,
  PerformanceTimelinePoint,
} from "@/lib/performance-dashboard";
import { GOCCIA_JIT_DEFAULT_SINCE_LABEL } from "@/lib/performance-engines";
import {
  ALL_HARDWARE_KEY,
  defaultHardwareClassKey,
  filterPointsByHardwareClass,
  type HardwareClassOption,
  summarizeHardwareClasses,
} from "@/lib/performance-hardware";

type TimelineRange = "14d" | "30d" | "all";

const RANGE_OPTIONS: Array<{
  value: TimelineRange;
  label: string;
  days: number;
}> = [
  { value: "14d", label: "Last 14 days", days: 14 },
  { value: "30d", label: "Last 30 days", days: 30 },
  { value: "all", label: "All time", days: Number.POSITIVE_INFINITY },
];

// One line per engine, each relative to QuickJS, which is the 1.00× line.
const SERIES = [
  {
    key: "gocciaInterpreterOverQuickjs",
    label: "Goccia interpreter (the target)",
    shortLabel: "Goccia interpreter",
    color: "var(--perf-goccia)",
    dash: undefined,
  },
  {
    key: "gocciaJitOverQuickjs",
    label: "Goccia with JIT",
    shortLabel: "Goccia with JIT",
    color: "var(--perf-goccia-jit)",
    dash: "10 4",
  },
  {
    key: "nodeJitlessOverQuickjs",
    label: "Node.js --jitless, interpreter-class context",
    shortLabel: "Node.js --jitless",
    color: "var(--perf-node-jitless)",
    dash: "6 4",
  },
  {
    key: "jscOverQuickjs",
    label: "JSC (no JIT), interpreter-class context",
    shortLabel: "JSC (no JIT)",
    color: "var(--perf-jsc)",
    dash: "2 4",
  },
  {
    key: "nodeOverQuickjs",
    label: "Node.js with JIT (for scale)",
    shortLabel: "Node.js",
    color: "var(--perf-node)",
    dash: "12 3 2 3",
  },
  {
    key: "jscJitOverQuickjs",
    label: "JSC with JIT (for scale)",
    shortLabel: "JSC (JIT)",
    color: "var(--perf-jsc-jit)",
    dash: "8 3 2 3 2 3",
  },
] as const;

function dateLabel(value: string): string {
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return value;
  return new Intl.DateTimeFormat("en-US", {
    month: "short",
    day: "numeric",
    year: "numeric",
    timeZone: "UTC",
  }).format(date);
}

function dateTimeLabel(value: string): string {
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return value;
  const formatted = new Intl.DateTimeFormat("en-US", {
    month: "short",
    day: "numeric",
    year: "numeric",
    hour: "2-digit",
    minute: "2-digit",
    hourCycle: "h23",
    timeZone: "UTC",
  }).format(date);
  return `${formatted} UTC`;
}

function shortDate(value: string): string {
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return value;
  return new Intl.DateTimeFormat("en-US", {
    month: "short",
    day: "numeric",
    timeZone: "UTC",
  }).format(date);
}

function shortDateTime(value: string): string {
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return value;
  const formatted = new Intl.DateTimeFormat("en-US", {
    month: "short",
    day: "numeric",
    hour: "2-digit",
    minute: "2-digit",
    hourCycle: "h23",
    timeZone: "UTC",
  }).format(date);
  return `${formatted} UTC`;
}

function hasSameDayRuns(points: readonly PerformanceTimelinePoint[]): boolean {
  const days = new Set<string>();
  for (const point of points) {
    const day = point.createdAt.slice(0, 10);
    if (days.has(day)) return true;
    days.add(day);
  }
  return false;
}

function ratio(value: number | null): string {
  return value === null ? "—" : `${value.toFixed(2)}×`;
}

function measurement(target: PerformanceTarget, value: number | null): string {
  if (value === null) return "—";
  if (target.unit === "score") return `${value.toFixed(2)} pts`;
  if (value >= 1_000_000) return `${(value / 1_000_000).toFixed(2)}s`;
  if (value >= 1_000) return `${(value / 1_000).toFixed(2)}ms`;
  return `${value.toFixed(2)}µs`;
}

function filterTimeline(
  points: PerformanceTimelinePoint[],
  range: TimelineRange,
): PerformanceTimelinePoint[] {
  if (range === "all" || points.length === 0) return points;
  const days = RANGE_OPTIONS.find((option) => option.value === range)?.days;
  const latest = Date.parse(points.at(-1)?.createdAt ?? "");
  if (!days || !Number.isFinite(latest)) return points;
  const start = latest - (days - 1) * 24 * 60 * 60 * 1000;
  return points.filter((point) => Date.parse(point.createdAt) >= start);
}

function suiteLabel(suite: PerformanceSuite): string {
  return suite === "awfy" ? "Are We Fast Yet" : "JetStream 3";
}

function pointLabel(
  point: PerformanceTimelinePoint,
  includeTime = false,
): string {
  const when = includeTime
    ? dateTimeLabel(point.createdAt)
    : dateLabel(point.createdAt);
  if (!point.complete) {
    return `${when} (${point.hardwareLabel}): incomplete; ${point.failedWorkloadCount} failed workload${point.failedWorkloadCount === 1 ? "" : "s"}`;
  }
  return `${when} (${point.hardwareLabel}), relative to QuickJS: ${SERIES.map(
    (series) => `${series.shortLabel} ${ratio(point[series.key])}`,
  ).join(", ")}`;
}

function resolveHardwareSelection(
  points: PerformanceTimelinePoint[],
  explicitKey: string | null,
): {
  options: HardwareClassOption[];
  selectedKey: string;
  selectedOption: HardwareClassOption | null;
  visiblePoints: PerformanceTimelinePoint[];
} {
  const options = summarizeHardwareClasses(points);
  const selectedKey =
    explicitKey === ALL_HARDWARE_KEY
      ? ALL_HARDWARE_KEY
      : explicitKey && options.some((option) => option.key === explicitKey)
        ? explicitKey
        : defaultHardwareClassKey(points);
  const selectedOption =
    options.find((option) => option.key === selectedKey) ?? null;
  return {
    options,
    selectedKey,
    selectedOption,
    visiblePoints: filterPointsByHardwareClass(points, selectedKey),
  };
}

function interpreterSpreadSummary(
  points: readonly PerformanceTimelinePoint[],
): string | null {
  const values = points
    .filter((point) => point.complete)
    .map((point) => point.gocciaInterpreterOverQuickjs)
    .filter((value): value is number => value !== null);
  if (values.length < 2) return null;
  const latest = values.at(-1) ?? null;
  const min = Math.min(...values);
  const max = Math.max(...values);
  return `Goccia interpreter ÷ QuickJS: latest ${ratio(latest)} (range ${ratio(min)}–${ratio(max)} across ${values.length} runs on this CPU).`;
}

function timelineSegments(
  points: PerformanceTimelinePoint[],
): PerformanceTimelinePoint[][] {
  const segments: PerformanceTimelinePoint[][] = [];
  let current: PerformanceTimelinePoint[] = [];
  for (const point of points) {
    const previous = current.at(-1);
    if (
      !point.complete ||
      (previous && previous.compatibilityKey !== point.compatibilityKey)
    ) {
      if (current.length > 0) segments.push(current);
      current = [];
    }
    if (point.complete) current.push(point);
  }
  if (current.length > 0) segments.push(current);
  return segments;
}

type SeriesKey = (typeof SERIES)[number]["key"];

function seriesRuns(
  segment: PerformanceTimelinePoint[],
  key: SeriesKey,
): Array<Array<{ point: PerformanceTimelinePoint; value: number }>> {
  const runs: Array<Array<{ point: PerformanceTimelinePoint; value: number }>> =
    [];
  let current: Array<{ point: PerformanceTimelinePoint; value: number }> = [];
  for (const point of segment) {
    const value = point[key];
    if (value === null) {
      if (current.length > 0) runs.push(current);
      current = [];
    } else {
      current.push({ point, value });
    }
  }
  if (current.length > 0) runs.push(current);
  return runs;
}

// A gridline's value: small ratios need more than one decimal (0.048×, not
// 0.0×).
function tickLabel(value: number): string {
  return value >= 1 ? value.toFixed(1) : value.toPrecision(2);
}

// A legend swatch drawn like its line: colour, dash pattern and point. Every
// line has a dash pattern of its own (the interpreter, the target, is the one
// solid line), so no two lines differ by colour alone.
function LegendLine({
  color,
  dash,
  className,
}: {
  color?: string;
  dash?: string;
  className?: string;
}) {
  return (
    <svg
      className={`perf-legend-line ${className ?? ""}`}
      viewBox="0 0 28 10"
      aria-hidden="true"
    >
      <line
        x1={1}
        x2={27}
        y1={5}
        y2={5}
        stroke={color}
        strokeDasharray={dash}
      />
      {color ? <circle cx={14} cy={5} r={3.5} fill={color} /> : null}
    </svg>
  );
}

function PerformanceChart({
  suite,
  points,
}: {
  suite: PerformanceSuite;
  points: PerformanceTimelinePoint[];
}) {
  if (points.length === 0) {
    return (
      <p className="perf-empty-chart">
        No retained {suiteLabel(suite)} reports yet.
      </p>
    );
  }
  const width = 920;
  const height = 320;
  const padX = 58;
  const padY = 40;
  const values = points.flatMap((point) =>
    SERIES.map((series) => point[series.key]).filter(
      (value): value is number => value !== null,
    ),
  );
  const maximum = Math.max(1, ...values);
  const minimum = Math.min(1, ...values);
  const logMinimum = Math.log(Math.max(0.01, minimum));
  const logMaximum = Math.log(maximum);
  const logSpan = Math.max(0.2, logMaximum - logMinimum);
  const low = Math.exp(logMinimum - logSpan * 0.08);
  const high = Math.exp(logMaximum + logSpan * 0.08);
  const x = (index: number) =>
    points.length === 1
      ? width / 2
      : padX + ((width - padX * 2) * index) / (points.length - 1);
  const y = (value: number) =>
    padY +
    ((height - padY * 2) * (Math.log(high) - Math.log(value))) /
      (Math.log(high) - Math.log(low));
  const pointIndex = new Map(
    points.map((point, index) => [point.runId, index]),
  );
  const ticks = [low, Math.sqrt(low * high), high];
  const segments = timelineSegments(points);
  const includeTime = hasSameDayRuns(points);
  const firstCreated = points[0]?.createdAt ?? "";
  const lastCreated = points.at(-1)?.createdAt ?? "";
  const sameEndpointDay =
    points.length > 1 && firstCreated.slice(0, 10) === lastCreated.slice(0, 10);

  return (
    <div className="perf-chart-shell">
      <svg
        className="perf-chart"
        viewBox={`0 0 ${width} ${height}`}
        role="img"
        aria-labelledby={`${suite}-chart-title ${suite}-chart-description`}
      >
        <title
          id={`${suite}-chart-title`}
        >{`${suiteLabel(suite)} engines relative to QuickJS over time`}</title>
        <desc id={`${suite}-chart-description`}>
          The Goccia interpreter, Goccia with its JIT, Node.js --jitless, JSC
          (no JIT), Node.js and JSC with its JIT, each relative to QuickJS on a
          logarithmic scale. The dashed line at one is QuickJS; values above one
          mean the engine was proportionally slower than QuickJS, below one
          faster. The interpreter-speed target is the Goccia interpreter below
          one; Node.js --jitless and JSC with its JIT off are interpreter-class
          context the target does not count; Node.js and JSC with their JITs are
          shown for scale. Runs before {GOCCIA_JIT_DEFAULT_SINCE_LABEL} measured
          a Goccia build without a JIT, so they count as the interpreter. Lines
          compare like-for-like runs within one runner hardware class and break
          when a run is incomplete, hardware class changes, or measurement
          versions change.
        </desc>
        {ticks.map((tick) => (
          <g key={tick}>
            <line
              x1={padX}
              x2={width - padX}
              y1={y(tick)}
              y2={y(tick)}
              className="perf-chart-grid"
            />
            <text x={8} y={y(tick) + 4} className="perf-chart-label">
              {tickLabel(tick)}×
            </text>
          </g>
        ))}
        <line
          x1={padX}
          x2={width - padX}
          y1={y(1)}
          y2={y(1)}
          className="perf-chart-parity"
        />
        <text x={padX + 4} y={y(1) - 6} className="perf-chart-label">
          QuickJS
        </text>
        {SERIES.flatMap((series) =>
          segments.flatMap((segment, segmentIndex) =>
            // A run without this series (an older report) splits the line.
            seriesRuns(segment, series.key).map((run, runIndex) => {
              const path = run
                .map(({ point, value }, index) => {
                  const timelineIndex = pointIndex.get(point.runId) ?? 0;
                  return `${index === 0 ? "M" : "L"} ${x(timelineIndex).toFixed(2)} ${y(value).toFixed(2)}`;
                })
                .join(" ");
              return (
                <path
                  key={`${series.key}-${segmentIndex}-${runIndex}`}
                  d={path}
                  fill="none"
                  stroke={series.color}
                  strokeDasharray={series.dash}
                  className="perf-chart-line"
                />
              );
            }),
          ),
        )}
        {points.map((point, index) =>
          point.complete ? (
            SERIES.map((series) => {
              const value = point[series.key];
              if (value === null) return null;
              return (
                <a
                  key={`${point.runId}-${series.key}`}
                  href={point.runUrl}
                  aria-label={`${series.label}. ${pointLabel(point, includeTime)}. Open CI run.`}
                >
                  <circle
                    cx={x(index)}
                    cy={y(value)}
                    r={5}
                    fill={series.color}
                    className="perf-chart-point"
                  >
                    <title>{pointLabel(point, includeTime)}</title>
                  </circle>
                </a>
              );
            })
          ) : (
            <a
              key={point.runId}
              href={point.runUrl}
              aria-label={`${pointLabel(point, includeTime)}. Open CI run.`}
            >
              <path
                d={`M ${x(index) - 6} ${y(1) - 6} L ${x(index) + 6} ${y(1) + 6} M ${x(index) + 6} ${y(1) - 6} L ${x(index) - 6} ${y(1) + 6}`}
                className="perf-chart-failure"
              >
                <title>{pointLabel(point, includeTime)}</title>
              </path>
            </a>
          ),
        )}
        <text x={padX} y={height - 10} className="perf-chart-date">
          {sameEndpointDay
            ? shortDateTime(firstCreated)
            : shortDate(firstCreated)}
        </text>
        <text
          x={width - padX}
          y={height - 10}
          textAnchor="end"
          className="perf-chart-date"
        >
          {sameEndpointDay
            ? shortDateTime(lastCreated)
            : shortDate(lastCreated)}
        </text>
      </svg>
      <ul className="perf-legend" aria-label="Chart legend">
        <li>
          <LegendLine className="perf-legend-parity" dash="6 5" />
          QuickJS = 1.00× (the target bar)
        </li>
        {SERIES.map((series) => (
          <li key={series.key}>
            <LegendLine color={series.color} dash={series.dash} />
            {series.label}
          </li>
        ))}
        <li>
          <span className="perf-legend-failure" aria-hidden="true">
            ×
          </span>
          Incomplete run
        </li>
      </ul>
    </div>
  );
}

function LatestMetric({
  suite,
  data,
}: {
  suite: PerformanceSuite;
  data: PerformanceSuiteData;
}) {
  const point = data.latestComplete;
  return (
    <article className="compat-metric perf-metric">
      <span>{suiteLabel(suite)}, relative to QuickJS</span>
      {SERIES.map((series) => (
        <Fragment key={series.key}>
          <strong>{point ? ratio(point[series.key]) : "—"}</strong>
          <small>{series.label}</small>
        </Fragment>
      ))}
      <p>
        {point
          ? `${point.stale ? "Last complete" : "Latest"} · ${dateLabel(point.createdAt)}`
          : "No complete report"}
      </p>
      {point ? (
        <p className="perf-metric-hardware">Runner: {point.hardwareLabel}</p>
      ) : null}
    </article>
  );
}

function HardwareFilterBar({
  suite,
  rangeLabel,
  totalInRange,
  options,
  selectedKey,
  selectedOption,
  visiblePoints,
  onSelect,
}: {
  suite: PerformanceSuite;
  rangeLabel: string;
  totalInRange: number;
  options: HardwareClassOption[];
  selectedKey: string;
  selectedOption: HardwareClassOption | null;
  visiblePoints: PerformanceTimelinePoint[];
  onSelect: (key: string) => void;
}) {
  if (totalInRange === 0) return null;
  const hasHardwareClasses = options.some(
    (option) => option.recorded || option.mixed,
  );
  if (!hasHardwareClasses) {
    return (
      <div className="perf-hardware-bar">
        <p className="perf-hardware-summary">
          Runner CPU: unrecorded on these retained reports ({totalInRange} in{" "}
          {rangeLabel}). New main CI runs record runner CPU model and machine
          class so trends compare like with like.
        </p>
      </div>
    );
  }
  const spread = selectedOption?.recorded
    ? interpreterSpreadSummary(visiblePoints)
    : null;
  return (
    <div className="perf-hardware-bar">
      <fieldset
        className="perf-hardware-buttons"
        aria-label={`${suiteLabel(suite)} runner hardware class`}
      >
        {options.map((option) => (
          <button
            key={option.key}
            type="button"
            className="perf-hardware-button"
            aria-pressed={selectedKey === option.key}
            title={option.label}
            onClick={() => onSelect(option.key)}
          >
            <span>{option.shortLabel}</span>
            <span className="perf-hardware-count">{option.totalRuns}</span>
          </button>
        ))}
        {options.length > 1 ? (
          <button
            type="button"
            className="perf-hardware-button"
            aria-pressed={selectedKey === ALL_HARDWARE_KEY}
            onClick={() => onSelect(ALL_HARDWARE_KEY)}
          >
            <span>All runners</span>
            <span className="perf-hardware-count">{totalInRange}</span>
          </button>
        ) : null}
      </fieldset>
      <p className="perf-hardware-summary">
        {selectedOption ? (
          <>
            Comparing {visiblePoints.length} of {totalInRange} runs in{" "}
            {rangeLabel} on <strong>{selectedOption.label}</strong>.
            {spread ? ` ${spread}` : ""}
          </>
        ) : (
          <>
            Showing all {totalInRange} runs across {options.length} runner
            hardware classes in {rangeLabel}. Trend lines never connect runs
            from different hardware classes.
          </>
        )}
      </p>
    </div>
  );
}

function TimelineTable({
  suite,
  points,
}: {
  suite: PerformanceSuite;
  points: PerformanceTimelinePoint[];
}) {
  const includeTime = hasSameDayRuns(points);
  return (
    <details className="perf-data-details">
      <summary>{suiteLabel(suite)} chart data</summary>
      <div className="perf-table-scroll">
        <table>
          <thead>
            <tr>
              <th scope="col">Date</th>
              <th scope="col">Runner CPU</th>
              {SERIES.map((series) => (
                <th scope="col" key={series.key}>
                  {series.shortLabel} ÷ QuickJS
                </th>
              ))}
              <th scope="col">Status</th>
              <th scope="col">Commit</th>
            </tr>
          </thead>
          <tbody>
            {points.map((point) => (
              <tr key={point.runId}>
                <th scope="row">
                  {includeTime
                    ? dateTimeLabel(point.createdAt)
                    : dateLabel(point.createdAt)}
                </th>
                <td>{point.hardwareLabel}</td>
                {SERIES.map((series) => (
                  <td key={series.key}>{ratio(point[series.key])}</td>
                ))}
                <td>{point.complete ? "Complete" : "Incomplete"}</td>
                <td>
                  <a href={point.runUrl}>{point.shortSha}</a>
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
    </details>
  );
}

function WorkloadTable({
  suite,
  latest,
  targets,
}: {
  suite: PerformanceSuite;
  latest: PerformanceTimelinePoint | null;
  targets: PerformanceTarget[];
}) {
  if (targets.length === 0) return null;
  return (
    <div className="compat-group-table perf-workloads">
      <h3>{suiteLabel(suite)}</h3>
      {latest ? (
        <p className="perf-workload-meta">
          Runner: {latest.hardwareLabel} · Commit{" "}
          <a href={latest.runUrl}>{latest.shortSha}</a> ·{" "}
          {dateLabel(latest.createdAt)}
        </p>
      ) : null}
      <div className="perf-table-scroll">
        <table>
          <thead>
            <tr>
              <th scope="col">Workload</th>
              <th scope="col">Goccia interpreter</th>
              <th scope="col">Goccia with JIT</th>
              <th scope="col">QuickJS</th>
              <th scope="col">Node.js --jitless</th>
              <th scope="col">JSC (no JIT)</th>
              <th scope="col">Node.js</th>
              <th scope="col">JSC (JIT)</th>
              <th scope="col">Interpreter ÷ QJS</th>
              <th scope="col">JIT ÷ QJS</th>
              <th scope="col">JIT ÷ Node --jitless</th>
              <th scope="col">JIT ÷ JSC (no JIT)</th>
              <th scope="col">JIT ÷ Node</th>
              <th scope="col">JIT ÷ JSC (JIT)</th>
              <th scope="col">Status</th>
            </tr>
          </thead>
          <tbody>
            {targets.map((target) => (
              <tr key={target.name}>
                <th scope="row">{target.name}</th>
                <td>{measurement(target, target.gocciaInterpreter)}</td>
                <td>{measurement(target, target.goccia)}</td>
                <td>{measurement(target, target.quickjs)}</td>
                <td>{measurement(target, target.nodeJitless)}</td>
                <td>{measurement(target, target.jsc)}</td>
                <td>{measurement(target, target.node)}</td>
                <td>{measurement(target, target.jscJit)}</td>
                <td>{ratio(target.gocciaInterpreterQuickjsRatio)}</td>
                <td>{ratio(target.quickjsRatio)}</td>
                <td>{ratio(target.nodeJitlessRatio)}</td>
                <td>{ratio(target.jscRatio)}</td>
                <td>{ratio(target.nodeRatio)}</td>
                <td>{ratio(target.jscJitRatio)}</td>
                <td>{target.failure ?? "Complete"}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </div>
    </div>
  );
}

export function PerformanceDashboard({
  data,
}: {
  data: PerformanceDashboardData;
}) {
  const [range, setRange] = useState<TimelineRange>("30d");
  const [selectedHardware, setSelectedHardware] = useState<
    Record<PerformanceSuite, string | null>
  >({ awfy: null, jetstream: null });
  const rangeLabel =
    RANGE_OPTIONS.find((option) => option.value === range)?.label ?? "All time";
  const awfyPoints = useMemo(
    () => filterTimeline(data.awfy.timeline, range),
    [data.awfy.timeline, range],
  );
  const jetStreamPoints = useMemo(
    () => filterTimeline(data.jetstream.timeline, range),
    [data.jetstream.timeline, range],
  );
  const awfyHardware = useMemo(
    () => resolveHardwareSelection(awfyPoints, selectedHardware.awfy),
    [awfyPoints, selectedHardware.awfy],
  );
  const jetStreamHardware = useMemo(
    () => resolveHardwareSelection(jetStreamPoints, selectedHardware.jetstream),
    [jetStreamPoints, selectedHardware.jetstream],
  );

  if (data.status !== "ready") {
    return (
      <div className="compat-page container">
        <section className="compat-empty">
          <strong>Performance Barometer unavailable</strong>
          <p>{data.message}</p>
          <a href={data.source.workflowUrl}>View benchmark workflow</a>
        </section>
      </div>
    );
  }

  return (
    <div className="compat-page perf-page container">
      <section className="compat-hero perf-hero">
        <div>
          <p className="section-kicker">performance target</p>
          <h1>Performance Barometer</h1>
          <p>
            The first performance target is an interpreter faster than QuickJS:
            the Goccia interpreter's QuickJS geomean ratios (AWFY and JetStream)
            both below 1.00× on every shipped platform. This page tracks it on
            Linux x64 with pinned AWFY and JetStream 3 workloads, beside Goccia
            with its JIT, which the Linux x64 build runs by default. Node.js
            with --jitless and JavaScriptCore with its JIT off are
            interpreter-class context comparators that the target does not
            count; Node.js and JavaScriptCore, each with its JIT, are shown for
            scale.
          </p>
        </div>
        <div className="compat-hero-actions">
          <a href={data.source.workflowUrl}>View CI workflow</a>
          <a href="/compatibility">ECMAScript compatibility</a>
        </div>
      </section>

      <section
        className="compat-metrics perf-metrics"
        aria-label="Latest ratios to QuickJS"
      >
        <LatestMetric suite="awfy" data={data.awfy} />
        <LatestMetric suite="jetstream" data={data.jetstream} />
        <article className="compat-metric perf-explainer">
          <span>How to read it</span>
          <strong>1.00×</strong>
          <small>QuickJS</small>
          <p>
            Each engine is shown relative to QuickJS: above 1.00× it was
            proportionally slower, below 1.00× faster. Cross-engine ratios still
            shift across CI CPU models, so each trend filters to one runner
            hardware class for like-for-like comparison.
          </p>
        </article>
      </section>

      <section className="compat-timeline-control" aria-label="Timeline range">
        <div>
          <span>Retained main-branch reports</span>
          <strong>
            {range === "all"
              ? "All time"
              : RANGE_OPTIONS.find((option) => option.value === range)?.label}
          </strong>
          <small>
            Every retained main-branch run is kept per suite. Trends filter to
            one runner CPU class by default and lines break when the runner
            hardware class, corpus, driver, subset, measured engines,
            reference-engine versions, engine-order mode or per-benchmark
            iteration counts change, and the Goccia lines where the default
            build gained its JIT.
          </small>
        </div>
        <SegmentedControl
          className="compat-range-buttons"
          label="Choose timeline range"
          value={range}
          onChange={(value) => setRange(value as TimelineRange)}
          size="sm"
        >
          {RANGE_OPTIONS.map((option) => (
            <SegmentedControlItem
              key={option.value}
              value={option.value}
              label={option.label}
            />
          ))}
        </SegmentedControl>
      </section>

      {(["awfy", "jetstream"] as const).map((suite) => {
        const rangePoints = suite === "awfy" ? awfyPoints : jetStreamPoints;
        const hardware = suite === "awfy" ? awfyHardware : jetStreamHardware;
        return (
          <section
            className="compat-section"
            key={suite}
            aria-labelledby={`${suite}-timeline-heading`}
          >
            <div className="section-head">
              <p className="section-kicker">north-star trend</p>
              <h2 id={`${suite}-timeline-heading`}>{suiteLabel(suite)}</h2>
            </div>
            <HardwareFilterBar
              suite={suite}
              rangeLabel={rangeLabel}
              totalInRange={rangePoints.length}
              options={hardware.options}
              selectedKey={hardware.selectedKey}
              selectedOption={hardware.selectedOption}
              visiblePoints={hardware.visiblePoints}
              onSelect={(key) =>
                setSelectedHardware((current) => ({ ...current, [suite]: key }))
              }
            />
            <PerformanceChart suite={suite} points={hardware.visiblePoints} />
            <TimelineTable suite={suite} points={hardware.visiblePoints} />
          </section>
        );
      })}

      <section
        className="compat-section"
        aria-labelledby="latest-workloads-heading"
      >
        <div className="section-head">
          <p className="section-kicker">latest report detail</p>
          <h2 id="latest-workloads-heading">Workload measurements</h2>
        </div>
        <div className="perf-workload-grid">
          <WorkloadTable
            suite="awfy"
            latest={data.awfy.latest}
            targets={data.awfy.targets}
          />
          <WorkloadTable
            suite="jetstream"
            latest={data.jetstream.latest}
            targets={data.jetstream.targets}
          />
        </div>
      </section>

      <p className="compat-note">
        QuickJS is the bar for the interpreter-speed target, which the Goccia
        interpreter (GOCCIA_JIT=0) has to beat; Goccia with its JIT is the
        default Linux x64 build. Runs before {GOCCIA_JIT_DEFAULT_SINCE_LABEL}{" "}
        measured a Goccia build without a JIT and count as the interpreter.
        Node.js --jitless and JSC with its JIT off are interpreter-class context
        the target does not count, and Node.js and JSC with their JITs are shown
        for scale. Hosted CI runners vary across CPU models and cloud hosts;
        each trend compares like-for-like runs within one hardware class, older
        reports without recorded CPU metadata stay readable as unrecorded
        hardware, incomplete runs remain visible as gaps, and the last complete
        measurement is labeled stale rather than carried forward as current.
      </p>
    </div>
  );
}
