import type {
  PerformanceDashboardData,
  PerformanceSuite,
} from "@/lib/performance-dashboard";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";

const SUITES: readonly PerformanceSuite[] = ["awfy", "jetstream"];

// The sentences the Performance page and its Markdown alternate open with: the
// last complete results, read from the reports. A suite or an engine without a
// complete result is left out, and a result older than its suite's newest run
// is dated.
export function performanceHeadline(
  data: Pick<PerformanceDashboardData, PerformanceSuite>,
  format: {
    ratio: (value: number) => string;
    date: (value: string) => string;
  },
): string {
  const results = SUITES.flatMap((suite) => {
    const point = data[suite].latestComplete;
    if (!point) return [];
    const engines = [
      ["interpreter", point.gocciaInterpreterOverQuickjs] as const,
      ["JIT", point.gocciaJitOverQuickjs] as const,
    ].flatMap(([engine, value]) =>
      value === null ? [] : [`${engine} ${format.ratio(value)}`],
    );
    if (engines.length === 0) return [];
    const age = point.stale
      ? ` (last complete run, ${format.date(point.createdAt)})`
      : "";
    return [
      `${engines.join(" and ")} on ${PERFORMANCE_SUITE_LABELS[suite]}${age}`,
    ];
  });
  if (results.length === 0) {
    return "Linux x64 CI runners measure Goccia against QuickJS on Are We Fast Yet and JetStream 3; no complete result is available yet.";
  }
  return `Goccia relative to QuickJS (below ${format.ratio(1)} is faster): ${results.join("; ")}. Measured on Linux x64 CI runners; the figures differ by CPU model.`;
}
