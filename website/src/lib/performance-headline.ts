import type {
  PerformanceDashboardData,
  PerformanceTimelinePoint,
} from "@/lib/performance-dashboard";

type GocciaRatioKey = keyof Pick<
  PerformanceTimelinePoint,
  "gocciaInterpreterOverQuickjs" | "gocciaJitOverQuickjs"
>;

// The sentences the Performance page and its Markdown alternate open with: the
// latest complete results, read from the reports. A suite or an engine without
// a complete result is left out.
export function performanceHeadline(
  data: Pick<PerformanceDashboardData, "awfy" | "jetstream">,
  formatRatio: (value: number) => string,
): string {
  const suites = [
    ["Are We Fast Yet", data.awfy.latestComplete],
    ["JetStream 3", data.jetstream.latestComplete],
  ] as const;
  const measured = (engine: string, key: GocciaRatioKey): string[] => {
    const ratios = suites.flatMap(([suite, point]) => {
      const value = point?.[key] ?? null;
      return value === null ? [] : [`${formatRatio(value)} on ${suite}`];
    });
    return ratios.length > 0 ? [`${engine} ${ratios.join(" and ")}`] : [];
  };
  const results = [
    ...measured(
      "Goccia's interpreter measured",
      "gocciaInterpreterOverQuickjs",
    ),
    ...measured("Goccia with its JIT measured", "gocciaJitOverQuickjs"),
  ];
  if (results.length === 0) {
    return "Linux x64 CI runners measure GocciaScript against QuickJS on Are We Fast Yet and JetStream 3; no complete result is available yet.";
  }
  return `${results.join(", and ")}, relative to QuickJS: below ${formatRatio(1)} is faster. These are the latest complete runs on Linux x64 CI runners, and the figures differ by CPU model.`;
}
