import { describe, expect, test } from "bun:test";
import { renderToStaticMarkup } from "react-dom/server";
import { PerformanceDashboard } from "@/components/performance-dashboard";
import type {
  PerformanceDashboardData,
  PerformanceSuiteData,
  PerformanceTimelinePoint,
} from "@/lib/performance-dashboard";
import {
  GOCCIA_JIT_DEFAULT_SINCE,
  GOCCIA_JIT_DEFAULT_SINCE_LABEL,
} from "@/lib/performance-engines";
import {
  hardwareClassKey,
  hardwareClassLabel,
  type RunnerHardware,
  UNRECORDED_HARDWARE_KEY,
  UNRECORDED_HARDWARE_LABEL,
} from "@/lib/performance-hardware";
import { performanceHeadline } from "@/lib/performance-headline";

function point(
  runId: number,
  createdAt: string,
  ratios: Partial<PerformanceTimelinePoint>,
): PerformanceTimelinePoint {
  const hardware: RunnerHardware | null =
    ratios.hardware === undefined ? null : ratios.hardware;
  return {
    suite: "awfy",
    runId,
    runNumber: runId,
    artifactId: runId,
    runUrl: `https://example.test/runs/${runId}`,
    headSha: "a".repeat(40),
    shortSha: `abc${runId}`,
    createdAt,
    complete: true,
    stale: false,
    gocciaJitOverQuickjs: null,
    gocciaInterpreterOverQuickjs: null,
    nodeJitlessOverQuickjs: 0.59,
    jscOverQuickjs: 0.71,
    nodeOverQuickjs: 0.065,
    jscJitOverQuickjs: 0.045,
    failedWorkloadCount: 0,
    workloadCount: 14,
    repetitions: 6,
    engineVersions: {},
    corpusCommit: "c",
    driverVersion: 2,
    hardware,
    hardwareClassKey: hardware
      ? hardwareClassKey(hardware)
      : UNRECORDED_HARDWARE_KEY,
    hardwareLabel: hardware
      ? hardwareClassLabel(hardware)
      : UNRECORDED_HARDWARE_LABEL,
    compatibilityKey: "k",
    ...ratios,
  };
}

const latest = point(2, "2026-12-01T00:00:00.000Z", {
  gocciaJitOverQuickjs: 0.215,
  gocciaInterpreterOverQuickjs: 0.52,
});
const suite: PerformanceSuiteData = {
  latest,
  latestComplete: latest,
  timeline: [
    point(1, "2026-11-20T00:00:00.000Z", { gocciaInterpreterOverQuickjs: 4.6 }),
    latest,
  ],
  targets: [
    {
      name: "Bounce",
      status: "complete",
      failure: null,
      unit: "microseconds",
      goccia: 120,
      gocciaInterpreter: 300,
      quickjs: 560,
      node: 40,
      nodeJitless: 330,
      jsc: 400,
      jscJit: 25,
      quickjsRatio: 0.21,
      nodeRatio: 3,
      nodeJitlessRatio: 0.36,
      jscRatio: 0.3,
      jscJitRatio: 4.8,
      gocciaInterpreterQuickjsRatio: 0.54,
    },
  ],
};
const data: PerformanceDashboardData = {
  status: "ready",
  generatedAt: "2026-12-01T01:00:00.000Z",
  source: { repositoryUrl: "#", workflowUrl: "#" },
  awfy: suite,
  jetstream: { ...suite, timeline: [], latest: null, latestComplete: null },
};
const html = renderToStaticMarkup(<PerformanceDashboard data={data} />);
const text = html
  .replace(/<[^>]+>/g, " ")
  .replace(/\s+/g, " ")
  .replaceAll("&#x27;", "'");

describe("Performance Barometer page", () => {
  test("opens with the last complete results, not a goal", () => {
    expect(text).toContain(
      "Performance Barometer Goccia relative to QuickJS (below 1.00× is faster): interpreter 0.52× and JIT 0.21× on Are We Fast Yet. Measured on Linux x64 CI runners; the figures differ by CPU model. How it is measured",
    );
    expect(text).not.toMatch(/\btarget\b/i);
  });

  test("dates an opening result that a newer incomplete run follows", () => {
    const stale = { ...latest, stale: true };
    const incomplete = point(3, "2026-12-02T00:00:00.000Z", {
      complete: false,
      gocciaInterpreterOverQuickjs: 0.99,
    });
    const opening = renderToStaticMarkup(
      <PerformanceDashboard
        data={{
          ...data,
          awfy: { ...suite, latest: incomplete, latestComplete: stale },
          jetstream: suite,
        }}
      />,
    );
    expect(opening).toContain(
      "interpreter 0.52× and JIT 0.21× on Are We Fast Yet (last complete run, Dec 1, 2026); interpreter 0.52× and JIT 0.21× on JetStream 3.",
    );
  });

  test("leaves a missing engine out of the opening, and says when there is no result", () => {
    const format = {
      ratio: (value: number) => `${value.toFixed(2)}×`,
      date: (value: string) => value,
    };
    const none = { ...suite, latestComplete: null };
    const interpreterOnly = {
      ...suite,
      latestComplete: { ...latest, gocciaJitOverQuickjs: null },
    };
    expect(
      performanceHeadline({ awfy: none, jetstream: interpreterOnly }, format),
    ).toContain("is faster): interpreter 0.52× on JetStream 3. Measured");
    expect(
      performanceHeadline({ awfy: none, jetstream: none }, format),
    ).toContain("no complete result is available yet");
  });

  test("draws a line per engine against QuickJS, the interpreter first", () => {
    const legend = text.slice(text.indexOf("QuickJS = 1.00×"));
    const order = [
      "QuickJS = 1.00×",
      "Goccia interpreter",
      "Goccia with JIT",
      "Node.js --jitless (no JIT)",
      "JSC (no JIT)",
      "Node.js with JIT",
      "JSC with JIT",
    ].map((label) => legend.indexOf(label));
    expect(order.every((index) => index >= 0)).toBe(true);
    expect([...order].sort((a, b) => a - b)).toEqual(order);
    // Each swatch shows its line's dash, so colour is not the only cue.
    const legendHtml = html.slice(html.indexOf('aria-label="Chart legend"'));
    expect(legendHtml).toContain('stroke-dasharray="6 4"');
    expect(legendHtml).toContain('stroke-dasharray="2 4"');
    expect(legendHtml).toContain('stroke-dasharray="8 3 2 3 2 3"');
  });

  test("draws JSC with its JIT as a line of its own", () => {
    const chart = html.slice(0, html.indexOf('aria-label="Chart legend"'));
    expect(chart).toContain('stroke="var(--perf-jsc-jit)"');
    expect(chart).toContain('fill="var(--perf-jsc-jit)"');
    expect(text).toContain("0.04× JSC with JIT");
  });

  test("leads the latest card with the interpreter's ratio to QuickJS", () => {
    const card = text.slice(
      text.indexOf("Are We Fast Yet, relative to QuickJS 0.52×"),
    );
    expect(card).toMatch(
      /^Are We Fast Yet, relative to QuickJS 0\.52× Goccia interpreter 0\.21× Goccia with JIT/,
    );
  });

  test("labels small ratios on the axis with enough precision", () => {
    expect(text).not.toContain(" 0.0×");
    expect(text).toMatch(/ 0\.0\d+× /);
  });

  test("names each workload column and puts the interpreter first", () => {
    expect(text).toContain(
      "Workload Goccia interpreter Goccia with JIT QuickJS Node.js --jitless JSC (no JIT) Node.js JSC (JIT) Interpreter ÷ QJS JIT ÷ QJS JIT ÷ Node --jitless JIT ÷ JSC (no JIT) JIT ÷ Node JIT ÷ JSC (JIT) Status",
    );
    expect(text).toContain("Bounce 300.00µs 120.00µs 560.00µs");
    expect(text).toContain(
      "40.00µs 25.00µs 0.54× 0.21× 0.36× 0.30× 3.00× 4.80× Complete",
    );
  });

  test("dates the JIT boundary from the cutoff it is drawn at", () => {
    expect(text).toContain(
      "Runs before #2187 merged (November 26, 2026 at 19:53 UTC) measured a Goccia build without a JIT",
    );
  });

  test("states the cutoff's own minute", () => {
    const minute = new Intl.DateTimeFormat("en-US", {
      dateStyle: "long",
      timeStyle: "short",
      hourCycle: "h23",
      timeZone: "UTC",
    }).format(new Date(GOCCIA_JIT_DEFAULT_SINCE));
    expect(GOCCIA_JIT_DEFAULT_SINCE_LABEL).toBe(`#2187 merged (${minute} UTC)`);
  });

  test("keeps unrecorded legacy reports readable with a clear note", () => {
    expect(text).toContain("Runner: Unrecorded runner CPU");
    expect(text).toContain("Runner CPU: unrecorded on these retained reports");
    expect(text).toContain("Date Runner CPU Goccia interpreter ÷ QuickJS");
  });

  test("filters trends to the dominant recorded CPU class and displays hardware metadata", () => {
    const epyc9v74: RunnerHardware = {
      os: "linux",
      arch: "x64",
      cpus: 4,
      cpuModel: "AMD EPYC 9V74 80-Core Processor",
      cpuFamily: 25,
      cpuModelId: 17,
      cloud: "azure",
    };
    const epyc7763: RunnerHardware = {
      os: "linux",
      arch: "x64",
      cpus: 4,
      cpuModel: "AMD EPYC 7763 64-Core Processor",
      cpuFamily: 25,
      cpuModelId: 1,
      cloud: "azure",
    };
    const p1 = point(10, "2026-12-03T06:00:00.000Z", {
      hardware: epyc9v74,
      gocciaJitOverQuickjs: 0.2,
      gocciaInterpreterOverQuickjs: 0.6,
      compatibilityKey: "k-9v74",
    });
    const p2 = point(11, "2026-12-03T10:00:00.000Z", {
      hardware: epyc7763,
      gocciaJitOverQuickjs: 0.23,
      gocciaInterpreterOverQuickjs: 0.75,
      compatibilityKey: "k-7763",
    });
    const p3 = point(12, "2026-12-03T14:00:00.000Z", {
      hardware: epyc9v74,
      gocciaJitOverQuickjs: 0.2,
      gocciaInterpreterOverQuickjs: 0.61,
      compatibilityKey: "k-9v74",
    });
    const multiSuite: PerformanceSuiteData = {
      ...suite,
      latest: p3,
      latestComplete: p3,
      timeline: [p1, p2, p3],
    };
    const multiHtml = renderToStaticMarkup(
      <PerformanceDashboard data={{ ...data, awfy: multiSuite }} />,
    );
    const multiText = multiHtml.replace(/<[^>]+>/g, " ").replace(/\s+/g, " ");
    expect(multiText).toContain(
      "Runner: AMD EPYC 9V74 80-Core Processor · 4 vCPU · Azure",
    );
    expect(multiText).toContain(
      "Comparing 2 of 3 runs in Last 30 days on AMD EPYC 9V74 80-Core Processor · 4 vCPU · Azure",
    );
    expect(multiText).toContain(
      "Goccia interpreter ÷ QuickJS: latest 0.61× (range 0.60×–0.61× across 2 runs on this CPU).",
    );
    // The 0.75× run from the slower CPU class is not mixed into the default chart data.
    const tableStart = multiText.indexOf("Are We Fast Yet chart data");
    const tableSection = multiText.slice(
      tableStart,
      multiText.indexOf("JetStream 3", tableStart),
    );
    expect(tableSection).toContain("0.60×");
    expect(tableSection).toContain("0.61×");
    expect(tableSection).not.toContain("0.75×");
    // Same-day runs include UTC timestamps so they are distinguishable.
    expect(tableSection).toContain("06:00 UTC");
    expect(tableSection).toContain("14:00 UTC");
    // Filter buttons expose both hardware classes plus All runners.
    expect(multiHtml).toContain('aria-pressed="true"');
    expect(multiText).toContain("AMD EPYC 9V74 · Azure 2");
    expect(multiText).toContain("AMD EPYC 7763 · Azure 1");
    expect(multiText).toContain("All runners 3");
  });

  test("keeps a single mixed-CPU class selected with clean singular wording", () => {
    const mixed: RunnerHardware = {
      os: "linux",
      arch: "x64",
      cpus: 4,
      cpuModel: null,
      mixed: true,
      cpuModels: [
        "AMD EPYC 7763 64-Core Processor",
        "AMD EPYC 9V74 80-Core Processor",
      ],
      cloud: "azure",
    };
    const mixedPoint = point(20, "2026-12-03T10:00:00.000Z", {
      hardware: mixed,
      gocciaJitOverQuickjs: 0.24,
      gocciaInterpreterOverQuickjs: 0.72,
      compatibilityKey: "k-mixed",
    });
    const mixedHtml = renderToStaticMarkup(
      <PerformanceDashboard
        data={{
          ...data,
          awfy: {
            ...suite,
            latest: mixedPoint,
            latestComplete: mixedPoint,
            timeline: [mixedPoint],
          },
        }}
      />,
    );
    const mixedText = mixedHtml.replace(/<[^>]+>/g, " ").replace(/\s+/g, " ");
    expect(mixedHtml).toContain('aria-pressed="true"');
    expect(mixedHtml).not.toContain('aria-pressed="false"');
    expect(mixedText).toContain(
      "Showing 1 run in Last 30 days on Mixed CPUs (AMD EPYC 7763, AMD EPYC 9V74)",
    );
    expect(mixedText).not.toContain("1 runs");
    expect(mixedText).not.toContain("1 runner hardware classes");
  });
});
