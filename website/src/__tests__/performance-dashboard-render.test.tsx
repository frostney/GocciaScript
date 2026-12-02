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

function point(
  runId: number,
  createdAt: string,
  ratios: Partial<PerformanceTimelinePoint>,
): PerformanceTimelinePoint {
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
const text = html.replace(/<[^>]+>/g, " ").replace(/\s+/g, " ");

describe("Performance Barometer page", () => {
  test("draws a line per engine against the QuickJS bar, the interpreter first", () => {
    const legend = text.slice(text.indexOf("QuickJS = 1.00×"));
    const order = [
      "QuickJS = 1.00× (the target bar)",
      "Goccia interpreter (the target)",
      "Goccia with JIT",
      "Node.js --jitless, interpreter-class context",
      "JSC (no JIT), interpreter-class context",
      "Node.js with JIT (for scale)",
      "JSC with JIT (for scale)",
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
    expect(text).toContain("0.04× JSC with JIT (for scale)");
  });

  test("leads the latest card with the interpreter's ratio to QuickJS", () => {
    const card = text.slice(
      text.indexOf("Are We Fast Yet, relative to QuickJS"),
    );
    expect(card).toMatch(
      /^Are We Fast Yet, relative to QuickJS 0\.52× Goccia interpreter \(the target\) 0\.21× Goccia with JIT/,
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
});
