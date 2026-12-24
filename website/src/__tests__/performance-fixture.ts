import type {
  PerformanceDashboardData,
  PerformanceSuiteData,
  PerformanceTarget,
  PerformanceTimelinePoint,
} from "@/lib/performance-dashboard";
import {
  hardwareClassKey,
  hardwareClassLabel,
  type RunnerHardware,
} from "@/lib/performance-hardware";

export const cpu = (
  cpuModel: string,
  rest: Partial<RunnerHardware> = {},
): RunnerHardware => ({
  os: "linux",
  arch: "x64",
  cpus: 4,
  cpuModel,
  cloud: "azure",
  ...rest,
});

export const EPYC = cpu("AMD EPYC 7763 64-Core Processor");
export const XEON = cpu("INTEL(R) XEON(R) PLATINUM 8573C");

/** A complete run at this time on this hardware. */
export function run(
  createdAt: string,
  hardware: RunnerHardware | null,
  jit: number,
  interpreter: number,
  rest: Partial<PerformanceTimelinePoint> = {},
): PerformanceTimelinePoint {
  const runId = Date.parse(createdAt) / 1000;
  return {
    suite: "awfy",
    runId,
    runNumber: 912,
    artifactId: runId,
    runUrl: `https://example.test/runs/${createdAt}`,
    headSha: "1234567890abcdef1234567890abcdef12345678",
    shortSha: "12345678",
    createdAt,
    complete: true,
    stale: false,
    gocciaJitOverQuickjs: jit,
    gocciaInterpreterOverQuickjs: interpreter,
    nodeJitlessOverQuickjs: 0.59,
    jscOverQuickjs: 0.71,
    nodeOverQuickjs: 0.06,
    jscJitOverQuickjs: 0.11,
    failedWorkloadCount: 0,
    workloadCount: 2,
    repetitions: 6,
    engineVersions: {},
    corpusCommit: "c",
    driverVersion: 2,
    hardware,
    hardwareClassKey: hardwareClassKey(hardware),
    hardwareLabel: hardwareClassLabel(hardware),
    compatibilityKey: "k",
    ...rest,
  };
}

export function workload(
  name: string,
  jit: number | null,
  interpreter: number | null,
): PerformanceTarget {
  const complete = jit !== null && interpreter !== null;
  return {
    name,
    status: complete ? "complete" : "degraded",
    failure: complete ? null : "goccia: timeout",
    unit: "microseconds",
    goccia: null,
    gocciaInterpreter: null,
    quickjs: null,
    node: null,
    nodeJitless: null,
    jsc: null,
    jscJit: null,
    quickjsRatio: jit,
    nodeRatio: null,
    nodeJitlessRatio: null,
    jscRatio: null,
    jscJitRatio: null,
    gocciaInterpreterQuickjsRatio: interpreter,
  };
}

export function suite(
  timeline: PerformanceTimelinePoint[],
  targets: PerformanceTarget[] = [],
): PerformanceSuiteData {
  return {
    latest: timeline.at(-1) ?? null,
    latestComplete: timeline.findLast((point) => point.complete) ?? null,
    timeline,
    targets,
  };
}

export function performanceData(
  awfy: PerformanceSuiteData,
  jetstream: PerformanceSuiteData,
): PerformanceDashboardData {
  return {
    status: "ready",
    generatedAt: "2026-12-23T15:00:00.000Z",
    source: { repositoryUrl: "#", workflowUrl: "#" },
    awfy,
    jetstream,
  };
}
