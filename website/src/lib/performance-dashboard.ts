import { createHash } from "node:crypto";
import { unstable_cache } from "next/cache";
import {
  type AwfyBlobRun,
  listAwfyBlobDailyRuns,
  readAwfyBlobReportJson,
} from "@/lib/awfy-blob-store";
import { GITHUB_REPO_URL } from "@/lib/github";
import {
  type JetStreamBlobRun,
  listJetStreamBlobDailyRuns,
  readJetStreamBlobReportJson,
} from "@/lib/jetstream-blob-store";
import {
  finitePositive,
  GOCCIA_JIT_DEFAULT_SINCE,
  LATER_REPORT_ENGINES,
  type QuickjsRatios,
} from "@/lib/performance-engines";
import {
  extractRunnerHardware,
  hardwareClassKey,
  hardwareClassLabel,
  type RunnerHardware,
} from "@/lib/performance-hardware";

export const PERFORMANCE_DASHBOARD_CACHE_SECONDS = 900;
export const PERFORMANCE_DASHBOARD_CACHE_CONTROL =
  "public, max-age=0, s-maxage=900, stale-while-revalidate=3600";

export type PerformanceSuite = "awfy" | "jetstream";
export type PerformanceMeasurementUnit = "microseconds" | "score";

type EngineStats = {
  ok?: unknown;
  timeout?: unknown;
  crash?: unknown;
  oom?: unknown;
  verificationFailed?: unknown;
  missingResult?: unknown;
  medianMicros?: unknown;
  medianScore?: unknown;
};

type NormalizedReport = {
  metadata: {
    driverVersion: number | null;
    corpusCommit: string;
    engineVersions: Record<string, string>;
    engineNames: string[];
    repetitions: number | null;
  };
  geomeanRatios: Record<string, number>;
  targets: Array<{
    name: string;
    engineStats: Record<string, EngineStats>;
    ratios: Record<string, number>;
  }>;
};

export type PerformanceTarget = {
  name: string;
  status: "complete" | "degraded";
  failure: string | null;
  unit: PerformanceMeasurementUnit;
  goccia: number | null;
  gocciaInterpreter: number | null;
  quickjs: number | null;
  node: number | null;
  nodeJitless: number | null;
  jsc: number | null;
  jscJit: number | null;
  quickjsRatio: number | null;
  nodeRatio: number | null;
  nodeJitlessRatio: number | null;
  jscRatio: number | null;
  jscJitRatio: number | null;
  gocciaInterpreterQuickjsRatio: number | null;
};

export type PerformanceTimelinePoint = {
  suite: PerformanceSuite;
  runId: number;
  runNumber: number;
  artifactId: number;
  runUrl: string;
  headSha: string;
  shortSha: string;
  createdAt: string;
  complete: boolean;
  stale: boolean;
  // Each engine relative to QuickJS (1.00× is QuickJS; above it the engine
  // was proportionally slower): what the chart draws, one line per engine.
  gocciaJitOverQuickjs: number | null;
  gocciaInterpreterOverQuickjs: number | null;
  nodeJitlessOverQuickjs: number | null;
  jscOverQuickjs: number | null;
  nodeOverQuickjs: number | null;
  jscJitOverQuickjs: number | null;
  failedWorkloadCount: number;
  workloadCount: number;
  repetitions: number | null;
  engineVersions: Record<string, string>;
  corpusCommit: string;
  driverVersion: number | null;
  hardware: RunnerHardware | null;
  hardwareClassKey: string;
  hardwareLabel: string;
  compatibilityKey: string;
};

export type PerformanceSuiteData = {
  latest: PerformanceTimelinePoint | null;
  latestComplete: PerformanceTimelinePoint | null;
  timeline: PerformanceTimelinePoint[];
  targets: PerformanceTarget[];
};

export type PerformanceDashboardData = {
  status: "ready" | "needs-blob-credentials" | "empty" | "error";
  message?: string;
  generatedAt: string;
  source: { repositoryUrl: string; workflowUrl: string };
  awfy: PerformanceSuiteData;
  jetstream: PerformanceSuiteData;
};

type RunMeta = Pick<
  AwfyBlobRun | JetStreamBlobRun,
  | "runId"
  | "runNumber"
  | "artifactId"
  | "runUrl"
  | "headSha"
  | "shortSha"
  | "createdAt"
>;

type RunSummary = {
  workloadCount?: unknown;
  targetCount?: unknown;
  failedWorkloadCount?: unknown;
  repetitions?: unknown;
  referenceRatios?: {
    quickjs?: unknown;
    node?: unknown;
    nodeJitless?: unknown;
    jsc?: unknown;
  };
  quickjsRatios?: { [Key in keyof QuickjsRatios]?: unknown };
  engineVersions?: Record<string, unknown>;
  corpusCommit?: unknown;
  driverVersion?: unknown;
  targetNames?: unknown;
  protocolKey?: unknown;
  hardware?: unknown;
};

type RunWithSummary = RunMeta & { summary: RunSummary };

function nonNegativeInteger(value: unknown): number {
  return typeof value === "number" && Number.isSafeInteger(value) && value >= 0
    ? value
    : 0;
}

function normalizeReport(
  value: unknown,
  suite: PerformanceSuite,
): NormalizedReport | null {
  if (!value || typeof value !== "object") return null;
  const report = value as Record<string, unknown>;
  if (!Array.isArray(report.targets)) return null;
  const metadata =
    report.metadata && typeof report.metadata === "object"
      ? (report.metadata as Record<string, unknown>)
      : {};
  const driver =
    metadata.driver && typeof metadata.driver === "object"
      ? (metadata.driver as Record<string, unknown>)
      : {};
  const corpus =
    metadata.corpus && typeof metadata.corpus === "object"
      ? (metadata.corpus as Record<string, unknown>)
      : {};
  const corpusEntry = corpus[suite === "awfy" ? "awfy" : "jetStream"];
  const corpusObject =
    corpusEntry && typeof corpusEntry === "object"
      ? (corpusEntry as Record<string, unknown>)
      : {};
  const options =
    metadata.options && typeof metadata.options === "object"
      ? (metadata.options as Record<string, unknown>)
      : {};
  const engineEntries = (
    Array.isArray(metadata.engines) ? metadata.engines : []
  ).filter(
    (engine): engine is Record<string, unknown> =>
      Boolean(engine) && typeof engine === "object",
  );
  const engineNames = engineEntries
    .map((engine) => engine.name)
    .filter((name): name is string => typeof name === "string");
  const engineVersions = Object.fromEntries(
    engineEntries
      .filter(
        (engine) =>
          typeof engine.name === "string" && typeof engine.version === "string",
      )
      .map((engine) => [engine.name as string, engine.version as string]),
  );
  const targets = report.targets
    .map((entry): NormalizedReport["targets"][number] | null => {
      if (!entry || typeof entry !== "object") return null;
      const target = entry as Record<string, unknown>;
      if (typeof target.name !== "string") return null;
      const summary =
        target.summary && typeof target.summary === "object"
          ? (target.summary as Record<string, unknown>)
          : {};
      const rawStats =
        summary.engineStats && typeof summary.engineStats === "object"
          ? (summary.engineStats as Record<string, unknown>)
          : {};
      const engineStats = Object.fromEntries(
        Object.entries(rawStats).filter(
          (entry): entry is [string, EngineStats] =>
            Boolean(entry[1]) && typeof entry[1] === "object",
        ),
      );
      const ratios = Object.fromEntries(
        Object.entries(
          summary.ratios && typeof summary.ratios === "object"
            ? (summary.ratios as Record<string, unknown>)
            : {},
        ).filter(
          (entry): entry is [string, number] =>
            finitePositive(entry[1]) !== null,
        ),
      );
      return { name: target.name, engineStats, ratios };
    })
    .filter(
      (target): target is NormalizedReport["targets"][number] =>
        target !== null,
    );
  const geomeanRatios = Object.fromEntries(
    Object.entries(
      report.geomeanRatios && typeof report.geomeanRatios === "object"
        ? (report.geomeanRatios as Record<string, unknown>)
        : {},
    ).filter(
      (entry): entry is [string, number] => finitePositive(entry[1]) !== null,
    ),
  );
  return {
    metadata: {
      driverVersion: typeof driver.version === "number" ? driver.version : null,
      corpusCommit:
        typeof corpusObject.commit === "string"
          ? corpusObject.commit
          : "unknown",
      engineVersions,
      engineNames,
      repetitions:
        typeof options.repetitions === "number" ? options.repetitions : null,
    },
    targets,
    geomeanRatios,
  };
}

function targetFailure(
  target: NormalizedReport["targets"][number],
  reportEngineNames: string[],
): string | null {
  const failures: string[] = [];
  const engines = ["goccia", "qjs", "node"];
  // Reports from before the Goccia interpreter engine and the node-jitless,
  // jsc and jsc-jit comparators carry no stats for them and are not degraded
  // for lacking them.
  for (const comparator of LATER_REPORT_ENGINES) {
    if (
      target.engineStats[comparator] ||
      reportEngineNames.includes(comparator)
    ) {
      engines.push(comparator);
    }
  }
  for (const engine of engines) {
    const stats = target.engineStats[engine];
    if (!stats) {
      failures.push(`${engine}: missing`);
      continue;
    }
    for (const [field, label] of [
      ["timeout", "timeout"],
      ["crash", "crash"],
      ["oom", "OOM"],
      ["verificationFailed", "verification failure"],
      ["missingResult", "missing result"],
    ] as const) {
      if (nonNegativeInteger(stats[field]) > 0)
        failures.push(`${engine}: ${label}`);
    }
  }
  return failures.length > 0 ? failures.join(", ") : null;
}

function targetsFromReport(
  report: NormalizedReport | null,
  suite: PerformanceSuite,
): PerformanceTarget[] {
  if (!report) return [];
  const field = suite === "awfy" ? "medianMicros" : "medianScore";
  return report.targets.map((target) => {
    const failure = targetFailure(target, report.metadata.engineNames);
    return {
      name: target.name,
      status: failure ? "degraded" : "complete",
      failure,
      unit: suite === "awfy" ? "microseconds" : "score",
      goccia: finitePositive(target.engineStats.goccia?.[field]),
      gocciaInterpreter: finitePositive(
        target.engineStats["goccia-interpreter"]?.[field],
      ),
      quickjs: finitePositive(target.engineStats.qjs?.[field]),
      node: finitePositive(target.engineStats.node?.[field]),
      nodeJitless: finitePositive(target.engineStats["node-jitless"]?.[field]),
      jsc: finitePositive(target.engineStats.jsc?.[field]),
      jscJit: finitePositive(target.engineStats["jsc-jit"]?.[field]),
      quickjsRatio: finitePositive(target.ratios.goccia_over_qjs),
      nodeRatio: finitePositive(target.ratios.goccia_over_node),
      nodeJitlessRatio: finitePositive(
        target.ratios["goccia_over_node-jitless"],
      ),
      jscRatio: finitePositive(target.ratios.goccia_over_jsc),
      jscJitRatio: finitePositive(target.ratios["goccia_over_jsc-jit"]),
      gocciaInterpreterQuickjsRatio: finitePositive(
        target.ratios["goccia-interpreter_over_qjs"],
      ),
    };
  });
}

// A short stand-in for a value that is only ever compared: in full it would be
// more than half of every point.
function digest(value: unknown): string {
  return createHash("sha256")
    .update(JSON.stringify(value))
    .digest("hex")
    .slice(0, 16);
}

function measuredJitBuild(createdAt: string): boolean {
  const created = Date.parse(createdAt);
  return (
    Number.isFinite(created) && created >= Date.parse(GOCCIA_JIT_DEFAULT_SINCE)
  );
}

function timelinePoint(
  suite: PerformanceSuite,
  run: RunMeta,
  summary: RunSummary | null,
): PerformanceTimelinePoint {
  const workloadCount = nonNegativeInteger(
    summary?.workloadCount ?? summary?.targetCount,
  );
  const failedWorkloadCount = nonNegativeInteger(summary?.failedWorkloadCount);
  const quickjsRatio = finitePositive(summary?.referenceRatios?.quickjs);
  const nodeRatio = finitePositive(summary?.referenceRatios?.node);
  const nodeJitlessRatio = finitePositive(
    summary?.referenceRatios?.nodeJitless,
  );
  const jscRatio = finitePositive(summary?.referenceRatios?.jsc);
  // Summaries published before ADR 0226 carry only Goccia's ratio over each
  // engine. Over the same workloads, a geomean of ratios divides like the
  // ratios do, so an engine over QuickJS is (Goccia / QuickJS) / (Goccia /
  // engine).
  const overQuickjs = (explicit: unknown, gocciaOverEngine: number | null) =>
    finitePositive(explicit) ??
    (quickjsRatio !== null && gocciaOverEngine !== null
      ? quickjsRatio / gocciaOverEngine
      : null);
  const jitBuild = measuredJitBuild(run.createdAt);
  const gocciaOverQuickjs =
    finitePositive(summary?.quickjsRatios?.goccia) ?? quickjsRatio;
  const gocciaJitOverQuickjs = jitBuild ? gocciaOverQuickjs : null;
  const gocciaInterpreterOverQuickjs =
    finitePositive(summary?.quickjsRatios?.gocciaInterpreter) ??
    (jitBuild ? null : gocciaOverQuickjs);
  const nodeJitlessOverQuickjs = overQuickjs(
    summary?.quickjsRatios?.nodeJitless,
    nodeJitlessRatio,
  );
  const jscOverQuickjs = overQuickjs(summary?.quickjsRatios?.jsc, jscRatio);
  const nodeOverQuickjs = overQuickjs(summary?.quickjsRatios?.node, nodeRatio);
  // JSC with its JIT joined after ADR 0226 (ADR 0234), so every summary that
  // measured it carries its ratio over QuickJS and none needs deriving.
  const jscJitOverQuickjs = finitePositive(summary?.quickjsRatios?.jscJit);
  const engineVersions = Object.fromEntries(
    Object.entries(summary?.engineVersions ?? {}).filter(
      (entry): entry is [string, string] => typeof entry[1] === "string",
    ),
  );
  const targetNames = Array.isArray(summary?.targetNames)
    ? summary.targetNames.filter(
        (name): name is string => typeof name === "string",
      )
    : [];
  const complete =
    Boolean(summary) &&
    workloadCount > 0 &&
    failedWorkloadCount === 0 &&
    quickjsRatio !== null &&
    nodeRatio !== null;
  const hardware = extractRunnerHardware(summary?.hardware);
  const hardwareKey = hardwareClassKey(hardware);
  const hardwareLabel = hardwareClassLabel(hardware);
  const compatibilityKey = digest({
    suite,
    corpus:
      typeof summary?.corpusCommit === "string"
        ? summary.corpusCommit
        : "unknown",
    driver:
      typeof summary?.driverVersion === "number" ? summary.driverVersion : null,
    // The page's lines are GocciaScript over QuickJS, which a new Node.js or
    // JSC does not move.
    quickjs: engineVersions.qjs ?? "unknown",
    // A change to the measured engines changes the alternating order every
    // engine runs in, so every line breaks there, as where the Goccia
    // interpreter engine joined. Where the default build gained the JIT, the
    // Goccia lines break by themselves: each is empty on one side.
    engines: Object.keys(engineVersions).sort(),
    protocol:
      typeof summary?.protocolKey === "string" ? summary.protocolKey : null,
    targets: targetNames.sort(),
    // Ratios shift across CI CPU models and host classes even with identical
    // binaries, so trend lines never connect runs from different hardware.
    hardware: hardwareKey,
  });
  // Name each field: a run read from Blob carries more than RunMeta at
  // runtime (its summary, report descriptor and, in older JetStream pointers,
  // the whole report), and the page serializes every point.
  return {
    suite,
    runId: run.runId,
    runNumber: run.runNumber,
    artifactId: run.artifactId,
    runUrl: run.runUrl,
    headSha: run.headSha,
    shortSha: run.shortSha,
    createdAt: run.createdAt,
    complete,
    stale: false,
    gocciaJitOverQuickjs: complete ? gocciaJitOverQuickjs : null,
    gocciaInterpreterOverQuickjs: complete
      ? gocciaInterpreterOverQuickjs
      : null,
    nodeJitlessOverQuickjs: complete ? nodeJitlessOverQuickjs : null,
    jscOverQuickjs: complete ? jscOverQuickjs : null,
    nodeOverQuickjs: complete ? nodeOverQuickjs : null,
    jscJitOverQuickjs: complete ? jscJitOverQuickjs : null,
    failedWorkloadCount,
    workloadCount,
    repetitions:
      typeof summary?.repetitions === "number" ? summary.repetitions : null,
    engineVersions,
    corpusCommit:
      typeof summary?.corpusCommit === "string"
        ? summary.corpusCommit
        : "unknown",
    driverVersion:
      typeof summary?.driverVersion === "number" ? summary.driverVersion : null,
    hardware,
    hardwareClassKey: hardwareKey,
    hardwareLabel,
    compatibilityKey,
  };
}

async function parseReport(
  json: string | null,
  suite: PerformanceSuite,
): Promise<NormalizedReport | null> {
  if (!json) return null;
  try {
    return normalizeReport(JSON.parse(json), suite);
  } catch {
    return null;
  }
}

function deduplicateRuns<Run extends RunMeta>(runs: Run[]): Run[] {
  const byRunId = new Map<number, Run>();
  for (const run of runs) byRunId.set(run.runId, run);
  return [...byRunId.values()];
}

async function buildSuiteData<Run extends RunWithSummary>(
  suite: PerformanceSuite,
  runs: Run[],
  readReport: (run: Run) => Promise<string | null>,
): Promise<PerformanceSuiteData> {
  const uniqueRuns = deduplicateRuns(runs);
  const timeline = uniqueRuns.map((run) =>
    timelinePoint(suite, run, run.summary),
  );
  const latest = timeline.at(-1) ?? null;
  const latestComplete =
    [...timeline].reverse().find((point) => point.complete) ?? null;
  if (latest && !latest.complete && latestComplete) latestComplete.stale = true;
  const latestRun = uniqueRuns.at(-1);
  let latestReport: NormalizedReport | null = null;
  if (latestRun) {
    try {
      latestReport = await parseReport(await readReport(latestRun), suite);
    } catch {
      latestReport = null;
    }
  }
  return {
    latest,
    latestComplete,
    timeline,
    targets: targetsFromReport(latestReport, suite),
  };
}

function emptySuite(): PerformanceSuiteData {
  return { latest: null, latestComplete: null, timeline: [], targets: [] };
}

function fallback(
  status: PerformanceDashboardData["status"],
  message: string,
): PerformanceDashboardData {
  return {
    status,
    message,
    generatedAt: new Date().toISOString(),
    source: {
      repositoryUrl: GITHUB_REPO_URL,
      workflowUrl: `${GITHUB_REPO_URL}/actions/workflows/ci.yml`,
    },
    awfy: emptySuite(),
    jetstream: emptySuite(),
  };
}

export async function loadUncachedPerformanceDashboardData(): Promise<PerformanceDashboardData> {
  const [awfyRuns, jetStreamRuns] = await Promise.all([
    listAwfyBlobDailyRuns(),
    listJetStreamBlobDailyRuns(),
  ]);
  const [awfy, jetstream] = await Promise.all([
    buildSuiteData("awfy", awfyRuns, readAwfyBlobReportJson),
    buildSuiteData("jetstream", jetStreamRuns, readJetStreamBlobReportJson),
  ]);
  if (awfy.timeline.length === 0 && jetstream.timeline.length === 0) {
    return fallback("empty", "No performance reports were found.");
  }
  return {
    status: "ready",
    generatedAt: new Date().toISOString(),
    source: {
      repositoryUrl: GITHUB_REPO_URL,
      workflowUrl: `${GITHUB_REPO_URL}/actions/workflows/ci.yml`,
    },
    awfy,
    jetstream,
  };
}

// The shape of the cached PerformanceDashboardData. The cache outlives a
// deploy, and the page reads every field it renders, so a deploy that adds or
// changes a field (as ADR 0234 added JSC with its JIT) bumps this: an entry
// cached under the old shape is then never read.
const PERFORMANCE_DASHBOARD_DATA_VERSION = "4";

// A failed read throws out of the cached function so the cache never keeps
// it: the previous good entry keeps being served while revalidation retries.
const loadCachedPerformanceDashboardData = unstable_cache(
  loadUncachedPerformanceDashboardData,
  ["performance-dashboard", PERFORMANCE_DASHBOARD_DATA_VERSION],
  {
    revalidate: PERFORMANCE_DASHBOARD_CACHE_SECONDS,
    tags: ["performance-dashboard"],
  },
);

export async function loadPerformanceDashboardData(): Promise<PerformanceDashboardData> {
  try {
    return await loadCachedPerformanceDashboardData();
  } catch (error) {
    return performanceLoadFailure(error);
  }
}

/** What stands in for the data when the reports could not be read. */
export function performanceLoadFailure(
  error: unknown,
): PerformanceDashboardData {
  const message = error instanceof Error ? error.message : String(error);
  const status = /No blob credentials|No read-write token/i.test(message)
    ? "needs-blob-credentials"
    : "error";
  return fallback(status, `Failed to read performance reports: ${message}`);
}

export const performanceDashboardTestApi = {
  loadUncachedPerformanceDashboardData,
  normalizeReport,
  buildSuiteData,
  targetsFromReport,
  timelinePoint,
};
