import { describe, expect, mock, test } from "bun:test";
import { gunzipSync } from "node:zlib";
import { summaryFromReport as summaryFromAwfyReport } from "../../scripts/publish-awfy-report";
import { summaryFromReport } from "../../scripts/publish-jetstream-report";

type PutCall = {
  pathname: string;
  body: unknown;
  options: Record<string, unknown>;
};

const putCalls: PutCall[] = [];
let listError: Error | null = null;

mock.module("@vercel/blob", () => ({
  BlobNotFoundError: class BlobNotFoundError extends Error {},
  get: async () => null,
  list: async () => {
    if (listError) throw listError;
    return { blobs: [], cursor: undefined, hasMore: false };
  },
  put: async (
    pathname: string,
    body: unknown,
    options: Record<string, unknown>,
  ) => {
    putCalls.push({ pathname, body, options });
    return {
      url: `https://blob.test/${pathname}`,
      downloadUrl: `https://blob.test/${pathname}?download=1`,
      pathname,
      contentType: String(options.contentType ?? "application/octet-stream"),
      contentDisposition: "",
      etag: "etag",
    };
  },
}));

describe("Performance Barometer data", () => {
  test("normalizes lower-is-better AWFY ratios", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const report = performanceDashboardTestApi.normalizeReport(
      {
        metadata: {
          driver: { version: 1 },
          corpus: { awfy: { commit: "awfy-sha" } },
          engines: [
            { name: "goccia", version: "0.8" },
            { name: "qjs", version: "2026-06-04" },
            { name: "node", version: "v24" },
          ],
          options: { repetitions: 5 },
        },
        targets: [
          {
            name: "Tiny",
            summary: {
              engineStats: {
                goccia: { ok: 5, medianMicros: 200 },
                qjs: { ok: 5, medianMicros: 100 },
                node: { ok: 5, medianMicros: 50 },
              },
              ratios: { goccia_over_qjs: 2, goccia_over_node: 4 },
            },
          },
        ],
        geomeanRatios: { goccia_over_qjs: 2, goccia_over_node: 4 },
      },
      "awfy",
    );
    expect(report?.geomeanRatios).toEqual({
      goccia_over_qjs: 2,
      goccia_over_node: 4,
    });
    expect(
      performanceDashboardTestApi.targetsFromReport(report, "awfy")[0],
    ).toMatchObject({
      unit: "microseconds",
      goccia: 200,
      quickjsRatio: 2,
      nodeRatio: 4,
      status: "complete",
    });
  });

  test("keeps incomplete runs as gaps", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const point = performanceDashboardTestApi.timelinePoint(
      "jetstream",
      {
        runId: 1,
        runNumber: 1,
        artifactId: 1,
        runUrl: "https://example.test/run/1",
        headSha: "abcdef123456",
        shortSha: "abcdef12",
        createdAt: "2026-07-12T00:00:00.000Z",
      },
      null,
    );
    expect(point.complete).toBe(false);
    expect(point.gocciaJitOverQuickjs).toBeNull();
    expect(point.gocciaInterpreterOverQuickjs).toBeNull();
    expect(point.nodeOverQuickjs).toBeNull();
    expect(point.nodeJitlessOverQuickjs).toBeNull();
    expect(point.jscOverQuickjs).toBeNull();
  });

  test("normalizes a driver 2 report with node-jitless and jsc", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const report = performanceDashboardTestApi.normalizeReport(
      {
        metadata: {
          driver: { version: 2 },
          corpus: { awfy: { commit: "awfy-sha" } },
          engines: [
            { name: "goccia", version: "0.8" },
            { name: "qjs", version: "2026-06-04" },
            { name: "node-jitless", version: "v24.1" },
            { name: "jsc", version: "2.52.6" },
            { name: "node", version: "v24.1" },
          ],
        },
        targets: [
          {
            name: "Tiny",
            summary: {
              engineStats: {
                goccia: { ok: 5, medianMicros: 200 },
                qjs: { ok: 5, medianMicros: 100 },
                "node-jitless": { ok: 5, medianMicros: 80 },
                jsc: { ok: 5, medianMicros: 120 },
                node: { ok: 5, medianMicros: 50 },
              },
              ratios: {
                goccia_over_qjs: 2,
                "goccia_over_node-jitless": 2.5,
                goccia_over_jsc: 1.6,
                goccia_over_node: 4,
              },
            },
          },
          {
            name: "Broken",
            summary: {
              engineStats: {
                goccia: { ok: 5, medianMicros: 200 },
                qjs: { ok: 5, medianMicros: 100 },
                "node-jitless": { ok: 5, medianMicros: 80 },
                node: { ok: 5, medianMicros: 50 },
              },
            },
          },
        ],
        geomeanRatios: {
          goccia_over_qjs: 2,
          "goccia_over_node-jitless": 2.5,
          goccia_over_node: 4,
        },
      },
      "awfy",
    );
    const [tiny, broken] = performanceDashboardTestApi.targetsFromReport(
      report,
      "awfy",
    );
    expect(tiny).toMatchObject({
      status: "complete",
      nodeJitless: 80,
      nodeJitlessRatio: 2.5,
      jsc: 120,
      jscRatio: 1.6,
    });
    // The report lists jsc, so a target without its stats degrades.
    expect(broken).toMatchObject({
      status: "degraded",
      failure: "jsc: missing",
      jsc: null,
      jscRatio: null,
    });
  });

  test("normalizes a report with JSC's JIT on and charts it against QuickJS", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const engines = [
      { name: "goccia", version: "0.8" },
      { name: "qjs", version: "2026-06-04" },
      { name: "node", version: "v24.1" },
      { name: "jsc", version: "2.52.6" },
      { name: "jsc-jit", version: "2.52.6" },
    ];
    const stats = {
      goccia: { ok: 5, medianMicros: 200 },
      qjs: { ok: 5, medianMicros: 100 },
      node: { ok: 5, medianMicros: 50 },
      jsc: { ok: 5, medianMicros: 120 },
    };
    const report = performanceDashboardTestApi.normalizeReport(
      {
        metadata: { driver: { version: 2 }, engines },
        targets: [
          {
            name: "Tiny",
            summary: {
              engineStats: {
                ...stats,
                "jsc-jit": { ok: 5, medianMicros: 25 },
              },
              ratios: { goccia_over_qjs: 2, "goccia_over_jsc-jit": 8 },
            },
          },
          { name: "Broken", summary: { engineStats: stats } },
        ],
      },
      "awfy",
    );
    const [tiny, broken] = performanceDashboardTestApi.targetsFromReport(
      report,
      "awfy",
    );
    expect(tiny).toMatchObject({
      status: "complete",
      jscJit: 25,
      jscJitRatio: 8,
    });
    // The report lists jsc-jit, so a target without its stats degrades.
    expect(broken).toMatchObject({
      status: "degraded",
      failure: "jsc-jit: missing",
      jscJit: null,
      jscJitRatio: null,
    });

    const awfyReport = {
      metadata: { driver: { version: 2 }, engines },
      targets: [
        {
          kind: "awfy",
          name: "Tiny",
          summary: {
            engineStats: { ...stats, "jsc-jit": { ok: 5, medianMicros: 25 } },
          },
        },
      ],
      geomeanRatios: {
        goccia_over_qjs: 2,
        goccia_over_node: 4,
        "goccia_over_jsc-jit": 8,
        "jsc-jit_over_qjs": 0.25,
      },
    };
    const summary = summaryFromAwfyReport(awfyReport);
    expect(summary.quickjsRatios.jscJit).toBe(0.25);
    const run = {
      runId: 1,
      runNumber: 1,
      artifactId: 1,
      runUrl: "https://example.test/run/1",
      headSha: "abcdef123456",
      shortSha: "abcdef12",
      createdAt: "2026-12-02T00:00:00.000Z",
    };
    expect(
      performanceDashboardTestApi.timelinePoint("awfy", run, summary)
        .jscJitOverQuickjs,
    ).toBe(0.25);
    // A summary from before ADR 0234 has no jscJit key and no JIT JSC line.
    const { jscJit: _jscJit, ...olderQuickjsRatios } = summary.quickjsRatios;
    expect(
      performanceDashboardTestApi.timelinePoint("awfy", run, {
        ...summary,
        quickjsRatios: olderQuickjsRatios,
      }).jscJitOverQuickjs,
    ).toBeNull();
  });

  test("keeps driver 1 reports without node-jitless or jsc complete", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const report = performanceDashboardTestApi.normalizeReport(
      {
        metadata: {
          driver: { version: 1 },
          corpus: { awfy: { commit: "awfy-sha" } },
          engines: [
            { name: "goccia", version: "0.8" },
            { name: "qjs", version: "2026-06-04" },
            { name: "node", version: "v24" },
          ],
        },
        targets: [
          {
            name: "Tiny",
            summary: {
              engineStats: {
                goccia: { ok: 5, medianMicros: 200 },
                qjs: { ok: 5, medianMicros: 100 },
                node: { ok: 5, medianMicros: 50 },
              },
              ratios: { goccia_over_qjs: 2, goccia_over_node: 4 },
            },
          },
        ],
        geomeanRatios: { goccia_over_qjs: 2, goccia_over_node: 4 },
      },
      "awfy",
    );
    expect(
      performanceDashboardTestApi.targetsFromReport(report, "awfy")[0],
    ).toMatchObject({
      status: "complete",
      failure: null,
      nodeJitless: null,
      nodeJitlessRatio: null,
      jsc: null,
      jscRatio: null,
    });
    const point = performanceDashboardTestApi.timelinePoint(
      "awfy",
      {
        runId: 1,
        runNumber: 1,
        artifactId: 1,
        runUrl: "https://example.test/run/1",
        headSha: "abcdef123456",
        shortSha: "abcdef12",
        createdAt: "2026-07-12T00:00:00.000Z",
      },
      {
        workloadCount: 1,
        failedWorkloadCount: 0,
        referenceRatios: { quickjs: 2, node: 4 },
        driverVersion: 1,
        targetNames: ["Tiny"],
      },
    );
    // A run before #2187 measured the interpreter as `goccia`.
    expect(point).toMatchObject({
      complete: true,
      gocciaInterpreterOverQuickjs: 2,
      gocciaJitOverQuickjs: null,
      nodeOverQuickjs: 0.5,
      nodeJitlessOverQuickjs: null,
      jscOverQuickjs: null,
    });
  });

  test("breaks the compatibility key when the JSC version changes", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const run = {
      runId: 1,
      runNumber: 1,
      artifactId: 1,
      runUrl: "https://example.test/run/1",
      headSha: "abcdef123456",
      shortSha: "abcdef12",
      createdAt: "2026-07-12T00:00:00.000Z",
    };
    const summary = {
      workloadCount: 1,
      failedWorkloadCount: 0,
      referenceRatios: { quickjs: 2, node: 4, jsc: 1.6 },
      engineVersions: { qjs: "2026-06-04", node: "v24", jsc: "2.52.6" },
      driverVersion: 2,
      targetNames: ["Tiny"],
    };
    const point = (value: typeof summary) =>
      performanceDashboardTestApi.timelinePoint("awfy", run, value);
    expect(point(summary).jscOverQuickjs).toBe(1.25);
    expect(
      point({
        ...summary,
        engineVersions: { ...summary.engineVersions, jsc: "2.52.7" },
      }).compatibilityKey,
    ).not.toBe(point(summary).compatibilityKey);
    expect(point(summary).compatibilityKey).toBe(
      point(summary).compatibilityKey,
    );
  });

  test("breaks the compatibility key when the protocol changes", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const run = {
      runId: 1,
      runNumber: 1,
      artifactId: 1,
      runUrl: "https://example.test/run/1",
      headSha: "abcdef123456",
      shortSha: "abcdef12",
      createdAt: "2026-07-12T00:00:00.000Z",
    };
    const summary = {
      workloadCount: 1,
      failedWorkloadCount: 0,
      referenceRatios: { quickjs: 2, node: 4, nodeJitless: 3, jsc: 1.6 },
      driverVersion: 2,
      targetNames: ["Tiny"],
      protocolKey: "alternate|Tiny:10/3/5",
    };
    const key = (value: typeof summary | { protocolKey?: undefined }) =>
      performanceDashboardTestApi.timelinePoint(
        "awfy",
        run,
        value as typeof summary,
      ).compatibilityKey;
    const base = key(summary);
    expect(key({ ...summary, protocolKey: "alternate|Tiny:10/4/5" })).not.toBe(
      base,
    );
    expect(key({ ...summary, protocolKey: undefined })).not.toBe(base);
    expect(key(summary)).toBe(base);
    expect(
      performanceDashboardTestApi.timelinePoint("awfy", run, summary)
        .nodeJitlessOverQuickjs,
    ).toBe(2 / 3);
    expect(
      performanceDashboardTestApi.timelinePoint("awfy", run, summary)
        .jscOverQuickjs,
    ).toBe(1.25);
  });

  test("builds retained history from daily summaries and reads only the latest report", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const reads: number[] = [];
    const runs = [1, 2, 3].map((runId) => ({
      runId,
      runNumber: runId,
      artifactId: runId,
      runUrl: `https://example.test/run/${runId}`,
      headSha: `abcdef0${runId}`,
      shortSha: `abcdef0${runId}`,
      createdAt: `2026-07-${String(runId).padStart(2, "0")}T00:00:00.000Z`,
      summary: {
        workloadCount: 1,
        failedWorkloadCount: 0,
        repetitions: 5,
        referenceRatios: { quickjs: 2, node: 4 },
        engineVersions: { qjs: "2026-06-04", node: "v24" },
        corpusCommit: "release-sha",
        driverVersion: 1,
        targetNames: ["tiny"],
      },
    }));
    const latestReport = JSON.stringify({
      metadata: {
        driver: { version: 1 },
        corpus: { jetStream: { commit: "release-sha" } },
        engines: [
          { name: "goccia", version: "0.8" },
          { name: "qjs", version: "2026-06-04" },
          { name: "node", version: "v24" },
        ],
        options: { repetitions: 5 },
      },
      targets: [
        {
          name: "tiny",
          summary: {
            engineStats: {
              goccia: { ok: 5, medianScore: 10 },
              qjs: { ok: 5, medianScore: 20 },
              node: { ok: 5, medianScore: 40 },
            },
            ratios: { goccia_over_qjs: 2, goccia_over_node: 4 },
          },
        },
      ],
      geomeanRatios: { goccia_over_qjs: 2, goccia_over_node: 4 },
    });
    const data = await performanceDashboardTestApi.buildSuiteData(
      "jetstream",
      runs,
      async (run: (typeof runs)[number]) => {
        reads.push(run.runId);
        return latestReport;
      },
    );
    expect(reads).toEqual([3]);
    expect(data.timeline).toHaveLength(3);
    expect(data.timeline.every((point) => point.complete)).toBe(true);
    expect(data.targets[0]?.name).toBe("tiny");
  });

  test("lets a failed read reject so the data cache never keeps it", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    // unstable_cache stores what its function resolves to and nothing when it
    // rejects, and keeps serving the stale entry when a revalidation rejects.
    listError = new Error("Vercel Blob: Failed to fetch blob: 500");
    try {
      await expect(
        performanceDashboardTestApi.loadUncachedPerformanceDashboardData(),
      ).rejects.toThrow("Failed to fetch blob: 500");
    } finally {
      listError = null;
    }
    expect(
      (await performanceDashboardTestApi.loadUncachedPerformanceDashboardData())
        .status,
    ).toBe("empty");
  });

  test("keeps a run's stored payload out of its timeline point", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    // A run read from Blob carries its summary, report descriptor and, in
    // older JetStream pointers, the whole report. The page serializes every
    // timeline point, so none of that may ride along.
    const run = {
      runId: 1,
      runNumber: 1,
      artifactId: 1,
      runUrl: "https://example.test/run/1",
      headSha: "abcdef01",
      shortSha: "abcdef01",
      createdAt: "2026-07-01T00:00:00.000Z",
      title: "CI",
      report: { path: "jetstream/runs/1/report.json.gz" },
      reportJson: "x".repeat(4096),
      summary: { workloadCount: 1, failedWorkloadCount: 0 },
    };
    const point = performanceDashboardTestApi.timelinePoint(
      "jetstream",
      run,
      run.summary,
    );
    expect(Object.keys(point).sort()).toEqual(
      [
        "suite",
        "runId",
        "runNumber",
        "artifactId",
        "runUrl",
        "headSha",
        "shortSha",
        "createdAt",
        "complete",
        "stale",
        "gocciaJitOverQuickjs",
        "gocciaInterpreterOverQuickjs",
        "nodeJitlessOverQuickjs",
        "jscOverQuickjs",
        "nodeOverQuickjs",
        "jscJitOverQuickjs",
        "failedWorkloadCount",
        "workloadCount",
        "repetitions",
        "engineVersions",
        "corpusCommit",
        "driverVersion",
        "hardware",
        "hardwareClassKey",
        "hardwareLabel",
        "compatibilityKey",
      ].sort(),
    );
  });

  test("summarizes JetStream failures and version boundaries", () => {
    expect(
      summaryFromReport({
        metadata: {
          driver: { version: 1 },
          corpus: {
            jetStream: {
              commit: "release-sha",
              benchmarks: { complete: {}, failed: {}, missing: {} },
            },
          },
          engines: [
            { name: "goccia", version: "0.8" },
            { name: "qjs", version: "2026-06-04" },
            { name: "node", version: "v24" },
          ],
          options: { repetitions: 5 },
        },
        targets: [
          {
            name: "complete",
            summary: {
              engineStats: {
                goccia: { ok: 5 },
                qjs: { ok: 5 },
                node: { ok: 5 },
              },
            },
          },
          {
            name: "failed",
            summary: {
              engineStats: {
                goccia: { timeout: 1 },
                qjs: { ok: 5 },
                node: { ok: 5 },
              },
            },
          },
        ],
        geomeanRatios: { goccia_over_qjs: 2, goccia_over_node: 4 },
      }),
    ).toEqual({
      workloadCount: 3,
      failedWorkloadCount: 2,
      repetitions: 5,
      referenceRatios: { quickjs: 2, node: 4, nodeJitless: null, jsc: null },
      quickjsRatios: {
        goccia: 2,
        gocciaInterpreter: null,
        nodeJitless: null,
        jsc: null,
        node: null,
        jscJit: null,
      },
      engineVersions: {
        goccia: "0.8",
        qjs: "2026-06-04",
        node: "v24",
      },
      corpusCommit: "release-sha",
      driverVersion: 1,
      targetNames: ["complete", "failed", "missing"],
      protocolKey: null,
      hardware: null,
    });
  });

  test("summarizes a driver 2 JetStream report with node-jitless and jsc", () => {
    const report = {
      metadata: {
        driver: { version: 2 },
        corpus: { jetStream: { commit: "release-sha" } },
        engines: [
          { name: "goccia", version: "0.8" },
          { name: "qjs", version: "2026-06-04" },
          { name: "node-jitless", version: "v24.1" },
          { name: "jsc", version: "2.52.6" },
          { name: "node", version: "v24.1" },
        ],
        options: { repetitions: 5, engineOrder: "alternate" },
      },
      targets: [
        {
          name: "zeta",
          iterations: 3,
          summary: {
            engineStats: {
              goccia: { ok: 5 },
              qjs: { ok: 5 },
              "node-jitless": { ok: 5 },
              jsc: { ok: 5 },
              node: { ok: 5 },
            },
          },
        },
        {
          name: "alpha",
          iterations: 20,
          summary: {
            engineStats: {
              goccia: { ok: 5 },
              qjs: { ok: 5 },
              "node-jitless": { ok: 5 },
              jsc: { ok: 5 },
              node: { ok: 5 },
            },
          },
        },
      ],
      geomeanRatios: {
        goccia_over_qjs: 2,
        goccia_over_node: 4,
        "goccia_over_node-jitless": 3,
        goccia_over_jsc: 1.6,
      },
    };
    expect(summaryFromReport(report)).toMatchObject({
      failedWorkloadCount: 0,
      referenceRatios: { quickjs: 2, node: 4, nodeJitless: 3, jsc: 1.6 },
      engineVersions: { jsc: "2.52.6" },
      driverVersion: 2,
      protocolKey: "alternate|alpha:20,zeta:3",
    });
    // A listed node-jitless engine is required once the report names it.
    const failing = structuredClone(report);
    const failingStats = (index: number) =>
      failing.targets[index]?.summary.engineStats as Record<string, unknown>;
    failingStats(0)["node-jitless"] = { timeout: 1 };
    expect(summaryFromReport(failing).failedWorkloadCount).toBe(1);
    delete failingStats(1)["node-jitless"];
    expect(summaryFromReport(failing).failedWorkloadCount).toBe(2);
    // A listed jsc engine is required once the report names it.
    const jscFailing = structuredClone(report);
    const jscStats = (index: number) =>
      jscFailing.targets[index]?.summary.engineStats as Record<string, unknown>;
    expect(summaryFromReport(jscFailing).failedWorkloadCount).toBe(0);
    jscStats(0).jsc = { crash: 1 };
    expect(summaryFromReport(jscFailing).failedWorkloadCount).toBe(1);
    delete jscStats(1).jsc;
    expect(summaryFromReport(jscFailing).failedWorkloadCount).toBe(2);
    // A report that predates jsc is not failed for lacking it.
    const legacy = structuredClone(report);
    legacy.metadata.engines = legacy.metadata.engines.filter(
      (engine) => engine.name !== "jsc",
    );
    for (const target of legacy.targets) {
      delete (target.summary.engineStats as Record<string, unknown>).jsc;
    }
    expect(summaryFromReport(legacy).failedWorkloadCount).toBe(0);
  });

  test("summarizes a driver 2 AWFY report with node-jitless, jsc and protocol", () => {
    const stats = {
      goccia: { ok: 5 },
      qjs: { ok: 5 },
      "node-jitless": { ok: 5 },
      jsc: { ok: 5 },
      node: { ok: 5 },
    };
    const summary = summaryFromAwfyReport({
      metadata: {
        driver: { version: 2 },
        corpus: { awfy: { commit: "awfy-sha" } },
        engines: [
          { name: "goccia", version: "0.8" },
          { name: "qjs", version: "2026-06-04" },
          { name: "node-jitless", version: "v24.1" },
          { name: "jsc", version: "2.52.6" },
          { name: "node", version: "v24.1" },
        ],
        options: { repetitions: 5, engineOrder: "alternate" },
      },
      targets: [
        {
          name: "Richards",
          kind: "awfy",
          innerIterations: 10,
          warmupIterations: 3,
          measuredIterations: 5,
          summary: { engineStats: stats },
        },
        {
          name: "Bounce",
          kind: "awfy",
          innerIterations: 100,
          warmupIterations: 2,
          measuredIterations: 4,
          summary: {
            engineStats: { ...stats, jsc: { crash: 1 } },
          },
        },
      ],
      geomeanRatios: {
        goccia_over_qjs: 2,
        goccia_over_node: 4,
        "goccia_over_node-jitless": 3,
        goccia_over_jsc: 1.6,
      },
    });
    expect(summary).toMatchObject({
      failedWorkloadCount: 1,
      referenceRatios: { quickjs: 2, node: 4, nodeJitless: 3, jsc: 1.6 },
      engineVersions: { jsc: "2.52.6" },
      driverVersion: 2,
      protocolKey: "alternate|Bounce:100/2/4,Richards:10/3/5",
    });
  });

  test("summarizes the Goccia interpreter beside the default build", () => {
    const stats = {
      goccia: { ok: 6 },
      "goccia-interpreter": { ok: 6 },
      qjs: { ok: 6 },
      node: { ok: 6 },
    };
    const report = {
      metadata: {
        driver: { version: 2 },
        corpus: { awfy: { commit: "awfy-sha" } },
        engines: [
          { name: "goccia", version: "0.18" },
          {
            name: "goccia-interpreter",
            version: "0.18",
            env: { GOCCIA_JIT: "0" },
          },
          { name: "qjs", version: "2026-06-04" },
          { name: "node", version: "v26" },
        ],
        options: { repetitions: 6, engineOrder: "alternate" },
      },
      targets: [
        { name: "Richards", kind: "awfy", summary: { engineStats: stats } },
        {
          name: "Bounce",
          kind: "awfy",
          summary: {
            engineStats: { ...stats, "goccia-interpreter": { crash: 1 } },
          },
        },
      ],
      geomeanRatios: {
        goccia_over_qjs: 0.25,
        "goccia-interpreter_over_qjs": 0.75,
        goccia_over_node: 3,
        node_over_qjs: 0.08,
      },
    };
    const summary = summaryFromAwfyReport(report);
    // The interpreter is listed, so its failed workload counts.
    expect(summary.failedWorkloadCount).toBe(1);
    expect(summary.quickjsRatios).toEqual({
      goccia: 0.25,
      gocciaInterpreter: 0.75,
      nodeJitless: null,
      jsc: null,
      node: 0.08,
      jscJit: null,
    });
    expect(
      summaryFromReport({
        ...report,
        metadata: { ...report.metadata, corpus: {} },
      }).quickjsRatios.gocciaInterpreter,
    ).toBe(0.75);
  });

  test("charts each engine relative to QuickJS, the Goccia build by when it had the JIT", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const { GOCCIA_JIT_DEFAULT_SINCE } = await import(
      "@/lib/performance-engines"
    );
    const run = (createdAt: string) => ({
      runId: 1,
      runNumber: 1,
      artifactId: 1,
      runUrl: "https://example.test/run/1",
      headSha: "abcdef01",
      shortSha: "abcdef01",
      createdAt,
    });
    const legacySummary = {
      workloadCount: 14,
      failedWorkloadCount: 0,
      referenceRatios: { quickjs: 2, node: 25, nodeJitless: 4, jsc: 2.5 },
    };
    const before = performanceDashboardTestApi.timelinePoint(
      "awfy",
      run("2026-11-26T19:00:00Z"),
      legacySummary,
    );
    // A run before the JIT shipped measured the interpreter as `goccia`.
    expect(before).toMatchObject({
      gocciaInterpreterOverQuickjs: 2,
      gocciaJitOverQuickjs: null,
      // (Goccia / QuickJS) / (Goccia / engine) = engine / QuickJS.
      nodeJitlessOverQuickjs: 0.5,
      jscOverQuickjs: 0.8,
      nodeOverQuickjs: 0.08,
    });
    const after = performanceDashboardTestApi.timelinePoint(
      "awfy",
      run(GOCCIA_JIT_DEFAULT_SINCE),
      legacySummary,
    );
    // From then on `goccia` is the JIT build, and no interpreter ran.
    expect(after).toMatchObject({
      gocciaInterpreterOverQuickjs: null,
      gocciaJitOverQuickjs: 2,
      nodeJitlessOverQuickjs: 0.5,
    });
    // #2187's own run records its push, 19:53:49, a second before GitHub's
    // merged_at; it measured the JIT. A run a second earlier did not.
    expect(
      performanceDashboardTestApi.timelinePoint(
        "awfy",
        run("2026-11-26T19:53:49Z"),
        legacySummary,
      ).gocciaJitOverQuickjs,
    ).toBe(2);
    expect(
      performanceDashboardTestApi.timelinePoint(
        "awfy",
        run("2026-11-26T19:53:48Z"),
        legacySummary,
      ),
    ).toMatchObject({
      gocciaJitOverQuickjs: null,
      gocciaInterpreterOverQuickjs: 2,
    });
    // Node.js over QuickJS does not depend on Goccia, so its line runs on;
    // the Goccia lines break by themselves, each empty on one side.
    expect(after.compatibilityKey).toBe(before.compatibilityKey);

    const current = performanceDashboardTestApi.timelinePoint(
      "awfy",
      run("2026-12-01T00:00:00Z"),
      {
        ...legacySummary,
        referenceRatios: { quickjs: 0.25, node: 3, nodeJitless: 0.4, jsc: 0.3 },
        quickjsRatios: {
          goccia: 0.25,
          gocciaInterpreter: 0.75,
          nodeJitless: 0.6,
          jsc: 0.7,
          node: 0.08,
        },
        engineVersions: { goccia: "0.18", "goccia-interpreter": "0.18" },
      },
    );
    expect(current).toMatchObject({
      gocciaJitOverQuickjs: 0.25,
      gocciaInterpreterOverQuickjs: 0.75,
      nodeJitlessOverQuickjs: 0.6,
      jscOverQuickjs: 0.7,
      nodeOverQuickjs: 0.08,
    });
    // A new engine in the alternating order changes the protocol.
    expect(current.compatibilityKey).not.toBe(after.compatibilityKey);

    const incomplete = performanceDashboardTestApi.timelinePoint(
      "awfy",
      run("2026-12-01T00:00:00Z"),
      { ...legacySummary, failedWorkloadCount: 1 },
    );
    expect(incomplete).toMatchObject({
      complete: false,
      gocciaJitOverQuickjs: null,
      nodeOverQuickjs: null,
    });
  });

  test("shows the Goccia interpreter in workload detail and degrades without it", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const report = performanceDashboardTestApi.normalizeReport(
      {
        metadata: {
          driver: { version: 2 },
          engines: ["goccia", "goccia-interpreter", "qjs", "node"].map(
            (name) => ({ name, version: "v" }),
          ),
        },
        targets: [
          {
            name: "Tiny",
            summary: {
              engineStats: {
                goccia: { ok: 6, medianMicros: 25 },
                "goccia-interpreter": { ok: 6, medianMicros: 75 },
                qjs: { ok: 6, medianMicros: 100 },
                node: { ok: 6, medianMicros: 8 },
              },
              ratios: {
                goccia_over_qjs: 0.25,
                "goccia-interpreter_over_qjs": 0.75,
              },
            },
          },
          {
            name: "Broken",
            summary: {
              engineStats: {
                goccia: { ok: 6, medianMicros: 25 },
                qjs: { ok: 6, medianMicros: 100 },
                node: { ok: 6, medianMicros: 8 },
              },
            },
          },
        ],
      },
      "awfy",
    );
    const [tiny, broken] = performanceDashboardTestApi.targetsFromReport(
      report,
      "awfy",
    );
    expect(tiny).toMatchObject({
      status: "complete",
      goccia: 25,
      gocciaInterpreter: 75,
      quickjsRatio: 0.25,
      gocciaInterpreterQuickjsRatio: 0.75,
    });
    expect(broken).toMatchObject({
      status: "degraded",
      failure: "goccia-interpreter: missing",
      gocciaInterpreter: null,
    });
  });

  test("marks missing AWFY workloads incomplete in daily summaries", () => {
    expect(
      summaryFromAwfyReport({
        metadata: {
          driver: { version: 1 },
          corpus: {
            awfy: {
              commit: "awfy-sha",
              benchmarks: { Bounce: "Bounce", Richards: "Richards" },
            },
          },
          engines: [
            { name: "goccia", version: "0.8" },
            { name: "qjs", version: "2026-06-04" },
            { name: "node", version: "v24" },
          ],
          options: { repetitions: 5 },
        },
        targets: [
          {
            name: "Bounce",
            kind: "awfy",
            summary: {
              engineStats: {
                goccia: { ok: 5 },
                qjs: { ok: 5 },
                node: { ok: 5 },
              },
            },
          },
          {
            name: "RuntimeProbe",
            kind: "probe",
            summary: {
              engineStats: {
                goccia: { crash: 1 },
                qjs: { ok: 5 },
                node: { ok: 5 },
              },
            },
          },
        ],
        geomeanRatios: { goccia_over_qjs: 2, goccia_over_node: 4 },
      }),
    ).toMatchObject({
      workloadCount: 2,
      failedWorkloadCount: 1,
      targetNames: ["Bounce", "Richards"],
      referenceRatios: { quickjs: 2, node: 4, nodeJitless: null, jsc: null },
      protocolKey: null,
    });
  });
});

describe("JetStream Blob store", () => {
  test("publishes compressed reports to distinct same-day run pointers", async () => {
    putCalls.length = 0;
    const { publishJetStreamReportsToBlob } = await import(
      "@/lib/jetstream-blob-store"
    );
    const reportJson = JSON.stringify({ schemaVersion: 1, targets: [] });
    const firstEntry = {
      runId: 101,
      runNumber: 7,
      artifactId: 1001,
      title: "CI",
      headSha: "abcdef123456",
      shortSha: "abcdef12",
      runUrl: "https://example.test/run/101",
      createdAt: "2026-07-12T10:00:00.000Z",
      updatedAt: "2026-07-12T10:05:00.000Z",
      artifactCreatedAt: "2026-07-12T10:05:00.000Z",
      summary: {
        workloadCount: 6,
        failedWorkloadCount: 0,
        repetitions: 5,
        referenceRatios: { quickjs: 2, node: 4, nodeJitless: null, jsc: null },
        engineVersions: { qjs: "2026-06-04", node: "v24" },
        corpusCommit: "release-sha",
        driverVersion: 1,
        targetNames: ["tiny"],
        protocolKey: null,
      },
      reportJson,
    };
    const runs = await publishJetStreamReportsToBlob([
      firstEntry,
      {
        ...firstEntry,
        runId: 102,
        runNumber: 8,
        artifactId: 1002,
        runUrl: "https://example.test/run/102",
        createdAt: "2026-07-12T12:00:00.000Z",
      },
    ]);
    expect(putCalls.map((call) => call.pathname)).toEqual([
      "jetstream/runs/1001/report.json.gz",
      "jetstream/daily/2026-07-12/101.json",
      "jetstream/runs/1002/report.json.gz",
      "jetstream/daily/2026-07-12/102.json",
    ]);
    expect(gunzipSync(putCalls[0]?.body as Uint8Array).toString("utf8")).toBe(
      `${reportJson}\n`,
    );
    // The report lives in its own blob; the daily pointer only points at it.
    const pointer = JSON.parse(String(putCalls[1]?.body));
    expect("reportJson" in pointer).toBe(false);
    expect(pointer.report.path).toBe("jetstream/runs/1001/report.json.gz");
    expect(runs.map((run) => run.runId)).toEqual([101, 102]);
    expect(runs[0]?.summary.referenceRatios.node).toBe(4);
  });
});

describe("Runner hardware classes and AWFY per-run pointers", () => {
  test("extracts runner hardware in summaries, breaks compatibilityKey across CPU classes, and keeps older reports readable", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const {
      ALL_HARDWARE_KEY,
      UNRECORDED_HARDWARE_KEY,
      UNRECORDED_HARDWARE_LABEL,
      defaultHardwareClassKey,
      filterPointsByHardwareClass,
      summarizeHardwareClasses,
    } = await import("@/lib/performance-hardware");

    const epyc7763 = {
      os: "linux",
      release: "7.0.0-1020-azure",
      arch: "x64",
      cpus: 4,
      cpuModel: "AMD EPYC 7763 64-Core Processor",
      cpuVendor: "AuthenticAMD",
      cpuFamily: 25,
      cpuModelId: 1,
      cpuStepping: 1,
      hypervisor: "Microsoft",
      machineVendor: "Microsoft Corporation",
      machineProduct: "Virtual Machine",
      cloud: "azure",
    };
    const epyc9v74 = {
      ...epyc7763,
      cpuModel: "AMD EPYC 9V74 80-Core Processor",
      cpuModelId: 17,
    };
    const awsRunner = {
      ...epyc9v74,
      release: "7.0.0-1018-aws",
      hypervisor: "KVM",
      machineVendor: "Amazon EC2",
      machineProduct: "c7a.xlarge",
      cloud: "aws",
    };
    const makeReport = (platform?: Record<string, unknown>) => ({
      metadata: {
        driver: { version: 2 },
        corpus: { awfy: { commit: "awfy-sha" } },
        platform,
        engines: [
          { name: "goccia", version: "0.19" },
          {
            name: "goccia-interpreter",
            version: "0.19",
            env: { GOCCIA_JIT: "0" },
          },
          { name: "qjs", version: "2026-06-04" },
          { name: "node", version: "v26" },
        ],
        options: { repetitions: 6, engineOrder: "alternate" },
      },
      targets: [
        {
          kind: "awfy",
          name: "Richards",
          innerIterations: 1,
          warmupIterations: 5,
          measuredIterations: 2,
          summary: {
            engineStats: {
              goccia: { ok: 6 },
              "goccia-interpreter": { ok: 6 },
              qjs: { ok: 6 },
              node: { ok: 6 },
            },
          },
        },
      ],
      geomeanRatios: {
        goccia_over_qjs: 0.21,
        "goccia-interpreter_over_qjs": 0.6,
        goccia_over_node: 3.1,
        node_over_qjs: 0.07,
      },
    });

    const legacySummary = summaryFromAwfyReport(
      makeReport({
        os: "linux",
        release: "7.0.0-1020-azure",
        arch: "x64",
        cpus: 4,
      }),
    );
    expect(legacySummary.hardware).toBeNull();

    const summary7763 = summaryFromAwfyReport(makeReport(epyc7763));
    const summary7763Patched = summaryFromAwfyReport(
      makeReport({ ...epyc7763, release: "7.0.0-1025-azure", cpuStepping: 2 }),
    );
    const summary9v74 = summaryFromAwfyReport(makeReport(epyc9v74));
    const summaryAws = summaryFromAwfyReport(makeReport(awsRunner));
    expect(summary7763.hardware?.cpuModel).toBe(
      "AMD EPYC 7763 64-Core Processor",
    );
    expect(summaryAws.hardware?.cloud).toBe("aws");

    const makeRun = (runId: number, createdAt: string) => ({
      runId,
      runNumber: runId,
      artifactId: runId,
      runUrl: `https://example.test/run/${runId}`,
      headSha: "a".repeat(40),
      shortSha: `sha${runId}`,
      createdAt,
    });
    const legacyPoint = performanceDashboardTestApi.timelinePoint(
      "awfy",
      makeRun(1, "2026-12-01T10:00:00.000Z"),
      legacySummary,
    );
    const point7763a = performanceDashboardTestApi.timelinePoint(
      "awfy",
      makeRun(2, "2026-12-02T10:00:00.000Z"),
      summary7763,
    );
    const point7763b = performanceDashboardTestApi.timelinePoint(
      "awfy",
      makeRun(3, "2026-12-02T14:00:00.000Z"),
      summary7763Patched,
    );
    const point9v74 = performanceDashboardTestApi.timelinePoint(
      "awfy",
      makeRun(4, "2026-12-02T16:00:00.000Z"),
      summary9v74,
    );
    const pointAws = performanceDashboardTestApi.timelinePoint(
      "awfy",
      makeRun(5, "2026-12-02T18:00:00.000Z"),
      summaryAws,
    );

    expect(legacyPoint.complete).toBe(true);
    expect(legacyPoint.hardware).toBeNull();
    expect(legacyPoint.hardwareClassKey).toBe(UNRECORDED_HARDWARE_KEY);
    expect(legacyPoint.hardwareLabel).toBe(UNRECORDED_HARDWARE_LABEL);
    // Routine kernel patch and stepping updates keep the same hardware class.
    expect(point7763b.hardwareClassKey).toBe(point7763a.hardwareClassKey);
    expect(point7763b.compatibilityKey).toBe(point7763a.compatibilityKey);
    // Different CPU models, cloud hosts, or unrecorded legacy runs break lines.
    expect(point9v74.compatibilityKey).not.toBe(point7763a.compatibilityKey);
    expect(pointAws.compatibilityKey).not.toBe(point9v74.compatibilityKey);
    expect(legacyPoint.compatibilityKey).not.toBe(point7763a.compatibilityKey);

    // Day-0 (legacy only) and single-recorded-run transitions fall back to "all".
    expect(defaultHardwareClassKey([legacyPoint])).toBe(ALL_HARDWARE_KEY);
    expect(defaultHardwareClassKey([legacyPoint, point9v74])).toBe(
      ALL_HARDWARE_KEY,
    );

    // Once a recorded CPU class has >= 2 complete runs, default picks the most frequent class.
    const allPoints = [
      legacyPoint,
      point7763a,
      point7763b,
      point9v74,
      pointAws,
    ];
    const classes = summarizeHardwareClasses(allPoints);
    expect(classes[0]?.key).toBe(point7763a.hardwareClassKey);
    expect(classes[0]?.completeRuns).toBe(2);
    expect(defaultHardwareClassKey(allPoints)).toBe(
      point7763a.hardwareClassKey,
    );
    expect(
      filterPointsByHardwareClass(allPoints, point7763a.hardwareClassKey).map(
        (point) => point.runId,
      ),
    ).toEqual([2, 3]);
  });

  test("publishes same-day AWFY reports to distinct per-run pointers without overwriting", async () => {
    putCalls.length = 0;
    const { publishAwfyReportsToBlob } = await import("@/lib/awfy-blob-store");
    const reportJson = JSON.stringify({ schemaVersion: 1, targets: [] });
    const baseEntry = {
      runId: 201,
      runNumber: 10,
      artifactId: 2001,
      title: "CI",
      headSha: "abcdef123456",
      shortSha: "abcdef12",
      runUrl: "https://example.test/run/201",
      createdAt: "2026-12-03T08:00:00.000Z",
      updatedAt: "2026-12-03T08:05:00.000Z",
      artifactCreatedAt: "2026-12-03T08:05:00.000Z",
      summary: {
        targetCount: 14,
        awfyCount: 14,
        probeCount: 0,
        workloadCount: 14,
        failedWorkloadCount: 0,
        repetitions: 6,
        referenceRatios: { quickjs: 0.21, node: 3, nodeJitless: 0.4, jsc: 0.3 },
        engineVersions: { qjs: "2026-06-04", node: "v26" },
        corpusCommit: "awfy-sha",
        driverVersion: 2,
        targetNames: ["Richards"],
        protocolKey: "alternate|Richards:1/5/2",
        hardware: {
          os: "linux",
          arch: "x64",
          cpus: 4,
          cpuModel: "AMD EPYC 7763 64-Core Processor",
          cloud: "azure",
        },
      },
      reportJson,
    };
    const runs = await publishAwfyReportsToBlob([
      baseEntry,
      {
        ...baseEntry,
        runId: 202,
        runNumber: 11,
        artifactId: 2002,
        runUrl: "https://example.test/run/202",
        createdAt: "2026-12-03T12:00:00.000Z",
      },
    ]);
    expect(putCalls.map((call) => call.pathname)).toEqual([
      "awfy/runs/2001/report.json.gz",
      "awfy/daily/2026-12-03/201.json",
      "awfy/runs/2002/report.json.gz",
      "awfy/daily/2026-12-03/202.json",
    ]);
    expect(runs.map((run) => run.runId)).toEqual([201, 202]);
  });

  test("extracts JetStream single and mixed hardware, deduplicates runs, disambiguates short labels, and matches cross-engine-report signatures", async () => {
    const { performanceDashboardTestApi } = await import(
      "@/lib/performance-dashboard"
    );
    const {
      ALL_HARDWARE_KEY,
      hardwareClassKey,
      resolveHardwareSelection,
      summarizeHardwareClasses,
    } = await import("@/lib/performance-hardware");
    const crossEngine = (await import(
      "../../../scripts/cross-engine-report.js"
    )) as {
      platformHardwareSignature: (platform: Record<string, unknown>) => string;
    };

    const epyc4 = {
      os: "linux",
      release: "7.0.0-1020-azure",
      arch: "x64",
      cpus: 4,
      cpuModel: "AMD EPYC 7763 64-Core Processor",
      cpuFamily: 25,
      cpuModelId: 1,
      cloud: "Azure",
      machineProduct: "Virtual Machine",
    };
    const epyc8 = { ...epyc4, cpus: 8, cloud: "azure" };
    const mixedPlatform = {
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

    const jsSingle = summaryFromReport({
      metadata: {
        driver: { version: 2 },
        corpus: { jetStream: { commit: "js-sha" } },
        platform: epyc4,
        engines: [
          { name: "goccia", version: "0.19" },
          { name: "qjs", version: "2026-06-04" },
          { name: "node", version: "v26" },
        ],
        options: { repetitions: 6, engineOrder: "alternate" },
      },
      targets: [
        {
          name: "hash-map",
          iterations: 3,
          summary: {
            engineStats: {
              goccia: { ok: 6 },
              qjs: { ok: 6 },
              node: { ok: 6 },
            },
          },
        },
      ],
      geomeanRatios: { goccia_over_qjs: 0.25, goccia_over_node: 3.1 },
    });
    expect(jsSingle.hardware?.cpuModel).toBe("AMD EPYC 7763 64-Core Processor");
    expect(jsSingle.hardware?.cloud).toBe("azure");

    // Parity between scripts/cross-engine-report.js and website/src/lib/performance-hardware.ts
    expect(crossEngine.platformHardwareSignature(epyc4)).toBe(
      hardwareClassKey(jsSingle.hardware),
    );

    const jsMixed = summaryFromReport({
      metadata: {
        driver: { version: 2 },
        corpus: { jetStream: { commit: "js-sha" } },
        platform: mixedPlatform,
        engines: [
          { name: "goccia", version: "0.19" },
          { name: "qjs", version: "2026-06-04" },
          { name: "node", version: "v26" },
        ],
        options: { repetitions: 6, engineOrder: "alternate" },
      },
      targets: [],
      geomeanRatios: {},
    });
    expect(jsMixed.hardware?.mixed).toBe(true);
    expect(jsMixed.hardware?.cpuModel).toBeNull();
    expect(jsMixed.hardware?.cpuModels).toEqual([
      "AMD EPYC 7763 64-Core Processor",
      "AMD EPYC 9V74 80-Core Processor",
    ]);

    // Disambiguate colliding short labels (e.g. 4 vCPU vs 8 vCPU on same CPU/cloud)
    const makeRun = (runId: number, createdAt: string, hardware: unknown) => ({
      runId,
      runNumber: runId,
      artifactId: runId,
      runUrl: `https://example.test/run/${runId}`,
      headSha: "a".repeat(40),
      shortSha: `sha${runId}`,
      createdAt,
      summary: { ...jsSingle, hardware },
    });
    const suiteData = await performanceDashboardTestApi.buildSuiteData(
      "awfy",
      [
        makeRun(1, "2026-12-03T06:00:00.000Z", epyc4),
        // Duplicate runId (e.g. legacy daily pointer + per-run pointer for same run) deduplicates cleanly.
        makeRun(1, "2026-12-03T06:00:00.000Z", epyc4),
        makeRun(2, "2026-12-03T12:00:00.000Z", epyc8),
      ],
      async () => null,
    );
    expect(suiteData.timeline.map((point) => point.runId)).toEqual([1, 2]);
    const options = summarizeHardwareClasses(suiteData.timeline);
    expect(options).toHaveLength(2);
    expect(options[0]?.shortLabel).not.toBe(options[1]?.shortLabel);
    expect(options.map((option) => option.shortLabel).sort()).toEqual([
      "AMD EPYC 7763 64-Core Processor · 4 vCPU · Azure",
      "AMD EPYC 7763 64-Core Processor · 8 vCPU · Azure",
    ]);

    // Single-class slice coerces explicit ALL_HARDWARE_KEY to the sole option.
    const singleSlice = suiteData.timeline.slice(0, 1);
    const resolved = resolveHardwareSelection(singleSlice, ALL_HARDWARE_KEY);
    expect(resolved.selectedKey).toBe(singleSlice[0]?.hardwareClassKey ?? "");
    expect(resolved.selectedOption?.key).toBe(singleSlice[0]?.hardwareClassKey);
  });
});
