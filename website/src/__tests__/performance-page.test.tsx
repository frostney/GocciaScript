import { describe, expect, test } from "bun:test";
import {
  AppRouterContext,
  type AppRouterInstance,
} from "next/dist/shared/lib/app-router-context.shared-runtime";
import { renderToStaticMarkup } from "react-dom/server";
import { Performance, performanceHref } from "@/components/performance";
import {
  performanceClaim,
  performanceFigures,
  whatIsShown,
  workloadsReading,
} from "@/lib/performance-text";
import {
  type PerformanceSuiteView,
  performanceView,
  selectedCpu,
} from "@/lib/performance-view";
import {
  cpu,
  EPYC,
  performanceData,
  run,
  suite,
  workload,
  XEON,
} from "./performance-fixture";

const awfy = suite(
  [
    run("2026-07-06T00:00:00Z", null, 4, 5),
    run("2026-12-03T10:00:00Z", EPYC, 0.3, 0.9),
    run("2026-12-19T23:59:00Z", XEON, 0.5, 0.8),
    run("2026-12-20T00:00:00Z", XEON, 0.2, 0.6),
    run("2026-12-21T10:00:00Z", EPYC, 0.18, 0.76),
    run("2026-12-22T10:00:00Z", EPYC, 0.2, 0.8),
    run("2026-12-23T14:00:00Z", EPYC, 0.19, 0.7),
  ],
  [workload("Sieve", 0.2, 0.9), workload("CD", 0.19, 0.55)],
);
const jetstream = suite(
  [run("2026-12-23T14:00:00Z", XEON, 0.1, 0.62)],
  [workload("hash-map", 0.07, 0.55), workload("lazy", 0.3, 1.16)],
);
const view = performanceView(performanceData(awfy, jetstream));
const viewOf = (data: typeof awfy) =>
  performanceView(performanceData(data, jetstream)).suites
    .awfy as PerformanceSuiteView;

describe("performance view", () => {
  test("takes each CPU's median over the latest run's day and the three before it", () => {
    const { cpus, since, trendSince } = viewOf(awfy);
    expect(since).toBe("2026-12-20");
    expect(trendSince).toBe("2026-12-03");
    expect(
      cpus.map(({ name, slug, runs, ratios }) => [
        name,
        slug,
        runs,
        ratios.jit,
        ratios.interpreter,
      ]),
    ).toEqual([
      ["Intel Xeon Platinum 8573C", "intel-xeon-platinum-8573c", 1, 0.2, 0.6],
      ["AMD EPYC 7763", "amd-epyc-7763", 3, 0.19, 0.76],
    ]);
  });

  test("never groups runs from two CPUs, and leaves out those without one recorded", () => {
    const mixed = cpu("", { cpuModel: null, mixed: true, cpuModels: ["a"] });
    const { cpus } = viewOf(
      suite([...awfy.timeline, run("2026-12-23T15:00:00Z", mixed, 9, 9)]),
    );
    expect(cpus.map(({ trend }) => trend.length)).toEqual([2, 4]);
    expect(JSON.stringify(cpus)).not.toContain(":9");
  });

  test("tells two machines with the same CPU apart", () => {
    const { cpus } = viewOf(
      suite([
        run("2026-12-23T13:00:00Z", EPYC, 0.2, 0.6),
        run(
          "2026-12-23T14:00:00Z",
          { ...EPYC, cloud: "aws", machineProduct: "m8id.xlarge" },
          0.2,
          0.7,
        ),
      ]),
    );
    expect(cpus.map(({ name }) => name)).toEqual([
      "AMD EPYC 7763 · Azure",
      "AMD EPYC 7763 · AWS m8id.xlarge",
    ]);
    expect(cpus.map(({ slug }) => slug)).toEqual([
      "amd-epyc-7763-azure",
      "amd-epyc-7763-aws-m8id-xlarge",
    ]);
  });

  test("adds to a name only what tells it from the others", () => {
    const names = (...machines: Parameters<typeof cpu>[1][]) =>
      viewOf(
        suite(
          machines.map((machine) =>
            run("2026-12-23T13:00:00Z", { ...EPYC, ...machine }, 0.2, 0.6),
          ),
        ),
      ).cpus.map(({ name }) => name);
    expect(names({ cpus: 4 }, { cpus: 8 }, { cloud: "aws" })).toEqual([
      "AMD EPYC 7763 64-Core Processor · 4 vCPU · Azure",
      "AMD EPYC 7763 64-Core Processor · 8 vCPU · Azure",
      "AMD EPYC 7763 · AWS",
    ]);
    const [first, second] = names({ cpuModelId: 1 }, { cpuModelId: 17 });
    expect([first.endsWith("model 1"), second.endsWith("model 17")]).toEqual([
      true,
      true,
    ]);
  });

  test("keeps two versions of another engine out of one figure", () => {
    const [{ ratios }] = viewOf(
      suite([
        run("2026-12-22T10:00:00Z", EPYC, 0.4, 0.8, {
          engineVersions: { node: "v26" },
          nodeOverQuickjs: 0.1,
        }),
        run("2026-12-23T10:00:00Z", EPYC, 0.2, 0.6, {
          engineVersions: { node: "v27" },
          nodeOverQuickjs: 0.05,
        }),
      ]),
    ).cpus;
    expect(ratios.node).toBe(0.05);
    expect(ratios.jit).toBeCloseTo(0.3);
  });

  test("breaks a line and starts the median again where the method changed", () => {
    const { cpus } = viewOf(
      suite([
        run("2026-12-21T10:00:00Z", EPYC, 0.5, 0.9),
        run("2026-12-22T10:00:00Z", EPYC, 0.2, 0.6, { compatibilityKey: "n" }),
        run("2026-12-22T11:00:00Z", EPYC, 0, 0, {
          complete: false,
          compatibilityKey: "n",
        }),
        run("2026-12-23T10:00:00Z", EPYC, 0.4, 0.8, { compatibilityKey: "n" }),
      ]),
    );
    expect(cpus[0].trend.map(({ line }) => line)).toEqual([1, 2, 3]);
    expect(cpus[0].runs).toBe(2);
    expect(cpus[0].ratios.jit).toBeCloseTo(0.3);
  });

  test("dates the medians from the last complete run", () => {
    const data = suite([
      run("2026-12-10T10:00:00Z", EPYC, 0.2, 0.6),
      run("2026-12-23T10:00:00Z", EPYC, 0, 0, { complete: false }),
    ]);
    const { since, cpus, latest } = viewOf(data);
    expect([since, cpus.length, latest.complete]).toEqual([
      "2026-12-07",
      1,
      false,
    ]);
  });

  test("shows the CPU the address names, or the one with the longest history", () => {
    const data = viewOf(awfy);
    expect(selectedCpu(data, "intel-xeon-platinum-8573c")?.runs).toBe(1);
    for (const slug of [undefined, "gone"]) {
      expect(selectedCpu(data, slug)?.name).toBe("AMD EPYC 7763");
    }
  });
});

describe("performance page texts", () => {
  const claim = (interpreter: number) =>
    performanceClaim(
      performanceView(
        performanceData(
          awfy,
          suite([run("2026-12-23T14:00:00Z", XEON, 0.1, interpreter)]),
        ),
      ),
    );

  test("claims to be faster only while every CPU is, as printed", () => {
    expect(claim(0.994)).toBe("Faster than QuickJS on every CPU we measure");
    // 0.996 is printed as 1.00×.
    for (const ratio of [0.996, 1.2]) {
      expect(claim(ratio)).toBe("GocciaScript's speed next to QuickJS");
    }
    expect(
      performanceClaim(performanceView(performanceData(awfy, suite([])))),
    ).not.toContain("Faster");
  });

  test("dates the medians", () => {
    expect(whatIsShown(viewOf(awfy))).toBe(
      "Linux x64, median of the runs since 20 December.",
    );
  });

  test("names the workloads where QuickJS is as fast or faster", () => {
    const reading = (...workloads: ReturnType<typeof workload>[]) =>
      workloadsReading(viewOf({ ...awfy, targets: workloads }));
    expect(reading(workload("A", 0.1, 0.9), workload("B", 0.1, 0.5))).toBe(
      "The latest run, on an AMD EPYC 7763. GocciaScript is faster on all 2.",
    );
    expect(
      reading(
        workload("A", 0.1, 0.996),
        workload("B", 0.1, 1.2),
        workload("C", 1.1, 1.3),
      ),
    ).toBe(
      "The latest run, on an AMD EPYC 7763. GocciaScript is not faster than QuickJS on C. The interpreter alone is not faster than QuickJS on A and B.",
    );
    expect(reading(workload("A", 0.1, 0.5), workload("B", null, null))).toBe(
      "The latest run, on an AMD EPYC 7763. 1 of 2 has no complete result.",
    );
  });
});

describe("performance page", () => {
  const page = (
    props: Partial<Parameters<typeof Performance>[0]> = {},
  ): string =>
    renderToStaticMarkup(
      <AppRouterContext value={{} as AppRouterInstance}>
        <Performance view={view} suite="awfy" {...props} />
      </AppRouterContext>,
    );

  test("opens with the claim, how to read it, and a figure for every CPU", () => {
    const html = page();
    expect(html).toContain("Faster than QuickJS on every CPU we measure</h1>");
    expect(html).toContain("Lower is faster.");
    expect(html).toContain(
      "AMD EPYC 7763: 0.19× with the JIT, 0.76× interpreter only, median of 3 runs",
    );
    expect(html).not.toMatch(/\btarget\b/i);
  });

  test("sends only the suite and the CPU on show", () => {
    expect(page()).not.toContain("hash-map");
    const other = page({ suite: "jetstream" });
    expect(other).toContain("hash-map");
    expect(other).not.toContain("Sieve");
    // What the page's elements carry is what is sent. This run is on the Xeon.
    const sent = (cpu: string) =>
      JSON.stringify(Performance({ view, suite: "awfy", cpu }));
    const run = "2026-12-19T23:59:00Z";
    expect(sent("intel-xeon-platinum-8573c")).toContain(run);
    expect(sent("amd-epyc-7763")).not.toContain(run);
  });

  test("links each suite, and keeps the CPU the visitor chose", () => {
    expect(performanceHref("awfy")).toBe("/performance");
    expect(performanceHref("jetstream", "amd-epyc-7763")).toBe(
      "/performance?suite=jetstream&cpu=amd-epyc-7763",
    );
    expect(page({ cpu: "amd-epyc-7763" })).toContain(
      'href="/performance?suite=jetstream&amp;cpu=amd-epyc-7763"',
    );
  });

  test("reads every run of the trend without a pointer", () => {
    const html = page();
    expect(html).toContain('role="slider"');
    expect(html).toContain(
      'aria-valuetext="23 December, 14:00 UTC: 0.19× with the JIT, 0.70× interpreter only"',
    );
  });

  test("has every charted figure in its tables", () => {
    const data = viewOf(awfy);
    const chosen = selectedCpu(data, undefined);
    if (!chosen) throw new Error("no CPU");
    const [cpus, workloads, runs] = performanceFigures(data, "awfy", chosen);
    expect(cpus.rows[1]).toEqual([
      "AMD EPYC 7763",
      "0.19×",
      "0.76×",
      "0.06×",
      "0.59×",
      "0.11×",
      "0.71×",
      "3",
    ]);
    expect(workloads.rows[0]).toEqual(["CD", "0.19×", "0.55×"]);
    expect(runs.rows).toHaveLength(chosen.trend.length);
    expect(runs.rows[0][0]).toBe("23 December, 14:00 UTC");
  });

  test("says why there is nothing to show", () => {
    const html = page({
      view: {
        status: "error",
        message: "Failed to read performance reports: fetch failed",
        suites: { awfy: null, jetstream: null },
      },
    });
    expect(html).toContain("Failed to read performance reports: fetch failed");
    expect(html).toContain("How it is measured");
    expect(html).not.toContain("Faster");
  });
});
