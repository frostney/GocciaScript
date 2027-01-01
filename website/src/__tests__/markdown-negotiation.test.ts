import { describe, expect, test } from "bun:test";
import {
  CONTROLS,
  CONTROLS_TEXT,
  type CodeSample,
  choiceCommand,
  EXAMPLE,
  HOSTS,
  OTHER_WAYS_TEXT,
  OTHER_WAYS_TITLE,
  samplesOf,
  USE_GROUPS,
  USES_TEXT,
  USES_TITLE,
} from "@/lib/home";
import { homeFigures } from "@/lib/home-figures";
import {
  acceptsMarkdown,
  estimateMarkdownTokens,
  MARKDOWN_CONTENT_TYPE,
  markdownResponseHeaders,
} from "@/lib/markdown-negotiation";
import { performanceView } from "@/lib/performance-view";
import { HOME_INTRO, HOME_TITLE } from "@/lib/positioning";
import { outputLines } from "@/lib/run-sample";
import { commandLine, LIMITS, ONE_CALL, PROGRAMS, TASK } from "@/lib/sandbox";
import {
  createSiteMarkdown,
  renderCompatibilityMarkdown,
  renderHomeMarkdown,
  renderPerformanceMarkdown,
  renderWebAssemblyMarkdown,
  resolveMarkdownRoute,
  yamlScalar,
} from "@/lib/site-markdown";
import type { Test262DashboardData } from "@/lib/test262-dashboard";
import {
  CROSSING_TEXT,
  FIRST_RUN,
  FRAMEWORKS,
  NEEDS,
  packageCall,
  SESSION,
  HOSTS as WASM_HOSTS,
} from "@/lib/webassembly";
import {
  EPYC,
  performanceData,
  run,
  suite,
  workload,
} from "./performance-fixture";
import { onTheDayOfTheFixtures } from "./today-fixture";
import { expectPageMarked } from "./unmarked-code";

onTheDayOfTheFixtures();

const compatibilityData = {
  status: "ready",
  generatedAt: "2026-07-16T06:44:17.371Z",
  source: {
    repositoryUrl: "https://github.com/frostney/GocciaScript",
    workflowUrl:
      "https://github.com/frostney/GocciaScript/actions/workflows/ci.yml",
    artifactName: "test262-results",
    reportName: "test262-results.json",
    minGroupTests: 25,
  },
  latest: {
    runId: 100,
    runNumber: 829,
    title: "CI",
    headSha: "0466e9bc9dbe787f3846c783ad823eacf879f186",
    shortSha: "0466e9bc",
    runUrl: "https://github.com/frostney/GocciaScript/actions/runs/100",
    createdAt: "2026-07-16T05:48:46.000Z",
    updatedAt: "2026-07-16T06:18:39.420Z",
    artifactId: 100,
    artifactCreatedAt: "2026-07-16T06:18:39.420Z",
    jsonUrl: "/api/test262/results/100",
    summary: {
      totalDiscovered: 100,
      totalRun: 100,
      passed: 99,
      failed: 1,
      wrapperInfraFailures: 0,
      timeouts: 0,
      durationSeconds: 10,
      byCategory: [
        {
          category: "language",
          run: 50,
          passed: 50,
          failed: 0,
          wrapperInfra: 0,
          timeouts: 0,
        },
        {
          category: "staging",
          run: 50,
          passed: 49,
          failed: 1,
          wrapperInfra: 0,
          timeouts: 0,
        },
      ],
    },
  },
  timeline: [],
  leastCovered: [
    {
      key: "staging/set",
      passed: 24,
      tests: 25,
      passRate: 0.96,
    },
  ],
  mostCovered: [],
} satisfies Test262DashboardData;

describe("acceptsMarkdown", () => {
  test("requires an explicit text/markdown accept entry", () => {
    expect(acceptsMarkdown(null)).toBe(false);
    expect(acceptsMarkdown("")).toBe(false);
    expect(
      acceptsMarkdown(
        "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
      ),
    ).toBe(false);
    expect(acceptsMarkdown("*/*")).toBe(false);
  });

  test("accepts text/markdown with optional parameters", () => {
    expect(acceptsMarkdown("text/markdown")).toBe(true);
    expect(acceptsMarkdown("text/html, text/markdown;q=0.7")).toBe(true);
    expect(acceptsMarkdown("TEXT/MARKDOWN; charset=utf-8")).toBe(true);
  });

  test("ignores text/markdown when q=0", () => {
    expect(acceptsMarkdown("text/markdown;q=0")).toBe(false);
  });

  test("normalizes text/markdown quality values", () => {
    expect(acceptsMarkdown("text/markdown;q=1.5")).toBe(true);
    expect(acceptsMarkdown("text/markdown;q=-1")).toBe(false);
    expect(acceptsMarkdown("text/markdown;q=abc")).toBe(false);
  });
});

describe("markdown response headers", () => {
  test("set markdown content type, vary, and token count", () => {
    const markdown = "# Title\n\nSome markdown content.";
    const headers = markdownResponseHeaders(markdown);

    expect(headers.get("content-type")).toBe(MARKDOWN_CONTENT_TYPE);
    expect(headers.get("vary")).toBe("Accept");
    expect(headers.get("x-markdown-tokens")).toBe(
      String(estimateMarkdownTokens(markdown)),
    );
  });
});

describe("resolveMarkdownRoute", () => {
  test("maps HTML page paths to markdown routes", () => {
    expect(resolveMarkdownRoute(undefined)).toEqual({ kind: "home" });
    expect(resolveMarkdownRoute([])).toEqual({ kind: "home" });
    expect(resolveMarkdownRoute(["docs"])).toEqual({ kind: "docs-index" });
    expect(resolveMarkdownRoute(["docs", "overview"])).toEqual({
      kind: "docs",
      id: "overview",
    });
    expect(resolveMarkdownRoute(["docs", "language"])).toEqual({
      kind: "docs",
      id: "language",
    });
    expect(resolveMarkdownRoute(["installation"])).toEqual({
      kind: "installation",
    });
    expect(resolveMarkdownRoute(["compatibility"])).toEqual({
      kind: "compatibility",
    });
    expect(resolveMarkdownRoute(["performance"])).toEqual({
      kind: "performance",
    });
    expect(resolveMarkdownRoute(["results"])).toEqual({ kind: "results" });
    expect(resolveMarkdownRoute(["playground"])).toEqual({
      kind: "playground",
    });
    expect(resolveMarkdownRoute(["sandbox"])).toEqual({ kind: "sandbox" });
    expect(resolveMarkdownRoute(["webassembly"])).toEqual({
      kind: "webassembly",
    });
  });

  test("does not invent markdown for unknown routes", () => {
    expect(resolveMarkdownRoute(["api", "execute"])).toBeNull();
    expect(resolveMarkdownRoute(["missing"])).toBeNull();
    expect(resolveMarkdownRoute(["docs", "missing"])).toBeNull();
  });
});

describe("createSiteMarkdown", () => {
  test("serializes frontmatter scalars with YAML-safe quoting", () => {
    expect(yamlScalar('Title: "quoted"\nnext')).toBe(
      '"Title: \\"quoted\\"\\nnext"',
    );
  });

  test("returns markdown for the playground selected example", async () => {
    const markdown = await createSiteMarkdown(
      ["playground"],
      new URLSearchParams("example=coffee"),
    );

    expect(markdown).toContain("# Playground");
    expect(markdown).toContain("CoffeeShop");
    expect(markdown).toContain("```js");
  });

  test("sandbox Markdown has every script, limit and program of the page", async () => {
    const markdown = (await createSiteMarkdown(["sandbox"])) ?? "";
    for (const sample of [TASK, ...LIMITS]) {
      for (const { text } of sample.files)
        expect(markdown).toContain(text.trimEnd());
      for (const option of sample.options)
        expect(markdown).toContain(`$ ${commandLine(sample, option)}\n`);
    }
    for (const { code } of PROGRAMS) expect(markdown).toContain(code);
    for (const { value } of ONE_CALL.figures)
      expect(markdown).toContain(`**${value}**`);
  });

  test("WebAssembly Markdown has every file, command and output of the page", () => {
    const markdown = renderWebAssemblyMarkdown(null, "0.22.0", null);
    for (const sample of [FIRST_RUN, ...NEEDS]) {
      for (const { text } of sample.files)
        expect(markdown).toContain(text.trimEnd());
      for (const option of sample.options)
        expect(markdown).toContain(
          [
            "```text",
            packageCall(sample, option),
            ...outputLines(option.output).map(({ text }) => text),
            "```",
          ].join("\n"),
        );
    }
    for (const { code } of FRAMEWORKS.flatMap(({ steps }) => steps))
      expect(markdown).toContain(code);
    for (const { code, output } of [...SESSION, ...WASM_HOSTS]) {
      expect(markdown).toContain(code);
      for (const { text } of output ?? []) expect(markdown).toContain(text);
    }
    expect(markdown).toContain("Version 0.22.0 is on npm.");
    // the one sentence that names these values
    expect(markdown.replace(CROSSING_TEXT[0], "")).not.toMatch(
      /undefined|null|NaN/,
    );
  });

  test("home Markdown has what the page shows", () => {
    const markdown = renderHomeMarkdown(
      {
        tagName: "v0.15.0",
        htmlUrl:
          "https://github.com/frostney/GocciaScript/releases/tag/v0.15.0",
        publishedAt: "2026-10-01T00:00:00Z",
        name: "GocciaScript 0.15.0",
        assets: [],
        highlights: ["Several engines on one thread"],
      },
      [
        {
          value: "99",
          text: "of 100 tests pass. You can see the [results by area](/compatibility).",
        },
      ],
    );

    expect(markdown).toContain(`# ${HOME_TITLE}\n\n${HOME_INTRO}\n`);
    for (const { code, output } of [
      ...EXAMPLE.steps.flatMap(samplesOf),
      ...HOSTS,
    ] as readonly CodeSample[]) {
      expect(markdown).toContain(`\n${code}\n`);
      for (const { text } of output ?? []) expect(markdown).toContain(text);
    }
    for (const control of CONTROLS) {
      expect(markdown).toContain(`\n${control.code}\n`);
      for (const choice of control.choices) {
        expect(markdown).toContain(
          `$ ${choiceCommand(control, choice)}\n${choice.output.text}\n`,
        );
        if (choice.file) expect(markdown).toContain(`\n${choice.file.code}\n`);
      }
    }
    for (const text of [
      ...EXAMPLE.languages.map(
        ({ label, text }) => `### ${label}\n\n${text}\n\n1. `,
      ),
      ...EXAMPLE.steps.map(({ title }, index) => `\n${index + 1}. ${title}\n`),
      `### ${OTHER_WAYS_TITLE}\n\n${OTHER_WAYS_TEXT}\n`,
      `\n${CONTROLS_TEXT}\n`,
      ...CONTROLS.map(
        ({ label, flags, text, more }) =>
          `**${label}** (\`${flags.join("`, `")}\`): ${text} ${more}`,
      ),
      `## ${USES_TITLE}\n\n${USES_TEXT}\n`,
    ])
      expect(markdown).toContain(text);
    for (const group of USE_GROUPS) {
      expect(markdown).toContain(`### ${group.title}\n\n${group.text}\n`);
      for (const { title, text } of group.uses)
        expect(markdown).toContain(`- **${title}**: ${text}`);
    }
    expect(markdown).toContain(
      "- **99** of 100 tests pass. You can see the [results by area](/compatibility).",
    );
    // The release, in its own words, before the example.
    const release = markdown.indexOf(
      "Version 0.15.0, released on 1 October.\n\nNew: Several engines on one thread\n\nGocciaScript is pre-1.0, so options and the host API can still change between releases. It's best to pin a version.\n\nThe [release notes](https://github.com/frostney/GocciaScript/releases/tag/v0.15.0) have the details. There are [other ways to install it](/installation) too.",
    );
    expect(release).toBeGreaterThan(0);
    expect(release).toBeLessThan(markdown.indexOf(EXAMPLE.title));
    expect(markdown).toContain("(/docs/questions)");
  });

  test("home Markdown without a release or a result makes none up", () => {
    const markdown = renderHomeMarkdown(null, homeFigures(null, null));
    expect(markdown).not.toMatch(/undefined|null|NaN/);
    expect(markdown).not.toContain("Version ");
    expect(markdown).toContain("/releases/latest)");
    expect(markdown).toContain("[results by area](/compatibility)");
  });

  test("renders a concise live compatibility alternate from dashboard data", () => {
    const markdown = renderCompatibilityMarkdown(compatibilityData);
    expectPageMarked(markdown);

    expect(markdown).toContain("# 99 of 100 tests in test262 pass");
    expect(markdown).toContain(
      "1 test didn't pass, and the JSON result names every run that failed.",
    );
    expect(markdown).toContain(
      "| Area | Passing | Share | Non-strict runs | Strict runs |",
    );
    expect(markdown).toContain("| Language | 50 of 50 tests | 100.0% | n/a |");
    expect(markdown).toContain(
      "The five path groups with the lowest share, of those with at least 25 tests",
    );
    expect(markdown).toContain(
      "| staging/set | 24 of 25 tests | 96.0% | n/a | n/a |",
    );
    expect(markdown).toContain("- Failed runs: 1\n- Timed-out runs: 0\n");
    expect(markdown).toContain(
      "- Share of tests passing: 99.0%\n- Runs passing: 99 of 100\n",
    );
    expect(markdown).toContain(
      "a test only passes when all of its runs pass. Nothing is skipped",
    );
    // A report without modes must not show a guessed split.
    expect(markdown).toContain("doesn't say which mode each test ran in");
    expect(markdown).toContain("- Commit: `0466e9bc`");
    expect(markdown).toContain(
      "- CI run: [#829](https://github.com/frostney/GocciaScript/actions/runs/100), 16 July, 05:48 UTC",
    );
    expect(markdown).not.toContain("/api/test262/latest");
  });

  test("renders strict and non-strict figures when the report records modes", () => {
    const counts = { failed: 0, wrapperInfra: 0, timeouts: 0 };
    const summary = compatibilityData.latest.summary;
    const withModes = {
      ...compatibilityData,
      latest: {
        ...compatibilityData.latest,
        summary: {
          ...summary,
          tests: { passed: 3999, total: 4000 },
          byMode: {
            "non-strict": { run: 60, passed: 60, ...counts },
            strict: { run: 40, passed: 39, ...counts, failed: 1 },
          },
          byCategory: summary.byCategory.map((category) => ({
            ...category,
            tests: { passed: category.passed - 25, total: 25 },
            byMode: {
              "non-strict": { run: 25, passed: 25, ...counts },
              strict: { run: 25, passed: category.passed - 25, ...counts },
            },
          })),
        },
      },
    };
    const markdown = renderCompatibilityMarkdown(withModes);
    expectPageMarked(markdown);

    expect(markdown).toContain(
      "If you count runs instead, 60 of 60 non-strict and 39 of 40 strict runs pass.",
    );
    expect(markdown).toContain(
      "| Language | 25 of 25 tests | 100.0% | 100.0% | 100.0% |",
    );
    expect(markdown).toContain(
      "| Staging | 24 of 25 tests | 96.0% | 100.0% | 96.0% |",
    );
    expect(markdown).toContain("# 3,999 of 4,000 tests in test262 pass");
    expect(markdown).toContain("- Share of tests passing: >99.9%\n");
  });

  test("renders the performance page's figures", () => {
    const markdown = renderPerformanceMarkdown(
      performanceView(
        performanceData(
          suite(
            [run("2026-12-23T14:00:00Z", EPYC, 0.25, 0.76)],
            [workload("Richards", 0.15, 0.87)],
          ),
          suite([]),
        ),
      ),
    );
    expectPageMarked(markdown);

    expect(markdown).toContain(
      "# How fast GocciaScript is compared with QuickJS\n\nEach figure is the time an engine takes for the same work, with QuickJS as 1.00×.",
    );
    expect(markdown).toContain(
      "### Are We Fast Yet on each CPU since 20 December",
    );
    expect(markdown).toContain(
      "| AMD EPYC 7763 | 0.25× | 0.76× | 0.06× | 0.59× | 0.11× | 0.71× | 1 |",
    );
    expect(markdown).toContain("| Richards | 0.15× | 0.87× |");
    expect(markdown).toContain(
      "[CI run #912](https://example.test/runs/2026-12-23T14:00:00Z), commit `12345678`.",
    );
    expect(markdown).toContain(
      "## JetStream 3\n\nThere's no complete result yet.",
    );
    expect(markdown).not.toMatch(/\btarget\b/i);
  });

  test("names the workloads the newest run has no result for", () => {
    const markdown = renderPerformanceMarkdown(
      performanceView(
        performanceData(
          suite(
            [
              run("2026-12-20T14:00:00Z", EPYC, 0.25, 0.76),
              run("2026-12-23T14:00:00Z", EPYC, 0, 0, { complete: false }),
            ],
            [workload("Richards", null, null)],
          ),
          suite([run("2026-12-23T14:00:00Z", EPYC, 0.1, 0.6)]),
        ),
      ),
    );
    expectPageMarked(markdown);
    // The medians are from the last complete run, the workloads from this one.
    expect(markdown).toContain(
      "medians of the runs from 17 to 20 December on Linux x64.",
    );
    expect(markdown).toContain("1 of 1 has no complete result.");
    // JetStream's run has no workloads, so no table of them either.
    expect(markdown.match(/### Workloads/g)).toHaveLength(1);
  });

  test("keeps the performance page's diagnosis when there is no data", () => {
    const suites = { awfy: null, jetstream: null };
    const message = "Failed to read performance reports: fetch failed";
    expect(
      renderPerformanceMarkdown({ status: "error", message, suites }),
    ).toContain(message);
    const markdown = renderPerformanceMarkdown({ status: "error", suites });
    expectPageMarked(markdown);
    expect(markdown).toContain("temporarily unavailable");
    expect(markdown).not.toContain("undefined");
    expect(markdown).toContain("(/performance)");
  });

  test("carries the test262 dashboard's diagnosis when no result is available", () => {
    const message =
      "Failed to read test262 reports from Vercel Blob: fetch failed";
    const markdown = renderCompatibilityMarkdown({
      ...compatibilityData,
      status: "error",
      message,
      latest: null,
    } as Parameters<typeof renderCompatibilityMarkdown>[0]);
    expectPageMarked(markdown);

    expect(markdown).toContain(message);
    expect(markdown).toContain("actions/workflows/ci.yml");
  });

  test("keeps a generic test262 diagnosis when there is no message", () => {
    const markdown = renderCompatibilityMarkdown({
      ...compatibilityData,
      status: "error",
      latest: null,
    } as Parameters<typeof renderCompatibilityMarkdown>[0]);
    expectPageMarked(markdown);

    expect(markdown).toContain("can't be read right now");
    expect(markdown).not.toContain("undefined");
  });
});
