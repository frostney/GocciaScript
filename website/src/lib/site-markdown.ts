import { resolveRepositoryLinks } from "@/lib/docs-links";
import {
  docsPageDescription,
  docsPageTitle,
  docsSource,
} from "@/lib/docs-source";
import { EXAMPLES, type Example } from "@/lib/examples";
import {
  fetchLatestRelease,
  GITHUB_RELEASES_URL,
  GITHUB_REPO_URL,
  isPreStable,
  type ReleaseInfo,
} from "@/lib/github";
import {
  HOMEBREW_INSTALL_COMMAND,
  QUICK_INSTALL_COMMANDS,
} from "@/lib/install-commands";
import {
  BUILTINS,
  FEATURES,
  PROFILE_DISABLED_FEATURES,
} from "@/lib/landing-data";
import {
  loadPerformanceDashboardData,
  type PerformanceDashboardData,
  type PerformanceSuite,
  type PerformanceSuiteData,
} from "@/lib/performance-dashboard";
import { GOCCIA_JIT_DEFAULT_SINCE_LABEL } from "@/lib/performance-engines";
import {
  ECMASCRIPT_SCOPE_ANSWER,
  GOCCIASCRIPT_SUMMARY,
  NATIVE_PLATFORM_DESCRIPTION,
  NODE_COMPATIBILITY_ANSWER,
  PRODUCTION_READY_ANSWER,
  PRODUCTION_READY_QUESTION,
  TYPE_ANNOTATIONS_ANSWER,
} from "@/lib/positioning";
import { SITE_DESCRIPTION } from "@/lib/site-url";
import {
  latestTest262Summary,
  loadTest262DashboardData,
  type Test262CategorySummary,
  type Test262DashboardData,
  type Test262SuiteSummary,
  test262RunIncludesAnnexB,
} from "@/lib/test262-dashboard";
import {
  TEST262_MODE_LABELS,
  TEST262_MODES,
  type Test262ModeBreakdown,
  test262ModeRate,
  test262ModeRates,
} from "@/lib/test262-modes";
import { compatibilityPercent } from "@/lib/test262-percent";
import { TOOL_CALL_FLOWS, TOOL_CALL_TASK } from "@/lib/tool-call-comparison";

export type MarkdownRoute =
  | { kind: "home" }
  | { kind: "docs"; id: string }
  | { kind: "installation" }
  | { kind: "compatibility" }
  | { kind: "performance" }
  | { kind: "playground" }
  | { kind: "sandbox" };

const EMPTY_EXAMPLE: Example = {
  id: "",
  label: "",
  desc: "",
  code: "",
};

export function yamlScalar(value: string): string {
  return JSON.stringify(value);
}

function frontmatter(title: string, description: string): string {
  return [
    "---",
    `title: ${yamlScalar(title)}`,
    `description: ${yamlScalar(description)}`,
    "---",
  ].join("\n");
}

function fence(code: string, language = ""): string {
  return [`\`\`\`${language}`, code.trimEnd(), "```"].join("\n");
}

function list(items: string[]): string {
  return items.map((item) => `- ${item}`).join("\n");
}

function releaseSummary(release: ReleaseInfo | null): string {
  if (!release) {
    return `Latest release: see [GitHub Releases](${GITHUB_RELEASES_URL}).`;
  }

  const published = release.publishedAt
    ? `, published ${release.publishedAt.slice(0, 10)}`
    : "";
  const prestable = isPreStable(release)
    ? " Pre-1.0: the host API and flags may change between releases; pin a version."
    : "";
  return `Latest release: [${release.tagName}](${release.htmlUrl})${published}.${prestable}`;
}

function docPageForId(id: string) {
  return docsSource.getPage(id === "readme" ? undefined : [id]);
}

function pickExample(
  preferredId: string | null | undefined,
  fallbackId?: string,
): Example {
  if (EXAMPLES.length === 0) return EMPTY_EXAMPLE;
  return (
    EXAMPLES.find((example) => example.id === preferredId) ??
    EXAMPLES.find((example) => example.id === fallbackId) ??
    EXAMPLES[0] ??
    EMPTY_EXAMPLE
  );
}

export function resolveMarkdownRoute(
  segments: readonly string[] | undefined,
): MarkdownRoute | null {
  const path = segments ?? [];
  if (path.length === 0) return { kind: "home" };

  const [section, id] = path;
  if (section === "docs") {
    if (path.length === 1) return { kind: "docs", id: "readme" };
    if (path.length === 2 && id && docPageForId(id)) {
      return { kind: "docs", id };
    }
    return null;
  }
  if (path.length !== 1) return null;
  if (section === "installation") return { kind: "installation" };
  if (section === "compatibility") return { kind: "compatibility" };
  if (section === "performance") return { kind: "performance" };
  if (section === "playground") return { kind: "playground" };
  if (section === "sandbox") return { kind: "sandbox" };
  return null;
}

async function docsMarkdown(id: string): Promise<string | null> {
  const page = docPageForId(id);
  if (!page) return null;
  const markdown = await page.data.getText("processed");
  if (markdown) return resolveRepositoryLinks(markdown, page);

  return [
    frontmatter(
      `${docsPageTitle(page)} - Docs - GocciaScript`,
      docsPageDescription(page),
    ),
    "",
    `# ${docsPageTitle(page)}`,
    "",
    docsPageDescription(page),
  ].join("\n");
}

async function homeMarkdown(): Promise<string> {
  const [release, compatibility] = await Promise.all([
    fetchLatestRelease(),
    loadTest262DashboardData(),
  ]);
  return renderHomeMarkdown(release, compatibility);
}

export function renderHomeMarkdown(
  release: ReleaseInfo | null,
  compatibility: Test262DashboardData,
): string {
  const summary = latestTest262Summary(compatibility);
  const conformanceFigure = summary
    ? `The latest published report${test262RunIncludesAnnexB(summary) ? "" : ", Annex B excluded,"} has ${compatibilityNumber(summary.passed)} of ${compatibilityNumber(summary.totalRun)} runs passing (${compatibilityPercent(summary.passed, summary.totalRun)}${modeClause(summary.byMode)}); see results `
    : "See results ";
  const heroExample = pickExample("coffee-typed");

  return [
    frontmatter("GocciaScript", SITE_DESCRIPTION),
    "",
    "# GocciaScript",
    "",
    SITE_DESCRIPTION,
    "",
    GOCCIASCRIPT_SUMMARY,
    "",
    releaseSummary(release),
    "",
    "## Evidence",
    "",
    list([
      `**Conformance.** test262, the official ECMAScript conformance suite, runs on every pull request that changes the engine and on main, and a regression against main fails the pull request. ${conformanceFigure}[by area on the compatibility dashboard](/compatibility).`,
      "**Tested on every engine change.** 40,000+ JavaScript tests run on every pull request that changes the engine, on Linux x64, and on six targets on main, plus differential suites checked against Bun and Vitest.",
      `**Fuzzing and memory checks.** Every night, AFL++ fuzzes the engine and heap snapshot reader, and the full test suite runs under FreePascal's heap checker (heaptrc) and Valgrind memcheck; see the [nightly workflow](${GITHUB_REPO_URL}/actions/workflows/fuzz.yml). The [weekly GC-stress run](${GITHUB_REPO_URL}/actions/workflows/gc-stress.yml) collects garbage every 8 instructions across the whole test suite and the GC-sensitive part of test262.`,
      "**In production.** GocciaScript is the engine behind [Shotcup's hosted sandboxes](https://shotcup.dev), where every run gets a fresh engine with hard limits.",
      "**Prebuilt for six targets.** Every release and nightly provides binaries for macOS and Linux (x64 and arm64) and Windows (x64 and x86). [Install with the one-line installer or Homebrew on macOS](/installation).",
    ]),
    "",
    "## Quick install",
    "",
    "macOS / Linux:",
    "",
    fence(QUICK_INSTALL_COMMANDS.macos, "sh"),
    "",
    "Windows PowerShell:",
    "",
    fence(QUICK_INSTALL_COMMANDS.windows, "powershell"),
    "",
    "## Start here",
    "",
    list([
      "[Open the Playground](/playground?example=coffee-typed)",
      "[Read the docs](/docs)",
      "[Check ECMAScript compatibility](/compatibility)",
      "[Installation options](/installation)",
      `[Source on GitHub](${GITHUB_REPO_URL})`,
    ]),
    "",
    "## Design principles",
    "",
    list(FEATURES.map((feature) => `**${feature.title}** - ${feature.body}`)),
    "",
    "## ECMAScript scope",
    "",
    ECMASCRIPT_SCOPE_ANSWER,
    "",
    "Use the [live compatibility dashboard](/compatibility) or its [concise Markdown alternate](/compatibility.md) for current generated test262 evidence.",
    "",
    "## Recommended language profile",
    "",
    "The recommended profile is policy, not the implementation ceiling. Every standard core form it disables has an explicit compatibility path. Dynamic source exposure remains a separate host decision: `eval` is installed only when an embedder opts in through the engine's `EnableEval` option, with no CLI flag or config key, while `Function()` requires an explicit unsafe opt-in.",
    "",
    "| Form | Implemented | Default profile | Enablement / exposure | Standards source |",
    "|------|-------------|-----------------|-----------------------|------------------|",
    ...PROFILE_DISABLED_FEATURES.map(
      (item) =>
        `| \`${item.name}\` | ${item.implemented ? "Yes" : "No"} | ${item.defaultProfile} | \`${item.enablement}\` | ${item.standardsSource} |`,
    ),
    "",
    "## Type annotations",
    "",
    TYPE_ANNOTATIONS_ANSWER,
    "",
    "## Runtime surface",
    "",
    "GocciaScript includes structured-data imports and parsers, console output, SemVer helpers, import maps, and a built-in test runner with `test`, `describe`, and `expect`. GocciaRunner's sandbox mode adds import-only `fs`, `goccia` and `goccia:search` modules backed by a virtual filesystem of copied inputs, sandbox shell commands, nested execution, file search, and explicit diffs.",
    "",
    NODE_COMPATIBILITY_ANSWER,
    "",
    list(BUILTINS.map((item) => `\`${item.name}\``)),
    "",
    "## Native platform",
    "",
    NATIVE_PLATFORM_DESCRIPTION,
    "",
    `## ${PRODUCTION_READY_QUESTION}`,
    "",
    PRODUCTION_READY_ANSWER,
    "",
    "## Example",
    "",
    heroExample.desc,
    "",
    fence(heroExample.code, heroExample.ext ?? "js"),
  ].join("\n");
}

async function installationMarkdown(): Promise<string> {
  const release = await fetchLatestRelease();

  return [
    frontmatter(
      "Installation - GocciaScript",
      "Install GocciaScript with Homebrew, a one-line installer, prebuilt binaries, or a source build.",
    ),
    "",
    "# Installation",
    "",
    "Pick the install method that fits your platform. Each release ships native binaries with GocciaScript's own compiler, VM and garbage collector, and no Node.js or other runtime underneath.",
    "",
    releaseSummary(release),
    "",
    "## Quick install",
    "",
    "macOS / Linux:",
    "",
    fence(QUICK_INSTALL_COMMANDS.macos, "sh"),
    "",
    "Windows PowerShell:",
    "",
    fence(QUICK_INSTALL_COMMANDS.windows, "powershell"),
    "",
    "You can inspect the install scripts directly at `/install` and `/install.ps1`.",
    "",
    "## Homebrew",
    "",
    "On macOS, install the latest release from the maintained `frostney/homebrew-tap`:",
    "",
    fence(HOMEBREW_INSTALL_COMMAND, "sh"),
    "",
    "## Pre-built binaries",
    "",
    `Download release archives from [GitHub Releases](${GITHUB_RELEASES_URL}). Each archive carries the whole toolchain — \`GocciaRunner\` (with its sandbox mode; \`GocciaScriptLoader\` before 0.14), \`GocciaScriptLoaderBare\`, \`GocciaTestRunner\`, \`GocciaTest262Runner\`, \`GocciaBundler\`, \`GocciaBenchmarkRunner\`, \`GocciaREPL\`, and \`GocciaFuzzHarness\` — alongside the \`tests/\`, \`fixtures/\`, \`benchmarks/\`, and \`examples/\` directories.`,
    "",
    "Everything unpacks into one versioned directory named after the archive (`gocciascript-<version>-<os>-<arch>/`), with every binary at its root. The quick-install scripts, and the manual commands on the [install page](/installation#binaries), both put exactly three binaries on your `PATH`: the runner (`GocciaRunner` from 0.14, `GocciaScriptLoader` before it), `GocciaTestRunner`, and `GocciaREPL`; the remaining tools are yours to copy out of that directory.",
    "",
    "## Build from source",
    "",
    "FreePascal is required.",
    "",
    fence(
      [
        "git clone https://github.com/frostney/GocciaScript",
        "cd GocciaScript",
        "./build.pas runner testrunner repl",
        "./build/GocciaRunner --help",
      ].join("\n"),
      "sh",
    ),
    "",
    "## Next",
    "",
    list([
      "[Read the docs](/docs)",
      "[Try the playground](/playground?example=coffee-typed)",
      `[Source on GitHub](${GITHUB_REPO_URL})`,
    ]),
  ].join("\n");
}

function compatibilityNumber(value: number): string {
  return value.toLocaleString("en-US");
}

function modeClause(byMode: Test262ModeBreakdown | undefined): string {
  const rates = test262ModeRates(byMode);
  return rates ? `; ${rates}` : "";
}

/** Per-mode section. A report from before the runner recorded modes gets an
 *  explicit "not available" line instead of a guessed split. */
function modeBreakdownLines(summary: Test262SuiteSummary): string[] {
  if (!summary.byMode) {
    return [
      "### Strict and non-strict",
      "",
      "Per-mode figures are not available for this report: it predates the runner recording the mode of each run.",
    ];
  }
  const byMode = summary.byMode;
  return [
    "### Strict and non-strict",
    "",
    "Each test that allows both modes runs once non-strict and once strict. Flagged tests run once and count under the mode they run in: `noStrict` and `raw` non-strict, `onlyStrict` strict, and module code counts as strict.",
    "",
    "| Mode | Pass rate | Passing runs | Failed | Timeouts |",
    "|------|-----------|--------------|--------|----------|",
    ...TEST262_MODES.map((mode) => {
      const counts = byMode[mode];
      return `| ${TEST262_MODE_LABELS[mode]} | ${test262ModeRate(
        byMode,
        mode,
      )} | ${compatibilityNumber(counts.passed)} / ${compatibilityNumber(
        counts.run,
      )} | ${compatibilityNumber(counts.failed)} | ${compatibilityNumber(
        counts.timeouts,
      )} |`;
    }),
  ];
}

function categoryModeCells(category: Test262CategorySummary): string {
  if (!category.byMode) return "n/a | n/a";
  return TEST262_MODES.map((mode) =>
    test262ModeRate(category.byMode, mode),
  ).join(" | ");
}

function compatibilityDate(value: string): string {
  const date = new Date(value);
  if (Number.isNaN(date.getTime())) return value;
  return date.toISOString().slice(0, 10);
}

export function renderCompatibilityMarkdown(
  data: Test262DashboardData,
): string {
  const summary = latestTest262Summary(data);
  const latest = data.latest;
  const currentResult =
    summary && latest
      ? [
          "## Latest main-branch result",
          "",
          `- Overall test262 corpus pass rate: **${compatibilityPercent(
            summary.passed,
            summary.totalRun,
          )}** (${compatibilityNumber(
            summary.passed,
          )} passed / ${compatibilityNumber(summary.totalRun)} runs)`,
          ...(summary.totalDiscovered > 0
            ? [
                `- Test files discovered: ${compatibilityNumber(
                  summary.totalDiscovered,
                )}`,
              ]
            : []),
          `- Failed: ${compatibilityNumber(summary.failed)}`,
          `- Timeouts: ${compatibilityNumber(summary.timeouts)}`,
          `- Wrapper infrastructure failures: ${compatibilityNumber(
            summary.wrapperInfraFailures,
          )}`,
          `- Commit: \`${latest.shortSha}\``,
          `- CI run: [#${latest.runNumber}](${latest.runUrl})`,
          `- Run date: ${compatibilityDate(latest.createdAt)}`,
          "",
          ...modeBreakdownLines(summary),
          "",
          "### Top-level test262 groups",
          "",
          "| Group | Pass rate | Passing runs | Non-strict | Strict |",
          "|-------|-----------|--------------|------------|--------|",
          ...summary.byCategory.map(
            (category) =>
              `| ${category.category} | ${compatibilityPercent(
                category.passed,
                category.run,
              )} | ${compatibilityNumber(
                category.passed,
              )} / ${compatibilityNumber(category.run)} | ${categoryModeCells(
                category,
              )} |`,
          ),
        ]
      : [
          "## Latest main-branch result",
          "",
          // The HTML dashboard shows the loader's diagnosis; carry the same one.
          data.message ??
            "The current test262 result is temporarily unavailable.",
          "",
          "Open the HTML dashboard or CI workflow for status.",
        ];

  return [
    frontmatter(
      "ECMAScript Compatibility - GocciaScript",
      "Live test262 compatibility summary generated from the same data as the GocciaScript compatibility dashboard.",
    ),
    "",
    "# ECMAScript Compatibility",
    "",
    "This is the concise Markdown representation of the authoritative GocciaScript compatibility page. It is generated from the same published main-branch test262 data as the HTML dashboard; it is not a second scorecard.",
    "",
    "The overall corpus pass rate describes this pinned test262 run. Read the top-level groups separately when evaluating core language, built-ins, Annex B, ECMA-402, or staging coverage.",
    "",
    "Every pass and fail count is a count of runs, not of test files: a test that allows both modes runs once non-strict and once strict. Reports published before the runner recorded the mode ran each file once and carry no strict or non-strict split.",
    "",
    ...currentResult,
    "",
    "## Links",
    "",
    list([
      "[Open the dashboard](/compatibility)",
      "[test262 harness docs](/docs/test262)",
      `[CI workflow](${GITHUB_REPO_URL}/actions/workflows/ci.yml)`,
    ]),
    "",
    "The dashboard and this Markdown alternate build the view from published Vercel Blob reports with CDN caching. The dashboard remains the canonical human-facing page.",
  ].join("\n");
}

function performanceRatio(value: number | null): string {
  return value === null ? "n/a" : `${value.toFixed(2)}x`;
}

function performanceSuiteLabel(suite: PerformanceSuite): string {
  return suite === "awfy" ? "Are We Fast Yet" : "JetStream 3";
}

function performanceSuiteMarkdown(
  suite: PerformanceSuite,
  data: PerformanceSuiteData,
): string[] {
  const point = data.latestComplete;
  const heading = `## ${performanceSuiteLabel(suite)}`;
  if (!point) return [heading, "", "No complete report has been retained yet."];
  const degraded = data.targets.filter(
    (target) => target.status === "degraded",
  );
  return [
    heading,
    "",
    "Each engine relative to QuickJS (1.00x is QuickJS; above it the engine was proportionally slower):",
    "",
    `- Goccia interpreter (the target: below 1.00x): **${performanceRatio(point.gocciaInterpreterOverQuickjs)}**`,
    `- Goccia with JIT: **${performanceRatio(point.gocciaJitOverQuickjs)}**`,
    `- Node.js --jitless, interpreter-class context: **${performanceRatio(point.nodeJitlessOverQuickjs)}**`,
    `- JSC (no JIT), interpreter-class context: **${performanceRatio(point.jscOverQuickjs)}**`,
    `- Node.js with JIT (for scale): **${performanceRatio(point.nodeOverQuickjs)}**`,
    `- JSC with JIT (for scale): **${performanceRatio(point.jscJitOverQuickjs)}**`,
    `- Workloads: ${compatibilityNumber(point.workloadCount)} (${compatibilityNumber(point.failedWorkloadCount)} failed)`,
    `- Runner: ${point.hardwareLabel}`,
    `- Commit: \`${point.shortSha}\``,
    `- CI run: [#${point.runNumber}](${point.runUrl})`,
    `- Run date: ${compatibilityDate(point.createdAt)}${point.stale ? " (last complete report)" : ""}`,
    ...(degraded.length > 0
      ? [
          // Targets come from the latest run, which differs from `point`
          // when that run is incomplete: name the run they belong to.
          `- Degraded workloads in the latest report${
            point.stale && data.latest
              ? ` ([#${data.latest.runNumber}](${data.latest.runUrl}), ${compatibilityDate(data.latest.createdAt)})`
              : ""
          }: ${degraded.map((target) => target.name).join(", ")}`,
        ]
      : []),
  ];
}

export function renderPerformanceMarkdown(
  data: PerformanceDashboardData,
): string {
  const body =
    data.status === "ready"
      ? [
          ...performanceSuiteMarkdown("awfy", data.awfy),
          "",
          ...performanceSuiteMarkdown("jetstream", data.jetstream),
        ]
      : [
          "## Latest main-branch result",
          "",
          // The HTML dashboard shows the loader's diagnosis; carry the same one.
          data.message ??
            "The current performance reports are temporarily unavailable.",
          "",
          "Open the HTML dashboard or CI workflow for status.",
        ];

  return [
    frontmatter(
      "Performance Barometer - GocciaScript",
      "GocciaScript's interpreter and its JIT against QuickJS, the bar for its first performance target, generated from the same data as the Performance Barometer page.",
    ),
    "",
    "# Performance Barometer",
    "",
    "This is the concise Markdown representation of the GocciaScript Performance Barometer page. It is generated from the same retained main-branch AWFY and JetStream 3 reports as the HTML dashboard.",
    "",
    `A ratio compares an engine with QuickJS on the same pinned workloads: 1.00x means aligned, and above 1.00x means the engine was proportionally slower. The first performance target is an interpreter faster than QuickJS: the GocciaScript interpreter's two QuickJS ratios below 1.00x on every shipped platform. These reports measure Linux x64, where the default GocciaScript build runs hot code through its JIT; the interpreter is the same build run with GOCCIA_JIT=0, and runs before ${GOCCIA_JIT_DEFAULT_SINCE_LABEL} measured a build without a JIT, so they count as the interpreter. Node.js with --jitless and JavaScriptCore (JSC) with its JIT off are interpreter-class context comparators that the target does not count; Node.js and JSC, each with its JIT, are shown for scale. Because hosted CI runners span multiple CPU models and cross-engine ratios shift across hardware, the dashboard tracks each run's runner hardware class and compares trends within one CPU class while keeping older unrecorded reports readable.`,
    "",
    ...body,
    "",
    "## Links",
    "",
    list([
      "[Open the dashboard](/performance)",
      "[Benchmark docs](/docs/benchmarks)",
      `[CI workflow](${data.source.workflowUrl})`,
    ]),
  ].join("\n");
}

function playgroundMarkdown(searchParams: URLSearchParams): string {
  const requested = searchParams.get("example");
  const example = pickExample(requested, "coffee-typed");

  return [
    frontmatter(
      "Playground - GocciaScript",
      "Run GocciaScript from the browser with example programs and selectable engine versions.",
    ),
    "",
    "# Playground",
    "",
    "Run GocciaScript from the browser. Choose an example and an engine version, toggle ASI, and execute the script. Versions up to 0.14 also offer their tree-walk interpreter through `--mode`; bytecode is the default for every version and the only backend from 0.15. A version whose release published WebAssembly modules runs in the visitor's browser by default on browsers supporting WebAssembly exception handling (`exnref`: Chrome/Edge 137+, Firefox 131+, Safari 18.4+); every other version runs on the server. Unticking the Run in browser checkbox sends that visitor's runs to the server, and the page remembers the choice; a browser that cannot run the modules also runs on the server, and so does a default browser run whose module does not start, while a visitor who ticked the checkbox sees that error instead. The browser engine reaches the same allowed hosts through the browser, with the limits the browser sets ([WebAssembly — Fetch through the host](/docs/webassembly#fetch-through-the-host)), and formats Intl with the locales its ICU data holds.",
    "",
    "## Examples",
    "",
    list(
      EXAMPLES.map((item) => `\`${item.id}\` - ${item.label}: ${item.desc}`),
    ),
    "",
    "## Selected example",
    "",
    `**${example.label}**`,
    "",
    example.desc,
    "",
    fence(example.code, example.ext ?? "js"),
  ].join("\n");
}

function sandboxMarkdown(): string {
  const gocciaFlow = TOOL_CALL_FLOWS.goccia;
  const runnerCommand = `# run from the directory holding goccia.json and main.js
# once: review and trust the sandbox section
./build/GocciaRunner --trust goccia.json

./build/GocciaRunner main.js --diff=unified`;
  const sandboxConfig = `{
  "sandbox": {
    "copy": ["project=/", "tools"],
    "copy-rw": ["out"]
  },
  "max-fs-bytes": "32MiB"
}`;
  const vfsScript = `import fs from "fs";
import { $, runScript } from "goccia";

fs.mkdirSync("/out", { recursive: true });
fs.writeFileSync("/out/summary.txt", "ready\\n");

const audit = runScript("/tools/audit.js", {
  sandbox: true,
  copy: ["/tools/audit.js", "/out=/input"],
  diff: true,
});

console.log(await $\`cat /out/summary.txt\`.text());
console.log(audit.diff);`;

  return [
    frontmatter(
      "Sandbox - GocciaScript",
      "AI-agent execution under explicit host control, with capability gates, limits, structured results, and a virtual filesystem of copied inputs.",
    ),
    "",
    "# Sandbox",
    "",
    "GocciaRunner's sandbox mode, a reference host built on the engine's capability model, runs AI-agent scripts under explicit host-defined capabilities. Scripts receive only the data, modules, and capabilities the host provides, run with explicit limits, and return structured results that the host can inspect.",
    "",
    "In filesystem workflows, host paths are copied into a virtual filesystem, sandbox writes stay in that filesystem, and changes are surfaced as explicit diffs.",
    "",
    "## Agent flow",
    "",
    list([
      "AI agent emits GocciaScript via a tool call.",
      "Goccia sandbox runs the script over `--copy` inputs and any `--modules` named on the command line, with capability gates, timeout, and memory cap.",
      "The host receives a structured JSON result.",
    ]),
    "",
    "## Virtual filesystem runner",
    "",
    'GocciaRunner\'s sandbox mode runs the entry inside an isolated virtual filesystem. `--copy` and the `sandbox` section of `goccia.json` copy files in before execution; they are snapshots, not live mounts, and only `--copy-rw` inputs are written back after a successful run. Source can import `"fs"` for Node-compatible synchronous, callback, and promise methods over the sandbox filesystem, and `"goccia"` for shell commands or nested execution.',
    "",
    fence(runnerCommand, "bash"),
    "",
    "`goccia.json`:",
    "",
    fence(sandboxConfig, "json"),
    "",
    "Inside the sandbox:",
    "",
    fence(vfsScript, "javascript"),
    "",
    "## Tool-call comparison",
    "",
    `Task: ${TOOL_CALL_TASK}`,
    "",
    "A typical shell-tool flow takes several dependent calls. The GocciaScript flow handles the same task in one sandboxed call:",
    "",
    fence(gocciaFlow.steps[0]?.call ?? "", "js"),
    "",
    "Result:",
    "",
    fence(gocciaFlow.steps[0]?.result ?? "", "json"),
    "",
    "## Sandbox preview",
    "",
    "The interactive page lets you edit a script and JSON globals, execute the runtime, and inspect the host result.",
  ].join("\n");
}

export async function createSiteMarkdown(
  segments: readonly string[] | undefined,
  searchParams = new URLSearchParams(),
): Promise<string | null> {
  const route = resolveMarkdownRoute(segments);
  if (!route) return null;

  switch (route.kind) {
    case "home":
      return homeMarkdown();
    case "docs":
      return docsMarkdown(route.id);
    case "installation":
      return installationMarkdown();
    case "compatibility": {
      const data = await loadTest262DashboardData();
      return renderCompatibilityMarkdown(data);
    }
    case "performance": {
      const data = await loadPerformanceDashboardData();
      return renderPerformanceMarkdown(data);
    }
    case "playground":
      return playgroundMarkdown(searchParams);
    case "sandbox":
      return sandboxMarkdown();
  }
}
