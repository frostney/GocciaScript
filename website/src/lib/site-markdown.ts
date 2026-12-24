import { type CheckResult, loadCheckResults } from "@/lib/check-runs";
import {
  compatibilityReading,
  modesReading,
  NOT_COVERED,
  NOT_COVERED_TITLE,
} from "@/lib/compatibility-text";
import { compatibilityFigures } from "@/lib/compatibility-view";
import { resolveRepositoryLinks } from "@/lib/docs-links";
import {
  DOCS_DESCRIPTION,
  DOCS_TITLE,
  docsPageDescription,
  docsPageTitle,
  docsParts,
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
  FPC_TOOLCHAIN_INSTALL_URL,
  HOMEBREW_INSTALL_COMMAND,
  QUICK_INSTALL_COMMANDS,
  SOURCE_BUILD_COMMANDS,
  SOURCE_BUILD_COMMANDS_WINDOWS,
} from "@/lib/install-commands";
import {
  BUILTINS,
  FEATURES,
  PROFILE_DISABLED_FEATURES,
} from "@/lib/landing-data";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import {
  HOW_MEASURED,
  HOW_TO_READ,
  performanceClaim,
  performanceFigures,
  whatIsShown,
  workloadsReading,
} from "@/lib/performance-text";
import {
  loadPerformanceView,
  type PerformanceView,
  selectedCpu,
} from "@/lib/performance-view";
import {
  ECMASCRIPT_SCOPE_ANSWER,
  GOCCIASCRIPT_SUMMARY,
  NATIVE_PLATFORM_DESCRIPTION,
  NODE_COMPATIBILITY_ANSWER,
  PRODUCTION_READY_ANSWER,
  PRODUCTION_READY_QUESTION,
  TYPE_ANNOTATIONS_ANSWER,
} from "@/lib/positioning";
import { linkServedLogo } from "@/lib/readme-logo";
import {
  ABOUT_TEST262,
  CHECKS_TITLE,
  checkState,
  checksSummary,
  conformanceClaim,
  conformanceDay,
  linkText,
  performanceRange,
  RESULT_UNREADABLE,
  RESULTS_READING,
  RESULTS_TITLE,
} from "@/lib/results-text";
import { SITE_DESCRIPTION } from "@/lib/site-url";
import type { Figures } from "@/lib/tables";
import {
  countShare,
  TEST262_COUNT_NOTE,
  test262CountText,
  test262SummaryCount,
} from "@/lib/test262-counts";
import {
  latestTest262Summary,
  loadTest262DashboardData,
  type Test262DashboardData,
  test262RunIncludesAnnexB,
} from "@/lib/test262-dashboard";
import { TOOL_CALL_FLOWS, TOOL_CALL_TASK } from "@/lib/tool-call-comparison";
import { dayAndTime } from "@/lib/utc-date";

export type MarkdownRoute =
  | { kind: "home" }
  | { kind: "docs-index" }
  | { kind: "docs"; id: string }
  | { kind: "installation" }
  | { kind: "compatibility" }
  | { kind: "performance" }
  | { kind: "results" }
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
  return docsSource.getPage([id]);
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
    if (path.length === 1) return { kind: "docs-index" };
    if (path.length === 2 && id && docPageForId(id)) {
      return { kind: "docs", id };
    }
    return null;
  }
  if (path.length !== 1) return null;
  if (section === "installation") return { kind: "installation" };
  if (section === "compatibility") return { kind: "compatibility" };
  if (section === "performance") return { kind: "performance" };
  if (section === "results") return { kind: "results" };
  if (section === "playground") return { kind: "playground" };
  if (section === "sandbox") return { kind: "sandbox" };
  return null;
}

/** `/docs`: every page of the docs in its group. */
export function renderDocsIndexMarkdown(): string {
  return [
    frontmatter(`${DOCS_TITLE} - GocciaScript`, DOCS_DESCRIPTION),
    "",
    `# ${DOCS_TITLE}`,
    "",
    DOCS_DESCRIPTION,
    "",
    ...docsParts().flatMap(({ title, groups }) => [
      `## ${title}`,
      "",
      ...groups.flatMap(({ title, text, links }) => [
        `### ${title}`,
        "",
        text,
        "",
        list(
          links.map(({ href, title, text }) => `[${title}](${href}): ${text}`),
        ),
        "",
      ]),
    ]),
  ].join("\n");
}

async function docsMarkdown(id: string): Promise<string | null> {
  const page = docPageForId(id);
  if (!page) return null;
  const markdown = await page.data.getText("processed");
  if (markdown) {
    return linkServedLogo(resolveRepositoryLinks(markdown, page), page.path);
  }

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
  const count = summary && test262SummaryCount(summary);
  const conformanceFigure = count
    ? `The latest published report${test262RunIncludesAnnexB(summary) ? "" : ", Annex B excluded,"} has ${test262CountText(count)} ${count.unit} passing; see results `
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
    "The recommended profile is policy, not the implementation ceiling. Every standard core form it disables has an explicit compatibility path. Dynamic source exposure is separate: the host removes `eval`, and no setting installs it, while `Function()` requires an explicit unsafe opt-in.",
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
    `This needs FreePascal 3.3.1 from [fpc-toolchain](${FPC_TOOLCHAIN_INSTALL_URL}). The version that package managers have cannot build the engine. The commands install it beside any other.`,
    "",
    "macOS and Linux:",
    "",
    fence(SOURCE_BUILD_COMMANDS, "sh"),
    "",
    "Windows PowerShell:",
    "",
    fence(SOURCE_BUILD_COMMANDS_WINDOWS, "powershell"),
    "",
    "After the build, point your `PATH` at `./build`.",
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

export function renderCompatibilityMarkdown(
  data: Test262DashboardData,
): string {
  const latest = latestTest262Summary(data) && data.latest;
  const [areas, lowest] = latest
    ? compatibilityFigures(data, latest, [], [], "")
    : [];
  return [
    frontmatter(
      "Compatibility - GocciaScript",
      "The latest test262 result of GocciaScript, area by area, and what it does not cover, from the same data as the Compatibility page.",
    ),
    "",
    `# ${conformanceClaim(latest?.summary ?? null)}`,
    "",
    ...(latest && areas && lowest
      ? [
          compatibilityReading(latest),
          "",
          ...figureTable(areas),
          ...(lowest.rows.length > 0 ? figureTable(lowest) : []),
          list([
            `Share of ${test262SummaryCount(latest.summary).unit} passing: ${countShare(test262SummaryCount(latest.summary))}`,
            `Runs passing: ${test262CountText({ passed: latest.summary.passed, total: latest.summary.totalRun })}`,
            `Failed runs: ${latest.summary.failed.toLocaleString("en-US")}`,
            `Timed-out runs: ${latest.summary.timeouts.toLocaleString("en-US")}`,
            `Runs with a wrapper infrastructure failure: ${latest.summary.wrapperInfraFailures.toLocaleString("en-US")}`,
            `Commit: \`${latest.shortSha}\``,
            `CI run: [#${latest.runNumber}](${latest.runUrl}), ${dayAndTime(latest.createdAt)}`,
          ]),
        ]
      : // The page shows the loader's diagnosis; carry the same one.
        [data.message ?? RESULT_UNREADABLE]),
    "",
    `## ${NOT_COVERED_TITLE}`,
    "",
    list(
      NOT_COVERED.map(
        ({ title, text, link }) =>
          `**${title}.** ${text} [${link.label}](${link.href})`,
      ),
    ),
    "",
    "## How it is counted",
    "",
    TEST262_COUNT_NOTE,
    "",
    ...(latest ? [modesReading(latest), ""] : []),
    "## Links",
    "",
    list([
      "[Compatibility page, with charts](/compatibility)",
      "[How test262 is run](/docs/test262)",
      ...(latest ? [`[The latest result as JSON](${latest.jsonUrl})`] : []),
      `[CI workflow](${GITHUB_REPO_URL}/actions/workflows/ci.yml)`,
    ]),
  ].join("\n");
}

function figureTable({ title, columns, rows }: Figures): string[] {
  const line = (cells: string[]) => `| ${cells.join(" | ")} |`;
  return [
    `### ${title}`,
    "",
    line(columns),
    line(columns.map((_, index) => (index === 0 ? "---" : "---:"))),
    ...rows.map(line),
    "",
  ];
}

export function renderPerformanceMarkdown(view: PerformanceView): string {
  const suites = Object.entries(PERFORMANCE_SUITE_LABELS).flatMap(
    ([key, label]) => {
      const suite = view.suites[key as keyof PerformanceView["suites"]];
      const cpu = suite && selectedCpu(suite, undefined);
      if (!suite || !cpu) {
        return [`## ${label}`, "", "There is no complete result yet.", ""];
      }
      // Every run on every CPU is in the JSON.
      const [cpus, workloads] = performanceFigures(
        suite,
        key as keyof PerformanceView["suites"],
        cpu,
      );
      return [
        `## ${label}`,
        "",
        whatIsShown(suite),
        "",
        ...figureTable(cpus),
        ...(suite.workloads.length > 0
          ? [...figureTable(workloads), workloadsReading(suite), ""]
          : []),
        `[CI run #${suite.latest.runNumber}](${suite.latest.runUrl}), commit \`${suite.latest.commit}\`.`,
        "",
      ];
    },
  );

  return [
    frontmatter(
      "Performance - GocciaScript",
      "How fast GocciaScript runs next to QuickJS, Node.js and JavaScriptCore, from the same data as the Performance page.",
    ),
    "",
    `# ${performanceClaim(view)}`,
    "",
    HOW_TO_READ,
    "",
    ...(view.status === "ready"
      ? suites
      : [
          // The page shows the loader's diagnosis; carry the same one.
          view.message ??
            "The current performance reports are temporarily unavailable.",
          "",
        ]),
    "## How it is measured",
    "",
    ...HOW_MEASURED.flatMap((text) => [text, ""]),
    "## Links",
    "",
    list([
      "[Performance page, with charts](/performance)",
      "[Method and commands](/docs/benchmarks)",
      "[Every run as JSON](/api/performance/dashboard)",
      `[CI workflow](${GITHUB_REPO_URL}/actions/workflows/ci.yml)`,
    ]),
  ].join("\n");
}

export function renderResultsMarkdown(
  test262: Test262DashboardData,
  performance: PerformanceView,
  checks: CheckResult[],
): string {
  const summary = latestTest262Summary(test262);
  const run = summary && test262.latest;
  const { awfy } = performance.suites;
  const summaryOfChecks = checksSummary(checks);
  return [
    frontmatter(
      "Results - GocciaScript",
      "What GocciaScript is tested on and how the latest runs went, from the same data as the Results page.",
    ),
    "",
    `# ${RESULTS_TITLE}`,
    "",
    RESULTS_READING,
    "",
    `## ${conformanceClaim(summary)}`,
    "",
    ABOUT_TEST262,
    "",
    run ? conformanceDay(run.createdAt) : RESULT_UNREADABLE,
    "",
    list([
      "[Results by area](/compatibility)",
      ...(run ? [`[Latest test262 run](${run.runUrl})`] : []),
    ]),
    "",
    `## ${performanceClaim(performance)}`,
    "",
    (awfy && performanceRange(awfy)) || RESULT_UNREADABLE,
    "",
    list([
      "[Every CPU, workload and engine](/performance)",
      ...(awfy ? [`[Latest benchmark run](${awfy.latest.runUrl})`] : []),
    ]),
    "",
    `## ${CHECKS_TITLE}`,
    "",
    ...(summaryOfChecks ? [summaryOfChecks, ""] : []),
    list(
      checks.map(
        (check) =>
          `**${check.when}.** ${checkState(check)}. ${check.what} [${linkText(check)}](${check.latest?.url ?? check.runsUrl})`,
      ),
    ),
    "",
    "[How GocciaScript is tested](/docs/testing)",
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
    case "docs-index":
      return renderDocsIndexMarkdown();
    case "docs":
      return docsMarkdown(route.id);
    case "installation":
      return installationMarkdown();
    case "compatibility": {
      const data = await loadTest262DashboardData();
      return renderCompatibilityMarkdown(data);
    }
    case "performance": {
      return renderPerformanceMarkdown(await loadPerformanceView());
    }
    case "results": {
      const [test262, performance, checks] = await Promise.all([
        loadTest262DashboardData(),
        loadPerformanceView(),
        loadCheckResults(),
      ]);
      return renderResultsMarkdown(test262, performance, checks);
    }
    case "playground":
      return playgroundMarkdown(searchParams);
    case "sandbox":
      return sandboxMarkdown();
  }
}
