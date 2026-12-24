import { type CheckResult, loadCheckResults } from "@/lib/check-runs";
import {
  compatibilityReading,
  modesReading,
  NOT_COVERED,
  NOT_COVERED_TITLE,
} from "@/lib/compatibility-text";
import { compatibilityFigures } from "@/lib/compatibility-view";
import { resolveRepositoryLinks } from "@/lib/docs-links";
import { docsList } from "@/lib/docs-list";
import {
  DOCS_DESCRIPTION,
  DOCS_TITLE,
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
  ALL_DOWNLOADS,
  CONTROLS,
  CONTROLS_LINK,
  CONTROLS_TITLE,
  type CodeSample,
  EMBED,
  EVIDENCE_TITLE,
  HOSTS,
  INSTALL_TITLE,
  installMethods,
  LANGUAGE,
  SANDBOX,
  TRY,
  versionText,
} from "@/lib/home";
import { type Figure, homeFigures } from "@/lib/home-figures";
import {
  FPC_TOOLCHAIN_INSTALL_URL,
  HOMEBREW_INSTALL_COMMAND,
  NPM_INSTALL,
  QUICK_INSTALL_COMMANDS,
  SOURCE_BUILD_COMMANDS,
  SOURCE_BUILD_COMMANDS_WINDOWS,
} from "@/lib/install-commands";
import { fetchNpmVersion } from "@/lib/npm";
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
import { HOME_INTRO, HOME_TITLE } from "@/lib/positioning";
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
import { outputLines, type RunOption, type RunSample } from "@/lib/run-sample";
import {
  ADD,
  ADD_TITLE,
  type CommandOption,
  commandLine,
  HOSTS_LINK,
  HOSTS_TEXT,
  HOSTS_TITLE,
  LIMITS,
  LIMITS_ALWAYS,
  LIMITS_LINK,
  LIMITS_TITLE,
  ONE_CALL,
  PACKAGE_LINK,
  PROGRAMS,
  SANDBOX_DESCRIPTION,
  SANDBOX_INTRO,
  SANDBOX_TITLE,
  TASK,
} from "@/lib/sandbox";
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
} from "@/lib/test262-dashboard";
import { dayAndTime } from "@/lib/utc-date";
import { packageModules } from "@/lib/vendor-manifest";
import {
  AGENT_LINK,
  AGENT_TITLE,
  DIFFERENCES,
  DIFFERENCES_LINK,
  DIFFERENCES_TITLE,
  FIRST_RUN,
  FRAMEWORKS,
  type ModuleSizes,
  moduleDownload,
  moduleSizes,
  NEEDS,
  NEEDS_LINK,
  NEEDS_TITLE,
  npmVersionText,
  packageCall,
  SESSION,
  SESSION_TEXT,
  SESSION_TITLE,
  SIZE_TITLE,
  sizeFigures,
  sizeText,
  WASM_DESCRIPTION,
  HOSTS as WASM_HOSTS,
  HOSTS_TITLE as WASM_HOSTS_TITLE,
  WASM_INTRO,
  WASM_TITLE,
} from "@/lib/webassembly";

export type MarkdownRoute =
  | { kind: "home" }
  | { kind: "docs-index" }
  | { kind: "docs"; id: string }
  | { kind: "installation" }
  | { kind: "compatibility" }
  | { kind: "performance" }
  | { kind: "results" }
  | { kind: "playground" }
  | { kind: "sandbox" }
  | { kind: "webassembly" };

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
  if (section === "webassembly") return { kind: "webassembly" };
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
    docsList(),
    "",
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
  const [release, test262, performance] = await Promise.all([
    fetchLatestRelease(),
    loadTest262DashboardData(),
    loadPerformanceView(),
  ]);
  return renderHomeMarkdown(
    release,
    homeFigures(latestTest262Summary(test262), performance.suites.awfy),
  );
}

/** A code sample, and what it printed. */
function sampleLines({
  code,
  language,
  output,
  link: more,
}: Pick<CodeSample, "code" | "language" | "output" | "link">): string[] {
  const lines = [fence(code, language === "bash" ? "sh" : language)];
  if (output) {
    lines.push("", fence(output.map(({ text }) => text).join("\n"), "text"));
  }
  if (more) lines.push("", link(more));
  return lines;
}

const link = ({ href, label }: { href: string; label: string }) =>
  `[${label}](${href})`;

export function renderHomeMarkdown(
  release: ReleaseInfo | null,
  figures: readonly Figure[],
): string {
  return [
    frontmatter("GocciaScript", SITE_DESCRIPTION),
    "",
    `# ${HOME_TITLE}`,
    "",
    HOME_INTRO,
    "",
    list([link(EMBED), link(TRY), "[Questions and answers](/docs/questions)"]),
    "",
    ...HOSTS.flatMap((host) => [
      `${host.label}:`,
      "",
      ...sampleLines(host),
      "",
    ]),
    `## ${SANDBOX.title}`,
    "",
    SANDBOX.text,
    "",
    ...sampleLines(SANDBOX.sample),
    "",
    `${SANDBOX.usedBy} ${link(SANDBOX.user)}.`,
    "",
    link(SANDBOX.link),
    "",
    `## ${CONTROLS_TITLE}`,
    "",
    ...CONTROLS.flatMap((control) => [
      `**${control.label}** (${control.flag}): ${control.text}`,
      "",
      ...sampleLines(control),
      "",
    ]),
    link(CONTROLS_LINK),
    "",
    `## ${EVIDENCE_TITLE}`,
    "",
    list(
      figures.map(
        (figure) => `**${figure.value}** ${figure.text}. ${link(figure.link)}`,
      ),
    ),
    "",
    `## ${LANGUAGE.title}`,
    "",
    LANGUAGE.text,
    "",
    link(LANGUAGE.link),
    "",
    `## ${INSTALL_TITLE}`,
    "",
    versionText(release),
    "",
    ...installMethods(release).flatMap((method) => [
      `**${method.label}.** ${method.text}`,
      "",
      ...sampleLines(method),
      "",
    ]),
    link(ALL_DOWNLOADS),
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
    "On macOS or Linux, install the latest release from the maintained `frostney/homebrew-tap`:",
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

/** A script with its files, and what each choice for it prints. */
function runSampleLines<Option extends RunOption>(
  one: RunSample<Option>,
  call: (sample: RunSample<Option>, option: Option) => string,
): string[] {
  return [
    ...one.files.flatMap(({ name, language, text }) => [
      `\`${name}\`:`,
      "",
      fence(text.trimEnd(), language),
      "",
    ]),
    ...one.options.flatMap((option) => [
      fence(
        [
          call(one, option),
          ...outputLines(option.output).map(({ text }) => text),
        ].join("\n"),
        "text",
      ),
      "",
    ]),
  ];
}

function sandboxMarkdown(): string {
  const sample = (one: RunSample<CommandOption>) =>
    runSampleLines(one, (...run) => `$ ${commandLine(...run)}`);
  return [
    frontmatter("Sandbox - GocciaScript", SANDBOX_DESCRIPTION),
    "",
    `# ${SANDBOX_TITLE}`,
    "",
    SANDBOX_INTRO,
    "",
    ...sample(TASK),
    "[Install](/installation)",
    "",
    `## ${LIMITS_TITLE}`,
    "",
    LIMITS_ALWAYS,
    "",
    ...LIMITS.flatMap((limit) => [
      `### ${limit.label}: \`${limit.flag}\``,
      "",
      limit.text,
      "",
      ...sample(limit),
    ]),
    link(LIMITS_LINK),
    "",
    `## ${HOSTS_TITLE}`,
    "",
    HOSTS_TEXT,
    "",
    ...PROGRAMS.flatMap((program) => [
      `${program.label}:`,
      "",
      ...sampleLines(program),
      "",
    ]),
    list([link(PACKAGE_LINK), link(HOSTS_LINK)]),
    "",
    `## ${ONE_CALL.title}`,
    "",
    ONE_CALL.text,
    "",
    list(ONE_CALL.figures.map(({ value, text }) => `**${value}** ${text}`)),
    "",
    link(ONE_CALL.link),
    "",
    `## ${ADD_TITLE}`,
    "",
    list(
      ADD.map((item) => `**${item.title}.** ${item.text} ${link(item.link)}`),
    ),
  ].join("\n");
}

export function renderWebAssemblyMarkdown(
  release: ReleaseInfo | null,
  npmVersion: string | null,
  sizes: ModuleSizes | null,
): string {
  const download = moduleDownload(release);
  return [
    frontmatter("WebAssembly - GocciaScript", WASM_DESCRIPTION),
    "",
    `# ${WASM_TITLE.before} ${WASM_TITLE.file} ${WASM_TITLE.after}`,
    "",
    WASM_INTRO,
    "",
    fence(NPM_INSTALL, "sh"),
    "",
    ...(npmVersion ? [npmVersionText(npmVersion), ""] : []),
    link(download),
    "",
    ...runSampleLines(FIRST_RUN, packageCall),
    `## ${AGENT_TITLE}`,
    "",
    ...FRAMEWORKS.flatMap((framework) => [
      `### ${framework.label}`,
      "",
      ...framework.text.flatMap((text) => [text, ""]),
      ...framework.steps.flatMap((step) => [
        `${step.title}:`,
        "",
        ...sampleLines(step),
        "",
      ]),
    ]),
    link(AGENT_LINK),
    "",
    `## ${SESSION_TITLE}`,
    "",
    SESSION_TEXT,
    "",
    ...SESSION.flatMap((turn) => [
      `**${turn.label}** (${turn.flag}): ${turn.text}`,
      "",
      ...sampleLines(turn),
      "",
    ]),
    `## ${SIZE_TITLE}`,
    "",
    ...(sizes ? [sizeText(sizes), ""] : []),
    list(sizeFigures(sizes).map(({ value, text }) => `**${value}** ${text}`)),
    "",
    `## ${WASM_HOSTS_TITLE}`,
    "",
    ...WASM_HOSTS.flatMap((host) => [
      `### ${host.label}`,
      "",
      `${host.versions} ${host.text}`,
      "",
      ...sampleLines(host),
      "",
    ]),
    `## ${NEEDS_TITLE}`,
    "",
    ...NEEDS.flatMap((need) => [
      `### ${need.label}: \`${need.flag}\``,
      "",
      need.text,
      "",
      ...runSampleLines(need, packageCall),
    ]),
    link(NEEDS_LINK),
    "",
    `## ${DIFFERENCES_TITLE}`,
    "",
    list(
      DIFFERENCES.map(
        (item) =>
          `**${item.title}.** ${item.text}${item.link ? ` ${link(item.link)}` : ""}`,
      ),
    ),
    "",
    link(DIFFERENCES_LINK),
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
    case "webassembly": {
      // Loads on a server only, and this file is tested without one.
      const { getVendorManifest } = await import(
        "@/lib/vendor-manifest-server"
      );
      const [release, npmVersion] = await Promise.all([
        fetchLatestRelease(),
        fetchNpmVersion(),
      ]);
      const vendored = packageModules(getVendorManifest());
      return renderWebAssemblyMarkdown(
        release,
        npmVersion,
        vendored && moduleSizes(vendored),
      );
    }
  }
}
