import { type CheckResult, loadCheckResults } from "@/lib/check-runs";
import {
  compatibilityMore,
  compatibilityReading,
  modesReading,
} from "@/lib/compatibility-text";
import { compatibilityFigures } from "@/lib/compatibility-view";
import { resolveRepositoryLinks } from "@/lib/docs-links";
import { docsList } from "@/lib/docs-list";
import { withoutSearchWords } from "@/lib/docs-search-words";
import {
  DOCS_DESCRIPTION,
  DOCS_TITLE,
  docsPageDescription,
  docsPageTitle,
  docsSource,
} from "@/lib/docs-source";
import type { Run } from "@/lib/example-folders";
import { outputText, SECOND_TERMINAL } from "@/lib/example-text";
import { EXAMPLES, type Example } from "@/lib/examples";
import {
  EXAMPLE_PROGRAMS,
  EXAMPLES_DESCRIPTION,
  EXAMPLES_INTRO_TO_READ,
  EXAMPLES_TITLE,
  exampleText,
  onWindows,
} from "@/lib/examples-page";
import type { ReleaseInfo } from "@/lib/github";
import {
  CONTROLS,
  CONTROLS_TEXT,
  CONTROLS_TITLE,
  type CodeSample,
  choiceCommand,
  EMBED,
  EVIDENCE_TITLE,
  EXAMPLE,
  HOSTS,
  INSTALLS,
  OTHER_WAYS_TEXT,
  OTHER_WAYS_TITLE,
  samplesOf,
  TRY,
  USE_GROUPS,
  USES_TEXT,
  USES_TITLE,
} from "@/lib/home";
import { type Figure, homeFigures } from "@/lib/home-figures";
import { INSTALL_WAYS, NPM_INSTALL } from "@/lib/install-commands";
import {
  DOWNLOADS,
  downloads,
  FIRST_RUN,
  INSTALLATION_DESCRIPTION,
  INSTALLATION_INTRO,
  INSTALLATION_TITLE,
  installWays,
  PIN,
  SOURCE,
  WASM,
} from "@/lib/installation";
import { latestRelease } from "@/lib/latest-release";
import { fetchNpmVersion } from "@/lib/npm";
import { PERFORMANCE_SUITE_LABELS } from "@/lib/performance-engines";
import {
  HOW_MEASURED,
  HOW_TO_READ,
  performanceClaim,
  performanceFigures,
  performanceMore,
  whatIsShown,
  workloadsReading,
} from "@/lib/performance-text";
import {
  loadPerformanceView,
  type PerformanceView,
  selectedCpu,
} from "@/lib/performance-view";
import { PLAYGROUND_DESCRIPTION, PLAYGROUND_TEXT } from "@/lib/playground-text";
import { HOME_INTRO, HOME_TITLE } from "@/lib/positioning";
import { linkServedLogo } from "@/lib/readme-logo";
import {
  newsText,
  notesText,
  OTHER_INSTALLS,
  releaseText,
  statusText,
} from "@/lib/release-text";
import {
  ABOUT_TEST262,
  CHECKS_MORE,
  CHECKS_TITLE,
  checkState,
  checksSummary,
  checkText,
  conformanceClaim,
  conformanceRun,
  performanceRun,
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
  HOSTS_TEXT,
  HOSTS_TITLE,
  LIMITS,
  LIMITS_ALWAYS,
  LIMITS_MORE,
  LIMITS_TITLE,
  ONE_CALL,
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
  AGENT_TEXT,
  AGENT_TITLE,
  CROSSING_TEXT,
  CROSSING_TITLE,
  DIFFERENCES,
  DIFFERENCES_TEXT,
  DIFFERENCES_TITLE,
  EXTEND_STEPS,
  EXTEND_TEXT,
  EXTEND_TITLE,
  FRAMEWORKS,
  hostText,
  type ModuleSizes,
  moduleSizes,
  moduleText,
  NEEDS,
  NEEDS_MORE,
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
  FIRST_RUN as WASM_FIRST_RUN,
  HOSTS as WASM_HOSTS,
  HOSTS_TEXT as WASM_HOSTS_TEXT,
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
  | { kind: "examples" }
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

export function fence(code: string, language = ""): string {
  // Longer than any fence in the code, such as a Markdown file's.
  const inside = code.match(/`{3,}/g) ?? [];
  const mark = "`".repeat(Math.max(2, ...inside.map((run) => run.length)) + 1);
  return [`${mark}${language}`, code.trimEnd(), mark].join("\n");
}

function list(items: string[]): string {
  return items.map((item) => `- ${item}`).join("\n");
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
  if (section === "examples") return { kind: "examples" };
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
    return linkServedLogo(
      resolveRepositoryLinks(withoutSearchWords(markdown), page),
      page.path,
    );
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
    latestRelease(),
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
}: Pick<CodeSample, "code" | "language" | "output">): string[] {
  const lines = [fence(code, language === "bash" ? "sh" : language)];
  if (output) {
    lines.push("", fence(output.map(({ text }) => text).join("\n"), "text"));
  }
  return lines;
}

const link = ({ href, label }: { href: string; label: string }) =>
  `[${label}](${href})`;

/** The options that set something, as code. */
const optionsOf = ({ flags }: { flags: readonly string[] }) =>
  flags.map((flag) => `\`${flag}\``).join(", ");

/** The latest release, as `LatestRelease` shows it. */
const releaseLines = (release: ReleaseInfo | null, more = ""): string[] => [
  ...(release ? [`${releaseText(release)}.`, ""] : []),
  ...[newsText(release), statusText(release)].flatMap((text) =>
    text ? [text, ""] : [],
  ),
  [notesText(release), more].filter(Boolean).join(" "),
  "",
];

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
    "## Install",
    "",
    ...Object.values(INSTALL_WAYS).flatMap((way) => [
      `${way.label}:`,
      "",
      ...sampleLines(way),
      "",
    ]),
    INSTALLS,
    "",
    ...releaseLines(release, OTHER_INSTALLS),
    `## ${EXAMPLE.title}`,
    "",
    ...EXAMPLE.languages.flatMap(({ label, text }, language) => [
      `### ${label}`,
      "",
      text,
      "",
      ...EXAMPLE.steps.flatMap((step, index) => [
        `${index + 1}. ${step.title}`,
        "",
        ...sampleLines(samplesOf(step)[language]),
        "",
      ]),
    ]),
    `### ${OTHER_WAYS_TITLE}`,
    "",
    OTHER_WAYS_TEXT,
    "",
    ...HOSTS.flatMap((host) => [
      `${host.label}:`,
      "",
      ...sampleLines(host),
      "",
    ]),
    `## ${CONTROLS_TITLE}`,
    "",
    CONTROLS_TEXT,
    "",
    ...CONTROLS.flatMap((control) => [
      `**${control.label}** (${optionsOf(control)}): ${control.text} ${control.more}`,
      "",
      fence(`// ${control.script}\n${control.code}`, "ts"),
      "",
      ...control.choices.flatMap((choice) => [
        `${choice.label}:`,
        "",
        ...(choice.file
          ? [fence(`// ${choice.file.name}\n${choice.file.code}`, "ts"), ""]
          : []),
        fence(
          `$ ${choiceCommand(control, choice)}\n${choice.output.text}`,
          "text",
        ),
        "",
      ]),
    ]),
    `## ${USES_TITLE}`,
    "",
    USES_TEXT,
    "",
    ...USE_GROUPS.flatMap((group) => [
      `### ${group.title}`,
      "",
      group.text,
      "",
      list(group.uses.map(({ title, text }) => `**${title}**: ${text}`)),
      "",
    ]),
    `## ${EVIDENCE_TITLE}`,
    "",
    list(figures.map((figure) => `**${figure.value}** ${figure.text}`)),
  ].join("\n");
}

export function renderInstallationMarkdown(
  release: ReleaseInfo | null,
): string {
  const samples = (all: readonly CodeSample[]) =>
    all.flatMap((sample) => [
      // The name of a file, or of a system.
      `${/\.\w+$/.test(sample.label) ? `\`${sample.label}\`` : sample.label}:`,
      "",
      ...sampleLines(sample),
      "",
    ]);
  return [
    frontmatter("Installation - GocciaScript", INSTALLATION_DESCRIPTION),
    "",
    `# ${INSTALLATION_TITLE}`,
    "",
    INSTALLATION_INTRO,
    "",
    ...releaseLines(release),
    ...installWays(release).flatMap((way) => [
      `**${way.label}.** ${way.text}`,
      "",
      ...sampleLines(way),
      "",
    ]),
    `## ${FIRST_RUN.title}`,
    "",
    list(FIRST_RUN.programs.map(({ name, text }) => `\`${name}\` ${text}`)),
    "",
    ...samples([FIRST_RUN.sample]),
    FIRST_RUN.more,
    "",
    `## ${PIN.title}`,
    "",
    PIN.text,
    "",
    ...samples(PIN.samples(release)),
    `## ${DOWNLOADS.title}`,
    "",
    DOWNLOADS.text,
    "",
    list(
      downloads(release).map(
        ({ system, text, builds }) =>
          `**${system}:** ${builds
            .map(({ label, url, size }) => `[${label}](${url}) (${size})`)
            .join(", ")}. ${text}`,
      ),
    ),
    "",
    `## ${WASM.title}`,
    "",
    WASM.text,
    "",
    ...samples(WASM.samples(release)),
    WASM.npm,
    "",
    fence(NPM_INSTALL, "sh"),
    "",
    `## ${SOURCE.title}`,
    "",
    SOURCE.text,
    "",
    ...samples(SOURCE.samples),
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
      "The latest test262 result of GocciaScript, area by area, from the same data as the Compatibility page.",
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
    "## How it is counted",
    "",
    TEST262_COUNT_NOTE,
    "",
    ...(latest ? [modesReading(latest), ""] : []),
    compatibilityMore(
      latest || null,
      data.source.workflowUrl,
      "[the page with charts](/compatibility)",
    ),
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
        return [`## ${label}`, "", "There's no complete result yet.", ""];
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
    `${performanceMore(view.suites.awfy?.latest.runUrl ?? null)} [The page itself](/performance) has charts.`,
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
    conformanceRun(run),
    "",
    `## ${performanceClaim(performance)}`,
    "",
    performanceRun(awfy),
    "",
    `## ${CHECKS_TITLE}`,
    "",
    ...(summaryOfChecks ? [summaryOfChecks, ""] : []),
    list(
      checks.map(
        (check) =>
          `**${check.when}.** ${checkState(check)}. ${checkText(check)}`,
      ),
    ),
    "",
    CHECKS_MORE,
  ].join("\n");
}

function playgroundMarkdown(searchParams: URLSearchParams): string {
  const requested = searchParams.get("example");
  const example = pickExample(requested, "coffee-typed");

  return [
    frontmatter("Playground - GocciaScript", PLAYGROUND_DESCRIPTION),
    "",
    "# Playground",
    "",
    ...PLAYGROUND_TEXT.flatMap((text) => [text, ""]),
    "## Examples",
    "",
    list(
      EXAMPLES.map(
        (item) => `**${item.label}** (\`${item.id}\`): ${item.desc}`,
      ),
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
    ...[...one.files, ...(one.program ? [one.program] : [])].flatMap(
      ({ name, language, text }) => [
        `\`${name}\`:`,
        "",
        fence(text.trimEnd(), language),
        "",
      ],
    ),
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
      `### ${limit.label}: ${optionsOf(limit)}`,
      "",
      limit.text,
      "",
      ...sample(limit),
    ]),
    LIMITS_MORE,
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
    `## ${ONE_CALL.title}`,
    "",
    ONE_CALL.text,
    "",
    list(ONE_CALL.figures.map(({ value, text }) => `**${value}** ${text}`)),
    "",
    `## ${ADD_TITLE}`,
    "",
    list(ADD.map((item) => `**${item.title}.** ${item.text}`)),
  ].join("\n");
}

/** A command of an example, and what it printed. */
function runLines({ command, output, meanwhile }: Run): string[] {
  return [
    fence(command, "sh"),
    "",
    ...(output.length > 0
      ? [fence(output.map(outputText).join("\n"), "text"), ""]
      : []),
    ...(meanwhile ? [SECOND_TERMINAL, "", ...meanwhile.flatMap(runLines)] : []),
  ];
}

function examplesMarkdown(): string {
  return [
    frontmatter("Examples - GocciaScript", EXAMPLES_DESCRIPTION),
    "",
    `# ${EXAMPLES_TITLE}`,
    "",
    EXAMPLES_INTRO_TO_READ,
    "",
    ...EXAMPLE_PROGRAMS.flatMap((example) => [
      `## ${example.title}`,
      "",
      exampleText(example),
      "",
      fence(example.get, "sh"),
      "",
      onWindows(example),
      "",
      fence(example.getOnWindows, "powershell"),
      "",
      ...example.runs.flatMap(runLines),
      ...example.files.flatMap(({ name, text }) => [
        `\`${name}\`:`,
        "",
        fence(text, name.split(".").at(-1)),
        "",
      ]),
    ]),
  ].join("\n");
}

export function renderWebAssemblyMarkdown(
  release: ReleaseInfo | null,
  npmVersion: string | null,
  sizes: ModuleSizes | null,
): string {
  const paragraphs = (texts: readonly string[]) =>
    texts.flatMap((text) => [text, ""]);
  return [
    frontmatter("WebAssembly - GocciaScript", WASM_DESCRIPTION),
    "",
    `# ${WASM_TITLE}`,
    "",
    WASM_INTRO,
    "",
    fence(NPM_INSTALL, "sh"),
    "",
    ...(npmVersion ? [npmVersionText(npmVersion), ""] : []),
    moduleText(release),
    "",
    ...runSampleLines(WASM_FIRST_RUN, packageCall),
    `## ${EXTEND_TITLE}`,
    "",
    EXTEND_TEXT,
    "",
    ...EXTEND_STEPS.flatMap(({ step, sample }, index) => [
      `${index + 1}. ${step}`,
      "",
      ...sampleLines(sample),
      "",
    ]),
    `### ${CROSSING_TITLE}`,
    "",
    ...paragraphs(CROSSING_TEXT),
    `## ${WASM_HOSTS_TITLE}`,
    "",
    WASM_HOSTS_TEXT,
    "",
    ...WASM_HOSTS.flatMap((host) => [
      `### ${host.label}`,
      "",
      ...paragraphs(hostText(host, release)),
      ...sampleLines(host),
      "",
    ]),
    `## ${NEEDS_TITLE}`,
    "",
    NEEDS_MORE,
    "",
    ...NEEDS.flatMap((need) => [
      `### ${need.label}: ${optionsOf(need)}`,
      "",
      need.text,
      "",
      ...runSampleLines(need, packageCall),
    ]),
    ...(sizes
      ? [
          `## ${SIZE_TITLE}`,
          "",
          sizeText(sizes),
          "",
          list(
            sizeFigures(sizes).map(({ value, text }) => `**${value}** ${text}`),
          ),
          "",
        ]
      : []),
    `## ${AGENT_TITLE}`,
    "",
    ...paragraphs(AGENT_TEXT),
    ...FRAMEWORKS.flatMap((framework) => [
      `### ${framework.label}`,
      "",
      ...paragraphs(framework.text),
      ...framework.steps.flatMap((step) => [
        `${step.title.includes(".") ? `\`${step.title}\`` : step.title}:`,
        "",
        ...sampleLines(step),
        "",
      ]),
    ]),
    `## ${SESSION_TITLE}`,
    "",
    SESSION_TEXT,
    "",
    ...SESSION.flatMap((turn) => [
      `**${turn.label}** (${optionsOf(turn)}): ${turn.text}`,
      "",
      ...sampleLines(turn),
      "",
    ]),
    `## ${DIFFERENCES_TITLE}`,
    "",
    DIFFERENCES_TEXT,
    "",
    list(DIFFERENCES.map(({ title, text }) => `**${title}.** ${text}`)),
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
      return renderInstallationMarkdown(await latestRelease());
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
    case "examples":
      return examplesMarkdown();
    case "webassembly": {
      // Loads on a server only, and this file is tested without one.
      const { getVendorManifest } = await import(
        "@/lib/vendor-manifest-server"
      );
      const [release, npmVersion] = await Promise.all([
        latestRelease(),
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
