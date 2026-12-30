// The words of the Examples page, shared by the page and its Markdown
// alternate. The page has the folders directly in `examples/`.

import { examplesOf, type ShownExample } from "./example-folders";
import { isAtLeast } from "./github";
import type { SandboxEngine } from "./sandbox-engine";

export const EXAMPLES_TITLE = "Examples";
const ABOUT_FOLDERS =
  "each is a folder that runs with GocciaScript 0.23.0 or later. The runner's own lines, such as the time a script took, are left out here.";
export const EXAMPLES_INTRO = `Programs to run and change in this page, or to take with you: ${ABOUT_FOLDERS}`;
/** For the page's Markdown, where nothing runs. */
export const EXAMPLES_INTRO_TO_READ = `Programs to take with you: ${ABOUT_FOLDERS}`;
export const EXAMPLES_DESCRIPTION =
  "Programs for GocciaScript with their source, commands and output: a linter that also formats, a bundler, a web server, a deterministic simulation.";
export const INSTALL_LINK = {
  href: "/installation",
  label: "Install GocciaScript",
};
export const SOURCE_LABEL = "The folder on GitHub";

/** For the page's Markdown. The page itself knows the visitor's system. */
export const onWindows = ({ runs }: ShownExample): string =>
  runs.some(({ meanwhile = [] }) =>
    meanwhile.some(({ command }) => command.startsWith("curl ")),
  )
    ? "On Windows, use these commands instead, and write `curl.exe` where the commands below have `curl`:"
    : "On Windows, use these commands instead:";

/** The order of the page. */
const ORDER = [
  "static-site-generator",
  "lint-and-format",
  "bundler",
  "web-server",
  "websocket-chat",
  "deterministic-simulation",
  "durable-refund",
  "sentinel",
  "rule-language",
  "node-module-resolver",
  "npm-imports",
];

const folders = examplesOf();
const missing = [...folders.keys()].filter((id) => !ORDER.includes(id));
if (missing.length > 0) {
  throw new Error(
    `src/lib/examples-page.ts has no place for ${missing.join(", ")}`,
  );
}

export const EXAMPLE_PROGRAMS: readonly ShownExample[] = ORDER.map((id) => {
  const example = folders.get(id);
  if (!example) throw new Error(`examples/ has no ${id}`);
  return example;
});

/** Why the page of `version`, the release it runs, only shows an example:
 *  undefined when it runs it. */
export function whyOnlyShown(
  { page }: ShownExample,
  version: string | undefined,
): string | undefined {
  const shown = "Below is what it prints on your machine.";
  if (!version)
    return `You can't run this example here, because the page has no engine that runs in a browser. ${shown}`;
  return page?.from && !isAtLeast(version, page.from)
    ? `You can run this example here once the page has GocciaScript ${page.from}. ${shown}`
    : undefined;
}

/** What of the language has its data in a file of its own. */
const USES_ICU = /\bIntl\.|\.toLocale|\.normalize\(/;

/** What a browser downloads from this site for the first run of an example. */
export function downloadOf(
  { files, runs }: Pick<ShownExample, "files" | "runs">,
  { bytes = 0, testBytes = 0, icuBytes = 0 }: SandboxEngine,
): number {
  const has = (program: string) =>
    runs.some(({ command }) => command.startsWith(`${program} `));
  return (
    (has("GocciaRunner") ? bytes : 0) +
    (has("GocciaTestRunner") ? testBytes : 0) +
    (files.some(({ text }) => USES_ICU.test(text)) ? icuBytes : 0)
  );
}
