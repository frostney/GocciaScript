// The words of the Examples page, shared by the page and its Markdown
// alternate. The page has the folders directly in `examples/`.

import { examplesOf, type ShownExample } from "./example-folders";
import { isAtLeast } from "./github";

export const EXAMPLES_TITLE = "Examples";
export const EXAMPLES_INTRO =
  "Programs to run and change in this page, or to take with you: each is a folder that runs with GocciaScript 0.23.0 or later. The runner's own lines, such as the time a script took, are left out here.";
export const EXAMPLES_DESCRIPTION =
  "Programs for GocciaScript, each with its source, its command and its output: a site generator, a web server, a WebSocket chat, durable steps and more.";
export const INSTALL_LINK = {
  href: "/installation",
  label: "Install GocciaScript",
};
export const SOURCE_LABEL = "The folder on GitHub";
export const FIRST_ON_MACHINE =
  "To run it on your machine, get the folder, then give the commands under its files:";
export const SECOND_TERMINAL =
  "In a second terminal, in the same folder, while it runs:";

/** For the page's Markdown. The page itself knows the visitor's system. */
export const ON_WINDOWS =
  "On Windows, where the `curl` of the commands below is `curl.exe` too:";

/** The order of the page. */
const ORDER = [
  "static-site-generator",
  "web-server",
  "websocket-chat",
  "node-module-resolver",
  "npm-imports",
  "durable-refund",
  "rule-language",
  "network-simulation",
  "sentinel",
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
export const whyOnlyShown = (
  { page }: ShownExample,
  version: string,
): string | undefined =>
  page?.from && !isAtLeast(version, page.from)
    ? `It runs in this page from GocciaScript ${page.from}, which is not out yet. This is what it prints on your machine.`
    : undefined;
