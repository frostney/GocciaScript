// The words of the Examples page, shared by the page and its Markdown
// alternate. The page has the folders directly in `examples/`.

import { examplesOf, type ShownExample } from "./example-folders";

export const EXAMPLES_TITLE = "Examples";
export const EXAMPLES_INTRO =
  "Programs to copy and change. Each is a folder that runs with GocciaScript 0.23.0 or later. The runner's own lines, such as the time a script took, are left out here.";
export const EXAMPLES_DESCRIPTION =
  "Programs for GocciaScript, each with its source, its command and its output: a site generator with MDX, a linter that also formats, a bundler, a web server, a deterministic simulation and more.";
export const INSTALL_LINK = {
  href: "/installation",
  label: "Install GocciaScript",
};
export const SOURCE_LABEL = "The folder on GitHub";
export const SECOND_TERMINAL =
  "In a second terminal, in the same folder, while it runs:";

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
