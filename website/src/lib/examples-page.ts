// The words of the Examples page, shared by the page and its Markdown
// alternate. The page has the folders directly in `examples/`.

import { examplesOf, type ShownExample } from "./example-folders";

export const EXAMPLES_TITLE = "Examples";
export const EXAMPLES_INTRO =
  "These are programs you can copy and change. Each one is a folder, and you need [GocciaScript 0.23.0 or later](/installation) to run it. The runner also prints how long a script took, which isn't shown here.";
export const EXAMPLES_DESCRIPTION =
  "You can copy these programs for GocciaScript with their source, commands and output, such as a linter that also formats, a bundler, a web server and a deterministic simulation.";
/** What an example is, and where its folder is. */
export const exampleText = ({ text, sourceUrl }: ShownExample) =>
  `${text} You can find [the folder on GitHub](${sourceUrl}).`;
export const SECOND_TERMINAL =
  "While it runs, use a second terminal in the same folder:";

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
