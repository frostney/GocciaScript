// The words of the Snippets page, shared by the page and its Markdown
// alternate. The snippets are the folders of `examples/snippets/`.

import { examplesOf, type ShownExample } from "./example-folders";

export const SNIPPETS_TITLE = "Snippets";
export const SNIPPETS_INTRO =
  "Small programs to copy and change. Each is a folder that runs with GocciaScript 0.23.0 or later. The runner's own lines, such as the time a script took, are left out here.";
export const SNIPPETS_DESCRIPTION =
  "Small programs for GocciaScript, each with its source, its command and its output: a site generator, a web server, a WebSocket chat, durable steps and more.";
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
  "web-server",
  "websocket-chat",
  "node-module-resolver",
  "npm-imports",
  "durable-refund",
  "rule-language",
  "network-simulation",
  "sentinel",
];

const folders = examplesOf("snippets");
const missing = [...folders.keys()].filter((id) => !ORDER.includes(id));
if (missing.length > 0) {
  throw new Error(`src/lib/snippets.ts has no place for ${missing.join(", ")}`);
}

export const SNIPPETS: readonly ShownExample[] = ORDER.map((id) => {
  const snippet = folders.get(id);
  if (!snippet) throw new Error(`examples/snippets has no ${id}`);
  return snippet;
});
