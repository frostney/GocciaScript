/** The home page's heading and the sentence under it. The heading and the share
 *  image set "Script" in italics between the two parts. */
export const HOME_TITLE_PARTS = {
  before: "A configurable",
  after: "engine to embed",
} as const;
export const HOME_TITLE = `${HOME_TITLE_PARTS.before} JavaScript ${HOME_TITLE_PARTS.after}`;
export const HOME_INTRO =
  "Add your own functions and modules, choose the language features, and set what a script can reach.";

/** What GocciaScript is, for a reader that sees only this. */
export const GOCCIASCRIPT_SUMMARY =
  "GocciaScript is a configurable JavaScript engine to embed. The host adds functions and modules of its own, chooses the language features, and sets what a script can reach and its time and memory limits. It runs from the command line, as WebAssembly, and inside native applications. The sandbox mode of GocciaRunner, made for code that AI agents write, is an example of a host, and GocciaScript is the engine behind Shotcup's hosted sandboxes (shotcup.dev).";

export const GOCCIASCRIPT_META_DESCRIPTION = `${HOME_TITLE}. ${HOME_INTRO}`;

export type Fact = { topic: string; text: string; docs: string };

/** What a reader is most likely to get wrong, each with the page that has the
 *  details. */
export const FACTS: readonly Fact[] = [
  {
    topic: "Language",
    text: "Core ECMAScript, tested with test262 in strict and in non-strict mode. Older forms such as var, function declarations, ==, while and traditional for loops are off by default, and each has a switch of its own. No setting installs eval.",
    docs: "/docs/language-tables",
  },
  {
    topic: "TypeScript and JSX",
    text: "It runs .js, .jsx, .ts, .tsx, .mjs and .mts files without a build step. Types are read and then ignored, as the TC39 Type Annotations proposal describes; --strict-types checks supported ones while the script runs. It does not replace tsc.",
    docs: "/docs/type-annotations",
  },
  {
    topic: "Node.js and the web",
    text: "GocciaScript provides a Node.js or web API when it fits the project and no package can provide it, and leaves the rest to packages. It has node:async_hooks, fetch, URL and other web APIs, and its sandbox has a Node-compatible fs module over a virtual filesystem. The same rule covers CommonJS, which it does not load today.",
    docs: "/docs/module-resolution",
  },
  {
    topic: "Tests",
    text: 'GocciaTestRunner runs tests written with test and expect, as in Vitest and Jest. Importing vi from "vitest" gives a built-in version of it, whose missing members throw an error with their name. It is not yet a complete replacement for Vitest.',
    docs: "/docs/testing-api",
  },
  {
    topic: "Evidence",
    text: "Every change to the engine runs test262 and 40,000+ JavaScript tests, and compares results with Vitest and Bun on shared suites. The engine is fuzzed and run under memory checkers every night, and its garbage collector is tested under stress every week.",
    docs: "/docs/testing",
  },
  {
    topic: "Status",
    text: "It is in production, and pre-1.0: the host API and the command-line flags can change between releases, so pin a version.",
    docs: "/docs/questions",
  },
  {
    topic: "Compilers",
    text: "Free Pascal builds every binary, and a program that compiles the engine in needs it. A program in another language uses the shared library. Delphi support is planned for a later release.",
    docs: "/docs/embedding",
  },
];

export function buildHomeStructuredData(origin: string) {
  return {
    "@context": "https://schema.org",
    "@type": "SoftwareApplication",
    name: "GocciaScript",
    applicationCategory: "DeveloperApplication",
    description: GOCCIASCRIPT_META_DESCRIPTION,
    url: new URL("/", origin).toString(),
    codeRepository: "https://github.com/frostney/GocciaScript",
    license: "https://github.com/frostney/GocciaScript/blob/main/LICENSE",
    isAccessibleForFree: true,
  };
}
