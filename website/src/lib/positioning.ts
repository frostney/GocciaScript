/** The home page's heading and the sentence under it. The heading and the share
 *  image set "Script" in italics between the two parts. */
export const HOME_TITLE_PARTS = {
  before: "A configurable",
  after: "engine to embed",
} as const;
export const HOME_TITLE = `${HOME_TITLE_PARTS.before} JavaScript ${HOME_TITLE_PARTS.after}`;
export const HOME_INTRO =
  "You decide which functions a script can call, which language features it gets, and which files and hosts it can use.";

/** What GocciaScript is, for a reader that sees only this. */
export const GOCCIASCRIPT_SUMMARY =
  "GocciaScript is a configurable JavaScript engine to embed in your own program. A Free Pascal program compiles it in, and a program in C or another language loads it as a shared library. You add your own functions and modules, choose the language features, and set what a script can reach, how long it can run and how much memory it can use. The engine also runs from the command line and as WebAssembly. `GocciaRunner` has a sandbox mode for code that AI agents write, which is one example of what you can build. GocciaScript is also the engine behind [Shotcup](https://shotcup.dev)'s hosted sandboxes.";

export const GOCCIASCRIPT_META_DESCRIPTION = `${HOME_TITLE}. ${HOME_INTRO}`;

export type Fact = { topic: string; text: string; docs: string };

/** What a reader is most likely to get wrong, each with the page that has the
 *  details. */
export const FACTS: readonly Fact[] = [
  {
    topic: "Language",
    text: "It supports core ECMAScript, tested with test262 in strict and in non-strict mode. Older forms such as `var`, `function`, `==`, `while` and traditional `for` loops are off by default, and you can turn each one on. No setting installs `eval`.",
    docs: "/docs/language-tables",
  },
  {
    topic: "TypeScript and JSX",
    text: "It runs `.js`, `.jsx`, `.ts`, `.tsx`, `.mjs` and `.mts` files without a build step. Types are read and then ignored, as the TC39 Type Annotations proposal describes. With `--strict-types`, the engine checks the types it supports while the script runs. It doesn't replace `tsc`.",
    docs: "/docs/type-annotations",
  },
  {
    topic: "Node.js and the web",
    text: "GocciaScript provides a Node.js or web API when it fits the project and no package can provide it, and leaves the rest to packages. It has `node:async_hooks`, `fetch`, `URL` and other web APIs, and its sandbox has a Node-compatible `fs` module over a virtual filesystem. That goes for CommonJS too, which it doesn't load today.",
    docs: "/docs/module-resolution",
  },
  {
    topic: "Tests",
    text: '`GocciaTestRunner` runs tests written with `test` and `expect`, as in Vitest and Jest. If you import `vi` from `"vitest"`, you get a built-in version. It isn\'t a complete replacement for Vitest yet, and a missing function throws an error that names it.',
    docs: "/docs/testing-api",
  },
  {
    topic: "Evidence",
    text: "test262 and more than 40,000 JavaScript tests run on every change to the engine. Some suites also run in Vitest and Bun, and the results have to agree. Every night the engine is fuzzed and run under memory checkers. Every week the tests run with a garbage collection every few kilobytes.",
    docs: "/docs/testing",
  },
  {
    topic: "Status",
    text: "It runs in production as the engine behind Shotcup, and it's still pre-1.0. The host API and the command-line options can still change between releases, so pin a version.",
    docs: "/docs/questions",
  },
  {
    topic: "Compilers",
    text: "Free Pascal builds every binary, and you need it to compile the engine into your program. A program in another language uses the shared library. Delphi support is planned for a later release.",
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
