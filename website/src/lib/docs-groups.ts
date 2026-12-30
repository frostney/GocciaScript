/** Where each page of the docs belongs: the groups of the menu, of `/docs` and
 *  of `llms.txt`, in the order a reader needs them. Every page has one place.
 *  `docs-groups.test.ts` fails for a page without one. */

/** A page, or with `section` a link to a part of a page that has its own entry
 *  elsewhere. */
export type DocsEntry = {
  /** The Markdown file, from the repository root. */
  path: string;
  /** What the reader finds there, in one line. */
  text: string;
  /** The name in the lists, where the page's own title does not serve. */
  title?: string;
  /** The id of a heading in the page. */
  section?: string;
  /** Files that belong to this page, because it lists them. */
  holds?: RegExp;
};

export type DocsGroup = {
  /** The id of the group on `/docs`. */
  id: string;
  title: string;
  text: string;
  entries: DocsEntry[];
};

export type DocsPart = { title: string; groups: DocsGroup[] };

const USE: DocsGroup[] = [
  {
    id: "start",
    title: "Start here",
    text: "Write a program, and learn what the engine is.",
    entries: [
      {
        path: "docs/tutorial.md",
        text: "From hello world to several files and async code, for people who know JavaScript.",
      },
      {
        path: "README.md",
        title: "What GocciaScript is",
        text: "The engine, its defaults, how to install it and a tour of the language.",
      },
      {
        path: "docs/installation.md",
        text: "What the install commands do, how to install from an archive, and which systems it runs on.",
      },
      {
        path: "docs/questions.md",
        text: "Short answers on compatibility, TypeScript, Node.js, the sandbox and production use.",
      },
    ],
  },
  {
    id: "embed",
    title: "Embed the engine",
    text: "Run scripts inside your application, and choose what they get.",
    entries: [
      {
        path: "docs/embedding.md",
        text: "Create an engine, add your own functions, set limits and handle errors, in Pascal.",
      },
      {
        path: "docs/raw-values.md",
        text: "Work on the engine's own values in Pascal: rooting, fast functions, shared bytes, closures.",
      },
      {
        path: "docs/several-engines.md",
        text: "More than one engine on a thread: calls between them, their limits, and what is refused.",
      },
      {
        path: "docs/sandbox-host.md",
        text: "Run untrusted programs over files in memory: fill them, limit the run, see what it changed.",
      },
      {
        path: "docs/running-in-steps.md",
        text: "Keep an engine in a host with a loop of its own: calls, timers in real time, waits you can end.",
      },
      {
        path: "docs/late-modules.md",
        text: "Supply modules when they arrive, such as from a network, and answer for names you did not list.",
      },
      {
        path: "docs/webassembly.md",
        text: "The engine as a WebAssembly module: how it gets files, network and locale data.",
      },
      {
        path: "docs/virtual-modules.md",
        text: "Give scripts modules that are not files.",
      },
      {
        path: "docs/host-environment.md",
        text: "Set the clock, the time zone and the random numbers a script sees.",
      },
      {
        path: "docs/bytecode-loading.md",
        text: "Compile scripts ahead of time, and load the result.",
      },
      {
        path: "docs/capability-audit.md",
        text: "Record what a script tried to reach, and what was allowed.",
      },
    ],
  },
  {
    id: "run",
    title: "Run scripts and sandboxes",
    text: "From the command line, with the limits you set.",
    entries: [
      {
        path: "docs/build-system.md",
        section: "compile-and-run",
        title: "Run a file",
        text: "With GocciaRunner, from a path or standard input.",
      },
      {
        path: "docs/build-system.md",
        section: "configuration-file-gocciajson",
        title: "goccia.json",
        text: "Every option as a setting in a file.",
      },
      {
        path: "docs/sandbox.md",
        text: "The sandbox: run a script on copies of its files, limit it, and see what it changed.",
      },
      {
        path: "docs/virtual-timers.md",
        text: "Give a script setTimeout: a wait of three days takes no real time.",
      },
      {
        path: "docs/permissions.md",
        text: "Which files, hosts, libraries and imports a script may reach.",
      },
      {
        path: "docs/module-resolution.md",
        text: "Which file an import finds, and how to use npm packages.",
      },
      {
        path: "docs/provider-imports.md",
        text: "Import packages straight from GitHub, pinned and verified.",
      },
      {
        path: "docs/errors.md",
        text: "Every error type, stack traces, timeouts and memory limits.",
      },
      {
        path: "docs/json-output.md",
        text: "The result of a run as JSON, for another program to read.",
      },
    ],
  },
  {
    id: "test",
    title: "Test your scripts",
    text: "With the test runner that comes with the engine.",
    entries: [
      {
        path: "docs/testing-api.md",
        text: "test, expect, mocks and fake timers, as in Vitest.",
      },
      {
        path: "docs/testing-custom-matchers.md",
        text: "Add your own checks to expect.",
      },
      {
        path: "docs/testing-context.md",
        text: "Give a test its fixtures, or skip it while it runs.",
      },
      {
        path: "docs/testing.md",
        section: "snapshot-testing",
        title: "Snapshot tests",
        text: "Compare a value with the one an earlier run saved.",
      },
      {
        path: "docs/testing.md",
        section: "gocciatestrunner-options",
        title: "Test runner options",
        text: "Choose files, run them side by side, and set time limits.",
      },
      {
        path: "docs/testing.md",
        section: "coverage",
        title: "Coverage",
        text: "See which lines and branches of your code ran.",
      },
    ],
  },
  {
    id: "language",
    title: "Look up the language",
    text: "What runs, what is off by default, and how to turn it on.",
    entries: [
      {
        path: "docs/language.md",
        text: "Every supported form, with examples and compatibility options.",
      },
      {
        path: "docs/language-tables.md",
        text: "The same at a glance: features, Web APIs and TC39 proposals.",
      },
      {
        path: "docs/type-annotations.md",
        text: "TypeScript syntax, and checking types while a script runs.",
      },
    ],
  },
  {
    id: "built-ins",
    title: "Look up a built-in",
    text: "The objects, functions and modules a script can use.",
    entries: [
      {
        path: "docs/built-ins.md",
        text: "The list of all of them, from Array to URL.",
      },
      {
        path: "docs/built-ins-fetch.md",
        text: "fetch, Response, AbortController and events.",
      },
      {
        path: "docs/built-ins-data-formats.md",
        text: "Read and write JSON, JSON5, YAML, TOML, CSV and TSV.",
      },
      {
        path: "docs/built-ins-temporal.md",
        text: "Dates, times, durations and time zones.",
      },
      {
        path: "docs/built-ins-intl.md",
        text: "Format numbers, dates and lists for a language and region.",
      },
      {
        path: "docs/built-ins-binary-data.md",
        text: "ArrayBuffer, DataView and typed arrays.",
      },
      { path: "docs/built-ins-file.md", text: "Blob and File." },
      {
        path: "docs/built-ins-sandbox-search.md",
        text: "Find files in a sandbox by name or content.",
      },
      {
        path: "docs/built-ins-async-context.md",
        text: "AsyncLocalStorage, for data that follows async code.",
      },
      {
        path: "docs/built-ins-ffi.md",
        text: "Call functions in a native library.",
      },
      {
        path: "docs/built-ins-ast.md",
        text: "Read source code as a syntax tree.",
      },
    ],
  },
];

const WORK: DocsGroup[] = [
  {
    id: "contribute",
    title: "Contribute",
    text: "Build it, change it and send the change.",
    entries: [
      {
        path: "docs/contributing/workflow.md",
        text: "From setup to what follows a merge.",
      },
      {
        path: "docs/build-system.md",
        text: "Build commands, options of every program, and CI.",
      },
      {
        path: "docs/contributing/code-style.md",
        text: "How the Pascal code is written.",
      },
      {
        path: "docs/core-patterns.md",
        text: "Conventions that come back throughout the engine.",
      },
      {
        path: "docs/adding-built-in-types.md",
        text: "The steps to add one, native or in JavaScript.",
      },
      {
        path: "docs/contributing/cli-conventions.md",
        text: "Arguments, streams and exit codes of the programs.",
      },
      {
        path: "docs/contributing/library-interface.md",
        text: "Change the C interface, its header and its numbers.",
      },
      {
        path: "docs/contributing/tooling.md",
        text: "Formatting, compiler traps, fuzzing and memory checks.",
      },
      {
        path: "docs/contributing/memory-caps.md",
        text: "Keep a heavy run from taking a shared machine down.",
      },
      {
        path: "docs/webassembly.md",
        section: "publishing-the-npm-package",
        title: "Publish the npm package",
        text: "How a release of the engine becomes one on npm.",
      },
      {
        path: "docs/contributing/temp-directories.md",
        text: "Where the benchmark drivers put files, and how to clean up.",
      },
    ],
  },
  {
    id: "test-and-measure",
    title: "Test and measure the engine",
    text: "The test suites, and how speed is measured.",
    entries: [
      {
        path: "docs/testing.md",
        text: "How the tests are organised, written and run.",
      },
      {
        path: "docs/test262.md",
        text: "How the official JavaScript suite is run and counted.",
      },
      {
        path: "docs/differential-testing.md",
        text: "The same tests in GocciaScript, Vitest and Bun.",
      },
      {
        path: "docs/es-toolkit-validation.md",
        text: "Checks with a library from npm.",
      },
      {
        path: "docs/benchmarks.md",
        text: "Run, write and compare benchmarks.",
      },
      {
        path: "docs/profiling.md",
        text: "See which instructions and functions take the time.",
      },
      {
        path: "docs/code-placement.md",
        text: "Tell a real speed change from where the code and its stack sit.",
      },
    ],
  },
  {
    id: "internals",
    title: "How the engine works",
    text: "Its parts, from source text to machine code.",
    entries: [
      {
        path: "docs/architecture.md",
        text: "The path of a script through the parts. Read this first.",
      },
      {
        path: "docs/engine/README.md",
        text: "What the engine covers, its limits and its working rules.",
      },
      {
        path: "docs/engine/design.md",
        text: "Values, heap, bytecode and interpreter in short.",
      },
      {
        path: "docs/bytecode-vm.md",
        text: "The compiler, the instructions, the interpreter and the JIT.",
      },
      {
        path: "docs/value-system.md",
        text: "How values, objects and property access are stored.",
      },
      {
        path: "docs/garbage-collector.md",
        text: "How memory is freed, and what Pascal code must do for it.",
      },
      {
        path: "docs/heap-snapshots.md",
        text: "Write a value out, and restore it in a new engine.",
      },
      {
        path: "docs/contributing/win32-safeseh.md",
        text: "Exception handling in the 32-bit Windows build.",
      },
    ],
  },
  {
    id: "decisions",
    title: "Decisions and investigations",
    text: "Why the engine is built this way. Each is a record of its day.",
    entries: [
      {
        path: "docs/adr/README.md",
        holds: /^docs\/adr\/\d{4,}-/,
        text: "Every design decision (ADR), with its reasons.",
      },
      {
        path: "docs/spikes/heap-snapshot-prototype.md",
        text: "Saving a paused run and restoring it in another process.",
      },
      {
        path: "docs/spikes/call-argument-overhead.md",
        text: "What passing arguments to a call costs.",
      },
      {
        path: "docs/spikes/lexer-performance-simplification.md",
        text: "A smaller and faster lexer.",
      },
      {
        path: "docs/spikes/parser-binary-expression-performance.md",
        text: "Less work per operator in the parser.",
      },
      {
        path: "docs/spikes/parser-hot-dispatch-performance.md",
        text: "Less work per token in the parser.",
      },
      {
        path: "docs/spikes/parser-paren-group-relexing.md",
        text: "Reading a group in parentheses only once.",
      },
      {
        path: "docs/spikes/fpc-dispatch-performance.md",
        text: "What a virtual or interface call costs in FreePascal.",
      },
      {
        path: "docs/spikes/fpc-generics-performance.md",
        text: "What generics cost in FreePascal.",
      },
      {
        path: "docs/spikes/fpc-hashmap-performance.md",
        text: "Hash maps for a language runtime, compared.",
      },
      {
        path: "docs/spikes/fpc-string-performance.md",
        text: "How FreePascal's strings perform.",
      },
    ],
  },
];

export const DOCS_PARTS: DocsPart[] = [
  { title: "Using GocciaScript", groups: USE },
  { title: "Working on GocciaScript", groups: WORK },
];

const pagesOf = (part: DocsPart) =>
  part.groups.flatMap(({ entries }) =>
    entries.filter(({ section }) => section === undefined),
  );

const FILE = "website/src/lib/docs-groups.ts";

const noPlace = (path: string) =>
  `${path} is in no group, so no reader would find it: add { path: "${path}", text: "…" } to the group in ${FILE} whose title says what its reader wants to do`;

/** What is wrong with the groups for the files that are published. */
export function docsGroupProblems(
  paths: readonly string[],
  parts: readonly DocsPart[] = DOCS_PARTS,
): string[] {
  const problems: string[] = [];
  const listed = parts.flatMap(pagesOf);
  for (const { path, section } of parts.flatMap(({ groups }) =>
    groups.flatMap(({ entries }) => entries),
  )) {
    if (!paths.includes(path)) {
      problems.push(
        `${path} is in the groups but not published: remove its entry${section ? ` for #${section}` : ""} from ${FILE}, or correct its path`,
      );
    }
  }
  for (const path of paths) {
    const places = listed.filter((entry) => entry.path === path).length;
    const held = listed.some(({ holds }) => holds?.test(path));
    if (places + (held ? 1 : 0) === 0) {
      problems.push(noPlace(path));
    } else if (places + (held ? 1 : 0) > 1) {
      problems.push(
        `${path} is in more than one place: keep one entry in ${FILE}; a link to a part of it has a \`section\``,
      );
    }
  }
  return problems;
}

/** The published files of each part, in the order of the lists. */
export function docsOrder(
  paths: readonly string[],
  parts: readonly DocsPart[] = DOCS_PARTS,
): string[][] {
  return parts.map((part) =>
    pagesOf(part).flatMap(({ path, holds }) => [
      path,
      ...(holds ? paths.filter((held) => holds.test(held)).sort() : []),
    ]),
  );
}

/** The group and entry a file belongs to. */
export function docsPlace(path: string): {
  group: DocsGroup;
  entry: DocsEntry;
} {
  for (const { groups } of DOCS_PARTS) {
    for (const group of groups) {
      for (const entry of group.entries) {
        if (entry.section !== undefined) continue;
        if (entry.path === path || entry.holds?.test(path))
          return { group, entry };
      }
    }
  }
  throw new Error(noPlace(path));
}
