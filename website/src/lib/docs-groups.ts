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
    text: "Write your first program and get to know the engine.",
    entries: [
      {
        path: "docs/tutorial.md",
        text: "Go from hello world to several files and async code. It helps to know JavaScript already.",
      },
      {
        path: "README.md",
        title: "What GocciaScript is",
        text: "Get to know the engine and its defaults, install it and take a tour of the language.",
      },
      {
        path: "docs/installation.md",
        text: "See what the install commands do, how to install from an archive and which systems it runs on.",
      },
      {
        path: "docs/questions.md",
        text: "Get short answers on compatibility, TypeScript, Node.js, the sandbox and production use.",
      },
    ],
  },
  {
    id: "embed",
    title: "Embed the engine",
    text: "Run scripts inside your application and choose what they get.",
    entries: [
      {
        path: "docs/embedding.md",
        text: "Create an engine, add your own functions, set limits and handle errors, in Pascal.",
      },
      {
        path: "docs/raw-values.md",
        text: "Work directly on the engine's own values in Pascal, for speed or for what handles don't cover.",
      },
      {
        path: "docs/several-engines.md",
        text: "Use more than one engine on the same thread, such as one for each plug-in.",
      },
      {
        path: "docs/sandbox-host.md",
        text: "Run untrusted programs on files in memory, from your own program.",
      },
      {
        path: "docs/running-in-steps.md",
        text: "Keep an engine running inside a game loop, a server or a desktop app.",
      },
      {
        path: "docs/late-modules.md",
        text: "Supply modules that take time to load, such as from a network, or whose names you don't know in advance.",
      },
      {
        path: "docs/webassembly.md",
        text: "Run the engine as a WebAssembly module, and give it files, network and locale data.",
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
    id: "libgoccia",
    title: "Embed from C, Rust and C#",
    text: "Use the engine as a shared library, from C or a language that calls C.",
    entries: [
      {
        path: "docs/libgoccia-tutorial.md",
        text: "Go from the download to a first program in C, and see the same in Rust, C# and Nim.",
      },
      {
        path: "docs/libgoccia.md",
        text: "Manage values, threads, async calls and limits, and choose what a script can reach.",
      },
      {
        path: "docs/libgoccia-reference.md",
        text: "Look up any call of the library, what it takes and what it returns.",
      },
    ],
  },
  {
    id: "run",
    title: "Run scripts and sandboxes",
    text: "Run them from the command line, with the limits you set.",
    entries: [
      {
        path: "docs/build-system.md",
        section: "compile-and-run",
        title: "Run a file",
        text: "Run a script from a path or from standard input with `GocciaRunner`.",
      },
      {
        path: "docs/build-system.md",
        section: "configuration-file-gocciajson",
        title: "Configuration file",
        text: "Keep your script's settings in `goccia.json`, next to the script.",
      },
      {
        path: "docs/sandbox.md",
        text: "Run a script on copies of its files, limit it and see what it changed.",
      },
      {
        path: "docs/virtual-timers.md",
        text: "Give a script `setTimeout`. A wait of three days takes no real time.",
      },
      {
        path: "docs/permissions.md",
        text: "Choose which files, hosts, libraries and imports a script may reach.",
      },
      {
        path: "docs/module-resolution.md",
        text: "Find out which file an import loads and how to use npm packages.",
      },
      {
        path: "docs/provider-imports.md",
        text: "Import packages straight from GitHub, pinned and verified.",
      },
      {
        path: "docs/errors.md",
        text: "Look up error types, stack traces, timeouts and memory limits.",
      },
      {
        path: "docs/json-output.md",
        text: "Get the result of a run as JSON, so another program can read it.",
      },
    ],
  },
  {
    id: "test",
    title: "Test your scripts",
    text: "The engine comes with a test runner.",
    entries: [
      {
        path: "docs/testing-api.md",
        text: "Use `test`, `expect`, mocks and fake timers as in Vitest.",
      },
      {
        path: "docs/testing-custom-matchers.md",
        text: "Add your own checks to `expect`.",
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
    text: "See what runs, what is off by default and how to turn it on.",
    entries: [
      {
        path: "docs/language.md",
        text: "Look up every supported form, with examples and compatibility options.",
      },
      {
        path: "docs/language-tables.md",
        text: "See the features, Web APIs and TC39 proposals at a glance.",
      },
      {
        path: "docs/type-annotations.md",
        text: "Use TypeScript syntax, and check types while a script runs.",
      },
    ],
  },
  {
    id: "built-ins",
    title: "Look up a built-in",
    text: "These are the objects, functions and modules a script can use.",
    entries: [
      {
        path: "docs/built-ins.md",
        text: "Find all of them in one list, from `Array` to `URL`.",
      },
      {
        path: "docs/built-ins-fetch.md",
        text: "Make requests with `fetch`, stop them with `AbortController` and handle events.",
      },
      {
        path: "docs/built-ins-data-formats.md",
        text: "Read and write JSON, JSON5, YAML, TOML, CSV and TSV.",
      },
      {
        path: "docs/built-ins-temporal.md",
        text: "Work with dates, times, durations and time zones.",
      },
      {
        path: "docs/built-ins-intl.md",
        text: "Format numbers, dates and lists for a language and region.",
      },
      {
        path: "docs/built-ins-binary-data.md",
        text: "Work with bytes in an `ArrayBuffer`, a `DataView` or a typed array.",
      },
      {
        path: "docs/built-ins-file.md",
        text: "Keep the content of a file in a `Blob` or a `File`.",
      },
      {
        path: "docs/built-ins-sandbox-search.md",
        text: "Find files in a sandbox by name or content.",
      },
      {
        path: "docs/built-ins-async-context.md",
        text: "Keep data that follows your async code in `AsyncLocalStorage`.",
      },
      {
        path: "docs/built-ins-ffi.md",
        text: "Use a native library from a script.",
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
        text: "Set up the project, make a change and get it merged.",
      },
      {
        path: "docs/build-system.md",
        text: "Look up the build commands, the options of every program and what CI does.",
      },
      {
        path: "docs/contributing/code-style.md",
        text: "See how the Pascal code is written.",
      },
      {
        path: "docs/core-patterns.md",
        text: "Learn the conventions that the whole engine follows.",
      },
      {
        path: "docs/adding-built-in-types.md",
        text: "Add a built-in type in Pascal or in JavaScript.",
      },
      {
        path: "docs/adding-host-modules.md",
        text: "Add a module that scripts import as goccia:<name>.",
      },
      {
        path: "docs/contributing/cli-conventions.md",
        text: "See how the programs treat arguments, streams and exit codes.",
      },
      {
        path: "docs/contributing/library-interface.md",
        text: "See how the C interface is defined, changed and versioned.",
      },
      {
        path: "docs/contributing/tooling.md",
        text: "Format the code, avoid compiler traps, fuzz the engine and check its memory.",
      },
      {
        path: "docs/contributing/memory-caps.md",
        text: "Keep a heavy run from taking a shared machine down.",
      },
      {
        path: "docs/webassembly.md",
        section: "publishing-the-npm-package",
        title: "Publish the npm package",
        text: "See how a release of the engine becomes one on npm.",
      },
      {
        path: "docs/contributing/temp-directories.md",
        text: "See where the benchmark drivers put files and how to clean up.",
      },
    ],
  },
  {
    id: "test-and-measure",
    title: "Test and measure the engine",
    text: "See the test suites and how speed is measured.",
    entries: [
      {
        path: "docs/testing.md",
        text: "See how the tests are organised, written and run.",
      },
      {
        path: "docs/test262.md",
        text: "See how the official JavaScript suite is run and counted.",
      },
      {
        path: "docs/differential-testing.md",
        text: "Run the same tests in GocciaScript, Vitest and Bun.",
      },
      {
        path: "docs/es-toolkit-validation.md",
        text: "Check that the es-toolkit library from npm works.",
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
        text: "Tell a real speed change from one caused by where the code sits in memory.",
      },
    ],
  },
  {
    id: "internals",
    title: "How the engine works",
    text: "See its parts, from source text to machine code.",
    entries: [
      {
        path: "docs/architecture.md",
        text: "Follow a script through the engine. Read this first.",
      },
      {
        path: "docs/engine/README.md",
        text: "See what the engine covers, where its limits are and which rules it is built by.",
      },
      {
        path: "docs/engine/design.md",
        text: "Get a short overview of the values, the heap, the bytecode and the interpreter.",
      },
      {
        path: "docs/engine/limits-in-built-ins.md",
        text: "See how a built-in that runs for long still stops at a time limit.",
      },
      {
        path: "docs/bytecode-vm.md",
        text: "Read about the compiler, the instructions, the interpreter and the JIT.",
      },
      {
        path: "docs/value-system.md",
        text: "See how values, objects and property access are stored.",
      },
      {
        path: "docs/garbage-collector.md",
        text: "See how memory is freed and what Pascal code must do for it.",
      },
      {
        path: "docs/heap-snapshots.md",
        text: "Save a value and restore it in a new engine.",
      },
      {
        path: "docs/contributing/win32-safeseh.md",
        text: "See how exceptions are handled in the 32-bit Windows build.",
      },
    ],
  },
  {
    id: "decisions",
    title: "Decisions and investigations",
    text: "These records say why the engine is built this way. They describe the engine as it was when each was written.",
    entries: [
      {
        path: "docs/adr/README.md",
        holds: /^docs\/adr\/\d{4,}-/,
        text: "Read every design decision (ADR) with its reasons.",
      },
      {
        path: "docs/spikes/heap-snapshot-prototype.md",
        text: "We tried to save a paused run and restore it in another process.",
      },
      {
        path: "docs/spikes/call-argument-overhead.md",
        text: "We measured what passing arguments to a call costs.",
      },
      {
        path: "docs/spikes/lexer-performance-simplification.md",
        text: "We looked for a smaller and faster lexer.",
      },
      {
        path: "docs/spikes/parser-binary-expression-performance.md",
        text: "We looked for less work per operator in the parser.",
      },
      {
        path: "docs/spikes/parser-hot-dispatch-performance.md",
        text: "We looked for less work per token in the parser.",
      },
      {
        path: "docs/spikes/parser-paren-group-relexing.md",
        text: "We looked for a way to read a group in parentheses only once.",
      },
      {
        path: "docs/spikes/fpc-dispatch-performance.md",
        text: "We measured what a virtual or interface call costs in Free Pascal.",
      },
      {
        path: "docs/spikes/fpc-generics-performance.md",
        text: "We measured what generics cost in Free Pascal.",
      },
      {
        path: "docs/spikes/fpc-hashmap-performance.md",
        text: "We compared hash maps for a language runtime.",
      },
      {
        path: "docs/spikes/fpc-string-performance.md",
        text: "We measured how fast Free Pascal's strings are.",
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
