import { expect, test } from "bun:test";
import { buildDocsIndex, searchDocs } from "@/lib/docs-search";
import { docsSections } from "@/lib/docs-sections";

/** What people who embed the engine may type, and the places that answer it.
 *  Both were written down before the search was changed for them, to see how it
 *  does with words nobody chose it for. So do not add a word to a page, or
 *  change the order, for one of these: the queries to work with are in
 *  `docs-search.test.ts`. */
const QUERIES: [query: string, answers: RegExp][] = [
  [
    "run a script from my application",
    /^(embedding|embedding#(quick-start|running-a-script-or-a-module|building-an-embedding|minimal-embedding-checklist)|sandbox#call-it-from-your-program)$/,
  ],
  [
    "embed in delphi",
    /^(embedding|embedding#(quick-start|running-a-script-or-a-module|building-an-embedding|minimal-embedding-checklist)|questions#which-compilers-does-it-support|overview#freepascal-and-native-embedding)$/,
  ],
  [
    "lazarus",
    /^(embedding|embedding#(quick-start|running-a-script-or-a-module|building-an-embedding|minimal-embedding-checklist)|questions#which-compilers-does-it-support|overview#freepascal-and-native-embedding)$/,
  ],
  [
    "evaluate a string of javascript",
    /^(embedding|embedding#(quick-start|running-a-script-or-a-module|building-an-embedding|minimal-embedding-checklist)|embedding#reading-return-values)$/,
  ],
  ["get the return value of a script", /^(embedding#reading-return-values)$/],
  [
    "pass data to a script",
    /^(embedding#injecting-custom-globals|embedding#injecting-a-native-function|embedding#sharing-native-bytes-with-a-script)$/,
  ],
  [
    "pass an object to javascript",
    /^(embedding#injecting-custom-globals|embedding#injecting-a-native-function)$/,
  ],
  [
    "return an array from pascal",
    /^(embedding#injecting-a-native-function|embedding#sharing-native-bytes-with-a-script|embedding#native-modules)$/,
  ],
  [
    "catch a javascript error in pascal",
    /^(embedding#error-handling|errors#embedding)$/,
  ],
  [
    "kill a runaway script",
    /^(embedding#(execution-limits|timeout|instruction-limit|aborting-a-run-from-another-thread)|errors#.*timeout.*|permissions#limits-and-units)$/,
  ],
  [
    "infinite loop",
    /^(embedding#(execution-limits|timeout|instruction-limit|aborting-a-run-from-another-thread)|errors#.*timeout.*|permissions#limits-and-units)$/,
  ],
  [
    "limit cpu",
    /^(embedding#(execution-limits|timeout|instruction-limit|aborting-a-run-from-another-thread)|errors#.*timeout.*|permissions#limits-and-units)$/,
  ],
  [
    "disable fetch",
    /^(embedding#capabilities-and-audit|embedding#fetch-transport|built-ins-fetch#network-capability|permissions(#(capabilities|net-scopes-and-private-ranges|embedding))?)$/,
  ],
  [
    "restrict file access",
    /^(permissions(#(capabilities|read-and-ffi-paths|embedding))?|embedding#capabilities-and-audit|embedding#sandbox-filesystem|sandbox(#.*)?)$/,
  ],
  [
    "untrusted code",
    /^(sandbox(#.*)?|embedding#(engine-lifecycle--realm-isolation|sandbox-filesystem|execution-limits)|permissions#sandbox-mode|questions#how-does-the-sandbox-work)$/,
  ],
  ["run scripts in parallel", /^(embedding#threading)$/],
  ["thread safety", /^(embedding#threading)$/],
  [
    "reuse the engine",
    /^(embedding#(long-lived-engine|engine-lifecycle--realm-isolation|engine-templates))$/,
  ],
  [
    "compile once run many times",
    /^(embedding#(bytecode-files|module-compile-cache)|bytecode-loading(#.*)?)$/,
  ],
  ["capture console output", /^(embedding#console-output-capture)$/],
  [
    "convert a value to a pascal string",
    /^(embedding#reading-return-values|embedding#injecting-a-native-function)$/,
  ],
  [
    "call a javascript function from pascal",
    /^(embedding#(calling-a-script-function|reading-a-closure))$/,
  ],
  [
    "expose a class to scripts",
    /^(embedding#(injecting-a-native-function|native-modules|injecting-custom-globals))$/,
  ],
  [
    "load modules from a database",
    /^(embedding#(native-modules|provided-modules|virtual-modules|custom-content-provider|module-resolution)|virtual-modules(#.*)?)$/,
  ],
  [
    "custom module loader",
    /^(embedding#(native-modules|provided-modules|virtual-modules|custom-content-provider|module-resolution)|virtual-modules(#.*)?)$/,
  ],
  ["return a promise from native code", /^(embedding#asynchronous-host-work)$/],
  ["event loop", /^(embedding#event-loop)$/],
  [
    "memory leak",
    /^(embedding#(garbage-collector|memory-limit)|garbage-collector(#.*)?)$/,
  ],
  [
    "host object",
    /^(embedding#(injecting-custom-globals|injecting-a-native-function|native-modules))$/,
  ],
  [
    "wrap a pascal record",
    /^(embedding#(injecting-a-native-function|native-modules|sharing-native-bytes-with-a-script))$/,
  ],
  [
    "which units do i need",
    /^(embedding#(building-an-embedding|minimal-embedding-checklist|quick-start))$/,
  ],
  ["hello world", /^(tutorial(#hello-world)?|embedding#quick-start)$/],
  ["recursion limit", /^(embedding#call-stack-depth-limit)$/],
  ["create a global variable", /^(embedding#injecting-custom-globals)$/],
  [
    "line number of an error",
    /^(embedding#error-handling|errors#stack-traces|errors#error-properties)$/,
  ],
  ["use from c++", /^(sandbox#call-it-from-your-program|webassembly(#.*)?)$/],
  [
    "callback",
    /^(embedding#injecting-a-native-function|built-ins-ffi#callbacks)$/,
  ],
  [
    "register a module",
    /^(embedding#(native-modules|provided-modules|virtual-modules|custom-content-provider|module-resolution)|virtual-modules(#.*)?)$/,
  ],
];

test("nine in ten of an embedder's queries have an answer in the first three", async () => {
  const index = buildDocsIndex(await docsSections());
  const missed = QUERIES.filter(
    ([query, answers]) =>
      !searchDocs(index, query)
        .slice(0, 3)
        .some(({ href }) => answers.test(href.replace("/docs/", ""))),
  ).map(([query]) => query);
  expect(missed.length, missed.join(", ")).toBeLessThanOrEqual(
    QUERIES.length / 10,
  );
});
