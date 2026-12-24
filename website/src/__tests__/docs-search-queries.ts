/** What people who embed the engine may type, and the places that answer it. */
type Queries = [query: string, answers: RegExp][];

/** The queries that the words on the pages and the order were worked out
 *  with. */
export const WORKED: Queries = [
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
  [
    "embed engine in delphi app",
    /^(questions#which-compilers-does-it-support|build-system#prerequisites|embedding#building-an-embedding)$/,
  ],
  [
    "hello world run script",
    /^(embedding#quick-start|embedding#running-a-script-or-a-module|tutorial#hello-world)$/,
  ],
  [
    "install fpc package",
    /^(embedding#building-an-embedding|build-system#prerequisites|embedding#minimal-embedding-checklist)$/,
  ],
  [
    "call pascal function from js",
    /^(embedding#injecting-a-native-function|embedding#native-modules|core-patterns#native-functions)$/,
  ],
  [
    "call js function from pascal",
    /^(embedding#calling-a-script-function|embedding#long-lived-engine)$/,
  ],
  [
    "pass object to script",
    /^(embedding#injecting-custom-globals|embedding#calling-a-script-function|embedding#sharing-native-bytes-with-a-script)$/,
  ],
  [
    "return array from js",
    /^(embedding#reading-return-values|embedding#calling-a-script-function)$/,
  ],
  [
    "convert js value to string",
    /^(embedding#reading-return-values|value-system#type-conversion|embedding#injecting-a-native-function)$/,
  ],
  [
    "catch js exception in pascal",
    /^(embedding#error-handling|errors#embedding)$/,
  ],
  [
    "script error line number",
    /^(embedding#error-handling|errors#stack-traces|errors#runtime-error-display)$/,
  ],
  [
    "throw error from native function",
    /^(embedding#injecting-a-native-function|core-patterns#native-functions)$/,
  ],
  [
    "limit script execution time",
    /^(embedding#timeout|embedding#execution-limits|permissions#limits-and-units)$/,
  ],
  [
    "stop infinite loop",
    /^(embedding#timeout|embedding#instruction-limit|embedding#aborting-a-run-from-another-thread)$/,
  ],
  [
    "sandbox disable file access",
    /^(embedding#capabilities-and-audit|permissions#embedding|embedding#sandbox-filesystem)$/,
  ],
  [
    "untrusted code safe",
    /^(sandbox#what-to-add-yourself|embedding#changing-the-defaults|sandbox#what-a-script-can-reach)$/,
  ],
  [
    "multiple threads one engine",
    /^(embedding#threading|core-patterns#one-engine-per-thread)$/,
  ],
  [
    "thread safety contexts",
    /^(embedding#threading|core-patterns#one-engine-per-thread|garbage-collector#threading-model)$/,
  ],
  [
    "import es modules",
    /^(embedding#module-resolution|embedding#running-a-script-or-a-module|module-resolution#resolution-order)$/,
  ],
  [
    "promises await from host",
    /^(embedding#asynchronous-host-work|embedding#event-loop)$/,
  ],
  [
    "event loop setTimeout",
    /^(embedding#event-loop|architecture#synchronous-microtask-queue|embedding#runtime-extensions)$/,
  ],
  [
    "bytecode compile cache",
    /^(embedding#module-compile-cache|bytecode-loading#embedding|embedding#bytecode-files)$/,
  ],
  [
    "performance vs v8",
    /^(benchmarks#the-performance-page|benchmarks#comparator-engines)$/,
  ],
  [
    "garbage collection native objects",
    /^(embedding#garbage-collector|core-patterns#rooting-values-across-allocation|embedding#sharing-native-bytes-with-a-script)$/,
  ],
  [
    "static linking no dll",
    /^(embedding#building-an-embedding|questions#what-does-it-need-on-my-machine)$/,
  ],
  [
    "linux arm deployment",
    /^(installation#what-it-runs-on|questions#what-does-it-need-on-my-machine)$/,
  ],
  [
    "json parse stringify host",
    /^(embedding#reading-return-values|embedding#injecting-custom-globals|built-ins-data-formats#json)$/,
  ],
];
