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
    "evaluate a string of javascript",
    /^(embedding|embedding#(quick-start|running-a-script-or-a-module|building-an-embedding|minimal-embedding-checklist)|embedding#reading-return-values)$/,
  ],
  [
    "get the return value of a script",
    /^(embedding#reading-return-values|embedding#values)$/,
  ],
  [
    "pass data to a script",
    /^(embedding#injecting-custom-globals|embedding#injecting-a-native-function|raw-values#sharing-native-bytes-with-a-script)$/,
  ],
  [
    "pass an object to javascript",
    /^(embedding#injecting-custom-globals|embedding#injecting-a-native-function|embedding#values)$/,
  ],
  [
    "return an array from pascal",
    /^(embedding#injecting-a-native-function|raw-values#sharing-native-bytes-with-a-script|embedding#native-modules)$/,
  ],
  [
    "catch a javascript error in pascal",
    /^(embedding#error-handling|errors#embedding|embedding#when-a-use-fails)$/,
  ],
  [
    "kill a runaway script",
    /^(embedding#(execution-limits|timeout|instruction-limit|aborting-a-run-from-another-thread)|permissions#limits-and-units|libgoccia#limits)$/,
  ],
  [
    "infinite loop",
    /^(embedding#(execution-limits|timeout|instruction-limit|aborting-a-run-from-another-thread)|permissions#limits-and-units|libgoccia#limits)$/,
  ],
  [
    "limit cpu",
    /^(embedding#(execution-limits|timeout|instruction-limit|aborting-a-run-from-another-thread)|permissions#limits-and-units|libgoccia#limits)$/,
  ],
  [
    "disable fetch",
    /^(embedding#capabilities-and-audit|embedding#fetch-transport|built-ins-fetch#network-capability|permissions(#(capabilities|net-scopes-and-private-ranges|embedding))?)$/,
  ],
  [
    "restrict file access",
    /^(permissions(#(capabilities|read-and-ffi-paths|embedding))?|embedding#capabilities-and-audit|embedding#sandbox-filesystem|sandbox(-host)?(#.*)?)$/,
  ],
  [
    "untrusted code",
    /^(sandbox(-host)?(#.*)?|embedding#(engine-lifecycle--realm-isolation|sandbox-filesystem|execution-limits)|permissions#sandbox-mode|questions#how-does-the-sandbox-work)$/,
  ],
  ["run scripts in parallel", /^(embedding#threading)$/],
  ["thread safety", /^(embedding#threading|libgoccia#threads)$/],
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
    /^(embedding#reading-return-values|embedding#injecting-a-native-function|embedding#making-reading-and-converting)$/,
  ],
  [
    "call a javascript function from pascal",
    /^(embedding#(calling-a-script-function|values)|raw-values#reading-a-closure)$/,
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
  [
    "return a promise from native code",
    /^(raw-values#asynchronous-host-work)$/,
  ],
  ["event loop", /^(embedding#event-loop)$/],
  [
    "memory leak",
    /^(embedding#(garbage-collector|holding-and-letting-go|memory-limit)|garbage-collector(#.*)?|libgoccia#who-owns-what)$/,
  ],
  [
    "host object",
    /^(embedding#(injecting-custom-globals|injecting-a-native-function|native-modules))$/,
  ],
  [
    "wrap a pascal record",
    /^(embedding#(injecting-a-native-function|native-modules)|raw-values#sharing-native-bytes-with-a-script)$/,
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
  [
    "use from c++",
    /^(sandbox#call-it-from-your-program|webassembly(#.*)?|libgoccia(-tutorial)?(#.*)?|questions#can-i-use-it-from-c-rust-c-or-another-language)$/,
  ],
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
    /^(embedding#calling-a-script-function|embedding#long-lived-engine|embedding#values)$/,
  ],
  [
    "pass object to script",
    /^(embedding#injecting-custom-globals|embedding#calling-a-script-function|raw-values#sharing-native-bytes-with-a-script|embedding#values|embedding#making-reading-and-converting)$/,
  ],
  [
    "return array from js",
    /^(embedding#reading-return-values|embedding#calling-a-script-function|embedding#values)$/,
  ],
  [
    "convert js value to string",
    /^(embedding#reading-return-values|value-system#type-conversion|embedding#injecting-a-native-function|embedding#making-reading-and-converting)$/,
  ],
  [
    "catch js exception in pascal",
    /^(embedding#error-handling|errors#embedding|embedding#when-a-use-fails)$/,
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
    /^(embedding#timeout|embedding#instruction-limit|embedding#aborting-a-run-from-another-thread|libgoccia#limits)$/,
  ],
  [
    "sandbox disable file access",
    /^(embedding#capabilities-and-audit|permissions#embedding|embedding#sandbox-filesystem|sandbox-host#the-files)$/,
  ],
  [
    "untrusted code safe",
    /^(sandbox|sandbox#what-to-add-yourself|embedding#changing-the-defaults|sandbox#what-a-script-can-reach)$/,
  ],
  [
    "multiple threads one engine",
    /^(embedding#threading|core-patterns#engines-and-threads|several-engines(#[a-z-]+)?)$/,
  ],
  [
    "thread safety contexts",
    /^(embedding#threading|core-patterns#engines-and-threads|several-engines(#[a-z-]+)?|garbage-collector#threading-model)$/,
  ],
  [
    "import es modules",
    /^(embedding#module-resolution|embedding#running-a-script-or-a-module|module-resolution#resolution-order)$/,
  ],
  [
    "promises await from host",
    /^(raw-values#asynchronous-host-work|embedding#event-loop)$/,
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
    /^(embedding#garbage-collector|core-patterns#rooting-values-across-allocation|raw-values#sharing-native-bytes-with-a-script|raw-values#rooting)$/,
  ],
  [
    "static linking no dll",
    /^(embedding#building-an-embedding|questions#what-does-it-need-on-my-machine)$/,
  ],
  [
    "linux arm deployment",
    /^(installation#what-it-runs-on|questions#what-does-it-need-on-my-machine|libgoccia(-tutorial#linux|#systems))$/,
  ],
  [
    "json parse stringify host",
    /^(embedding#reading-return-values|embedding#injecting-custom-globals|built-ins-data-formats#json)$/,
  ],
];

/** Written by someone who had seen neither the docs nor the search, to see how
 *  it does with words nobody chose it for; without the queries that the
 *  first set or `docs-search.test.ts` has too. So do not add a word to a page,
 *  or change the order, for one of these. */
export const HELD_OUT: Queries = [
  [
    "sandbox untrusted script",
    /^(sandbox-host(#.*)?|sandbox#executive-summary|sandbox#what-to-add-yourself|embedding#sandbox-filesystem|embedding#engine-lifecycle--realm-isolation|permissions#sandbox-mode)$/,
  ],
  ["timeout for script execution", /^(embedding#timeout)$/],
  ["stack trace of error", /^(errors#stack-traces|embedding#error-handling)$/],
  [
    "await a promise from Pascal",
    /^(embedding#running-a-script-or-a-module|embedding#event-loop)$/,
  ],
  [
    "setTimeout event loop",
    /^(embedding#event-loop|embedding#running-a-script-or-a-module|errors#timer-callbacks)$/,
  ],
  [
    "reuse engine for many scripts",
    /^(embedding#long-lived-engine|embedding#engine-templates|embedding#engine-lifecycle--realm-isolation)$/,
  ],
  ["global variable from host", /^(embedding#injecting-custom-globals)$/],
  ["console.log output redirect", /^(embedding#console-output-capture)$/],
  [
    "fetch HTTP request allowed hosts",
    /^(permissions#net-scopes-and-private-ranges|embedding#capabilities-and-audit|embedding#fetch-transport)$/,
  ],
  [
    "read file from script",
    /^(embedding#sandbox-filesystem|sandbox-host#(a-run|the-files)|built-ins#sandbox-modules)$/,
  ],
  [
    "Date timezone",
    /^(host-environment#pascal-embedders|host-environment#default-compatibility|built-ins-temporal#time-zone-data)$/,
  ],
  ["BigInt numbers", /^(built-ins#bigint)$/],
  [
    "precompile script",
    /^(embedding#bytecode-files|bytecode-loading#embedding|embedding#module-compile-cache)$/,
  ],
  [
    "virtual module from memory",
    /^(embedding#virtual-modules|virtual-modules#embedding-api|embedding#provided-modules)$/,
  ],
  [
    "TypeScript support",
    /^(questions#can-it-run-typescript-or-jsx|type-annotations#executive-summary)$/,
  ],
  ["ship single executable", /^(questions#what-does-it-need-on-my-machine)$/],
  [
    "upgrade to new version breaking changes",
    /^(embedding#upgrading-from-014|questions#is-it-ready-for-production|libgoccia#versions-and-upgrades)$/,
  ],
  [
    "unit test my scripts",
    /^(testing-api#writing-tests|testing#running-tests|embedding#runtime-extensions)$/,
  ],
  [
    "garbage collection free memory",
    /^(embedding#garbage-collector|garbage-collector#javascript-api)$/,
  ],
  [
    "error codes list",
    /^(errors#error-types|errors#sandbox-filesystem-errors|errors#module-loading-errors|libgoccia(#errors|-reference#goccia_status))$/,
  ],
  [
    "syntax error position",
    /^(embedding#error-handling|errors#parser-error-display)$/,
  ],
  ["disable eval", /^(embedding#changing-the-defaults|language#eval)$/],
  [
    "Delphi compatibility",
    /^(questions#which-compilers-does-it-support|embedding#building-an-embedding)$/,
  ],
];
