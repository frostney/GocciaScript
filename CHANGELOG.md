# Changelog

All notable changes to GocciaScript are documented in this file.

## [0.24.1] - 2026-12-31

### Highlights

- **A class that extends another no longer crashes the engine when it gets too many arguments.** A list too long for what is left of the stack could crash the program, or overwrite other memory without an error. It happened with `Reflect.construct`, with `new` through `bind` or a `Proxy`, and with `super(...)` to a parent that itself extends a class. The script now gets a `RangeError: Maximum call stack size exceeded`, which it can catch. The fault is in every version from 0.18.0 to 0.24.0 (#4023).
- Nothing else changes from 0.24.0. The other changes made since then come with 0.25.0.

### 🐛 Fixed

- fix(vm): throw a RangeError when a derived class is constructed with more arguments than the stack has room for (#4022) (#4023)

## [0.24.0] - 2026-12-30

### Highlights

#### Hot loops on Linux compute the right values

- On Linux x64, 0.22.0 and 0.23.0 can give a wrong value, or crash, in an ordinary program: a loop that runs often enough to be optimized could mix up its local variables or the types of its values. No option is needed for it to happen, so everyone who runs either version on Linux x64 should update. Other platforms do not have this optimizer (#3861, #3872, #3892).

#### Programs over files in memory

- Any Free Pascal program can run scripts over files that it holds in memory, with quotas, read-only paths and a list of what a run changed. `TGocciaSandboxHost` no longer needs the command-line units, and everything runs on the thread that calls it ([guide](https://www.gocciascript.dev/docs/sandbox-host)) (#3740).
- `--timeout`, `--max-instructions` and `--max-memory` hold for a sandboxed script and all the scripts it starts together. Each script it started used to get limits of its own (#3835).

#### More for hosts that embed the engine

- In an engine that runs in steps, a host function can return a promise and settle it later. A host can tie a pointer to a script object. A function of the host's can answer `fetch` or load modules ([guide](https://www.gocciascript.dev/docs/embedding)) (#3811).
- On Linux x64, engines on several threads all run compiled code at the same time. Only one thread did before (#3738).
- A host that links compiled scripts into its program can have each function read on its first call, which saves memory for a large library (#3761).

#### Faster dates, big numbers and formatting

- Most `Date` operations are up to ten times as fast on Linux x64 and Intel Macs (#3739).
- `format` and `formatToParts` of an `Intl.DateTimeFormat` that is used again are at least ten times as fast (#3903).
- Large BigInts are read and printed much faster: one of 80,000 digits becomes text in about 40 ms instead of 1.6 s (#3813).

#### Timers that take no real time

- `GocciaRunner --virtual-timers` gives a script `setTimeout` and `setInterval`. A wait of three days is over at once, and the script's clocks go on by three days ([guide](https://www.gocciascript.dev/docs/virtual-timers)) (#3949).

#### Unicode 18

- Identifiers, `\p{…}`, upper and lower case, normalization, URLs and JSON5 know the characters of Unicode 18.0.0 (#3841).

#### Tests closer to Vitest

- `vi.mock` also applies to packages, CommonJS files, import-map names and aliases, and to imports with a type, such as JSON (#3845, #3870, #3960).
- A `describe` function can be `async`. `expect(value, "message")`, `vi.isMockFunction` and `vi.defineHelper` are new, and `mock.instances` is filled (#3751).

#### Fixed

- `/` and `%` of BigInts gave wrong results for many divisors of more than 64 bits (#3783).
- `y = y++` keeps the old value of a local variable (#3900), `++` and `--` accept an object that converts to a BigInt (#3893), and `super.x` in an arrow function calls a getter with the right `this` (#3897).
- On Linux, a script that opens two libraries by path gets both, where the second was the first one again (#3978). On ARM Macs, C functions get small structs and variadic arguments right when they are passed on the stack (#3755).
- On macOS, a script that `GocciaRunner` runs can open a window again (#3910).
- With `--max-memory`, a loop in a function that replaces a large string or array in a local variable no longer needs memory for the old one too, unless it is a parameter or a closure uses it (#3759, #3909).
- An answer to `fetch` arrives while the script waits with `Atomics.waitAsync` (#3964).
- `import()` loads a module again after every save, also after two within one second (#3946).
- Packages that `--allow-import=node_modules` finds above the project, as in a monorepo, load (#3832). `--add`, `--install` and `--update` also pin what a package imports with `import.defer()`, `import.source()`, a template or an empty type (#3775, #3821).

#### Upgrade notes

Code that worked in 0.23.0 can behave differently. Every bytecode file (`.gbc`) must be compiled again (#3761).

**JavaScript**

- **Regular expressions:** `/[\d-a-z]/` matches a digit, `-`, `a` or `z`, no longer the letters between (#3887). With `i` but without `u` or `v`, a Greek letter with iota subscript no longer matches its capital, as in `/\u1f80/i.test("\u1f88")` (#3963).
- **`{ __proto__: __proto__ }`** sets the object's prototype, where it made an own property (#3792).
- **Errors in code that never runs** are reported before anything runs, such as `if (false) g() = {y = 1};` in non-strict code. With `--warning-unsupported-features`, so are those in skipped statements, such as `var yield = 1;` in strict code (#3795).
- **`i = i++`** on a local variable leaves it as it is, where it used to count up (#3900).
- **Error positions:** a repeated name is reported where it repeats, and a bad enum value at the value, no longer at the start of the declaration or the last member (#3732).
- **`--deterministic`** also sets the default locale to `en-US`, where it was the machine's (#3929).

**TypeScript**

- A key or a default inside a type has to be a whole expression, so `{ [a.]: string }` and `(p = a +) => void` are `SyntaxError`s (#3772).
- With `--strict-types`, a function type is also checked when a key or a default in its parameters holds `<`, `>` or a shift (#3725, #3788).

**Modules**

- **Virtual modules:** `./x.js` in a virtual module such as `mem:/a.js` means the virtual module `mem:/x.js`, never a file (#3793). `import.meta.url` in one with a bare name, such as `addr`, is that name and no longer a `file:` URL, so `new URL("./data.txt", import.meta.url)` throws there (#3838).
- **A script in `/`** or directly on a Windows drive has that directory as its project, so its imports may read any file below it. Before, the project was the current directory (#3862).
- **Lockfiles:** `--install --frozen` can fail for a package whose lockfile misses files that are now found. Run `--install` once (#3775, #3821).
- **Configuration:** a path in `globals`, `modules`, `alias` or a permission that holds half of a surrogate pair is an error, where it named another file or nothing. An import map given to `--install` has to exist (#3677).

**Tests**

- **`describe`** functions run after the rest of the file, no longer where they stand. Code after a `describe` cannot use what its function sets up (#3751).
- **Cleanup:** `afterAll` hooks and `onTestFinished` callbacks run last to first. A hook that is registered inside a running test or hook is ignored (#3850).
- **`test` or `describe`** called inside a running test throws, as in Vitest. Make the outer `test` a `describe` (#3751).
- **`vi.spyOn`** on a method that is already a mock of `vi` returns that mock, not a second one, so earlier calls still count. Call `vi.restoreAllMocks()` in an `afterEach`, and `vi.clearAllMocks()` too if the method is a `vi.fn()` (#3928).
- **`vi.mock`** calls that had no effect before now apply, such as those for packages. One for a package now fails the file unless its factory is a synchronous arrow function that returns an object literal directly, such as `() => ({ get: vi.fn() })`, with every export that the test and the code it tests import. A relative path in a mock's factory starts from the test file, no longer from the mocked module (#3845).

**Sandbox and command line**

- Scripts that a sandboxed script starts share its limits, so raise `--timeout`, `--max-instructions` or `--max-memory` if they need more together (#3835).
- What a sandboxed script prints counts against `--max-memory`, and so does printed text that `--output=json` or `compact-json` collects. At the limit `console.log` throws a `RangeError`. With `--silent`, the JSON report leaves printed text out (#3898).
- A new file name in the sandbox has at most 255 UTF-16 code units and a path 8,192; a longer one fails with `ENAMETOOLONG`. A write that a quota refuses leaves the file as it was, where it used to empty it. The shell's `>` still empties its file first (#3831).
- `result` of `runScript` is a copy that keeps a date and a BigInt. Bytes come as a `Uint8Array`, an error with its name and message only, and a promise as the value it gives. A `Map`, a `Set` or a function is `undefined`. Most of these were plain objects before (#3922).

**Pascal hosts and builds from source**

- **Building:** a project that depends on GocciaScript needs lwpt's packages in version 1.1.0 (#3817). Releases are built with Free Pascal 3.3.1+23 (#3822). `-dCLI_UNICODE_STRINGS` is only needed with units that use lwpt's `cli` package (#3817).
- **Sandbox:** `TGocciaSandboxHost` is in `Goccia.Sandbox.Host`, no longer in `Goccia.CLI.SandboxHost`, and `CompileRootRuns` is `CompileRuns`. Runs and callbacks are on the thread that calls `Run` and use its stack. Each run had 64 MB of its own (16 MB in a 32-bit program), so give that thread a large stack if scripts nest or recurse deeply. An exception from a callback while a nested run executes ends the whole run; one from `OnConfigureEngine` or `OnEngineTemplate` still ends only that nested run. `TGocciaSandboxDiffFormat` is in `Goccia.Sandbox.Context` (#3740).
- **Nested runs:** the host's time, instruction and memory limits hold for a run and all it starts together, and `OnConfigureEngine` can lower them for a nested run, not raise them (#3835). A nested run starts with its caller's language profile, configuration, timers, permissions and audit sink ([guide](https://www.gocciascript.dev/docs/sandbox-host#nested-runs)) (#3740).
- **Threads:** delete calls of `JitTakeThread`, `JitClaimThread` and `JitReleaseThread`. Each thread compiles its own code, and `JitInterpretThread(True)` keeps one in the interpreter (#3738).
- **Bytecode:** the last parameter of `LoadArtifact` is a set of options. `[aloKeepSuspensionLiveness]` stands for the former `True` (#3761).
- **Running a module again** under the same file name runs it again, where the second run did nothing (#3803).
- **Floating point:** making an engine masks floating-point exceptions for its own thread only, no longer for threads started later. If those divide by zero, call `SetExceptionMask` in them (#3796).
- **Kept output:** a host that keeps the lines from `OnConsole` should count them with `Engine.ChargeHostMemory`, or a script that prints without end can still fill the process (#3898).


### ⚡ Performance

- perf(engine): an empty block costs the parser and compiler a third fewer instructions (#3959)
- perf(parser): report an error in a nest of unclosed for heads in linear time (#3735) (#3819)
- perf(engine): a class's private names are checked and compiled in linear time (#3906)
- perf(engine): a statement's fixed cost in the parser and compiler drops by a quarter (#3908)
- perf(engine): Intl.DateTimeFormat keeps its ICU formatters open between calls (#3903)
- perf(scripts): check-doc-duplication takes seconds, not minutes, and accepts a file to report on (#3877)
- perf(engine): a BigInt's text, a nested array's join and formatToParts no longer take quadratic time (#3813)
- perf(engine): a prototype's change visits only the stores that cached an add (#3744)
- perf(engine): make Date operations up to ten times as fast on x86-64 Linux and macOS (#3739)

### 🌐 Website

- fix(website): a card on Home keeps its picture on hover until the clip plays (#3993)
- feat(website): each setting on Home has a switch that changes what its script does (#3945)
- feat(website): Home shows how to embed the engine, and what to build with it (#3918)
- feat(website): Home installs first, from the latest release (#3860)

### 🏗️ Internal

- build(benchmarks): GocciaRunner's code layouts have a build entry, and the placement page says what was found for the interpreter (#3953)
- test(ci): the nightly's choice of build is tested against a simulated GitHub (#3970)
- test(regexp): keep the compile-cost checks from failing by chance on a busy machine (#3905) (#3912)
- docs(npm): the package's page opens with running scripts in your program and extending them with your functions (#3973)
- docs(ci): the engine workflow's comments give the current reason its tests stand in scripts (#3921)
- test(engine): the reading that a deadline has to stop takes five times as long as the deadline (#3944)
- test(engine): a script that prints ok and then crashes fails its engine test (#3939)
- test(cli): the timeout checks of the test runner hold on a busy machine (#3881) (#3891)
- ci: a merge that changes only the website or documentation starts no engine builds or tests (#3911)
- docs: the five pages without an executive summary have one (#3923)
- ci(docs): a page a pull request grows keeps 40 lines under its limit, so two open ones can both merge without turning main red (#3879)
- ci: the nightly can publish a passing commit after main changes a workflow file (#3907)
- test(cli): the memory check of 600,000 async calls no longer fails by chance (#3855)
- chore(json5): bump suite pin to 6d21f2f8 (#2853)
- ci: the engine test scripts run whole outside GitHub too (#3869)
- build: compile with FPC 3.3.1+23, so that a script called back from C on Windows x64 leaves the caller's registers as they were (#3822)
- chore(deps): build with lwpt 1.1.0, whose HTTP client refuses .invalid hosts in every build (#3817)
- ci: a new engine test no longer changes a workflow file (#3829)
- docs(adr): record that a host has no way to install eval (#3857)
- ci: a download that breaks off is tried again instead of failing the job (#3809)
- test: the nested-run timeout checks pass on a machine that stalls (#3756) (#3780)
- docs(release): the 0.23.0 notes say on which platforms the programs are smaller (#3776)
- test: check arguments.length once per case, so that the heap-snapshot step of CI takes half as long (#3750)
- test: the module-load tests pass on a slow machine (#3466) (#3718)
- test(engine): the deadline end test counts only the wait it is about (#3760)

### 🐛 Fixed

- fix(modules): a module saved twice within one second is loaded again by a later import() (#3946)
- fix(ffi): on Linux, a script that opens two libraries by path gets both, not the first one twice (#3976) (#3978)
- fix(testing): an import with a `type` attribute of a module mocked by `vi.mock` gets the mock (#3846) (#3960)
- fix(regexp): `--` and `&&` over `\q{…}` strings no longer take quadratic time or run past the deadline (#3875) (#3975)
- fix(regexp): with `i` alone, a Greek letter with iota subscript no longer matches its capital (#3882) (#3963)
- fix(engine): a fetch that starts between two Atomics.waitAsync waits is answered while the script goes on waiting (#3964)
- fix(engine): --deterministic prints numbers and dates the same under every machine locale (#3929)
- fix(vitest): vi.restoreAllMocks puts the original method back after two spies on it (#3928)
- fix(ci): the nightly finds a passing build even after more than 30 merges (#3967)
- fix(cli): a syntax error with --source-map names its file, line and code on every system (#3931)
- fix(benchmarks): the PR comparison's code layouts put hot code at every place in a cache line (#3937) (#3952)
- fix(parser): a scan ahead reads `await` in a class field's initializer as the parse does (#3735) (#3874)
- fix(parser): a scan ahead reads a slash as the parse does (#2700, #2747, #2783, #3608, #3786) (#3806)
- fix(testing): a `vi.mock` of a CommonJS package or `.cjs` file is applied instead of refused (#3808) (#3870)
- fix(regexp): a character class matches every member however many ranges it is written with, and `[\d-a-z]` has no range from `a` to `z` (#3834) (#3887)
- fix(engine): `y = y++` keeps the old value of a local `y`, and `y` changes only when its assignment is due (#3890, #3896) (#3900)
- fix(engine): text that a host keeps until a run ends counts against the memory limit (#3898)
- fix(engine): `super.x` in an arrow function reads a getter with the method's `this` (#3883) (#3897)
- fix(engine): a hot loop's locals keep their values when it leaves optimized code without a throw (#3892)
- fix(modules): import.meta names a virtual module by its address, a bare name as it is and a file path as its URL (#3838)
- fix(gc): replacing a local's value no longer needs memory for the old one too, unless a closure captures it (#3733) (#3909)
- fix(engine): `++` and `--` accept an object that converts to a BigInt (#3884) (#3893)
- fix(engine): a hot loop checks the type a value has now, not the type it had before (#3872)
- fix(cli): on macOS a run's only script runs on the main thread, so it can open a window (#3910)
- fix(scripts): run-cli-checks names the programs a check needs that are not built, before it starts any (#3876)
- fix(engine): a host's floating-point settings no longer reach threads started later (#3796)
- fix(sandbox): the host's time, instruction and memory limits hold for a script and its nested runs together (#3835)
- fix(engine): a throw from optimized code gives the handler the value every local has then (#3861)
- fix(modules): import.meta.resolve follows the import map as an import does, and granted packages above the project load (#3832)
- fix(testing): `afterAll` hooks and `onTestFinished` callbacks run last to first, and a hook registered while tests run is ignored (#3850)
- fix(engine): a WebAssembly run from C:\p finds its files as elsewhere (#3862)
- fix(testing): vi.mock applies to packages, import-map names and aliases, and a factory imports from its test file (#3789, #3790) (#3845)
- fix(sandbox): a file that is emptied or cut gives its memory back, and a write past a quota changes nothing (#3831)
- fix(parser): a computed key that starts with `[name in` is an expression in a function type's parameters (#3721) (#3788)
- fix(tools): package installs follow imports with an empty `type` or type arguments (#3799) (#3821)
- fix(build): a program and its fault-injection variant build in one `lwpt build` (#3807)
- fix(modules): a module entry runs again under its file name (#3803)
- fix(testing): a test file named through a link or a Windows short name keeps its vi.mock (#3766) (#3804)
- fix(engine): a collection frees what a script dropped in a temporary or a returned call's registers, so the next allocation is not refused (#3759)
- fix(engine): on macOS, setting the machine's clock no longer moves a time limit (#3774) (#3779)
- fix(modules): a relative import in a virtual module names the module at its address, never a file (#3793)
- fix(parser): an expression that is read and never run keeps its early errors (#3795)
- fix(engine): `{ __proto__: __proto__ }` sets the object's prototype (#3791) (#3792)
- fix(tools): package installs follow import.defer(), import.source() and template specifiers (#3722) (#3775)
- fix(console): an unpaired surrogate keeps its place in printed text under every locale (#3652) (#3782)
- fix(ffi): on ARM macOS, pass small structs, unions and variadic arguments on the stack where C reads them (#3753) (#3755)
- fix(ci): the nightly also publishes a main commit whose hand-started CI run passed (#3802)
- fix(parser): a type reads its computed keys and defaults as TypeScript's parser does, so `[a.]` and `(p = a +) => void` are refused (#3598, #3719, #3720) (#3772)
- fix(bigint): / and % give the right quotient and remainder for a divisor of more than 64 bits (#3778) (#3783)
- fix(testing): an async describe keeps its suite, a test waiting out the timer limit fails alone, and expect takes a message (#3673, #3694, #1278, #1560) (#3751)
- fix(engine): a path with an unpaired surrogate names no file, and goccia:ast returns its text whole (#2852, #2758, #2964) (#3677)
- fix(ci): the pull request benchmark comparison builds both sides on one commit of main, so what main gained is no longer marked as the pull request's (#3765) (#3767)
- fix(parser): an error points at the text that is wrong: a repeated name where it repeats, an enum member at its initializer, and U+2028 or U+2029 ends a line everywhere (#2769, #2932, #2949) (#3732)
- fix(parser): the arrow probe's read of a return type goes on where an earlier read ended (#2884, #3074) (#3731)
- fix(engine): a function type is enforced whatever its parameters hold, and a property named import is no import (#2733, #2716) (#3725)

### 🚀 Added

- feat(cli): GocciaRunner --virtual-timers gives a script setTimeout, and a wait of three days takes no real time (#3949)
- feat(website): an Examples page with nine programs to copy, which CI runs (#3943)
- feat(jit): run compiled code in a library opened with dlopen, and on several threads at once (#3738)
- feat(npm): a program gives a script functions of its own and gets its last value (#3922)
- feat(library): a C program answers fetch and modules, makes promises, and ties pointers to objects (#3811) — the C library is in the source only; no release archive holds it yet
- feat(engine): move the Unicode tables to 18.0.0, so identifiers, `\p{…}`, case mapping, URL and JSON5 know its new characters (#2809) (#3841)
- feat(embedding)!: run programs over files in memory from any host, nested runs included, on the caller's thread (#3740) — breaking for hosts of `TGocciaSandboxHost`: its unit is `Goccia.Sandbox.Host`, `CompileRootRuns` is `CompileRuns` and compiles nested runs too, callbacks arrive on the thread that called `Run`, with that thread's stack, an exception from a callback while a nested run executes ends the whole run, and `TGocciaSandboxDiffFormat` is in `Goccia.Sandbox.Context` (docs/sandbox-host.md)
- feat(library): call GocciaScript from C and any language that can, through a versioned C interface with statuses, counted values and callbacks (#3729) — the C library is in the source only; no release archive holds it yet
- feat(engine): a host can have its bytecode read function by function, on the first call (#3761)

## [0.23.0] - 2026-12-28

### Highlights

#### GocciaScript as a dependency

- A Free Pascal project can now depend on the engine's source by version, with [lwpt](https://github.com/frostney/lwpt) 1.0 or later. Its `lwpt.toml` names `gocciascript`, and `lwpt install` and `lwpt build` do the rest. The [embedding guide](https://www.gocciascript.dev/docs/embedding) has a complete `lwpt.toml` to copy (#3671).
- lwpt also builds, tests and formats GocciaScript itself, in place of `build.pas` and `format.pas`. Its packages replace GocciaScript's own copies of the version, command-line, testing and HTTP client code (#3671).
- On Linux and macOS the programs are a quarter to a third smaller, because unused code is left out: `GocciaRunner` for macOS arm64 is 16.3 MB, where it was 23.9 MB (#3671).

#### Several engines on one thread

- A Pascal host can make any number of engines on one thread, each apart from the others, and a host function of one may call another ([guide](https://www.gocciascript.dev/docs/several-engines)). A second engine used to overwrite the first without an error (#3706).
- One engine can also have further realms, each with a global object and web globals of its own, such as `URL`, `console` and events, for documents that run beside each other. `CreateHostRealm` makes one ([guide](https://www.gocciascript.dev/docs/raw-values#further-realms)) (#3726).

#### Fixed

- `goccia:semver` gives node-semver's answers for ranges it got wrong. `> 1.2.3` matched only `1.2.3`, `^1.2.3-beta.2` missed `1.2.3-beta.3`, and `-2.3.4` meant any version. `inc` makes a prerelease without an identifier, where it returned `null`, and follows its last argument, `identifierBase`. `subset` and `ltr` no longer give wrong answers, such as `subset("*", ">=1")` being `true` (#3671).
- `--` ends the options of `GocciaRunner`, `GocciaTestRunner`, `GocciaBenchmarkRunner` and `GocciaBundler`, so `GocciaRunner -- --app.js` runs the file `--app.js` (#3671).
- TypeScript files can give an optional call type arguments, as in `f?.<string>(x)` (#3716).
- In TypeScript files, more types are read: modifiers such as `{ public a: T }`, and in `.tsx` a generic function type as a value's type argument (#3716), members separated by `;` in an object type inside a default value or a computed key (#3698), and a division after `new C<X>` in a type alias, an interface or a `declare` declaration (#3685).
- An import or export name written as the string `"*namespace*"`, `"*defernamespace*"` or `"*source*"` is an ordinary name. Modules and `Map`s whose names are chosen to collide no longer take quadratic time (#3705).
- `--max-memory` holds where it could be passed by up to 36%: a loop that grows one array, many waiting promise jobs, and a promise with many reactions. Looking up keys that no object has no longer uses up memory for good (#3717).

#### Upgrade notes

Code that worked in 0.22.0 can behave differently. Bytecode files keep their format: the few that import the name `"*defernamespace*"` as a string must be compiled again. One that imports `"*namespace*"` still loads, but gets its fix only when it is compiled again (#3705).

**`fetch` and network permissions** (#3671)

- **Public addresses:** a `net` grant for every host, or for a host name, no longer reaches addresses for documentation, benchmarking or 6to4, such as `192.0.2.1`. Name the address or its range as well, or allow `private`, which also opens loopback and the local network.
- **Scopes:** a host that ends in a number has to be a full IP address without leading zeros, so `--allow-net=010.0.0.1` and `--deny-net=8.8.8` are errors. An IPv6 address with a zone, such as `fe80::1%eth0`, is also an error.
- **Redirects** that turn a request into a `GET` also drop `Content-Digest`, `Content-Disposition`, `Content-MD5`, `Content-Range`, `Digest`, `Last-Modified` and `Repr-Digest`.
- **Messages** of some failed connections, and of bodies that are cut off or malformed, have new wording. They are still `TypeError`s.
- **HTTPS on Linux:** a new connection takes about 10 ms longer, because each one reads the system's certificates. A request that reuses an open connection takes no longer. A replaced certificate file now takes effect without a restart.

**JavaScript syntax**

- No property access, call or template can follow `x++` or `x--` directly: `x++.y`, `x++[0]`, `x++()`, ``x++`t` `` and `x++?.y` are `SyntaxError`s, as in other engines. Write `(x++).y`. A `[`, a `(` or a template on the next line starts a new statement, where it used to continue the `x++`. After a declaration such as `const z = x++`, it is a `SyntaxError` unless `--compat-asi` is on. A `.` or `?.` on the next line always is (#3710).
- An arrow function used as a condition needs parentheses: `(() => {}) ? a : b` (#3710).
- An invalid regular expression that also repeats something too often, such as `/a{99999999}(/`, is a `SyntaxError` even in code that never runs (#3730).

**`goccia:semver`** (#3671)

- **Versions:** `=1.2.3` and `V1.2.3` are no longer versions. `valid` returns `null` for them and `satisfies` returns `false`, while `major`, `sort` and comparisons such as `gt` throw a `TypeError`. `clean` still turns `=1.2.3` into `1.2.3`.
- **Ranges:** `V1.2.3`, `==1.2.3`, `1.x.3` and `1.2-beta` are no longer ranges, so `validRange` returns `null`.
- **`{ loose: true }`** still accepts `=1.2.3` and `==1.2.3`, and now also `01.2.3`, but none of the others.
- **`sort` and `rsort`** sort the array they are given, where they returned a new one. Pass a copy to keep the order. `simplifyRange` sorts its array too.
- **Wrong types:** `clean` throws a `TypeError` for a value that is not a string, and `satisfies` for a number as the version, where they returned `null` and `false`. A range has to be a string, a `Range` or a `Comparator`: for a number such as `18`, `satisfies` returns `false` and `validRange` returns `null`, while `minVersion` and `intersects` throw a `TypeError`. The `intersects` method of a `Range` takes a `Range` and that of a `Comparator` a `Comparator`, no longer a string.
- **Prereleases:** with `{ includePrerelease: true }`, `^1.2.3` and `~1.2.3` no longer match `1.2.3-alpha`, and `coerce` keeps the prerelease.
- **Others:** the range `>*` matches nothing, where it matched everything. `coerce` with `{ rtl: true }` reads `1.2.3.4` as `2.3.4`, where it gave `4.0.0`.

**TypeScript**

- `let v: (x = n > { a: 1; b: 2 }) => void` is a `SyntaxError`, as in TypeScript (#3698).
- `n++! / 2` is also a `SyntaxError`; write `(n++)! / 2`. So is `import type yield = require("./m.js")`, because `yield` is a reserved word in modules (#3710).
- These are `SyntaxError`s too, as in TypeScript: a keyword of a type written with an escape, such as `\u0061ny`, `debugger` as a tuple element or type argument, such as `[debugger]`, and an arrow function's type parameter list that starts with `in`, such as `<in T,>(x: T) => x`. In JSX, so is an element after a `.`, such as `h.<div />` (#3716).

**Pascal hosts and builds from source**

- **Building:** install lwpt 1.0 or later and run `lwpt build --mode release` instead of `./build.pas --prod` ([guide](https://www.gocciascript.dev/docs/build-system)) (#3671).
- **Your own compile command** needs `-dHTTPCLIENT_UNICODE_STRINGS`, for WebAssembly also `-dHTTPCLIENT_NO_SOCKETS`, and the source folders of lwpt's `semver` and `httpclient` packages on its unit path. With a unit that uses lwpt's `cli` package, such as `Goccia.Application` and most `Goccia.CLI.*` units, it also needs `-dCLI_UNICODE_STRINGS` and that package's source folder (#3671).
- **Shared connections:** `CreateHTTPConnections` is gone. Pass `FetchOverNetwork` a `THTTPConnectionPool` from `HTTPClient.Connections`. Without one, each redirect opens a connection of its own. Most types of `HTTPTypes`, such as `THTTPExchangeEvent`, are now in `HTTPClient.Types`, and `TNetworkCancellation` is in `HTTPClient.Cancellation`. `THTTPRequestOptions` replaces `THTTPRequestPolicy` (#3671).
- **Several engines:** `SetSandbox` is refused on a thread that has an engine; use `Engine.Sandbox`. Where a thread has several engines, a hook such as `SetFileReadHook`, set before `Create`, reaches only the first; set it after each `Create` (#3706).


### 🐛 Fixed

- fix(engine): a read of a key no object holds keeps nothing, and array and job-queue growth stay within the memory limit (#3634, #3655, #3669) (#3717)
- fix(engine): early errors for a cover-initialized name in an assignment target, a rest element's initializer and a pattern beside the RegExp count limit (#3700, #2710, #3122) (#3730)
- fix(parser): read type keywords however written, and an optional call's type arguments (#3680) (#3716)
- fix(parser): report an error deep in nested loop heads in linear time, and refuse an arrow before `?`, a chain after `x++` and `let` in an erased import (#3642) (#3710)
- fix(ci): let the clean-up after a merge remove a worktree that was built with lwpt (#3734)
- fix(ci): start each PR benchmark run's stack at another place (#3727)
- fix(parser): a `;` ends a member of an object type anywhere in an expression inside a type, not only right after `as`, `satisfies`, `<` or `=>` (#3698)
- fix(engine): read a string module name as a name whatever its text, and load names built to collide in linear time (#3660, #3661) (#3705)
- fix(engine): pre-parse nested cover grammars once, exit 1 for a script that does not parse, and start test scripts off a 50 ms limit (#2857, #2858, #3683) (#3703) — the exit status is that of the `goccia` engine binary, which is in no release archive; the faster pre-parse also reaches `GocciaTest262Runner` and Pascal hosts with an unrestricted profile
- fix(parser): a `/` after `new C<X>` or an asserted type divides in type aliases, interfaces and `declare` declarations (#3685)

### 🚀 Added

- feat(embedding): an engine can have further realms with the host's web globals of their own (#3726)
- feat: build, test and format with lwpt instead of build.pas and format.pas, and fetch through its HTTP client (#3671)
- feat(engine): let one thread hold several engines, each apart from the others (#3706)

## [0.22.0] - 2026-12-27

### Highlights

#### Embedding in Pascal

- A host can run an engine in steps: `Start` runs a file, `Call` calls a function, and `RunPending(TimeoutMs)` runs what is left, with timers in real time and a wait that any thread can end ([guide](https://www.gocciascript.dev/docs/running-in-steps), #3600). `Run` works as before.
- `Engine.Values` gives counted handles that make, read, convert and call a script's values. They stay right across garbage collections, and a wrong use is a named error (#3662).
- A host can supply a module later. The import waits, a static one included, while timers and other requests go on (#3397, #3693).
- A script reads a module file only from the folder or read grant the host names. This breaks hosts whose scripts import files: see the upgrade notes (#3564).
- `Math`, `**` and `%` give the same bits on every platform, WebAssembly included (#3410).

#### Limits that hold

- A time limit now also ends regular expression searches, long spans in JSON, YAML and TOML, and whole-string built-ins such as `normalize` (#3384, #3386, #3484, #3502). On macOS a run now usually stops within a few milliseconds of its limit, where it could be up to 250 ms late (#3332).
- `--max-memory` counts large arrays, concatenations and strings that built-ins copy before they are made, so a script gets a `RangeError` it can catch (#3562, #3583, #3676).
- Deep recursion and deeply nested data that ended the process now throw an error a script can catch, or simply work (#3393, #3455, #3469, #3473).
- The limits also cover what a run loads before its entry, and the error names the file. A `--modules` file with an endless loop used to run on past `--timeout` and `--max-instructions` (#3658).

#### Web platform

- `fetch` sends `PUT`, `PATCH` and `DELETE`, each with a permission of its own (#3306), and reads gzip, deflate and Brotli responses (#3314). Requests to one server share connections (#3331), and on Linux they share one HTTP/2 connection when the server offers it (#3339).
- `fetch`, `Response`, `Headers`, `URL`, the encoders and the timers convert their arguments as Web IDL says (#3638, #3656).

#### TypeScript and JSX

- `enum` members without an initializer count up (#3185), and `namespace` declarations run as the code `tsc` emits for them (#3201).
- Code that slipped into a type used to disappear without a message. It is now a `SyntaxError` where it stands (#3480, #3550, #3592).
- More syntax is read: `x!: number`, `declare` fields and TypeScript's modifiers in any order (#3575), `const g = f<string>;` (#3571), and generic methods in object literals and index signatures in classes (#3691).
- `--strict-types` checks return types (#3190). JSX decodes character references such as `&amp;` (#3141), and errors in a JSX file name its own lines and columns (#3440).

#### Speed

- A program of 8,000 modules loads in 420 ms instead of 13,799 ms (production build, Linux x86-64) (#3556), and a module entry is parsed once instead of twice (#3171).
- Regular expressions with many alternatives, loops or empty groups compile in linear time (#3358, #3419), and `indexOf`, `split`, `replace` and their siblings search repetitive text in linear time (#3409).
- The first `localeCompare` of a process takes 4.3 ms instead of 55.6 ms (production build, Linux x86-64) (#3439).
- On Linux x86-64 the JIT compiles generator steps, `for...of` loops and objects that never leave their function (#3102).

#### Tests, console and sandbox

- The test library reaches Vitest 4.1.10's verdict in many more cases, and adds `expect.soft`, `toBeTypeOf`, `test.for` and `describe.for` (#3406, #3465, #3622). A test that waits for something that never comes fails alone, and the tests after it still run (#3699). A matcher from `expect.extend` also works inside `toEqual`, and an async one can be awaited (#3286, #3338).
- `console.log` prints dates, class instances, holes, cycles and more in Node 24's forms, applies format specifiers such as `%s`, and runs none of the value's code (#3478, #3533).
- A sandbox host can keep the files of a failed run with `--diff=json-contents`, and set the working directory with `--cwd` (#3343).
- WebAssembly runs under a limit take about 1.07 times as long as runs without one, where they took 2.34 times as long (14 AWFY workloads, Node.js 24, Apple silicon) (#3297).

#### Fixed: missed regular expression matches on x86-64

- In 0.18.0 to 0.21.0 on x86-64 (Linux, Windows and macOS), a regular expression used on several very long texts could miss a match, and some patterns took seconds instead of milliseconds. The fault was in the compiler those releases were built with (#3678).

#### Upgrade notes

Code, tests or output that worked in 0.21.0 can behave differently.

**For everyone**

- **Bytecode:** the format is version 211, where 0.21.0 wrote 205. A `.gbc` file compiled by 0.21.0 is refused and must be compiled again.
- **Network permissions:** a `net` grant without a method list now also allows `PUT`, `PATCH` and `DELETE`, and a deny that lists `GET+HEAD+POST` no longer blocks the whole host. Write a read-only grant as `GET+HEAD host`, and a full deny without a method list (#3306).
- **Endless timers fail the run:** a run whose timers keep starting timers stopped silently after 10,000 callbacks and counted as a success. It now fails with `Timer limit reached`. In `GocciaTestRunner` only a test or file that waits for such timers fails, as before, now with this message (#3552).
- **Results of `Math`, `**` and `%`:** the last bit can differ from 0.21.0 on native builds. Update snapshots and exact comparisons that hold such values (#3410).
- **`ShadowRealm.prototype.importValue()`** of a project file needs a `read` grant, as a computed `import()` does (#3541).
- **Limits:** a script close to `--max-memory` or `--max-instructions` can now reach it, because more work is counted: concatenations and large arrays before they are made, matches of `replace` and `split`, and the loops of native built-ins (#3384, #3386, #3562, #3583, #3676). Files loaded before the entry, such as those of `--modules` and `--globals`, count against every limit too (#3658). A string longer than 536,870,888 code units is a `RangeError` (#3676).

**TypeScript**

- **A type or a type-only declaration needs its `;`.** `type A = 1` without one used to erase the next statement, often the rest of the file, without a word. It is now a `SyntaxError`; add the `;`, or use `--compat-asi`, where the next line runs (#3592).
- **Code inside or after a type** is a `SyntaxError` instead of being erased, such as `let x: number + 2;`, `v as any ++;` or `let r: Foo<n = 5>;`. So are declarations without all their parts, such as `type T;`, `interface D;` or `declare class C;` (#3103, #3112, #3124, #3480, #3550, #3592).
- **Forms TypeScript refuses** are refused: `Foo<>`, JSDoc types such as `?string`, `((x)) => 1`, `get x?() {}`, and `debugger` or an escaped keyword as a type's name (#3143, #3550, #3592, #3621, #3691).
- **Line breaks:** the `extends` of a conditional type must be on the line of the type before it, with or without `--compat-asi` (#3550, #3592). Without `--compat-asi`, a modifier such as `private` alone on the line before its field is a `SyntaxError` (#3575).
- **`<` … `>` holds type arguments only when all of it reads as types,** so `new Foo < (b - 1) > (v)` is now a comparison, in `.js` files too. In `.ts` files more is read as type arguments: `f<-1>(x)` is a call, and `a < b >` at the end of a line is no comparison. Put parentheses around the side you mean: `(a < b) > c` (#3441, #3526, #3571).
- **Casts and pattern matching:** `v as (x: unknown) => unknown is 5` is now a cast. Write `(v as (x: unknown) => unknown) is 5` for the match (#3691).
- **`--strict-types`:** a returned value that does not fit an annotated return type throws a `TypeError`, and a `return f()` in such a function is no longer a tail call (#3190).

**JavaScript syntax**

- These ran and are now a `SyntaxError`: an unparenthesized arrow function after `await` (#3229); `this #a` without a dot (#3215, #3219); a decorator that is not a name, dotted names, one call of those or `@(expression)` (#3563); an import binding named `let` through an escape (#3653); `in` in the `using` initializer of a `for(;;)` head (#3653); `break` without a label in a labelled block outside a loop (#3327); `await` or `yield` in the `extends` clause, a computed key or a decorator of a class inside the parameters of an async or generator function (#3198); and a line that starts with `/` after `new X` without parentheses, which now divides (#3173).
- Inside a loop or `switch`, a `break` without a label in a labelled block now leaves that loop or `switch`, where it left only the block. Write `break label` to leave the block (#3327).
- ``new tag`text`.x`` makes an object of the member `x`, as in Node; it used to read `x` from the new object (#3441).
- A decorator's `context.name` is `"2"`, not `2`, for a computed integer key, and a symbol for an anonymous class at a symbol key (#3581).
- `--warning-unsupported-features` still skips syntax that is switched off, but the skipped code has to parse (#3667). A malformed `for...of` head is a `SyntaxError` (#3107, #3653).

**JSX**

- Character references are decoded: `&amp;` gives `&`. Remove any decoding of your own (#3141).
- `<x.y />` passes the value of `x.y` to the factory, not the string `"x.y"` (#3659). `{a, b}` in an attribute or in text is one value, `b` (#3635).
- `@jsxFactory` and `@jsxFragment` take a name or dotted names; any other value is ignored (#3635).
- In every file except `.ts` and `.mts`, write `export default <T,>(x: T) => x` for a generic arrow function; a bare `<T>` there is now read as an element (#3290).

**Built-ins and web APIs**

- **`fetch`:** it checks all its options and rejects with a `TypeError` where it ignored an invalid `mode`, `cache`, `credentials` or `referrer` (#3656). Compressed bodies arrive decoded, while `content-length` stays as sent (#3314). `Response.statusText` is `""` over HTTP/2 (#3339). A `101` answer rejects (#3353).
- **Arguments:** a Symbol where a web API wants a string, and a BigInt or Symbol where one wants a number, throw a `TypeError` (#3638, #3656).
- **Global object:** `Object.keys(globalThis)` lists web platform globals such as `performance` and `atob`, where it was empty (#3181).
- **Clocks:** `event.timeStamp` uses the clock of `performance.now()`, and `console.time` prints fractions of a millisecond (#3239). Under `--deterministic` the clocks no longer start to move after the first timer (#3225).
- **`structuredClone`** refuses a `ShadowRealm`, FFI objects and module sources with a `DataCloneError` (#3131).
- **Inherited read-only properties:** a strict write to one held by a module namespace, a `String` object or a frozen array (its `length`) throws a `TypeError` where it made an own property, as in `Object.create(namespace).x = 1` (#3162).
- **`Function` constructor:** arguments that form a function only once they are joined are a `SyntaxError` (#3610).
- **Temporal and Intl:** `Temporal.Duration` refuses `"P5"`, which it read as five years (#3210). `trailingZeroDisplay: "stripIfInteger"` and the `roundingMode` of `Intl.PluralRules` take effect (#3100, #3130).
- **YAML and TOML:** a decimal YAML integer past 64 bits is a number, where it was a string; quote it to keep its digits. A hexadecimal or octal one, which was read as a wrong number, is now the nearest number. A TOML hexadecimal, octal or binary integer past 64 bits is a `SyntaxError` (#3420).
- **`goccia:semver`:** `1.2.3 - 2.3.4` is a range that includes both ends (#3501).

**Tests**

- **Deep equality** compares what it ignored: `new Date(0)` no longer equals `new Date(1)`, nor `/a/` `/b/`, nor a `match` result a plain array. The same holds for `URL`s, symbol keys, subclasses and iterables (#3149, #3406, #3465). Under `toEqual`, an element or key holding `undefined` no longer equals an expected matcher that accepts `undefined` (#3278).
- **`toMatchObject`** accepts more, so `expect(0).not.toMatchObject({})` now fails, but it compares a `Date` in full (#3149, #3232).
- **`expect.assertions(n)`** counts calls of `expect`, not matchers (#3622).
- **`describe.todo`** calls its function, to list the tests in it as todo, so other code in the function runs too. A `test.only` inside `describe.only` runs alone, without the suite's other tests (#3699).
- **Custom matchers:** await an async one, or its failure is an unhandled rejection (#3338). `this.equals` does not look into a `Set` or `Map` unless you pass `[this.utils.iterableEquality]` (#3286). An object with an `asymmetricMatch` function is a matcher (#3622).
- **`test.each`:** titles are filled as in Vitest, so `%s` of an array gives `1,2`. A snapshot stored under an old title is reported missing on CI; run once with `--update-snapshots` (#3340, #3457, #3566). A table's rows are spread only when every row is an array (#3654).
- **Snapshots:** an instance of a typed array, `ArrayBuffer` or `DataView` subclass prints under its own class, a spy under its method's name, and an unpaired surrogate is kept. Update them once (#3157, #3401, #3417).
- **Timers:** one that throws in a hook fails that hook or its test, not the next test. After the last hook such an error was lost and the file passed; now the file fails (#3568).
- **Text and reports:** failure messages have new wording (#3383, #3457, #3478). An error in a JavaScript `--globals` or `--modules` file names that file, line and column (#3488); for a data file the message names the file (#3505). Coverage of JSX files uses the file's own lines (#3506).

**Console, sandbox and command line**

- **`console.log`** applies `%s`, `%d` and the like when more arguments follow. Log untrusted text as `console.log("%s", text, value)`. A `Date`, a class instance, a cycle and others print as in Node 24, and a getter prints as `[Getter]` (#3478, #3533).
- **Shell:** `await` on a `$` command runs it (#3345), and `cd` in `$` also moves `fs`'s relative paths (#3343). `sed` refuses what GNU `sed` refuses, such as `3p5p`, and `s/a/b/2g` replaces from the second match on (#3321, #3335, #3352, #3373).
- **Copying:** `--copy` stops at a directory it cannot read. On a volume that ignores case, write-back skips a script's `readme.md` instead of replacing `README.md`, and exits 1 (#3520). `--diff=unified` marks every line of a changed file, where it marked only the first (#3375).
- **File names** are UTF-8 in every locale on Linux and macOS. A path argument or working directory in other bytes ends the run with exit 2 (#3538).
- **Reports:** a program read from stdin is named `<stdin>`, without a directory (#3615), and under `--source-type=script` a failed static import names the file as you gave it, not by its absolute path (#3670).
- **`GocciaBundler`:** an `output` set in a config file no longer writes through a hard link on Linux and macOS. Its derived source map no longer writes through a symbolic link, nor on Linux and macOS through a hard link. Use `--output` for that (#3104, #3111).

**Pascal hosts**

- **Name the folder scripts may import from.** `Capabilities` grants nothing until it is set, and the engine no longer guesses the project, so a script's file import throws `PermissionDenied`. Add `Engine.ProjectRoot := DiscoverProjectRoot(FileName);`, or name a folder of your own. That covers imports with a literal path; a computed `import(name)` needs a `read` grant. Modules the host supplies need nothing (#3564).
- **Unit names:** most units of `source/shared` have the prefix `Goccia.`, such as `Goccia.TimingUtils` and `Goccia.FileUtils`, and `Shared.inc` is now `Goccia.inc` (#3586).
- **Threads:** an engine refuses calls and `Free` from a thread other than its own with `EGocciaValueError` (#3662).
- **`Profile.Restricted := False`** now reads the whole language in the entry too. In return, an unrestricted script entry no longer reads JSX (#3235).
- **Import settings** such as `Resolver` and `Capabilities` take effect when they are assigned and hold between runs. Keep an object you assign alive, or assign `nil` before you free it (#3521).
- **Exceptions from `OnConsole`** end the script without its `catch` and `finally`, and `Run` raises them (#3662). A module that fails after its top-level `await` waited fails its run in every host (#3596).
- **`Deterministic` together with `HostEnvironment`** is a `TypeError` (#3225), and a fetch transport can receive `PUT`, `PATCH` and `DELETE` (#3306).
- **`TGocciaSandboxHost.DiffText`** takes a format instead of a Boolean: write `sdfUnified` for `True` and `sdfJson` for `False`, with `Goccia.CLI.SandboxMode` in `uses` (#3343).
- **Compiler:** build with Free Pascal 3.3.1+22, which `toolchain.lock` pins. `build.pas` still accepts older 3.3.1 builds, but with those the engine can keep the missed regular expression matches on x86-64, and a 32-bit Windows build can be wrong (#3639, #3678).
- **Your own compile command** needs `source/generated` on its include path, ahead of an old `build/engine/gen`. If you make your own `Goccia.PreludeSnapshot.inc`, put its folder before both, or the empty one in `source/generated` is used (#3560).


### ⏪ Reverted

- revert: cancel every superseded main CI run again (reverts #3205) (#3207)

### ⚡ Performance

- perf(engine): a stack trace checks a prelude frame with no exception frame, and a short trace needs no heap buffer (#3663) (#3674)
- perf(modules): a program loads in time linear in its modules, and a namespace through export * in time linear in its names (#3016) (#3556)
- perf(compiler): a module compiles as fast as the same script (#3164) (#3442)
- perf(engine): a run under a deadline takes the last run's timer thread instead of starting one (#3426) (#3446)
- perf(engine): a cloned engine starts in the memory the last one left (#3427) (#3444)
- perf(intl): the first localeCompare or toLocaleString in a process no longer spends most of its time listing ICU's locales (#3439)
- perf(temporal): a thread makes the Chinese and Dangi calendars' caches on its first such date (#3425) (#3429)
- perf(testing): importing vitest compiles nothing, and built-ins a script changed do not reach the shim (#3404) (#3407)
- perf(vm): run a built-in's small callback without entering Execute (#3315)
- perf(engine): turn an integer into a string without an RTL string or an exception frame (#3307)
- perf(wasm): a run under a limit counts its instructions in a fast loop (#3297)
- perf(temporal): find a time zone's alias by binary search and its identifier without parsing (#3298)
- perf(engine): compile generator steps, for-of loops and objects that never escape (#3102)

### 🌐 Website

- feat(website): the docs have a search (#3385)
- feat(website): the Installation page starts with the command for your system (#3387)
- feat(website): the Sandbox page shows what a script can reach, and runs it in the browser (#3382)
- feat(website): the docs menu and /docs follow what a reader wants to do (#3380)
- fix(website): the Windows installer brings the ICU libraries its programs load (#3379) (#3381)
- fix(website): the installer creates the directory it installs into (#3376) (#3378)
- feat(website): the menu has six entries, and Home says what GocciaScript is with examples that run (#3371)
- feat(website): the Compatibility page leads with the count and what it does not cover (#3366)
- feat(website): a Results page says what is tested and how the latest runs went (#3362)
- fix(website): the keyboard can leave the code editors, and a screen reader names them (#3364)
- docs(website): the website and VISION.md name the engine settings that exist (#3360)
- feat(website): the Performance page opens with the results and sends one view (#3350)
- fix(website): amber links and buttons in the light theme read at 4.5:1 (#3356)
- perf(website): Home loads 311 KB of JavaScript instead of 545, and a build fails when a page grows (#3351)
- feat(website): the site has its own Astryx theme, with code on dark panels (#3326)
- fix(website): the phone menu closes when a link in it is followed (#3324)
- build(website): move to Astryx 0.7.33, with its agent guide and checker (#3316)
- feat(website): show the new cup-and-drop logo everywhere the project shows one (#3294)
- fix(website): docs code keeps its language, and diagrams are drawn (#3295) (#3311)
- fix(website): components keep their spacing and the chosen theme holds everywhere (#3296)
- feat(website): the test262 figures count tests, not runs (#3304)
- fix(website): no image answer can hold the site build: external images are sized under one time limit and a byte cap (#2905) (#3170)
- fix(website): the site build asks a failed release request again and waits out the nightly's replacement (#2972, #3134) (#3144)

### 🏗️ Internal

- docs(timers): a timeout past 2^31 - 1 stays 1 ms, recorded as a departure from HTML (#3645) (#3696)
- test(regexp): a regex reused on several long subjects finds the match in each (#3688)
- test(engine): the 100 ms limit of a call is measured by the limit's own clock, so a Windows clock step no longer fails the check (#3684)
- build: compile with FPC 3.3.1+22, so that a regex on x86_64 finds its match in long subjects (#3678)
- build: compile with FPC 3.3.1+21, which lets i386-win32 build at -O4 (#3639)
- test(http): two connection tests wait until a server's close or bytes reach the client instead of failing at random on macOS (#3602) (#3604)
- refactor(shared): give the shared units the Goccia prefix so they compile beside other packages (#3586)
- test(cli): the check of an aborted fetch's worker waits longer on a slow machine instead of failing (#3587) (#3588)
- test(string): the search speed checks no longer fail a linear search on a busy machine (#3597)
- test(engine): the importValue case of the import rules test grants the read it now needs (#3570)
- test(engine): the first-use set-up test reads the host's preludes from their snapshot, so it stays well inside its 300 s limit (#3561)
- docs(adr): record that GocciaScript builds, tests and ships as an lwpt package (#3559)
- test(engine): the engine's early-stop checks leave out the time to read the file, and hold on a busy machine (#3536) (#3546)
- docs(embedding): the capability audit page names the AuditSink property, and says what a host sees when its sink raises (#3528) (#3529)
- test(engine): the abort check of a JSON.parse asks while values are read, not while its text is copied (#3503) (#3504)
- chore(changelog): name `flat` and `Reflect.set` in the entry of #3455 (#3468)
- test(cli): the checks that a parse stops at --timeout allow for giving its memory back (#3454)
- docs(adr): two decision records no longer hold the same text, so the docs check passes again (#3462)
- docs: comments no longer name the removed EnableEval and EnableShadowRealm (#3370)
- ci(release): the Homebrew formula's pull request merges itself once the tap's checks pass (#3347)
- ci(release): each release proposes itself to the Homebrew tap (#3302)
- test(cli): a timing check no longer fails when a busy runner slows the compile it measures (#3292) (#3293)
- ci: run only the pull-request jobs that read a changed file (#3191) (#3288)
- docs(performance): public text reports measured performance and sets no target (#3285)
- ci: the cli jobs run the latest Bun release (#3279)
- test(json5): JSON5.parse names a refused character outside the BMP whole at every place it can name one (#3153) (#3250)
- ci(macos): the Intel macOS jobs switch Spotlight indexing off, so their compile and test steps no longer share the runner with it (#3200) (#3216)
- test(cli): judge the BigInt Map and Set check by how its time grows in one process, not one run against 2,000 ms (#3206) (#3218)
- chore(skills): sync provisioned skills (#3188)
- test(cli): judge the nested-parse speed checks by how time grows inside one process, not one run against a fixed time (#3168) (#3197)
- ci(build): fault-build builds its programs several at a time, as build now builds its applications, so it takes about half as long on macOS (#3172) (#3183)
- test(engine): the Map iterator regression script finishes under GC stress inside the workflow's 30-minute limit (#3194)
- ci(pr): report comment steps try a failed GitHub API request again instead of failing the job on one 5xx (#3189) (#3192)
- docs: say the public API is what is exported, with no separate public and internal list (#3184)
- docs(contributing): ask for a Pascal test only where a JavaScript or CLI test cannot reach (#3178) (#3182)
- chore(skills): remove find-skills so agents stop picking skills from the skills.sh leaderboard (#3180)
- chore(jetstream): bump pin to 19027ebd (#3101)
- chore(skills): sync provisioned skills (#3099)
- test(cli): the CLI --timeout timing checks take up to three attempts when a busy machine skews one run (#3150) (#3166)
- test(regexp): measure compile-cost growth in alternating paired rounds so the checks hold under load (#2979) (#3151)
- chore(delivery): a merged worktree that holds only generated files is removed by the clean-up after a merge (#3140)
- test(parser): fail the nested-type speed checks on a super-linear parse, not on a slow runner (#3110)

### 🐛 Fixed

- fix(testing): a todo suite is collected and reported as todo, .resolves and .rejects fail as Vitest does, and a test nothing can settle fails alone (#3647, #3648, #3675) (#3699)
- fix(engine): every limit bounds what a run loads before its entry, and the benchmark runner names a memory limit (#3624, #3625, #3626) (#3658)
- fix(compiler): a discarded expression leaves no value it made in a register, so a loop of new URL(big); no longer has every other call refused (#3687) (#3709)
- fix(parser): warning mode reads a skipped statement as the parser does with its option on, and a jump to a stripped label keeps its target or is refused (#3585) (#3667)
- fix(parser): read type syntax where TypeScript has it: generic object-literal methods, class index signatures, `<<` type arguments, predicates after `as`, reserved names in types (#2746) (#3691)
- fix(engine): a string past the longest length throws before it is made, prepends write in place, and native list loops stop at the memory limit (#3569, #3616, #3580) (#3676)
- fix(parser): a for head is read once, as the loop it is, and a binding named let through an escape is refused in strict loop heads and imports (#3091) (#3653)
- fix(fetch): convert the arguments of Response, fetch, Headers, TextEncoder, TextDecoder, AbortSignal and the timers in Web IDL order (#3628) (#3656)
- fix(engine): a source longer than any string is refused instead of looping for ever (#3672)
- fix(engine): refuse a bytecode module record whose parts disagree, and locate a Script's failed import at its run name (#3670)
- fix(parser): a `/` after `new C<X>` or an asserted type divides inside brackets and templates in arrow parameters and in types (#3668)
- fix(jsx): read a `<` in a type as type syntax and allow an element after a block's `}`; a tag name may hold a dash, and a member tag name is a value (#3659)
- fix(testing): .each spreads a row only when every row is an array, a snapshot matcher that stops early keeps its entry, and the playground lists a file's tests (#3612, #3613, #3620) (#3654)
- fix(parser): a return-typed arrow in a conditional is found whatever its body holds, and `((x)) => 1` and `get x?() {}` are refused (#3549, #3565, #3553, #3542, #3543, #3567) (#3621)
- fix(parser): a destructured parameter's computed key can be an expression in a type argument list (#3651)
- fix(engine): a run no longer waits for an Atomics.waitAsync that nothing can end (#3601)
- fix(engine): a module has one deferred namespace, a specifier is resolved as written, and a stdin module is `<stdin>` in every report (#3013) (#3615)
- fix(parser): code in or after a skipped type declaration, type parameter list or type-only import is a SyntaxError, not erased (#2693, #2828, #3070, #3519) (#3592)
- fix(cli): a `--module` name and an `--add`, `--remove` or `--update` key are read as UTF-8 in every locale, and write-back has no locale skip (#3627) (#3632)
- fix(web): URL, URLSearchParams, atob, btoa, TextEncoder, Blob.slice and the console's labels convert a string argument as Web IDL does, so a Symbol throws a TypeError (#2776) (#3638)
- fix(jsx): text in an element's braces stays one value of its call, and type parameters on the line after a name stay types (#3603, #3495, #3607) (#3635)
- fix(testing): goccia --test applies its time, instruction and stack limits, and both runners name a spent limit by its own text (#3578, #3579) (#3636)
- fix(engine): under `--max-memory` a concatenation and a string a built-in copies in are refused before they are made, so the script's `catch` block runs (#2890, #2891) (#3583)
- fix(cli): a file name is the UTF-8 of its text in every locale, so a path names the same file under C and ISO-8859-1 (#2910, #2907, #2915, #2888) (#3538)
- fix(parser): warning mode skips every for loop whose head the loop can read, and a skipped body ends where its statement ends (#3530, #3532, #3547, #3584) (#3606)
- fix(engine): the Function constructor runs none of its text, and a.length = v takes the current length when converting v freezes the array (#2820, #2829) (#3610)
- fix(engine): a module that throws after its top-level await waited fails its run in every host (#3596)
- fix(testing): a test run the memory limit refuses names its RangeError, in goccia --test and GocciaTestRunner (#3557) (#3582)
- fix(testing): a test.each title prints as Vitest prints it, and each matcher makes the reads Vitest's message makes (#3450, #3263) (#3566)
- fix(parser): class members are read as TypeScript reads them: a field's !, a typed field before }, declare fields, and TypeScript's modifiers and static in any order (#2768, #2732, #2727, #2770, #2728, #2744, #2745) (#3575)
- fix(engine): a timer that throws in a test's hook fails that test or hook, not the next test (#3568)
- fix(parser): type arguments are erased on a value without a call, in a return-typed arrow body in a conditional and on a decorator call (#3443, #3475, #3523) (#3571)
- fix(decorators): a decorator's context.name is a string or a symbol for every computed key (#3537) (#3581)
- fix(engine): under --max-memory a large cell counts the nursery before it joins old space, and a limit the set-up cannot fit is a fatal limit error (#2892, #2825) (#3562)
- fix(modules): a module that takes a namespace import can be imported after an importer of it failed to link (#3573) (#3576)
- fix(modules): a data module's parse error names its specifier when the file name holds "=" (#3524) (#3577)
- fix(parser): a body that warning mode skips divides where it divides, and a decorator the grammar does not allow is a SyntaxError (#3477, #3471) (#3563)
- fix(engine): the host parses the JSON it is given with the engine's own JSON.parse and reads a config and a module descriptor by their own keys, whatever an earlier script did (#3507) (#3558)
- fix(parser): code inside, before or after a type is a SyntaxError where it stands, not erased with the type (#2694, #2677, #2688, #3470) (#3550)
- fix(engine): an import() leaves nothing behind once it has settled or was dropped (#3539)
- fix(engine): each run has its own budget of virtual timers, and one that spends it fails (#3552)
- fix(engine): ShadowRealm.importValue() needs a read grant for a project file, as a computed import() does, and its failure names the call and the grant (#3527) (#3541)
- fix(jit): a float array's NaN element is NaN in compiled code, whatever its bytes are (#3551)
- fix(engine): FFI.union stays a union, and a subclass of a built-in keeps its prototype, when the program's code calls another built-in inside the call (#3540)
- fix(parser): a type alias reads its type parameter list across line breaks under ASI, as a class does (#3109) (#3525)
- fix(engine): an import() between two runs uses the engine's resolver, checks and read policy, and one queued while the host environment loads is judged too (#3510) (#3521)
- fix(engine): structuredClone refuses a function without running its code, and toTemporalInstant ignores what a script did to Temporal (#2940, #3413) (#3522)
- fix(sandbox): copy-in stays inside its tree and stops at what it cannot read, and write-back keeps the host's spelling (#2913, #2911, #2887) (#3520)
- fix(bytecode): a bytecode file in which two instructions share an inline cache is refused (#3435) (#3518)
- fix(parser): a comparison with a bracketed expression between `<` and `>`, such as `new Foo < (b - 1) > (v)`, is no longer read as type arguments (#2680) (#3526)
- fix(coverage): the coverage report of a JSX file names its own lines and columns (#3437) (#3506)
- fix(parser): a stray `/` where no expression starts is reported where it stands (#3438) (#3480)
- fix(cli): a --globals or --modules data file that does not parse is named in the report, which no longer points at the entry (#3481) (#3505)
- fix(engine): hashing a long string that becomes a Map, Set or property key, or a symbol, stops at a time limit (#3476) (#3502)
- fix(engine): recursion on a file thread uses the thread's whole 64 MiB stack on Linux and Windows, not the size of the main thread's (#3461) (#3489)
- fix(npm): a signal that aborts while a script starts stops the run at once, with the files written so far (#3485) (#3490)
- fix(cli): an error in a `--globals`, `--modules` or `--host-environment` module names its own file and line, not the entry at 0:0 (#3422) (#3488)
- fix(semver): a hyphen range such as `1.2.3 - 2.3.4` is an inclusive interval, not two exact versions (#3496) (#3501)
- fix(engine): string built-ins stop at a time limit, and split, DataView, bind and the az, lt and tr case mappings match the specification (#3433, #3434, #3472, #3474) (#3484)
- fix(parser): a lone surrogate as a module export name gets a suggestion that names its missing half (#3132) (#3483)
- fix(npm): a `timeoutMs` of 24.8 days or more is refused with the largest value, instead of ending the run at once (#3491) (#3492)
- fix(build): a development build of a Pascal test compiles its own units, not the ones a production build left (#3482) (#3487)
- fix(cli): a script path that names a pipe, such as <(…) or /dev/stdin, is read to its end and run (#3118) (#3447)
- fix(console): console.log prints dates, regexes, holes, keys and cycles as Node 24 does, and runs none of the value's code (#3448, #3449, #2834) (#3478)
- fix(parser): an arrow function parameter's default may hold type arguments with a comma, as in `new Map<string, number>()` (#2833) (#3479)
- fix(testing): deep equality compares iterables, array keys and errors as Vitest does (#3431) (#3465)
- fix(engine): deep recursion on a native stack of 1 MiB or less throws a RangeError instead of ending the process (#3451) (#3473)
- fix(engine): a direct eval in global code sees the with object and stays strict, and its var conflicts with every block around it (#3436, #3458, #3459) (#3464)
- fix(yaml): a short document whose collection keys grow to gigabytes of text throws instead of ending the process (#3467) (#3469)
- fix(engine): `flat` on a deeply nested array and `Reflect.set` up a long prototype chain no longer end the process (#2788, #2789) (#3455)
- fix(testing): a failure message names a function or class, and console.log prints symbol keys (#3414, #3432) (#3457)
- fix(regexp): a pattern with hundreds of thousands of optional items or empty alternatives compiles instead of ending the process (#2824) (#3456)
- fix(jsx): an error in a JSX file names its own line and column (#3133, #2753) (#3440)
- fix(parser): a wrong token in a declaration's head is reported where it stands (#3136, #3137) (#3445)
- fix(parser): members and typed templates go on with the callee of `new` (#3441)
- fix(engine): an assignment looks a global name up before its value runs (#3396) (#3430)
- fix(engine): a run stops sooner after its deadline on a busy Mac, in a loop over regular expression matches and in a long repeat (#3408) (#3428)
- fix(data): a TOML or YAML integer past 64 bits is never another number (#3418) (#3420)
- fix(testing): align deep equality with Vitest on symbol keys, key order, own indices and entries below arrays (#3262) (#3406)
- fix(engine): built-ins use the realm's own helpers when a script has replaced them (#3421)
- fix(regexp): patterns with many loops, empty groups or literals compile in linear time (#3333) (#3419)
- fix(testing): a snapshot names a subclass of a typed array by its class, as Vitest does (#3398) (#3417)
- fix(string): a search in repetitive text takes linear time in indexOf, lastIndexOf, includes, split, replace and replaceAll (#3389) (#3409)
- fix(engine): the JSON, YAML and TOML parsers stop at a run's limits inside long spans (#2999) (#3386)
- fix(testing): a snapshot serializer's printer writes short forms, cuts and spacing as Vitest does (#3395) (#3401)
- fix(engine): strict code throws when a global name's owner leaves the prototype chain while the name is looked up (#3399)
- fix(website): an engine download that stops ends with an error, and a slow one goes on (#3400)
- fix(engine): functions inherit a prototype property and list their own in its place (#3155, #3156) (#3394)
- fix(toml): a key or table header of very many parts no longer ends the process (#3390) (#3393)
- fix(regexp): a search and the loops over its matches look at the run's limits (#3336) (#3384)
- fix(tests): run AfterAll once when AfterAll raises in Pascal unit tests (#3145) (#3392)
- fix(testing): matchers resist test-file changes and print their samples (#3348, #3349) (#3383)
- fix(npm): npx gocciascript runs a file directly below /, by sharing the whole file system with its module (#3377)
- fix(sandbox): --diff=unified marks every line of a changed file (#3374) (#3375)
- fix(sandbox): sed refuses q after two addresses, so 1,2q stops with an error (#3368) (#3373)
- fix(wasm): a script imports the files beside it when the host shares its directory as /, ../.. or a short name (#3281) (#3372)
- fix(build): the source build works from its documented steps, on Windows too (#3367)
- fix(regexp): compile single-character alternatives without quadratic cost (#3147) (#3358)
- fix(sandbox): sed needs a ; or a line break between two commands, so pd and 3p5p are refused (#3341) (#3352)
- fix(testing): a failure message prints an asymmetric matcher inside a value as it prints one on its own, not as {} (#3265) (#3340)
- fix(fetch): read past interim responses to the final one (#3353)
- fix(sandbox): await on a shell command runs it, and .quiet() keeps its output (#3344) (#3345)
- fix(testing): await an async expect.extend matcher, and finish comparing matchers that hold themselves (#3264, #3276) (#3338)
- fix(regexp): the empty pattern with u or v never matches inside a surrogate pair (#3337) (#3342)
- fix(jit): a strict store to an undeclared global keeps its value across a collection (#3160) (#3346)
- fix(sandbox): sed s takes one number and g and p once each, reads 02 as 2 and skips blanks before a flag (#3328) (#3335)
- fix(engine): a run under a time limit stops on time on macOS, and a waiting run stops at the deadline (#3018) (#3332)
- fix(regexp): a back reference matched backwards under u or v never starts inside a surrogate pair (#3329) (#3334)
- fix(wasm): a script imports data files when the host preopens its directory under a relative name (#3282) (#3330)
- fix(compiler): break, continue and return through finally reach the right loop (#3327)
- fix(intl): a time zone name outside ASCII is a RangeError on macOS too (#3310)
- fix(sandbox): grep and sed patterns, cut -c and tr take a character outside the BMP as one character, and sed s///Ng replaces from the Nth match (#3268, #3269) (#3321)
- fix(wasm): the directory the host preopens works as a --copy source, a directory argument and --config (#3289) (#3300)
- fix(gc): a small cell is not born old when a key or shape charge cuts the nursery short (#3320)
- fix(jsx): a division after a number that ends in a dot is not read as a regular expression (#3317)
- fix(jsx): comparisons in two attributes or children of a .tsx element stay apart (#3312)
- fix(jsx): a method named delete can have type parameters in a .tsx file (#3303)
- fix(jsx): read white space outside ASCII as white space around an element (#3299)
- fix(testing): make expect.extend matchers asymmetric and give them Vitest's equals (#3254, #3255) (#3286)
- fix(wasm): a program from stdin runs with its output and errors when the host preopens no directory (#3283)
- fix(jsx): export default takes an element, a fragment or a regular expression (#3290)
- fix(testing): toEqual counts the defined keys of both sides, reading every value, before it compares them (#3251, #3221) (#3278)
- fix(jsx): new with an element constructs what the element is, not the factory (#3277)
- fix(parser): report a forgotten async at the await, and read a setter's parameter as the setter's own code (#3267)
- fix(jsx): read a new expression's type arguments in .tsx where the parser does (#3266)
- fix(sandbox): a shell command takes a character outside the BMP as one character (#3246) (#3261)
- fix(ci): every artifact download is tried once more when its first try fails (#3233) (#3259)
- fix(testing): inside an asymmetric matcher, toStrictEqual counts a key holding undefined as missing, as Vitest does (#3237) (#3257)
- fix(testing): toEqual and toStrictEqual compare a Set member or Map entry with every candidate, as Vitest does (#3236) (#3256)
- fix(engine): a decimal string whose exponent past 1,000,000 is cancelled by its digits keeps its value (#3161) (#3249)
- fix(ci): every artifact upload is tried once more when its first try fails (#3167) (#3244)
- fix(sandbox): a refused shell flag or sed command outside the BMP is named whole, not as U+FFFD (#3243) (#3248)
- fix(testing): a test file given by a bare name writes its inline snapshot in the working directory (#3222) (#3247)
- fix(testing): deep equality pairs a value met again on its path with its first partner, as Vitest does (#3208) (#3240)
- fix(lexer): a syntax error names a refused character outside the BMP whole, not as U+FFFD (#3234) (#3245)
- fix(testing): toMatchObject matches any value against a shape without keys, and a snapshot's property shape skips Object.prototype, as Vitest does (#3209, #3211) (#3232)
- fix(events): put an event's timeStamp on performance.now()'s clock (#3239)
- fix(engine): for...in over a Proxy lists the keys of its prototype (#3242)
- fix(jsx): divide after a type that ends in type arguments (#3241)
- fix(parser): refuse every unparenthesized arrow function after await (#3229)
- fix(compiler): keep the reference inside a parenthesized optional chain (#3238)
- fix(engine): run the whole language through TGocciaEngine.Run when Profile.Restricted is False (#3163) (#3235)
- fix(engine): free an ended engine's closure cells (#3227)
- fix(timers): keep a deterministic run's clocks fixed after a timer (#3225)
- fix(parser): take an operator or a line break after a new expression's type arguments (#3231)
- fix(parser): read a private name as a member only after . or ?. (#3219)
- fix(parser): report await in a plain arrow's parameters in a class static block, and read it as a name in class field initializers (#3230)
- fix(engine): link the AFL-instrumented fuzz harness again (#3228)
- fix(parser): accept a private name spelled like a keyword everywhere (#3215)
- fix(testing): toMatchObject matches Set and Map members as subsets and compares a cyclic shape in full once it closes, as Vitest does (#3046, #3047) (#3212)
- fix(temporal): refuse a duration text ending in a number without a unit (#3210)
- fix(ci): leave one main run to finish once none has succeeded for three hours (#3202) (#3205)
- fix(engine): accept await in an async arrow function inside a class static block (#3198)
- fix(testing): deep equality compares Dates, RegExps and Number, String and Boolean objects by what they hold, so new Date(0) no longer equals new Date(1) (#3048) (#3149)
- fix(engine): look for an unhandled rejection only among rejected promises (#3199)
- fix(runtime): make web platform global operations and attributes enumerable (#2944) (#3181)
- fix(parser): read a division after a bare new expression, and await an operand named as, from, static or let (#3173)
- fix(engine): report a function's prototype as present before it is read (#2960) (#3162)
- fix(engine): lex and parse a module entry once instead of twice (#3010) (#3171)
- fix(engine): convert long decimal strings to numbers in linear time (#2996) (#3169)
- fix(engine): the GC-stress and bytecode round-trip sweeps run each test file through GocciaTestRunner and fail a file whose plain run does not pass (#3165)
- fix(json5): count all line ends and report invalid key escapes at backslash (#2810) (#3158)
- fix(testing): keep lone UTF-16 surrogates in file and inline snapshots (#2859) (#3157)
- fix(engine): grade run262.py against GocciaT262 outcomes and fail gate.sh on regressions (#2826) (#3154)
- fix(tests): run AfterEach after failing Pascal unit tests so cleanup executes (#2896) (#3152)
- fix(modules): a source text module's source object has its realm's own ModuleSource constructor, no longer AbstractModuleSource (#2976) (#3148)
- fix(parser): `debugger` or an escaped keyword no longer names an interface, type alias, namespace or module, and a class head is refused at a `/` or a member after its type arguments (#3113, #3114, #3115, #3121) (#3143)
- fix(jsx): attribute strings and JSX text decode HTML character references such as `&amp;`, `&#65;` and `&copy;` (#2962) (#3141)
- fix(engine): a JSON, JSON5 or YAML module's namespace lists a lone-surrogate key once, under its own code units (#3012) (#3139)
- fix(structuredClone): a ShadowRealm, an FFI object or a module source throws DataCloneError instead of copying as a plain object (#2918) (#3131)
- fix(modules): an import whose specifier has a NUL fails with Module not found instead of loading the file named before the NUL (#2879) (#3127)
- fix(intl): trailingZeroDisplay "stripIfInteger" drops the fraction digits of a whole rounded number (#3097) (#3130)
- fix(scripts): isolate markdown file discovery self-test from enclosing git repositories (#3119) (#3129)
- fix(engine): a regular expression literal past 65,536 constants keeps its own pattern, and no table index wraps in its operand (#3000) (#3125)
- fix(parser): an ambient class, enum, namespace or module needs its body, so the statements after declare class C are no longer erased (#3108, #3075) (#3124)
- fix(parser): export default interface is read and erased as export interface is (#3072) (#3123)
- fix(cli): confine GocciaBundler derived source maps from config outputs (#3105) (#3111)
- fix(parser): a type alias needs an = and a type after it, so type T; and type T = ; are no longer erased (#3071) (#3112)
- fix(parser): an interface declaration needs its body, so nothing after it is erased (#3089) (#3103)
- fix(parser): a malformed for-of or for-in head with no `;` of its own is a SyntaxError at its token, not a for(;;) loop that warning recovery skips (#3067) (#3107)
- fix(cli): refuse malformed and unspellable confined config paths (#3104) — since #3538 only malformed paths are refused: file names are UTF-8 in every locale
- fix(builtins): sort leaves a length-1 receiver untouched; Intl takes strings and BigInts at their bounds and precision (#3100)

### 🚀 Added

- feat(embedding): every import, an entry's own included, waits for a module the host supplies later (#3693)
- feat(embed): the engine builds as a shared library that a C program uses on every tested system (#3665) — in the source only: no release archive contains the library yet, and its functions are temporary
- feat(embedding): hold an engine's values through counted handles (#3662)
- feat(engine): a Pascal host runs pending work in steps, with timers in real time (#3600)
- feat(testing): expect.assertions counts expect calls, a script's asymmetricMatch object is a matcher, and expect.soft, toBeTypeOf and test.for exist, as in Vitest (#3611, #3044, #3045, #3486) (#3622)
- feat(console): console.log applies format specifiers and names an object's class as Node 24 does, running none of the value's code (#3494, #3493) (#3533)
- feat(build): commit the engine's prelude includes so it compiles from a checkout (#3560)
- feat(engine): a host keeps part of the native stack free for its own natives (#3572)
- feat(embedding)!: a Pascal host names the folder a script's imports may read (#3564) — breaking for embedders: `TGocciaEngine` no longer guesses the project, and unset `Capabilities` refuse module files too. A host whose scripts import files adds `Engine.ProjectRoot := DiscoverProjectRoot(FileName);`, or names a folder or `read` grant of its own (docs/embedding.md, Capabilities and Audit); the CLI is unchanged
- feat(engine): Math, ** and % give the same bits on every platform (#3405) (#3410)
- feat(parser): read a mapped type in call and new type arguments beside a template literal type (#3411)
- feat(website): the docs search finds what an embedder calls it (#3402)
- feat(engine): an import waits for a module the embedder is still fetching (#3397) — for every import, static ones included, since #3693
- feat(shared): the HTTP client sends OPTIONS requests for an embedder (#3391)
- feat(release): publish the npm package gocciascript with each release (#3365)
- feat(wasm): the npm package gocciascript runs untrusted scripts on Node, Bun and in browsers (#3357) — not on npm yet when this release was made
- feat(sandbox): a host can read a failed run's files and set the working directory (#3343)
- feat(typescript): run namespace declarations as tsc emits them (#3201)
- feat(fetch): requests to one origin share an HTTP/2 connection (#3339) — on Linux, over HTTPS
- feat(fetch): requests to one origin share their connections (#3331)
- feat(embedding): report each hop a forwarded request makes (#3325)
- feat(fetch): read gzip, deflate and Brotli responses (#3314)
- feat(fetch): send PUT, PATCH and DELETE requests (#3306)
- feat(enum): number enum members that have no initializer as TypeScript does (#3185)
- feat(ast): let goccia:ast parse() set language compatibility modes per call (#1526) (#3186)
- feat(types): check return types under --strict-types (#3190)

## [0.21.0] - 2026-12-21

### Highlights

#### Faster engine set-up for embedders

- Temporal and Intl (#2894), host modules (#2899) and most web-platform globals (#2919) are set up on their first use instead of in every engine, and an embedder can hold a deferred global such as `Blob` without building it (#2969).
- A host that makes an engine per script can copy it from a verified image of a set-up engine with `TGocciaEngineTemplate`, on 64-bit Linux and macOS; elsewhere it builds the engine (#2977). The sandbox loads `<goccia:sandbox>` from the runner's prelude snapshot (#2866), and the call frame stack is reserved as zeroed pages instead of being zero-filled (#2863).
- The baseline JIT keeps a run's instruction count, deadline, abort handle and frame limit, so a bounded root run can run compiled code when the host gives its thread the JIT; nested runs stay interpreted (#3030).

#### Web platform

- The global object is an `EventTarget` that reports callback exceptions to its `error` event (#2665), and it fires `unhandledrejection` and `rejectionhandled` with `PromiseRejectionEvent` (#3022). A listener that cancels `unhandledrejection` keeps that rejection from failing the run.
- `File`, and Blob and File cloning in `structuredClone` (#2640); `data:` URLs in `fetch` (#2651); `Headers` keeps Fetch's header list and guard, and a script-made `Response` has type `default` and a checked `statusText` (#2647, #2650); `TextDecoder` for GBK, gb18030, Big5, EUC-JP, ISO-2022-JP, Shift_JIS and EUC-KR (#2637).

#### Conformance and correctness

- Intl data comes from CLDR 49, and `Intl.Locale.prototype.getNumberingSystems` lists the numbering systems a locale has in common use (#3081). RegExp with the `i` and `v` flags folds class operands before set operations (#3088).
- Built-ins and operators keep their values alive across a garbage collection (#2761, #2796, #2812, #2815, #2840 and others).
- On Linux and macOS the process holds text as UTF-8 in every locale (#3026), and reports written for a program to read are UTF-8 whatever the locale (#3008).

#### Upgrade notes

Code, tests or output that worked in 0.20.0 can behave differently:

- **Bytecode:** the format is version 205, where 0.20.0 wrote 203. A `.gbc` file compiled by 0.20.0 is refused and must be compiled again (#2926, #2939).
- **TypeScript syntax:** code the parser used to erase after or inside a type, in an `implements` clause, after a `declare` or after a type-only export is now a `SyntaxError`, or under `--compat-asi` may now run (#2689, #2831, #2845, #3062, #3077, #3078, #3079). An `as` or `is` that starts a line no longer continues the line before: without `--compat-asi` that is a `SyntaxError`, and under `--compat-asi` the new line is its own statement (#2685). Under `--compat-asi`, `interface` or `type` alone before a line break is an identifier (#3053).
- **JavaScript syntax:** forms that ran are now a `SyntaxError`: a strict-code binding named `eval` or `arguments` (#2740); in strict code, a legacy octal escape, `\8` or `\9` in a string that names something (#2946); a comma after a rest element (#2735); `async` or `*` before a spread, a getter, a setter or a field (#2731, #2759); a `let`, `const` or `using` binding named `let` through an escape in non-strict code (#3082); an enum with two members of the same name (#2929); `await yield` in an async generator (#2736); in non-strict code, a for-of target that starts with `let`, such as `let.x` (#3056); a postfix pattern guard on a line after its pattern (#2699).
- **Built-ins that are not constructors:** 73 of them, such as `atob` and `fetch`, throw a `TypeError` when called with `new` and have no own `prototype` (#2947).
- **Events and `DOMException`:** `dispatchEvent` and `controller.abort()` no longer throw a listener's exception; it goes to the global `error` event (#2665). A `DOMException` has no own `name`, `message` or `code`, and `URLMISMATCH_ERR` is now `URL_MISMATCH_ERR` (#2846, #2980).
- **Fetch:** the headers of a fetched response, of `Response.error()` and of `Response.redirect()` are immutable, so `append`, `set` and `delete` throw a `TypeError`, and an invalid `statusText` throws (#2647, #2650).
- **Intl:** with CLDR 49, `new Intl.NumberFormat("ar").format(123)` gives `"123"` where it gave `"١٢٣"`, and regional locales such as `ar-EG` resolve to themselves (#3081).
- **Test runner:** `GocciaTestRunner --output=json` reports a failed file's `error.type`, `error.message`, `line`, `column` and `fileName` as `GocciaRunner` does, and both report a thrown value that is not an error by its text (#2838); an imported module's early error is a `SyntaxError` (#2765). A timer or queued callback that throws after the test report fails the file with exit 1, and `TGocciaEngine.RunTests` exposes it as `LateError` (#3019). A failed assertion prints an `Error` as its name and message, which changes a `test.each` title that prints one and its external snapshot's key (#3060), and `toMatchObject` matches a function only with itself or a shape without keys (#3049).
- **Command line:** the `goccia` engine binary exits with status 2 on an unknown option, a value on a flag or a second file, and a file whose name starts with `-` needs `--` before it (#2854). `--timeout` counts from the moment the file is handed to the engine, its compile included (#3011).
- **Paths and output:** a permission scope on an existing path whose real path is not UTF-8 or cannot be resolved ends the run at start-up (#2881); `FFI.open` refuses a library path the locale's encoding would turn into another file (#2865); with a structured `GocciaBenchmarkRunner` format (`json`, `compact-json` or `csv`) on stdout, the script's console lines go to stderr (#3008).
- **Release archives:** they ship `fixtures/`, and the native ones their FFI fixture library, so the bundled test suite runs from an unpacked native archive (#3090).

### ⚡ Performance

- perf(engine): keep intrinsic and host setup in the interpreter (#3033)
- perf(engine): make engines from a verified image of a set-up engine (#2977)
- perf(engine): read the memory limit, the host's build facts and the prelude snapshot's index once per process (#2968)
- perf(engine): set up the web platform on its first use (#2919)
- perf(engine): set up host modules on their first import (#2899)
- perf(engine): set up Temporal and Intl on their first use (#2894)
- perf(sandbox): load `<goccia:sandbox>` from the runner's prelude snapshot instead of compiling it in every sandboxed engine (#2860) (#2866)
- perf(engine): reserve the call frame stack as zeroed pages instead of zero-filling 11 MB in every engine (#2861) (#2863)
- perf(fetch): scan a ByteString with the native RegExp again (#2657)

### 🌐 Website

- docs: count 40,000+ tests for 0.21.0 (#3092)
- fix(website): the dev server watches the docs it serves, not every file in the repository (#3055) (#3059)
- fix(website): build the site when a file it is built from outside website/ changes (#2875) (#2963)
- fix(website): fetch a base commit outside the clone from the repository's address (#2933) (#2937)
- fix(website): a branch's first preview is built when the branch changed a site file, not only when its last commit did (#2927) (#2931)
- fix(website): the build no longer fails when GitHub refuses its release lookup: it reads the stored token and falls back to the live site's versions (#2877) (#2924)
- fix(website): an image host that fails or stalls no longer fails the site build (#2807) (#2906)
- fix(website): keep the API functions' traces bounded, so api/execute stays well under Vercel's size limit (#2742)

### 🏗️ Internal

- chore(awfy): bump pin to 18be3568 (#3093)
- chore(test262): bump pin to e4a5a93b (#2794)
- chore(skills): sync provisioned skills (#2988)
- chore(awfy): bump pin to 0b6dd93a (#2986)
- chore(tc39-mcp): bump pin to v0.6.7 (#2987)
- chore(jetstream): bump pin to 0643805a (#2813)
- test(cli): the CLI checks read a child's output from files, and a failing check says what its runs returned (#2945) (#3076)
- docs: name live CLI, website, playground, and post-merge verifiers in DoD (#3039)
- ci(engine): run realm-setup-moves.js under a 4 KB nursery on i386-win32, which catches #2662's stale target (#3029)
- ci(build): compile the applications twice and fail the build when the two compiles differ (#3027) (#3028)
- test(cli): --log, --audit-log, --diff-file and the JSON error envelope are checked under each locale, and Windows CI checks the package store's path limit with long paths off (#3017)
- test(cli): the freed-fetch-slot test waits for its connections instead of one fixed second (#2992) (#2994)
- docs(workflow): a change to a prelude file gets the full CI run (#2966)
- chore(skills): sync provisioned skills (#2811)
- chore(awfy): bump pin to 715573ac (#2802)
- docs: say which code is non-strict, a function constructor's body included (#2950) (#2958)
- docs(testing): name the Bun release the cli jobs run (#2953)
- test(cli): the caught-refusal check's async generator shape catches a refusal at its `yield` too (#2956) (#2957)
- ci(windows): extract ICU with 7-Zip where Git Bash has no unzip (#2895)
- docs(workflow): say where `main` goes after a merge: CI, the website and the nightly prerelease (#2876)
- docs(tooling): describe the `ProcessEncoding` unit's locale rule and what a single-byte locale loses on Linux and macOS, where the guide still said it installs `cwstring` (#2867) (#2870)
- test(wpt): run the web-platform-tests Blob and File suites (#2660)
- test(wpt): web-platform-tests' fetch Headers, Response and basic suites run in the test suite (#2646)
- test(cli): bound the RegExp refusal checks' peak memory by a control run of the same script, not an absolute 40 MiB (#2616) (#2634)
- chore(skills): sync provisioned skills (#2632)
- ci(skills): publish the weekly skills refresh as the skills App so its pull request checks run (#2629)

### 🐛 Fixed

- fix(release): archives ship the fixtures their tests read, and the FFI library for their target (#2874) (#3090)
- fix(parser): in non-strict code a let, const or using binding named let through an escape is a SyntaxError (#3068) (#3082)
- fix(regexp): fold v-flag class operands under ignoreCase before set operations (#3088)
- fix(intl): list a locale's numbering systems in common use, from CLDR 49 (#3081)
- fix(parser): a generic function type can be the first type argument of an annotation (#2683) (#3080)
- fix(parser): declare enum, declare class and declare function need a name, so a block after them is no longer erased (#3079)
- fix(parser): declare global with no body ends where a statement ends, so nothing after it is erased (#3065) (#3078)
- fix(parser): a type-only export is read as the export it looks like, so it goes on across lines under ASI and erases nothing after it (#3066) (#3077)
- fix(parser): a for-in or for-of head whose binding is named let reports the name (#3054) (#3069)
- fix(parser): a type alias continues at an = that starts the next line under ASI (#3051) (#3063)
- fix(parser): declare and export type start a declaration only before what they declare, so nothing after them is erased (#3050) (#3062)
- fix(engine): a file timeout reports the file's limit after a test that ran under its own deadline (#3032) (#3061)
- fix(testing): a failed assertion prints an Error as its name and message (#2982) (#3060)
- fix(testing): a test under --test-timeout makes as many nested calls as without it (#3031) (#3058)
- fix(engine): a stop published while the frame bound is raised stays in force (#3037) (#3057)
- fix(parser): in non-strict mode a for head that starts with let is read as the grammar's lookahead says (#2970) (#3056)
- fix(parser): under --compat-asi, interface or type before a line break is an identifier, not a declaration (#2971) (#3053)
- fix(structuredClone): the enumerable own keys are taken before the first value is read (#2975) (#3052)
- fix(testing): toMatchObject matches a function only with itself or a shape without keys, as Vitest does (#2983) (#3049)
- fix(jit): free the optimizing tier's dropped tables, inline deopt descriptors and capped state (#3041) (#3042)
- fix(structuredClone): an error's message comes from its own data property and its name is compared as it is (#2974) (#3043)
- fix(build): concurrent build.pas runs always create their own unit directories (#3035) (#3040)
- fix(engine): a test's deadline cannot fire into the next test and end the file as a run timeout (#3024) (#3038)
- fix(engine): a host's abort request sets the interrupt before the frame bound on every processor (#3034) (#3036)
- fix(engine): a module's load is linear in the names it imports and exports (#3001)
- fix(encoding): the process holds text as UTF-8 in every locale on Linux and macOS (#3015, #2837) (#3026)
- fix(engine): a compile under --timeout stops by the clock at its own looks, without waiting for the timer thread (#3018)
- fix(fetch): a data: URL's response comes in a fetch task, after the caller's microtasks (#3021)
- fix(regexp): built-in calls leave the script's RegExp.$1 and lastMatch alone (#3020)
- fix(testrunner): a timer or queued callback that throws after the test report fails the file (#2654) (#3019)
- fix(engine): a module namespace lists its exports in code unit order, so every one of them can be read (#3009) (#3014)
- fix(engine): --timeout counts from the moment the file is handed to the engine, its compile included (#2965) (#3011)
- fix(packages): long-path aware programs, and a cache path too long for Windows is refused by name and length (#2904) (#3007)
- fix(cli): reports written for a program to read are UTF-8 whatever the locale (#2893) (#3008)
- fix(engine): a bytecode file over the 64 MiB limit is refused where it is written, not only where it is read (#3002) (#3006)
- fix(engine): a jump over 8,388,608 instructions or more reaches its target instead of wrapping backward (#2995) (#3004)
- fix(engine): an arguments object lists length before callee, mapped or not, also after it is written (#2991) (#3003)
- fix(engine): JSON.parse and JSON, YAML and TOML imports check the run's limits while they parse (#2993) (#2998)
- fix(engine): a cached property add is replayed for an ordinary object only (#2961) (#2997)
- fix(classes): a field named prototype on a function throws whether or not prototype was read (#2948) (#2990)
- fix(engine): a read-only attribute's TypeError names DOMException, Blob and File instead of Object (#2985) (#2989)
- fix(engine): a compiled regular expression's program starts from zeroed memory, so an engine image of the engine target's units is not refused (#2984)
- fix(web): a DOMException instance has no own name, message or code (#2980)
- fix(web): the event classes' attributes are enumerable, as Web IDL defines them (#2922) (#2978)
- fix(jsx): an attribute string ends at its first closing quote, also after a backslash (#2943) (#2973)
- fix(enum): an enum member may have a BigInt value (#2930) (#2967)
- fix(modules): a module source keeps its `ModuleSource` tag after a ShadowRealm is made (#2951) (#2959)
- fix(scripts): the Markdown file list drops a symlinked duplicate when the tree is reached through a symlink (#2952) (#2955)
- fix(parser): strict code refuses a legacy octal escape, \8 or \9 in a string that names something (#2934) (#2946)
- fix(prelude): built-in functions that are not constructors no longer construct or have a prototype (#2917) (#2947)
- fix(enum): inside an initializer the enum's name is the enum itself, and a defined member is read-only (#2925) (#2939)
- fix(structuredClone): refuse every arguments object, also a mapped one and one a write has changed (#2920) (#2941)
- fix(web): a web interface's operations are enumerable, as Web IDL defines them (#2922) (#2942)
- fix(parser): a token that spans lines is read and reported from where it starts (#2928) (#2936)
- fix(structuredClone): clone a RegExp whose prototype is null as a RegExp (#2921) (#2938)
- fix(parser): an enum with two members of the same name is a SyntaxError (#2908) (#2929)
- fix(enum): every member is its own property and iterated in declaration order, and a string name that spells no identifier binds nothing (#2909, #2912) (#2926)
- fix(structuredClone): copy an object that only inherits from a built-in's prototype, and refuse a real instance whatever its prototype (#2902) (#2923)
- fix(sandbox): `--copy-rw` no longer writes an edit to a second file under an ISO-8859 locale: a host name is read as UTF-8 in every locale (#2883) (#2916)
- fix(parser): accept an enum member named with a reserved word, as an identifier or as a string (#2901) (#2914)
- fix(tests): the Pascal unit test programs leave nothing in the temp folder, and a program that does fails the unit test step (#2880) (#2900)
- fix(engine): reserve a substring copied out of a built string before making it, so `--max-memory` refuses it within the limit and the script's `catch` block runs (#2855) (#2898)
- fix(sandbox): keep files whose names differ only in non-ASCII characters apart under an ASCII locale, and never write one back as `?.txt` (#2871) (#2889)
- fix(parser): stop reading a nested arrow parameter default or pattern again at every enclosing `(`, which took 2 s to parse a valid 200 KB program (#2872) (#2886)
- fix(permissions): deny a path whose real path is not UTF-8 or cannot be resolved instead of judging it by its spelling (#2864) (#2881)
- fix(engine): refuse a file nested past the limit in the pre-parser instead of ending the engine binary with a segmentation fault (#2817) (#2873)
- fix(cli): return from JoinThread when the thread ends, not up to 100 ms later (#2862) (#2868)
- fix(fetch): stop copying `Headers` values one character at a time, which allocated megabytes per large value and made refused `fetch` calls at `--max-memory` cost thousands of collections (#2847) (#2869)
- fix(ffi): refuse a library path that the locale's encoding would turn into another file, which let `FFI.open` load a library outside its capability (#2843) (#2865)
- fix(engine): refuse an unknown option, a value on a flag and a second file on the engine binary's command line instead of running without them (#2819) (#2854)
- fix(engine): keep U+FFFE and U+FFFF in function source, the Function constructor, call errors, Intl output and `--global` (#2755) (#2850)
- fix(engine): throw a `RangeError` when the two conversions of an assigned array `length` differ, and accept in `Object.defineProperty` the lengths ECMA-262 accepts (#2803) (#2848)
- fix(json5): generate the parser suite from upstream's ES module tests so the weekly bump runs again (#2805) (#2849)
- fix(parser): reject anything but type references in a class's `implements` clause, and a `;` in a checked type outside an object type's braces, instead of erasing the code (#2790) (#2845)
- fix(web): give `DOMException` `Function.prototype` as its prototype, all 25 legacy code constants and code 10 for `InUseAttributeError` (#2818) (#2846)
- fix(engine): keep JSON.parse with a reviver from returning wrong data or faulting when a collection moves the value it just parsed (#2823) (#2840)
- fix(cli): report a failed test file's error type, position and file name in `GocciaTestRunner`'s JSON, and the text of a thrown value that is not an error in both runners' (#2767) (#2838)
- fix(engine): delete an element at a far index when the array is shortened, also when a collection ran while it was assigned (#2808) (#2836)
- fix(web): make a `DOMException` an error for `Error.isError`, with a `message` getter and its name in its stack (#2804) (#2835)
- fix(parser): read a computed key and a parameter default inside a type as an expression (#2729) (#2831)
- fix(engine): keep the search string of `indexOf`, `includes`, `startsWith` and `endsWith` alive while the position is converted (#2792) (#2827)
- fix(engine): throw a `RangeError` when `JSON.stringify` or `JSON.parse` runs low on native stack (#2778) (#2822)
- fix(engine): stop three roots of the built-in set-up going stale if the define that stores their function collects (#2754) (#2821)
- fix(engine): read a typed array element before the accumulator or the search value in `reduce`, `reduceRight`, `includes` and `indexOf` (#2785) (#2816)
- fix(engine): stop property definitions and a proxy's own-property lookup using stale addresses after a collection (#2797) (#2815)
- fix(engine): return every piece from `split` with a regular expression when a collection moves the string (#2798) (#2814)
- fix(engine): keep the search value of `indexOf`, the argument of `concat` and the mapper of `flatMap` alive while a getter runs (#2793) (#2812)
- fix(web): convert `DOMException`'s arguments once, `message` first, reject a Symbol, and clone it from the name and message it was constructed with (#2773) (#2806)
- fix(engine): read the typed array back after an `Atomics` index conversion that can collect (#2781) (#2801)
- fix(engine): stop an object's string conversion throwing when a collection inside `toString` reuses its nursery address (#2777) (#2800)
- fix(engine): keep the buffer `subarray` passes to the species constructor alive across the species lookup (#2784) (#2799)
- fix(engine): keep the other operand of `==` and `!=` alive while the object operand is converted (#2780) (#2796)
- fix(parser): read `implements` after `class` as the clause of an anonymous class expression (#2757) (#2795)
- fix(parser): read `accessor` before `}` or `?`, and `static` after a TypeScript modifier, as the member's name (#2726) (#2787)
- fix(parser): read a `/` after a variable named `await`, `async`, `let`, `type` or `interface` as a division (#2707) (#2786)
- fix(engine): report a source position for the compiler's early syntax errors (#2721) (#2765)
- fix(engine): convert `name` before reading `message` in `Error.prototype.toString` (#2766) (#2779)
- fix(parser): end a type at a name spelled like a type operator, and keep `abstract` with a `new` on the next line (#2686) (#2774)
- fix(parser): read `async`, `get` or `set` before `=` as a shorthand property with a default (#2724) (#2775)
- fix(parser): accept a private member with a default as a destructuring target (#2697) (#2771)
- fix(gc): end an engine's and a host's set-up with a minor collection, so no intrinsic is young when a script runs (#2760)
- fix(parser): accept a class expression named `from` or `as` (#2725) (#2762)
- fix(engine): read GOCCIA_NURSERY_KB once in Goccia.Engine, so GocciaTestRunner and every other host take it (#2764)
- fix(url): keep U+FFFE, U+FFFF and, under a non-UTF-8 locale, accented text in parsed query names and values (#2739) (#2763)
- fix(engine): keep NativeError constructors' prototype and Error.prototype.toString's name across a collection (#2738) (#2761)
- fix(parser): reject `async` or `*` before a getter, a setter or a field (#2723) (#2759)
- fix(engine): a throw after super() returned no longer ends in an access violation on macOS arm64 (#2715) (#2752)
- fix(fetch): hold a POST body once more while the request starts, not twice (#2756)
- fix(engine): run a class's field initializers on the constructor its frame holds, not a copy a collection moved (#2749)
- fix(parser): read a `/` after a TypeScript non-null `!` as a division in the look-ahead scans (#2703) (#2748)
- fix(url): parse long URLs in linear time and parse a fetched network URL once (#2737) (#2743)
- fix(parser): reject a binding named `eval` or `arguments` in strict code (#2718) (#2740)
- fix(parser): end a bare `yield` at a line break before `+` or `-` under ASI (#2708) (#2736)
- fix(parser): reject a comma after a binding pattern's rest element or rest property (#2714) (#2735)
- fix(parser): continue a class member across a line break after `static` under ASI (#2712) (#2734)
- fix(parser): reject `async` or `*` before an object literal's spread (#2713) (#2731)
- fix(parser): keep a function or constructor type's `=>` inside an arrow function's return type (#2684) (#2722)
- fix(parser): read a regular expression after a statement-leading `yield` in a generator (#2701) (#2720)
- fix(engine): leave an anonymous function default unnamed when its destructuring target is parenthesized (#2704) (#2719)
- fix(ast): start a call's spread argument and a binding pattern's rest element at their `...` (#2706) (#2717)
- fix(engine): read a private member on the left of `in` instead of compiling it as a brand check (#2676) (#2711)
- fix(parser): read a `/` after a shift or bitwise assignment, a spread or a statement keyword as a regular expression in the look-ahead scans (#2678) (#2705)
- fix(ast): report an assertion and parentheses on a loop or destructuring target that becomes a pattern (#2687) (#2702)
- fix(parser): read a pattern guard only on its pattern's line, and the draft's `if (…)` guard pattern (#2682) (#2699)
- fix(parser): take `#x in obj` as the left operand of the relational operator after it (#2672) (#2698)
- fix(parser): read `a < b ? x : y > (c)`, `a < b as T > (c)` and `a < void 0 > (c)` as comparisons (#2673) (#2696)
- fix(parser): keep a qualified type name going across a line break at its '.' under ASI (#2669) (#2695)
- fix(parser): erase an assertion on a for-in or for-of target (#2674) (#2690)
- fix(parser): reject code after a complete type instead of erasing it with the type (#2681) (#2689)
- fix(parser): take `is` and `as` as operators only on the line of their left operand (#2675) (#2685)
- fix(parser): end an asserted type at the shift and bitwise assignment operators (#2671) (#2679)
- fix(parser): apply the operator after `as T` and `satisfies T` to the asserted value (#2667) (#2670)
- fix(parser): close a type argument list before '=' and '=>' written without a space (#2666) (#2668)
- fix(timers): run intervals in the idle drains while another timer is pending, with HTML's nesting clamp (#2599) (#2659)
- fix(engine): allocate before reading the target in the remaining intrinsic setup calls, so the i386-win32 engine no longer faults setting up a ShadowRealm's Promise (#2664)
- fix(fetch): time out a request whose AbortSignal.any() signal depends on an AbortSignal.timeout() (#2635) (#2658)
- fix(fetch): Response.json sets application/json unless init's headers name a content type (#2653)
- fix(fetch): a Response made by script has type "default", and its statusText must be a reason-phrase (#2650)
- fix(fetch): Headers keeps each header as Fetch's header list does and carries its guard (#2647)
- fix(events): abort an AbortSignal.timeout signal from its timer task, not when its state is read (#2595) (#2639)
- fix(structuredClone): keep an error's cause (#2638)
- fix(structuredClone): transfer the ArrayBuffers in options.transfer (#2636)
- fix(build): show the error output of the FFI fixture script, the test programs and the listing scans when they fail (#2630)
- fix(changelog): render the changelog without calling GitHub, so it renders with no network or past the API rate limit (#2628)

### 🚀 Added

- feat(engine): compiled code keeps a run's instruction count, deadline, abort handle and frame limit (#3030)
- feat(events): fire unhandledrejection and rejectionhandled at the global object, with PromiseRejectionEvent, onunhandledrejection and onrejectionhandled (#2633) (#3022)
- feat(engine): an embedder holds a deferred global without building it (#2969)
- feat(events): make the global object an EventTarget and report callback exceptions to its error event (#2596) (#2665)
- feat(fetch): answer data: URLs through Fetch's data: URL processor (#2651)
- feat(file): add the File interface and clone Blobs and Files in structuredClone (#2640)
- feat(encoding): TextDecoder decodes the legacy multi-byte encodings (GBK, gb18030, Big5, EUC-JP, ISO-2022-JP, Shift_JIS, EUC-KR) (#2637)

## [0.20.0] - 2026-12-04

### Highlights

#### WebAssembly engine performance

- Moving to `fpc-toolchain` 3.3.1+14 (#2625) fixes the `wasm32` backend's `br_table`/`goto` bug that previously flattened labeled dispatch procedures into a state-machine loop. Measured across the 14 AWFY workloads, the 0.20.0 WebAssembly build runs about 5.6× faster than 0.19.0 and takes about 0.46× the time of `quickjs-ng`'s WebAssembly build on x86-64 with Node.js 26 (4.5× faster than `3.3.1+13` and 0.62× of `quickjs-ng` on arm64 with Node.js 24).
- Other WebAssembly gains: Binaryen `wasm-opt` in production builds (#2622), native `exnref` exceptions (#2618), removing eager memory reservation so start-up memory halves from 102 MiB to 53 MiB (#2600), and precompressed brotli-11 `GocciaRunner.wasm` playground downloads of about 2.29 MB, down from 3.68 MB (#2611, #2618, #2622, #2625).

#### Browser compatibility change

- Because the `wasm32-wasip1` modules now use standardized WebAssembly `exnref` exceptions (#2618), in-browser execution requires Chrome/Edge 137+, Firefox 131+, or Safari 18.4+. Older browsers automatically fall back to the hosted server runner. Standalone WASI hosts need Node.js 24.15.0+ or 25+ (`--experimental-wasm-exnref` on Node.js 22–24.14), Wasmtime 47+, or Bun 1.3+.

#### User-visible engine and host updates

- **Encoding:** `TextDecoder` decodes `UTF-16LE`, `UTF-16BE` (#2592), and `x-user-defined` (#2591) natively alongside UTF-8.
- **Events and abort signals:** `Event` exposes its phase constants, `initEvent`, and an own `isTrusted` property (true for abort events), `CustomEvent` is available (#2606), and `AbortSignal.any()` links to source signals and fires a source's `abort` event before its dependents' (#2613).
- **Timers:** Real timers due at the same time fire in start order, and intervals reschedule after their callback and its queued microtasks have run (fake timers keep Vitest's creation-time/id order) (#2601).
- **Console:** Typed arrays, `ArrayBuffer`, `SharedArrayBuffer`, and `DataView` format like `util.inspect` (#2605).
- **JSON reporting:** Single-file and per-file `memory.heap.deltaAllocatedBytes` now measure from after engine creation, and `GocciaTestRunner`'s `timing.exec_ns` excludes engine startup (#2603).
- **Memory accounting:** `HeapReserve` accounts for cell headers and alignment (#2624).
- **Capabilities and sandbox:** `--allow-net` and `--deny-net` accept HTTP method-scoped rules such as `GET+HEAD example.com` (#2602), and `SandboxShell` adds pipelines, redirections, globs, expanded coreutils, safety hooks, and scoped `.cwd()` / `.env()` (#2604).

### ⚡ Performance

- perf(wasm): move to fpc-toolchain 3.3.1+14 for wasm32 br_table dispatch (#2625)
- perf(wasm): optimize production wasm32-wasip1 modules with Binaryen wasm-opt (#2622)
- perf(wasm): build WebAssembly modules with native exnref exceptions from fpc-toolchain 3.3.1+13 (#2618)
- perf(wasm): avoid eager zero-fill and large fixed reservations on wasm32 (#2600)

### 🌐 Website

- docs: count 35,000+ tests, sync capability and AWFY docs, and add 0.20.0 release highlights (#2626)
- perf(website): serve precompressed brotli-11 playground engine assets (#2611)
- fix(website): align playground examples with current engine and docs (#2612)
- fix(website,apps): report script time and GC allocations in playground run figures (#2603)

### 🏗️ Internal

- feat(perf): record runner hardware, keep per-run AWFY history, and compare barometer trends within CPU classes (#2615)
- test(wpt): web-platform-tests' HTML atob, queueMicrotask, timers and structuredClone suites run in the test suite (#2614)
- test(wpt): web-platform-tests' DOM events and abort suites run in the test suite (#2597)

### 🐛 Fixed

- fix(engine): account for cell headers and alignment in HeapReserve and collect in ROOM_PROBE (#2624)
- fix(events): AbortSignal.any() links to source signals and fires the source's abort event before its dependents', as DOM says (#2613)
- fix(console): format typed arrays, ArrayBuffer, SharedArrayBuffer, and DataView like util.inspect (#2605)
- fix(events): Event has its phase constants, initEvent and an own isTrusted that is true for the abort event, and CustomEvent exists (#2606)
- fix(timers): timers due at the same time run in the order they were started, an interval starting again when its callback returns (#2601)
- fix(encoding): TextDecoder decodes UTF-16LE and UTF-16BE, natively beside UTF-8 (#2592)
- fix(encoding): TextDecoder decodes x-user-defined, bytes 0x80-0xFF as U+F780-U+F7FF (#2591)

### 🚀 Added

- feat(sandbox): harden SandboxShell with pipelines, coreutils, safety hooks, and scoped .cwd()/.env() (#2604)
- feat(capabilities): add HTTP method-scoped net rules (#2602)

## [0.19.0] - 2026-12-03

### ⚡ Performance

- perf(engine): keep Function.prototype.bind chains linear in memory (#2587)
- perf(jit): inline more callees, unbox phi operands where they are made, and call new Array's native directly, about 9% faster on AWFY under the JIT (#2579)
- perf(ast): stop copying goccia:ast's result in the prelude, so tokens cost what they did before the new engine (#2525)
- perf(fetch): normalize a fetch's URL once, keeping fetchCheck's result for fetchStart (#2467)
- perf(engine): an import of an export const reads a cache register its first read fills (#2428)
- perf(compiler): a module's top level reads an import through its own %modcells register, without copying it first (#2389)
- perf(vm): read import bindings in FastLoop and both compiled tiers, so a hot read of an imported function no longer drops to the interpreter (#2322)
- perf(regexp): matchAll makes its matcher and RegExp String Iterator natively, so iterating an unmodified RegExp costs a fifth of what it did (#2310)

### 🌐 Website

- docs: say Delphi support is planned, name the WebAssembly release modules, count 23,000+ tests, and quote HTML-like changelog subjects (#2586)
- feat(website): the playground runs a version with WebAssembly modules in the browser by default, with the server as its fallback (#2575)
- feat(website): the playground's browser runs read ICU's data on the first use of ICU (#2573)
- feat(website): let the playground run its engine in the browser as WebAssembly (#2537)
- fix(docs): write ADR 0225's `<external>/<name>` as code so the docs site builds (#2464)
- docs(adr): generate the ADR index from the ADR files instead of committing it (#2451)
- ci(website): add an owner-only workflow that rebuilds dashboard history snapshots (#2248)
- fix(website): regenerate Fumadocs output before tsc so type-check no longer fails at random (#2199)
- fix(website): bring the Performance page back by writing history snapshots and keeping dashboard data small (#2194)

### 🏗️ Internal

- test(wpt): web-platform-tests' Encoding suites run in the test suite under WPT's own testharness.js, one runner test per subtest (#2588)
- chore(skills): refresh project Agent Skills and move the weekly refresh to known-good-route 8ee85dc (#2582)
- chore(skills): refresh project skills from known-good-route, so deliveries here go through to merged (#2576)
- docs(contributing): the engine's default ceiling is not a process cap, so cap every heavy run, check the cap and budget the caps together (#2572)
- build: link the wasm32-wasip1 modules with wasm-ld from fpc-toolchain 3.3.1+12 (#2567)
- ci(pr): build ci.yml's production programs for i386-win32 when a change can alter a Win32 link, so an unreviewed SafeSEH input fails the pull request (#2566)
- chore(timezone): bump data to 2026f (#2536)
- chore(test262): bump pin to 380d42b7 (#2448)
- chore(awfy): bump pin to 23a67e76 (#2454)
- docs(build): raise build-system.md's line limit to 910 (#2544)
- build: move to fpc-toolchain 3.3.1-b11 and the action's current v1 commit (#2517)
- test: give each iteration error contract its own file and allowlist entry (#2503)
- test(engine): lock in that a caller's own registers past a callee's end hold no stale pointer after a collection (#2279) (#2506)
- test(number): lock in Number.prototype.toString radix output past 2^53 and for subnormals (#2496)
- test(modules): lock in static text and bytes imports of a .cjs file in every host that loads modules (#2476)
- ci(engine): run the JavaScript suite with the JIT and its optimizing tier, which its per-file timeout kept off (#2471)
- refactor(pipeline): remove the dynamic-function wrapper parses nothing calls since #2187 (#2461)
- build: move to fpc-toolchain 3.3.1-b10, which fixes the two miscompiles listingscan guards against (#2445)
- test(url): run web-platform-tests' URL parsing, origin and setter data as generated suites (#2443)
- test(cli): clear the room probe's reference to each buffer, so the RegExp budget check's search is never refused outside its try (#2420)
- test(events): check an AbortSignal.timeout signal against a timeout no run reaches before the check (#2371)
- docs(language): list every Annex B surface that ships, and the legacy RegExp statics apart from them (#2373)
- ci: spend fewer macOS runner minutes per full CI run (#2265)
- test(source-pipeline): time the linear-parse checks in back-to-back pairs, so a slow spell on a shared runner does not fail them (#2291)
- test(http): reserve the ::1 and 127.0.0.1 ports as a pair in the reused-hop IPv6 test (#2234)
- test(cli): run selected test-cli-apps.ts sections with --section (#2235)
- ci(yaml): gate CI on yaml-test-suite values with a native compliance runner (#2250)
- ci: run the system-resolver checks on macOS, and fetch the live site from the nightly macOS build daily (#2210)

### 🐛 Fixed

- fix(release): the linux-x64 binaries start on glibc 2.34 again, a build whose Linux binaries need a newer glibc fails, and the site's build reports a binary that cannot start (#2577)
- fix(ci): every JetStream shard measures the same Node.js build, and a shard that does not get it fails at installation (#2581)
- fix(engine): the default memory ceiling follows the process's own cgroup limit, so a runaway script in a capped scope is refused instead of killed (#2570)
- fix(benchmarks): each PR benchmark run measures another code layout of each build, so placement widens the range a change must clear (#2564)
- fix(gc): clear an engine's realm slots and roots when it ends, so the thread's next engine never scans them (#2565)
- fix(test262): build the Win32 runner without an unreviewed toolchain unit, and apply the corrections byte for byte on Windows (#2562)
- fix(engine): every abort leaves the module evaluations it cut short to load again on a reused engine (#2556)
- fix(engine): Goccia.build.gcStress is true under --gc-stress and --gc-verify, so the deep-chain tests shrink under GC stress (#2555)
- fix(test262): pin every run to UTC and apply the suite corrections in the runner, so a local run grades as CI does (#2551)
- fix(benchmarks): measure the PR comparison one file at a time, interleaved, with a measured noise floor (#2546)
- fix(engine): an array iterator's next reads its index before the length, so a length getter that steps the iterator does not move the outer step (#2553)
- fix(testrunner): skip helpers/ and fixtures/ when collecting test files, so a helper made to fail on load fails only the tests that import it (#2550)
- fix(ci): run the WebAssembly suite on three runners so it fits the job's timeout (#2543)
- fix(build): compile with the FPC build toolchain.lock pins whenever it is installed, whatever fpc is on PATH (#2541)
- fix(sandbox): keep case twins in the run diff and order it by bytes (#2542)
- fix(benchmarks): report oom only for SIGKILL or an engine's memory message, not the word oom in a source excerpt (#2532)
- fix(web): TextDecoder decodes the Encoding Standard's single-byte encodings, so new TextDecoder("latin1") works (#2528)
- fix(jsx): allow whitespace and comments around =, after a spread's {, after < and inside a closing tag (#2531)
- fix(engine): report a return or throw that is not callable with one text on every path (#2530)
- fix(jsx): end a JSX attribute expression at its own closing brace (#2529)
- fix(ast): list the comments the JSX transformer removes in comments (#2524)
- fix(engine): end an async generator's yield* on a done return() result without awaiting its value (#2522)
- fix(cli): check GocciaRunner's runtime suggestions against the engine's throw sites (#2516)
- fix(jsx): report an element or fragment left open at the end of the input (#2523)
- fix(parser): read a type-only specifier's name as TypeScript does, reserved words included (#2519)
- fix(tests): give each Pascal test run temp paths no other run can share (#2518)
- fix(format): leave comment text alone when a wrapped comment line starts with function or procedure (#2520)
- fix(jsx): read `<K extends keyof P>(…) =>` in .tsx as a generic arrow, as TypeScript does (#2514)
- fix(builtins): give Number.prototype.toString(radix) the fewest digits that read back to the number (#2508)
- fix(parser): read a top-level await using as module syntax in detection, and refuse it in Script code and class static blocks (#2500)
- fix(ci): retry the JavaScriptCore install after a wait when every mirror fails to download (#2504)
- fix(engine): Generator.prototype.next, return and throw refuse an async generator (#2501)
- fix(jit): leave calls to the interpreter once a second realm exists, so another realm's function runs in its realm (#2507)
- fix(cli): resolve --hide-paths per file like every other option (#2498)
- fix(engine): report a value that is not iterable with the engine's catalogue texts (#2490)
- fix(builtins): report an iterator's next that is not callable as "iterator.next is not a function" everywhere (#2487)
- fix(builtins): clamp String indexOf's and includes's position instead of wrapping it to 32 bits (#2484)
- fix(parser): settle a top-level for await on Module in detection, and refuse it at the top level of a Script (#2485)
- fix(modules): name the module in a typed JSON import's parse failure, as an untyped one does (#2482)
- fix(parser): under --compat-annex-b, run a detected entry as a Module when its Script reading fails on `<!--` (#2477)
- fix(jit): resume an optimized region's ToInt32 deopt at its own instruction, so a hot loop does not run again (#2469)
- fix(engine): name why a property or prototype write failed, in the previous engine's texts (#2468)
- fix(modules): refuse every imported .cjs file as CommonJS, wherever its specifier points (#2455)
- fix(parser): refuse a nested type-only import or export at its keyword, as tsc does (#2453)
- fix(parser)!: read HTML-like comments in every Script-goal parse under --compat-annex-b, and in none without it (#2456) — breaking: `eval` code, `Function` code and the `goccia` engine binary's entry read `<!--` and `-->` comments only under `--compat-annex-b` now, an unrestricted profile included
- fix(child-process): close a macOS child's descriptors from its own list, not up to the limit (#2446)
- fix(url): run each URL setter as the basic URL parser with the URL given and its state override (#2439)
- fix(hooks): leave the engine's test programs in scripts/engine to the engine's style (#2413)
- fix(url): let a Windows drive letter replace a file: base's path and drive letter (#2407)
- fix(url): keep every part of a userinfo with more than one @ (#2394)
- fix(url): write /. before a hostless path that starts with an empty segment in href (#2401)
- fix(url): percent-encode an opaque path with the C0 control set and a path's ^, as the URL Standard does (#2391)
- fix(url): keep a leading ? of a URL's query in its searchParams (#2404)
- fix(url): read U+0000 as a code point of the input and trim any C0 control or space from its ends (#2381)
- fix(url): give a blob: URL the origin of the http, https or file URL its path names (#2403)
- fix(ci): install JavaScriptCore from a sources list of the script's own, so a runner image's apt sources cannot fail it (#2436)
- fix(build): build a prelude written in UTF-8, and report one that is not with its file, line and column on standard error (#2437)
- fix(builtins): find a groupBy value's group through a Map instead of searching every key (#2434)
- fix(collections): hash a BigInt Map or Set key by its value, so BigInt keys spread across the index (#2433)
- fix(test262): run each case in a worker process of its own on Windows too, so a crash ends only that case (#2396)
- fix(jit): keep a thread that does not hold the JIT out of it, so its runs cost what they cost with GOCCIA_JIT=0 (#2430)
- fix(engine): let preludes define data properties in one instruction, so CSV and TSV rows reach no setter a script adds to Object.prototype or Array.prototype (#2402)
- fix(types): read a type name with characters above U+00FF as one token (#2427)
- fix(fetch): record an abandoned audit event when the engine stops waiting for a request (#2426)
- fix(engine): a module's cell table is an object kind of its own, so a bytecode file cannot hand JavaScript its cells (#2424)
- fix(text): test a character's code point, not its code-page conversion, so a non-ASCII host or module address is read whole and a Latin-1 type name compiles (#2423)
- fix(timers): fail the run with a timer callback's exception outside a test runner (#2380)
- fix(fetch): send each header code unit as the byte it stands for, and refuse one above U+00FF (#2425)
- fix(modules): name a symlinked module by its real path in stack traces and diagnostics (#2405)
- fix(cli): serialize worker threads' writes to stdout and stderr, so parallel sections lose no console line (#2417)
- fix(fetch): reject the returned promise for an invalid argument or a refused destination, instead of throwing (#2408)
- fix(parser): a nested import or export declaration is a SyntaxError at its keyword, in a Script too (#2418)
- fix(engine): give TakeRejections one exit so FPC returns the array it made (#2409)
- fix(threads): fence the decrement a shared object's last release frees it at, on every non-x86 target (#2395)
- fix(parser): a for-in head's var initializer (Annex B.3.5) no longer needs --compat-traditional-for-loop (#2410)
- fix(modules): import.meta.resolve answers a provider entry with its address, without a grant or a download (#2397)
- fix(packages): run a provider download on a worker the run stops waiting for at its deadline or abort (#2383)
- fix(cli): apply a per-file config's timeout, max-instructions and max-stack (#2377)
- fix(engine): a bytecode file's import read refuses a table entry that is not a cell (#2388)
- fix(parser): a decorated class can be exported, with its decorators before or after export (#2378)
- fix(url): parse special-scheme IPv4 and all IPv6 hosts as the URL Standard does, and refuse forbidden domain code points (#2370)
- fix(web): decode TextDecoder input natively, so Response text() and json() no longer time out under heaptrc (#2353)
- fix(engine): refuse Run, RunArtifact, RunTests and RunBenchmarks while the engine runs an entry (#2367)
- fix(cli): read a program on stdin as UTF-8 whatever the locale, and keep the text of --multifile sections (#2344)
- fix(ci): publish as nightly only a commit whose workflow files are main's (#2364)
- fix(ci): a dispatched Engine run is never cancelled by a later push (#2350)
- fix(promise): throw a memory-limit refusal met at an await's resumption into the async function or generator (#2354)
- fix(engine): clear the dead pointers past StackTop at each collection, so no return or compiled frame meets a stale one (#2346)
- fix(fetch): answer an .invalid host as never resolving, without a DNS lookup (#2358)
- fix(engine): empty the injected global names when an engine ends, so a thread's next engine neither keeps nor matches them (#2360)
- fix(engine): count a refused reservation that frees nothing toward the memory limit's end (#2361)
- fix(snapshot): a heap snapshot restore allocates in proportion to its input, and the one-bit-change check measures that instead of time (#2341)
- fix(engine): refuse a cached add transition on an object that is not extensible (#2349)
- fix(engine): give each evaluation of a prelude's class private names of its own (#2345)
- fix(engine): make the engine's run limits the only ones, and delete the interpreter's never-armed limit API (#2343)
- fix(test262): --filter takes brace sets and repeats, and a selection of nothing fails (#2338)
- fix(benchmarks): the drivers remove their temp directories on a signal and mark them with their owner (#2337)
- fix(fetch): fill a request's headers from a sequence of pairs or a record as new Headers does (#2336)
- fix(intl): Intl constructors read new.target.prototype once, and a revoked proxy behind a bound new.target throws (#2335)
- fix(temporal): Temporal constructors reject an invalid argument before reading new.target.prototype (#2332)
- fix(engine): keep iterator kinds and generator states out of the bits every object has (#2328)
- fix(engine): make deleting properties cost memory in proportion to what it removes (#2327)
- fix(engine): store a tagged template's object in the realm's cache without [[Set]] (#2324)
- fix(weakref): WeakRef and FinalizationRegistry reject an invalid argument before reading new.target.prototype (#2323)
- fix(regexp): a v-mode class matches its empty \q{} string and tries its strings longest first (#2318)
- fix(cli): report an error's unpaired surrogates as U+FFFD (#2313)
- fix(engine): native Def helpers allocate the function before reading their rooted target, so the i386-win32 engine no longer crashes setting up intrinsics (#2312)
- fix(engine): let a Map or Set compact under an iterator left part-way, so LRU eviction stays linear (#2308)
- fix(fetch): reading a Response body takes its bytes instead of copying them (#2307)
- fix(engine): keep prelude records, lists and tables away from properties a script adds to Object.prototype or Array.prototype (#2303)
- fix(sandbox): write a string's unpaired surrogates as U+FFFD in fs writes (#2305)
- fix(parser): erase TypeScript's abstract on classes and their members (#2300)
- fix(testing): make goccia:test from intrinsics captured before any script runs (#2298)
- fix(modules): end a provider-package download at the run's --timeout (#2296)
- fix(permissions): throw the realm's own PermissionDenied, never the global binding (#2294)
- fix(engine): poll the run's limits for each own key a built-in lists or walks (#2290)
- fix(strict-types): check every write to a Script's typed top-level var and let (#2288)
- fix(sandbox): return an embedder's abort as a result and let its natives end a run at a ceiling (#2287)
- fix(strict-types): check parameters with defaults and annotated catch parameters (#2286)
- fix(regexp): free compiled patterns no RegExp uses, and collect before a match's storage is refused (#2280)
- fix(engine): report a missing script file as GocciaRunner does instead of crashing with an unhandled exception (#2282)
- fix(engine): poll long BigInt digit strings on i386 again, and fail CI on masked tests FPC 3.3.1 compiles away (#2278)
- fix(adr): reserve each ADR's number on the remote so parallel branches never share one (#2277)
- fix(gcstress): run a copy of the engine so a rebuild during a stress run does not fail the rest of it (#2276)
- fix(engine): mix each engine's Math.random seed so engines made close together get unrelated streams (#2274)
- fix(yaml): reject repeated mapping keys and shallow closing brackets, and return one document from YAML.parse (#2275)
- fix(gc): count keys, symbols and shapes against --max-memory and refuse sized allocations before they are made (#2268)
- fix(sandbox): charge the search's native work to the run's limits (#2270)
- fix(modules): locate a run's error at a load failure only when it is that failure (#2271)
- fix: every application stops on an engine fault with exit 70 instead of reporting a script error (#2255)
- fix(jit): unmap a thread's code at its cleanup and test the optimizing tier (#2263)
- fix(nightly): push the nightly tag with git before replacing the release (#2264)
- fix(modules): resolve import.meta and Script imports from a symlinked file's real path (#2252)
- fix(engine): discard a failed run's queued work and report an abort's own error (#2249)
- fix(bytecode): preserve declaration locations in link errors (#2225)
- fix(hooks): lint only the staged Markdown before a commit (#2233)
- fix(engine): wait on a huge Atomics.wait timeout as on an infinite one (#2257)
- fix(engine): exit cleanly after an asynchronous Atomics.waitAsync (#2259)
- fix(engine): charge typed-array element loops to execution limits (#2253)
- fix(fetch): stop an aborted request at its next socket poll, so its worker slot frees at once (#2246)
- fix(strict-types): leave untyped parameters unchecked in mapped arguments (#2245)
- fix(engine): make prelude built-ins call only intrinsics captured before any script runs (#2219)
- fix(engine): charge typed-array fill to execution limits (#2229)
- fix(jit): seal generated code read-execute (#2221)
- fix(engine): interrupt Atomics.wait at the run deadline (#2223)
- fix(engine): keep a raw U+FFFE or U+FFFF in source and data files instead of reading it as "?" (#2214)
- fix(fetch): queue requests past the 16-worker cap instead of rejecting them (#2212)
- fix(fetch): a macOS HTTPS read no longer waits for a record after the response has fully arrived (#2209)
- fix(modules): evaluate a file once across symlinked imports (#2206)
- fix(engine): discard queued work when a run aborts (#2196)
- fix(strict-types): check stores compiled before typed declarations (#2205)
- fix(strict-types): check writes through mapped arguments (#2204)
- fix(regexp): charge compiled patterns and matching storage to the memory limit (#2197)
- fix(yaml): preserve sibling keys in block sequence mappings (#2195)
- fix(array): refuse array copies that cannot fit the memory limit (#2192)

### 🚀 Added

- feat(fetch): support POST requests with buffered bodies (#2589)
- feat(wasm): link ICU4C into the wasm32-wasip1 modules, which read its data from a file the host offers (#2571)
- feat(embed): let an embedder keep compiled modules and hand them back on a later run (#2552)
- feat(build): let the WebAssembly build fetch through a device file its host offers (#2540)
- feat(build): publish the WebAssembly modules with releases and the nightly (#2535)
- feat(build): build GocciaRunner and GocciaTestRunner for WebAssembly (wasm32-wasip1) (#2534)
- feat(perf): measure JSC with its JIT on the barometer, for scale (#2533)
- feat(cli): --hide-paths hides paths in messages, Suggestion lines and progress lines, and only the command line or root config sets it (#2478)
- feat(engine): let an embedder free the templates of a compile it never runs (#2481)
- feat(perf): measure Goccia with its JIT and as the interpreter, and chart each engine against QuickJS (#2470)
- feat(cli): add --hide-paths, which shows diagnostic files relative to the config's directory and others as `<external>/<name>` (#2460)
- feat(fetch): give a non-ASCII host its UTS #46 ToASCII form, and match net scopes written in Unicode (#2458)
- feat(url): run UTS #46 ToASCII on a special-scheme domain with a non-ASCII code point (#2411)
- feat(engine): a .cjs entry is always a Script, and an import or export declaration in it is a SyntaxError (#2415)
- feat(cli): --source-type=detect and "source-type": "detect" ask for the default goal again (#2356)
- feat(engine): keep each upvalue's name on its template and let a host read a script function's captures (#2348)
- feat(fetch): let an embedder answer fetch requests through its own transport (#2331)
- feat(embed): let an embedder create an ArrayBuffer over bytes it owns, without a copy (#2299)
- feat(embed): let an embedder supply a module's source or bytecode on first import (#2292)
- feat(embed): restore a run-scoped abort handle (#2239)
- feat(yaml): parse YAML 1.2.2 with a port of saphyr's scanner and event parser (#2260)
- feat(embed): let engines that share a job share one instruction budget (#2243)
- feat(embed): pump asynchronous host work (#2237)
- feat(embed): register native module factories (#2231)
- feat(embed): opt in to module-only Vitest support (#2238)
- feat(embed): report charged instruction counts (#2228)
- feat(annex-b): add --compat-annex-b and keep escape and unescape under it (#2208)

## [0.18.0] - 2026-11-26

### ⚡ Performance

- perf(array): join writes its result once at its exact size, so `${array}` and join take linear time (#2147)

### 🌐 Website

- fix(website): docs pages served as Markdown resolve repository links as their HTML pages do (#2165)

### 🏗️ Internal

- docs: give --max-memory's real default and annotate the 0.18.0 changelog entries the engine change affects (#2188)
- chore(test262): bump pin to ebf6ae62 (#2133)
- ci(website): run the website's Biome check, type-check and tests on pull requests (#2175)
- chore(tc39-mcp): bump pin to v0.6.6 (#2135)
- chore(awfy): bump pin to f35aed0a (#2137)
- test(intl): accept narrow month names in the zh iso8601 range test (#2145)
- test(compiler): count work, not wall-clock time, in the switch case-clause scaling test (#2126)

### 🐛 Fixed

- fix(build): give each checkout its own instantfpc cache, so concurrent build.pas runs from different worktrees no longer collide (#2182)
- fix(process): a child process no longer inherits the parent's files, locks and other children's pipes on Unix (#2184)
- fix(with): resolve for-in and for-of heads and destructuring var through the with object (#2177)
- fix(strict-types): check ++ and -- on a strictly typed binding before the store (#2176)
- fix(sandbox): copy-in refuses FIFOs, sockets and devices instead of waiting on them (#2169)
- fix(strict-types): check class member parameters, and check every argument and var redeclaration before code trusts its type (#2161)
- fix(fuzz): give the instrumented harness a 1 MiB coverage map, with afl-fuzz and afl-showmap built to match (#2172)
- fix(strict-types): enforce an annotation only where every value of its type passes, so N["kind"] accepts "text" (#2160)
- fix(console): write each console line as it is logged, with error, warn, assert and trace on stderr (#2164)
- fix(sandbox): a filesystem root stays a root in copy-in and write-back (#2166)
- fix(fuzz): build afl-as from AFL++ v4.21c, so the fuzz jobs run on ubuntu-26.04 again (#2170)
- fix(sandbox): pin a read-write input before copy-in reads it (#2155)
- fix(engine): FPC i386 builds compute doubles in SSE2, so subnormal results round once (#2157)
- fix(fetch): connect to IPv6 and fall back across address families (#2154)
- fix(engine): x ** -1 and Math.pow(x, -1) return the correctly rounded 1 / x (#2153)
- fix(engine): an entry whose imports fail to evaluate frees the list it collected them in (#2152)
- fix(object-model): a definition takes its descriptor on every exit, so a raise inside one never leaks it (#2151)
- fix(regexp): source keeps an escaped slash as written, so new RegExp(re.source, re.flags) matches what re matches (#2150)
- fix(compiler): module code clears what each top-level statement left, and an imported module keeps no completion value (#2148)
- fix(engine): take a Linux thread's stack bounds from pthread_getattr_np, so a stack next to another keeps the right reserve (#2146)
- fix(vm): a callee that can drop a parameter releases the caller's copies of its arguments (#2036)
- fix(vm): a value the program has dropped is no longer held by await, catch or yield (bytecode format v101) (#2035) — kept by the new engine (#2187), which writes bytecode format 200 and refuses format 100 and 101 files
- fix(parser): erase template literal types in TypeScript call and new type arguments (#2144)
- fix(loader): an imported module's parse warnings honour SuppressWarnings and never precede a JSON envelope (#2038)
- fix(array): an instruction budget reaches native loops over a huge array, so a limit or abort can stop them (#2037)
- fix(jsx): support TypeScript type arguments on JSX elements and erase them (#2139)
- fix(intl): format iso8601 with Gregorian data when ICU 78 drops its names (#2143)
- fix(vm): name boxed numeric keys in nullish access errors (#2134)
- fix(output): replace unpaired surrogates in UTF-8 text (#2132)
- fix(array): honor string coercion and guard cyclic joins (#2129)
- fix(parser): preserve regexp iterables in assignment-target for-of loops (#2128)
- fix(parser): resolve Script await identifiers by source goal (#2122)

### 🚀 Added

- feat!: run every GocciaScript application on the new engine, and delete the old interpreter, compiler and VM (#2187) — breaking for embedders: `TGocciaEngine` in `Goccia.Embed` replaces the old engine classes (docs/embedding.md maps them); the CLI keeps its options, config keys and reports, and the toolchain is FPC 3.3.1 from fpc-toolchain

## [0.17.0] - 2026-11-07

### 🌐 Website

- docs: reposition the README, website and package metadata for embedding first (#2114)

### 🏗️ Internal

- docs: bring docs, website and glossary in line with 0.17.0 before the release (#2123)
- fix(windows): pin reviewed SafeSEH non-handler routines to their own source (#2115)
- docs(vision): make GocciaScript embedding-first, with the sandbox as a reference host (#2110)
- docs(orchestration): drop the per-lane context-size limits (#2117)
- test(docs): the conformance-claim sentinel covers scripts, workflows, skills and every README (#2109)
- perf(benchmarks): time AWFY warm, alternate the engine order, and add node --jitless and JSC comparators (#2112)
- docs(skills): point issue validation at GocciaTest262Runner and the pin file (#2108)
- docs(adr): put Annex B in the test262 conformance target (ADR 0177) (#2105)
- docs(adr): record performance targets: the interpreter beats QuickJS, then .gcbundle, an opt-in JIT and a compiled executable (#2103)
- chore(skills): sync provisioned skills (#2097)

### 🐛 Fixed

- fix(test262): run annexB by default, with $262 as the harness's only global (#2116)
- fix(test262): run each unflagged script test in both strict and non-strict mode (#2113)
- fix(parser): allow newlines before async-named method parameters (#2120)
- fix(windows): console output shows characters outside the console's code page (#2106)
- fix(test262): evaluate harness includes as separate non-strict Scripts and apply "use strict" to the test only (#2101)
- fix(generator): restore specific async yield delegation errors (#2104)

### 🚀 Added

- feat(engine): embedders opt into a supported global eval through EnableEval (#2107)
- feat(runtime): the File API's Blob global (#2048)

## [0.16.0] - 2026-11-05

### ⚡ Performance

- perf(text): splitting source into lines skips the newline rewrite and per-line conversion for ASCII text (#1987)
- perf(text): ASCII text converts between UTF-16 and UTF-8 without iconv on Linux and macOS (#1986)
- perf(ast): parse() builds its result without assignment lookups, per-position numbers or node copies (#1984)
- perf(gc): destroying an object frees its property descriptors without copying each key (#1985)
- perf(fetch): reuse the connection across same-origin redirects, share one OpenSSL context, set TCP_NODELAY (#1992)
- perf(compiler): bound expression, binding and parser work (#1979)
- perf(vm): numeric opcodes read each operand once and write their result in place (#1909)
- perf(compiler): remove repeated binding scans and hash clustering (#1967)
- perf(parser): a TypeScript comparison chain parses in time linear in the code after it (#1948)
- perf(compiler): a closure that captures thousands of bindings compiles in linear time (#1947)
- perf(compiler): right-nested and unary chains compile in time linear in their length (#1946)
- perf(compiler): a branch past a 16-bit jump offset takes its long form without compiling the program again (#1949)
- perf(engine): parameter lists and destructuring patterns parse and compile in linear time (#1938)
- perf(compiler): a chain of binary operators compiles in time linear in its length (#1940)
- perf(compiler): a switch with let or const declarations in its case clauses compiles in linear time (#1939)
- perf(vm): a call to a function that never reads its arguments as passed copies them only into its registers (#1911)
- perf(compiler): a call at a function's top level checks its register in constant time, so a call per binding no longer compiles in quadratic time (#1922)
- perf(bytecode): branch on small integer constants in one instruction and read length without boxing (#1913)

### 🌐 Website

- fix(website): self-host fonts so builds no longer fail when Google Fonts is unreachable (#1965)

### 🏗️ Internal

- docs: bring docs, website and glossary in line with 0.16.0 before the release (#2098)
- test(heaptrc): the #1910 far-length cases run at a short sparse length (#2049)
- chore(jetstream): bump pin to 5fb9b491 and follow upstream's move to workloads/ (#2024)
- feat(examples): expression-style lays out a long line the way Biome does, and picks quotes as Biome does (#2043)
- feat(examples): expression-style puts a trailing comma on multi-line destructuring patterns (#2039)
- feat(examples): expression-style puts a trailing comma on multi-line exported function, function type, tuple type and type parameter lists (#2034)
- test(classes): the discarded-class brand test runs in under a second under heaptrc instead of timing out the memory-safety job (#2020)
- test(gc-stress): the sparse for-of and object-literal limit tests finish under GC stress instead of timing out (#2019)
- chore(skills): sync provisioned skills (#2022)
- chore(toml-test): bump pin to 96fd0884 (#2018)
- chore(test262): bump pin to 91c70759 (#2017)
- docs(skills): the repo-native skills rely on build.pas's stale-state retry instead of a clean build after merges (#2014)
- chore(timezone): bump data to 2026f (#2011)
- feat(examples): expression-style puts a trailing comma on a multi-line import or export specifier list (#2013)
- perf(build): scope test builds and avoid busy waits (#1851)
- test(compiler): replace remaining chain and capture timing assertions with work counters (#1982)
- ci: compile programs concurrently and retry failed build uploads (#1960)
- refactor(vm): the dispatch loop keeps its hot arms first and aligned, and AWFY A/Bs tell work from placement (#1945)
- test(bytecode-limits): each limit test file runs in under two seconds, so a slow macOS runner stays within the 30 s file timeout (#1936)
- chore(skills): sync provisioned skills, so address-feedback reads CodeRabbit's check runs as well as its commit statuses (#1931)
- chore(skills): sync provisioned skills, so address-feedback reads CodeRabbit's waits from its new summary opening (#1914)
- ci: build with FPC 3.2.4 from frostney/fpc-toolchain instead of FPC 3.2.2 (#1904)

### 🐛 Fixed

- fix(generator): suspend async yield delegation while awaiting results (#2047)
- fix(parser): reject top-level using declarations in scripts (#2046)
- fix(build): let Win32 builds accept the disposal emitter and compiler test (#2044)
- fix(parser): erase overload signatures, drop `this` parameters and parse generic async arrows (#2041)
- fix(parser): erase ambient declarations (declare) like type and interface declarations (#2040)
- fix(resource-management): generator return(), for await using heads and module top levels dispose their resources (#2016)
- fix(runner): --output=json and --silent mute the goccia:test reporter in a module-only install (#2030)
- fix(gc): a request the memory limit refused is collected for again after the program drops what it held (#2026)
- fix(compiler): a catch clause and a finished loop clear the registers they left above the live ones (#2025)
- fix(types): an interface whose type parameter defaults to an object type parses (#2028)
- fix(compiler): a script's top-level let and var release their initializer once the binding is reassigned (#2023)
- fix(format): a uses clause holding a comment is left as written instead of swallowing the rest of the file (#2012)
- fix(resource-management): await using disposal follows the Await steps of DisposeResources (#2008)
- fix(modules): a module entry's top-level await suspends the module (#2009)
- fix(iteration): a generator's return() through for...of propagates close errors (#2003)
- fix(async-iteration): close for await and settle async generator results from their Await's job (#2001)
- fix(engine): a promise an extension settles can be awaited inside a goccia:test test (#1996)
- fix(async-generators): await a returned value before leaving try (#1994)
- fix(runner): collect after each file, file argument and multifile section (#1706)
- fix(build): retry a target once from a clean unit directory on stale FPC state (#1847)
- fix(windows): speed up 32-bit exceptions with SafeSEH tables (#1983)
- fix(profiler): exclude recursive bookkeeping and capture directory runs (#1968)
- fix(bundler): emit reproducible bytecode without output or private-name collisions (#1973)
- fix(parser): enforce declaration and strict directive early errors (#1966)
- fix(parser): import type from "m", import type, { y } and import type, * as ns bind type as the default import instead of being erased (#1935)
- fix(profiler): a recursive function's total time counts each outermost call once, so it no longer exceeds `<module>`'s (#1943)
- fix(ast): goccia:ast reports type, interface, import type and export type declarations by kind, not as EmptyStatement (#1925)
- fix(compiler): a function past the bytecode's 16-bit limits is a catchable SyntaxError, and a long branch compiles to a long jump instead of jumping to the wrong place (#1926)
- fix(engine): ** and Math.pow are correctly rounded in nearly every case, and a negative base keeps its sign for integral exponents of 2^31 or more (#1924)
- fix(compiler): an annotated binding read before any checked store gives NaN under --strict-types instead of aborting (#1915)
- fix(compiler): calls in tail position of a concise arrow body reuse the caller's frame (#1916)
- fix(engine): for...of and spread over an array follow its length past the stored elements (#1910)
- fix(intl): Segments.prototype.containing computes its segments without a throwaway segment iterator (#1907)
- fix(heap-snapshot): a restore fills a shim's or Intl's prototype slot without building what the run did not (#1905)
- fix(array): arrays the engine builds for scripts create their elements instead of assigning them (#1902)
- fix(array): push, unshift, pop and splice set a length past 2^31 - 1, and splice moves the right elements there (#1900)
- fix(release): release archives keep the executable bit on the Linux and macOS binaries (#1899)

### 🚀 Added

- feat(ast): the expression view reports what overload signatures, `this` parameters and `declare module` hold, and expression-style formats them and `with` clauses as Biome does (#2045)
- feat(ast): the expression view reports import attributes with their key and value (#2042)
- feat(runtime): a host stops a run from another thread through an abort handle (#2032)
- feat(ast): the expression view reports type annotations, type literals and generics as nodes with ranges (#2021)
- feat(vm): BytecodeClosureOf returns the closure behind a bytecode function value (#2000)
- feat(ast): goccia:ast reports import and export specifiers, the children of type-only module statements, and static keys (#1981)
- feat(ast): goccia:ast reports expressions, properties, parameters and class members on request, through one child enumeration on the node (#1930)
- feat(profiler): --profile=compile reports lex, parse and compile time and the compiler's work per source function (#1944)
- feat(ast): parse() can return every token and comment, so a tool finds strings, templates and regexes without its own lexer (#1927)
- feat(compiler): infer operator, const and const-function result types (#1908)

## [0.15.1] - 2026-10-23

### 🐛 Fixed

- fix(heap-snapshot): mutant tests check a restored root's class and sweep the same bytes whatever version is baked in (#1896)

## [0.15.0] - 2026-10-23

### ⚡ Performance

- perf(compiler): a branch condition that is a call tests the result where the call left it (#1887)
- perf(compiler): let and const bindings set their TDZ hole once, and an initializer that cannot reach its binding writes it directly (#1882)
- perf(compiler): test &&, ||, ! and strict null or undefined comparisons in a branch condition as jumps (#1881)
- perf(compiler): assignments, compound assignments and calls write registers directly instead of through copies (#1885)
- perf(array): element stores write dense slots directly, and fill a hole when no prototype can intercept it (#1884)
- perf(vm): a[k] op= v and a[k]++ keep an Int key instead of converting it to a string (#1880)
- perf(compiler): a counted for loop whose body creates no closure uses its counter as the iteration binding (#1883)
- perf(vm): constructing an instance of a class without private names skips the brand-stamping pass (#1879)
- perf(vm): classify an arithmetic result as int32 or float without calling IsNaN, IsInfinite and Frac (#1877)
- perf(vm): the bytecode dispatch loop uses no goto, so every target compiles one dispatch path (#1859)
- perf(gc): reserve and release external bytes without an exception frame (#1863)
- perf(vm): poll a timeout and an instruction limit without repeated thread-variable lookups (#1862)
- perf(proxy): a Proxy records [[Call]] and [[Construct]] when it is created, so a call through a chain of Proxies is linear in its depth (#1810)
- perf(engine): top-level declarations parse, compile and link in linear time (#1789)
- perf(vm): decode the opcode once per instruction and widen operands only after an OP_WIDE prefix (#1698)
- perf(runtime): allocate number boxes, property descriptors and class-instance properties without implicit exception frames (#1697)
- perf(sandbox): fs.readFileSync, fs.writeFileSync and the sandbox diff stop copying and comparing whole files a byte at a time (#1732)
- perf(gc): register each allocated value with one thread-variable lookup and an inline list append (#1700)
- perf(typed-array): set, slice, copyWithin and the copying constructor move same-type data as one block (#1659)
- perf(text): TextEncoder.encode and string file writes size their UTF-8 output once, 8-15x faster on large strings (#1691)
- perf: for-await-of over arrays and async generators runs 2–5x faster in bytecode mode (#1621)
- Date and the other legacy shims run as bytecode, and an empty script boots in half the instructions (#1633)
- perf(vm): private fields and private methods run in about half the instructions in bytecode mode, now ahead of the interpreter (#1622)
- perf: spreading an array into a new array runs faster in bytecode than in the interpreter (#1619)
- perf(eval): a direct eval that repeats its source reuses its compiled code instead of keeping a new copy per call (#1617)
- perf: cut empty-script boot by 17% in both modes, so bytecode boots below the interpreted default on main (#1613)
- perf(compiler): keep constant folding in sloppy functions without direct eval, and give each eval call an OP_DIRECT_EVAL site (bytecode v91) (#1600)
- perf(engine): cut engine boot by about 4%, so bytecode mode boots in fewer instructions than interpreted mode on main (#1483)
- perf(regexp): give global replace, match, split and matchAll a fixed, lower cost per match (#1417)
- perf(runtime): read one thread-local word per allocation and none per bytecode call for the checks that are normally off (#1397)
- perf(vm): set up and tear down a bytecode call frame in a third of the instructions (#1362)
- perf(runtime): validate a shape, allocate a value and check the stack depth without an exception frame (#1339)
- perf(vm): serve a prototype-cached property read without recomputing shapes or walking the class chain (#1372)
- perf(compiler): read let bindings and parameters from their registers as operands (#1367)
- perf(builtins): read a string primitive's method without boxing it, and format integer keys as UTF-16 (#1351)
- perf(vm): decide === and !== on the registers instead of materializing both operands (#1343)
- perf(vm): apply bitwise and shift operators to a non-int32 number without boxing it (#1338)
- perf(vm): read, write and iterate array and typed-array elements directly (#1312)
- perf(vm): move a value into a register without walking its class hierarchy (#1318)
- perf(vm): halve the cost of native calls and cut FFI call and struct field overhead (#1317)
- perf(vm): resolve the execution context stack once per call instead of nine thread-local lookups (#1313)
- perf(vm): read top-level bindings and bytecode constants in place, and propagate top-level const values (#1319)
- perf(vm): read an upvalue without copying its descriptor (#1316)
- perf(compiler): use initialized const locals as operands without copying them (#1314)

### 🌐 Website

- docs: README and site lead with what GocciaScript is for and the evidence (#1835)
- fix(website): the site describes one bytecode engine and keeps the mode toggle only for releases up to 0.14 (#1662)
- fix(website): build the site when docs/ or README.md change, so docs-only merges reach gocciascript.dev (#1597)

### 🏗️ Internal

- docs: bring docs, website and glossary in line with 0.15.0 before the release (#1894)
- test(thread-polls): read the poll states through a pointer, so i386 at -O2 calls the slow path with the right state (#1878)
- ci(gc-stress): the weekly GC-stress job covers every tests/ file, with large cases sized down under stress (#1865)
- test(cli): config priority checks fail when TOML loses, and shard merge rejects non-bytecode reports (#1858)
- chore(skills): sync provisioned skills, adding capability tiers to deliver and milestone-rush (#1842)
- chore(skills): sync provisioned skills (#1808)
- chore(test262): bump pin to d53ebc8b (#1806)
- test(snapshot): bound the exercise-reach check by instructions (#1828)
- test(snapshot): hardening for the heap snapshot reader, with full sweeps and heaptrc in the scheduled fuzz workflow (#1823)
- docs(adr): ADR 0148, a paused run's heap can be snapshotted at an idle point and restored in a fresh engine (#1795)
- docs(agents): CLAUDE.md imports AGENTS.md with @AGENTS.md instead of a symlink (#1793)
- ci(memory-safety): suppress memcheck's report on the runtime library's aligned over-read in IndexByte and IndexWord (#1780)
- docs: the docs describe one bytecode engine, and ADR 0138 records the interpreter's removal (#1661)
- refactor(engine)!: embedders create an engine without choosing an executor (#1656)
- refactor(engine)!: delete the tree-walk interpreter, so every binary is about 575 KB smaller (#1649)
- refactor(engine): the evaluation context, decorators and deep equality move out of the tree-walk evaluator's namespace (#1645)
- ci: a weekly GC-stress run reports tests that fail only when the VM collects every 8 instructions (#1638)
- refactor(engine): function and generator values no longer need the tree-walk evaluator, and bytecode array callbacks run fewer instructions (#1639)
- chore(skills): sync provisioned skills (#1610)
- chore(tc39-mcp): bump pin to v0.6.5 (#1609)
- chore(test262): bump pin to 2e0a5676 (#1606)
- ci: cross-compile the Linux and Windows targets on Linux runners, halving full CI's macOS runner time (#1603)
- test(ffi): stop the callback-slot exhaustion test failing when another FFI test holds a callback at the same time (#1599)
- docs(workflow): dispatch full CI for test-cli checks that compare output text or reported paths (#1596)
- Make the console-rendering and config-globals CLI checks pass on Windows and macOS, turning main green (#1594)
- docs(adr): accept compiling direct eval as a closure of its call site, after completing the bridge's call-site record first (#1577)
- chore(skills): sync provisioned skills, adding the green default-branch gate to deliver and git-workflow (#1507)
- chore(skills): sync provisioned skills (#1502)
- ci(nightly): check every three hours and publish the newest passing build when it is ahead of the last nightly (#1371)
- chore(skills): sync vendored skills so the CodeRabbit adapter gates each head on its own statuses (#1341)
- chore(repo): stop tracking the agent handoff file (#1335)
- test(modules): fail when a data-module loader reads a provider file without verifying it (#1328)
- chore(timezone): bump data to 2026e (#1301)
- ci(nightly): expect the macOS nightly archives as .zip, which is what packaging produces (#1296)
- chore(skills): sync known-good-route skills so the CodeRabbit adapter budgets reviews and recognises finished ones (#1297)
- docs: link known-good-route rules instead of restating them, and gate platform-sensitive changes on full CI (#1292)
- ci: stop a hung test job or superseded main run from holding macOS runners for hours (#1291)

### 🐛 Fixed

- fix(windows): file names and printed text outside the ANSI code page survive, so sandbox search passes on Windows (#1889)
- fix(array): an index store reaches the prototype chain exactly when the array does not own the index (#1888)
- fix(fetch): charge response bodies to the engine memory limit (#1874)
- fix(ci): skip PR report and comment jobs in a cancelled run (#1857)
- fix(fetch): honour the redirect option and fail on a 21st redirect (#1872)
- fix(engine): own properties named like private storage keys enumerate and answer `in` like any other (#1864)
- fix(compiler): a var in a class static block is scoped to that block (#1861)
- fix(test): load CLI globals modules before running tests (#1855)
- fix(array): use undefined for omitted with arguments (#1856)
- fix(test): round-trip module snapshots without restore failures (#1850)
- fix: scope fetch credentials across redirects (#1846)
- fix(math): preserve the full Number range in Math.round (#1841)
- fix(gc): root number receivers, Proxy trap receivers, primitive wrappers and key lists that builtins read after guest code (#1834) (#1844)
- fix(tls): SChannel keeps its extra input instead of copying it from freed memory, and TLS sends end by the request's deadline (#1840)
- fix(fuzz): afl-fuzz gets coverage from an afl-as instrumented harness, so its queue grows past the seeds (#1839)
- fix(fetch): a write to a reset connection fails the fetch instead of ending the process with SIGPIPE (#1838)
- fix(gc): builtins root what they made or read before a collection can free it, and a second import of an errored module no longer rethrows a freed error (#1833)
- fix(fuzz): the fuzz harness shuts its runtime down before it exits, so the heap snapshot replay ends with nothing allocated (#1836)
- fix(engine): every public evaluation entry establishes the floating-point mode (#1825)
- fix(regexp): compiling alternatives and named groups costs time linear in the pattern (#1826)
- fix(snapshot): the heap snapshot reader builds for 32-bit targets again, and no allocation sized from its input can wrap there (#1832)
- fix(sandbox): a --deterministic run stamps its files at the epoch, and an embedder can give the sandbox its clock (ADR 0151) (#1830)
- fix(url): the URL parser percent-encodes non-ASCII code points as UTF-8 (#1820)
- fix(function): a bound function's prototype is the target's [[GetPrototypeOf]] (#1812) (#1819)
- fix(fetch): a response body cut short is a network error, and every TLS call ends at the request's deadline (#1813)
- fix(fetch): a redirect's Location resolves against the response's URL and the request URL sent has no dot segments (#1809)
- fix(threading): a worker the watchdog abandoned takes no further file and records nothing (#1801)
- fix(fetch): Response.url is the URL serialized without its fragment, on the built-in client and a transport (#1804)
- fix(vm): a throw leaving the VM through native code no longer runs the error's name and message getters (#1803)
- fix(memory-safety): the scheduled heaptrc and memcheck steps fit their limits: no per-character or per-digit allocations, single-worker memcheck shards (#1802)
- fix(atomics): a wait that Atomics.notify counted returns "ok" even when its timeout passed first (#1797)
- fix(gc): a small live set collects as its heap grows under a large --max-memory ceiling, and dropped new Array(n) storage reaches the heap trigger (#1772)
- fix(gc): marking no longer recurses once per object, so a collection over a deep chain cannot run out of native stack (#1792)
- fix(shadowrealm): an early error keeps its message in the caller realm's SyntaxError (#1791)
- fix(cli): --print and --output=json read the last value while its engine is alive (#1775)
- fix(engine): a growable SharedArrayBuffer keeps one data block, so a grow loses no agent's writes (#1783)
- fix(runtime): TextDecoder.decode and TextEncoder.encodeInto refuse resizable and growable buffers, as Web IDL requires (#1778)
- fix(atomics): a wait interrupted by a timeout leaves the waiter list as it found it (#1779)
- fix(parser): a line break between yield and *, before =>, or after a method's async is checked (#1773)
- fix(modules)!: an entry with import or export runs as a module, so a cycle through it evaluates each module once (#1683)
- fix(semver): an empty comparator carries the options it was given instead of reading uninitialised memory (#1774)
- fix(engine): a run frees everything it allocated, so the scheduled memory-safety job's heaptrc step passes and its Valgrind step runs (#1722)
- fix(runtime): typed arrays hand native readers the current data block, and Atomics revalidates after converting its arguments (#1751)
- fix(date): toString and toTimeString write a local mean time offset as hours and minutes (#1728)
- fix(temporal): named time zones keep daylight saving time after 2037 by following the TZif footer rule (#1733)
- fix(cli): a sandbox run no longer copies its last value out of the engine unless --print asks for it (#1766)
- fix(date): dates near the time value range keep their valid instant off UTC (#1729)
- fix(vm): a call that runs guest code stores its result where the register stack now is (#1711)
- fix(parser): with --compat-asi, return, throw and yield keep a template or string that spans lines (#1760)
- fix(modules): reloading a changed module again no longer crashes the host, and old functions keep their version (#1669)
- fix(regexp): v-flag classes follow the ClassSetExpression grammar, so syntax characters, doubled punctuators and range operands of && or -- are a SyntaxError (#1762)
- fix(parser): deeply nested source, long operator and call chains, and deeply nested RegExp patterns throw a SyntaxError instead of crashing (#1664)
- fix(parser): accept as, from and async as labels, and let and static in sloppy code (#1759)
- fix(date): Date.parse reads legacy date strings without an offset as local time (#1720)
- fix(ffi): variadic calls on Windows ARM64 pass floats and structs in integer registers, so the callee reads the right values (#1718)
- fix(cli): Windows trust saves no longer race on a new store directory, and full CI runs the source/app Pascal tests on every target (#1721)
- fix(cli): `--output=json` keeps an empty last console line in `output` instead of dropping it (#1758)
- fix(modules): defining a property through a failed deferred namespace no longer leaks its descriptor (#1756)
- fix(compiler): a top-level `const [a, b = a] = [1]` gives b = 1 instead of throwing a ReferenceError (#1755)
- fix(parser): accept `from` and `as` as names in destructuring binding patterns (#1752)
- fix(gc): scripts whose live data sits close to the --max-memory ceiling run at normal speed instead of collecting at every checkpoint (#1682)
- fix(reflect): Reflect.getOwnPropertyDescriptor and Proxy defineProperty trap descriptors no longer run Object.prototype setters (#1757)
- fix(decorators): a decorated class defined inside a decorator no longer ends the outer class's decoration (bytecode v95) (#1684)
- fix(bigint): ToDouble keeps the full mantissa when built with FPC 3.2.4 (#1709)
- fix(sandbox): a whole-file write holds exactly its bytes instead of the next power of two (#1743)
- fix(sandbox): fs writes a TypedArray's or DataView's byteLength bytes, not one byte per element (#1731)
- fix(regexp): exec, test, search and match no longer charge the subject again per match (#1753)
- fix(proxy): getOwnPropertyDescriptor and defineProperty invariant checks no longer read a target descriptor freed by guest code (#1754)
- fix(runtime): decode atob in linear time and memory (#1742)
- fix(engine): a fetch awaited after a top-level await that settles at once completes instead of ending the run silently (#1702)
- fix(decorators): addInitializer throws a TypeError instead of crashing when called after its decorator returned, and for a non-callable argument (#1671)
- fix(engine): Array, Set, RegExp, Proxy.revocable, TypedArray and Math built-ins no longer use freed values after a collection, and FinalizationRegistry.unregister finds a collected registration (#1701)
- fix(decorators): a decorator on a private method, getter or setter gets the element and its replacement takes effect (#1650)
- fix(function): bind keeps its bound this and arguments when the target's length or name getter collects (#1713)
- fix(modules): a collection during an import cycle no longer fails the module with a TDZ ReferenceError (#1695)
- fix(fetch): concurrent first HTTPS requests on Linux no longer fail with "HTTPS requires OpenSSL" (#1694)
- fix(engine): an anonymous class with extends in a block no longer overwrites a later variable, so a closure sees the class it was assigned (#1675)
- fix(engine): a callable Proxy as toPrimitive, valueOf, a typed-array callback or a decorator no longer crashes, and deep Proxy/bound-function chains throw RangeError (#1663)
- fix(typed-array): slice throws when its species result views the source's own immutable buffer (#1689)
- fix(parser): ternaries whose branches are arrows returning parenthesized objects parse, so prettier 3.9's standalone bundle compiles (#1660)
- fix(engine): constructing the last of 30,000 chained subclasses no longer crashes in bytecode mode (#1677)
- fix(engine): Iterator.zip and zipKeyed no longer crash or pad with freed values, and structuredClone gives each getter result its own clone, when guest code collects (#1658)
- fix(test262): negative parse and resolution tests pass only when the engine rejects the source before running it (#1670)
- fix(engine): disposeAsync, object literals with a computed __proto__ key, and assignments that first touch a legacy member no longer crash when a collection runs (#1696)
- fix(fetch): host names resolve through the system resolver on Linux and macOS, so /etc/hosts names and IPv6-only nameservers work (#1681)
- fix(modules): a module-source entry waits for a dependency's top-level await in bytecode mode (#1654)
- fix(vm): adding or comparing an Int16 immediate to a proven Number holding NaN, an infinity or -0 no longer aborts the process (#1686)
- fix(engine): builtins survive a collection during startup, and Iterator.concat, Iterator.from and three other built-ins no longer use freed values when a getter, trap or shim load collects (#1678)
- fix(modules): export * from the entry in an import cycle forwards the entry's own exports in bytecode mode (#1653)
- fix(engine): for await no longer calls return() when next() throws or rejects in bytecode mode (#1643)
- fix(promise): Promise.try and finally on a subclass no longer crash or hang when guest code they run collects (#1630)
- fix(gc): an over-budget --max-memory run refuses with a catchable RangeError again on development builds (#1632)
- fix(engine): an async function survives a collection while await reads the awaited value's then (#1627)
- fix(engine): a thrown error survives a collection in the iterator return() a built-in calls before rethrowing it (#1631)
- fix(vm): a long-running bytecode script no longer grows by about 64 bytes for every call that captures a variable (#1624)
- fix(modules): a module's function declarations run as compiled bytecode instead of tree-walking on every call (#1623)
- fix(vm): `#m in C` is true for C's own static private methods and accessors in bytecode mode, in and out of eval (#1616)
- fix(engine): stop failing a module with the rejected promise its last statement leaves, so the max-memory sweep reports a RangeError in both modes (#1614)
- fix(vm): throw ReferenceError when bytecode reads a script var whose configurable global property was deleted (bytecode v94) (#1611)
- fix(vm): let bytecode direct eval see earlier eval vars, class-body strictness and TDZ conflicts, and its caller's bindings after the call returns (#1586)
- fix(eval): run eval found on a with object, or a saved eval after the global is replaced, as a direct eval (#1598)
- fix(errors): locate a call at its callee's name and a failed property read at its property, as V8 does, and a missing module at the import that asked for it (#1579)
- fix(vm): count constructor, async, generator and accessor calls against --max-stack in bytecode, and stop them before the native stack runs out (#1482)
- fix(cli): stop the test runner leaking its discovered file list, removing the runner's share of the memory-safety heaptrc report (#1593)
- fix(vm): let a nested class's field initializers read the outer class's private names in bytecode mode (#1591)
- console.log shows functions, classes and errors, and bytecode errors keep their suggestion and location (#1578)
- fix(regexp): keep quantifier bounds above 1,000,000 instead of clamping them, and reject counts no program can hold (#1590)
- fix(runtime): clone typed arrays, DataView, Date, RegExp, primitive wrappers and DOMException as their own kinds in structuredClone (#1576)
- Name private members as written in bytecode-mode errors, and stop private-method assignment from replacing the method (#1581)
- fix(vm): run a built-in subclass's own set/add from super(iterable) and give it the built-in's prototype when new.target has none (#1588)
- fix(bytecode): carry a closure's write to a traditional for loop's let binding into the next iteration (#1585)
- fix(bytecode): throw ReferenceError when a default parameter initializer reads or assigns its own parameter (#1584)
- fix(compiler): run static field initializers as methods of the class in bytecode mode (#1434)
- fix(runtime): resolve a private name through the class body the code is in, in nested functions, computed methods and object-literal methods (#1433)
- fix(regexp): match a greedy single-character loop over more than 10 million characters, and report the step limit with its own message (#1458)
- fix(regexp): reject a pattern whose compiled program does not fit the VM's 24-bit operands instead of truncating jump targets (#1431)
- fix(runtime): read an ArrayBuffer's and a SharedArrayBuffer's byteLength, maxByteLength, resizable, detached, immutable and growable through its prototype chain (#1438)
- fix(modules): keep a module's value exports alive without its namespace object (#1573)
- fix(intl): stop later engines on a thread from reading a freed Intl.Segmenter toStringTag (#1572)
- fix(vm): locate each bytecode caller frame at the call it is making, and report a thrown error's line and column in JSON (#1496)
- fix(vm): stop a collection during a numeric self-recursion from following freed objects in bytecode mode (#1454)
- fix(runtime): keep an auto-accessor's value in a private name and initialize it in order with fields and static elements (#1426)
- fix(bytecode): keep a parameter or let/const when a sloppy block function shares its name (#1493)
- fix(runtime): take Object.prototype.toString's builtin tag only from the internal slots ECMA-262 lists (#1437)
- fix(vm): stop a --max-stack=0 recursion with peak memory near --max-memory instead of 2.2 times it (#1506)
- fix(errors): keep a stack trace to its innermost 100 frames so a 2M-frame RangeError is built in 0.56 s instead of 15 s (#1505)
- fix(gc): keep garbage near the --max-memory ceiling instead of letting it reach about six times the ceiling (#1471)
- fix(test-cli): stop the entry self-import test from failing on macOS, where the runner names the temp directory /private/var (#1499)
- fix(runtime): read a Proxy target's keys once, after IsExtensible, in the ownKeys invariant check, so d nested ownKeys traps run 2^d - 1 times instead of (3^d - 1)/2 (#1495)
- fix(runtime): throw RangeError instead of crashing when deeply nested Proxies forward any internal method (#1432)
- fix(bytecode): start every function-body var as undefined instead of a surplus argument or a destructuring temporary (#1492)
- fix(bytecode): give a body var named like a parameter its own binding when the parameter list has a default (#1489)
- fix(compiler): keep an imported binding visible to later inputs in the bytecode REPL (#1361)
- fix(vm): give -0 for an integer product of zero and a negative number (#1344)
- fix(runtime): give a structuredClone object clone Object.prototype as its prototype (#1422)
- fix(bytecode): give an imported module's top level the whole --max-stack limit (#1486)
- fix(compiler): enforce inferred `let` types only for literal initializers under --strict-types in bytecode mode (#1363)
- fix(bytecode): name the binding in TDZ and const-assignment errors, as the interpreter does (#1450)
- fix(runtime): list a function's or class's re-created length or name after the keys that existed before it (#1428)
- fix(runtime): list typed array elements in JSON.stringify and compare them in toEqual and toStrictEqual (#1424)
- fix(bytecode): assign a var initializer inside catch (x) to the catch parameter it redeclares (#1488)
- fix(bytecode): apply a compound assignment's operator to a const before throwing the assignment TypeError (#1449)
- fix(modules): evaluate an entry module once when it imports itself or sits in an import cycle (#1484)
- fix(bytecode): bind destructured parameters left to right, each in its TDZ until initialized (#1453)
- fix(bytecode): compile a default parameter or var initializer that applies postfix ++ or -- to its own binding (#1445)
- fix(vm): stop a bytecode recursion at the --max-memory ceiling with a catchable RangeError instead of growing until the OS kills it (#1485)
- fix(runtime): give an anonymous class its contextual name before its static fields and static blocks run (#1429)
- fix(bytecode): run array binding defaults and nested patterns before closing the iterator (#1457)
- fix(coverage): report the branches of a ternary or logical expression a constant decides (#1452)
- fix(cli): compile constant expressions that fold to Infinity or NaN in GocciaBundler instead of aborting (#1358)
- fix(vm): stop giving a decorator's replacement method a home object, so a direct eval inside it cannot use super (#1435)
- fix(vm): assign to a class property instead of defining it when the function has more than 255 constants (#1430)
- fix(runtime): decide how String, Number, Boolean, Array and Object are called from the constructor, not from its name (#1427)
- fix(runtime): read a typed array element through Reflect.get, a Proxy without a get trap, and an object that inherits from a typed array (#1425)
- fix(runtime): enumerate a prototype chain of any length in for...in (#1423)
- fix(runtime): find a symbol key on the prototype chain in `in` and Reflect.has (#1420)
- fix(test-runner): parse each shim once per thread and collect after every file a worker runs (#1440)
- fix(compiler): stop a call to a return-annotated arrow from aborting or giving a wrong result in bytecode mode (#1466)
- fix(scripts): make the doc checks skip gitignored files, so a repo copy under tmp/ is no longer scanned (#1444)
- fix(compiler): stop a `let` reassigned to a non-number from giving a wrong sum or aborting in bytecode mode (#1460)
- fix(bytecode): allow exactly --max-stack nested calls, not one fewer (#1468)
- fix(test262): stop a directory race between workers from failing the conformance run (#1340)
- fix(modules): reject an unresolvable import in a bytecode entry before any module evaluates (#1459)
- fix(vm): stop a caught throw from leaving its position on the frame that catches it (#1451)
- fix(fetch): report Response.length as 0, as WebIDL derives from the Fetch constructor (#1421)
- fix(nightly): restore the executable bit on the binaries before archiving them (#1419)
- fix(runtime): walk prototype chains in a loop, call a Proxy in the chain through its traps, and throw RangeError on a Proxy cycle (#1396)
- fix(regexp): give a subject of 21,474,837 code units or more its full step budget (#1385)
- fix(runtime): freeze and seal a class, and keep the attributes of its length and name when they are redefined or assigned (#1387)
- fix(runtime): read a typed array's length, byteLength, byteOffset, buffer and BYTES_PER_ELEMENT through its prototype chain (#1383)
- fix(runtime): call the own setter of a class instance, array, Map, typed array or String object instead of replacing it (#1382)
- fix(vm): assigning a function to a property no longer lets a direct eval inside it use super (#1388)
- fix(nightly): find the newest passing build by walking main's commits, not the runs list (#1386)
- fix(nightly): pick the newest passing build from the newest runs, not through the API's status filter (#1384)
- fix(benchmark): time samples on macOS with a clock that resolves below a microsecond (#1366)
- fix(vm): throw ReferenceError for `++` and `--` on a binding in its temporal dead zone in bytecode mode (#1354)
- fix(vm): accept a sloppy direct eval var that shadows an enclosing function's const in bytecode mode (#1360)
- fix(compiler): resolve names in a finally block run by return, break or continue outside the try block in bytecode mode (#1355)
- fix(vm): stop a variable captured in a block left by an exception from aliasing a later variable (#1352)
- fix(compiler): keep the binding of a for...of var head visible after the loop in bytecode mode (#1353)
- fix(vm): throw TypeError for `in` with a BigInt or Symbol on the right (#1350)
- fix(compiler): keep the TDZ for a const read from a later switch clause in bytecode mode (#1315)
- fix(fetch): end the run with a TimeoutError when --timeout elapses during a fetch (#1327)
- fix(testrunner): stop a failed file's queued jobs from crashing the next file (#1311)
- fix(runtime)!: report an unhandled promise rejection and fail the run (#1302)
- fix(microtasks): keep a caller's pending jobs when a nested run drains or fails (#1299)

### 🚀 Added

- feat(sandbox): search the virtual filesystem by name, content and fuzzy name (#1875)
- feat(snapshot): module records, module scopes and namespace objects, restored without running a module body (ADR 0148, ADR 0150) (#1827)
- feat(test): verify heap snapshot round trips across the suite (#1837)
- feat(bytecode): load precompiled modules from buffers with profile verification (#1845)
- feat(snapshot): restore built-in differences atomically (#1829)
- feat(snapshot): every built-in slot resolves by its name, and shims' internals pass the accounting check without hiding the run's objects (ADR 0148) (#1824)
- feat(snapshot): functions, closures and suspended generators, named by the bytecode of their module (ADR 0148) (#1807)
- feat(snapshot): the heap snapshot format, codec registry, writer and reader, built-in naming and the pause checkpoint (ADR 0148) (#1796)
- feat(fetch): let an embedder answer fetch requests through its own transport (#1784)
- feat(sandbox): an embedder can mark virtual filesystem paths read-only, and a script's writes there fail with EROFS (#1750)
- feat(cli)!: every binary runs bytecode only, and --mode or a "mode" config key now exits with status 2 (#1644)
- feat!: run scripts, tests, benchmarks and the REPL in bytecode mode by default (#1481) — superseded in this release by #1644: bytecode is the only execution mode, and `--mode` or a `"mode"` config key exits with status 2
- feat(eval): compile sloppy direct eval to bytecode with a hidden variable object per function, and delete the tree-walk eval bridge (bytecode v93) (#1607)
- feat(eval): compile direct eval at strict call sites to bytecode as a closure of the call site (bytecode v92) (#1604)
- feat(eval): compile indirect eval and ShadowRealm.prototype.evaluate to bytecode instead of running them on the tree-walk evaluator (#1601)
- feat(scripts): probe engine depth limits by hand, with every run memory-capped and timed out (#1448)
- feat(engine): report every unhandled rejection to a host through OnUnhandledRejection (#1336)

## [0.14.0] - 2026-09-28

### ⚡ Performance

- perf(strings): defer copies in bytecode accumulators (#1235)
- perf(array): reuse live callback argument roots (#1236)
- perf(vm): keep execution contexts unmanaged on the call path (#1219)
- perf(bytecode): fuse less-than compares into OP_JUMP_IF_NOT_LT (#1217)
- perf(vm): skip coverage and limit polls on production dispatch (#1216)
- perf(bytecode): fuse increment, add-immediate, write IC, and local property reads (#1215)
- perf(gc): keep worker allocations running during another worker's collection (#1213)

### 🌐 Website

- perf(website): cache dashboard history in immutable snapshots (#1232)
- refactor(website): centralize report storage and publication (#1228)
- perf(website): throttle rate-limit bucket cleanup (#1227)
- fix(website): print install commands without a double slash (#1253)
- fix(website): resolve AEO leftovers on 404 and canonical URL consistency (#1240)
- fix(seo): fix 404 metadata leak and align H1 with engine-first positioning (#1225)

### 🏗️ Internal

- chore(skills): sync known-good-route skills so skipped or rate-limited reviews count as missing (#1287)
- docs: verify every docs page and the website against the 0.14 binaries (#1272)
- chore(test262): bump pin to 7ab7fafa (#1284)
- docs(orchestration): add a repository orchestration policy (#1280)
- docs(adr): record the unified allow/deny capability model (#1256)
- ci(coderabbit): stop reviewing vendored Agent Skills (#1263)
- refactor(ci): share report publication setup (#1229)
- docs(sandbox): scope the write-back flush guarantee to POSIX and Windows (#1252)
- chore(toml-test): bump pin to ff49d109 (#1246)
- chore(skills): sync provisioned skills and replace removed workflow skills (#1249)
- chore(test262): bump pin to 0a888ef3 (#1242)
- chore(tc39-mcp): bump pin to v0.6.3 (#1239)
- chore(test262): bump pin to aae8cf6e (#1237)
- refactor(builtins): release temporary member definitions after construction (#1231)
- refactor(runtime): remove unused ASCII memo cleanup (#1226)
- refactor(runtime): centralize ordered property keys (#1234)
- refactor(csv-tsv): share callback conversion and chunk results (#1233)
- chore(toml-test): bump pin to bc8f2c2c (#1223)
- chore(jetstream): bump pin to c603c04d (#1224)
- chore(test262): bump pin to 77100523 (#1222)

### 🐛 Fixed

- fix(modules): verify provider data modules on load, and gate reviews on CodeRabbit completion (#1285)
- fix(cli): read the value of a short option such as -j 4 (#1283)
- fix(temporal): detect the system time zone on Linux and macOS (#1282)
- fix(modules): keep host paths out of script-visible module-loading errors (#1281)
- fix(capabilities): close four ways guest code could bypass its capability set (#1261)
- fix(fetch): keep an engine's fetch policy when a nested run ends (#1258)
- fix(cli): keep --no-host-filesystem in force when a JavaScript manifest is loaded (#1257) — `--no-host-filesystem` is removed in this release: host reads are denied by default, and `--deny-read` also refuses the project's own imports
- fix(profiling): count allocations in host-run bytecode callbacks (#1230)
- fix: recognise `of` only in for-of headers, flush write-back before replacing, keep retained `parse` callable (#1251)
- fix: refuse symlinked write-back temporaries, parse JSX `of` as an identifier, bound goccia:ast hosts (#1250)
- fix(parser): JSX comment trivia and ASI inside type declarations (#1243)
- fix(cli): materialize parked parse docs before growth-gate parking (#1241)
- fix(compliance): use detected CPU count for default workers (#1238)
- fix(compiler): evaluate const increment RHS and recheck global for-limits (#1220)
- fix(gc): make BytesAllocated reads tear-free on 32-bit targets (#1214)
- fix(runtime): correctness, GC-safety, and conformance fixes across the new stack layers (#1212)
- fix(runtime): root the instanceof prototype-chain walk across proxy traps (#1211)
- fix(runtime): complete EGocciaBytecodeThrow boundary handling (#1210)
- fix(shadowrealm): unpin ShadowRealm.prototype at host teardown (#1209)
- fix(modules): close class-body strictness leaks and enforce symlink containment (#1208)
- fix(diagnostics): render identical runtime-error diagnostics in both modes with sandbox-safe code frames (#1206)
- fix(runtime): root binary-operator operands across coercion re-entry (#1205)
- fix(classes): run the implicit-constructor chain per spec on every construction path (#1204)
- fix(runtime): reject async promises with the thrown value across the executor boundary (#1203)
- fix(interpreter): root async module evaluation across its synchronous prefix (#1202)
- fix(modules): classify stripped source by UTF-16 code units for bare-specifier detection (#1201)
- fix(runtime): GC-rooting, class-construction, and sandbox-capability corrections across the stack (#1200)
- fix(interpreter): let the GC own pattern-matching scopes and root match temporaries (#1198)
- fix(bytecode): root the function object of suspended async continuations (#1197)
- fix(interpreter): run instance elements when classes are constructed reflectively (#1196)
- fix(runtime): resolve argument-array holes through the prototype chain (#1195)
- fix(classes): run field initializers in the definition environment at spec-mandated points (#1194)
- fix(bytecode): match call/apply/bind intrinsics by identity in method-call fast paths (#1193)
- fix(testing): render Error-like rejection reasons as Name: message (#1191)
- fix(bytecode): run compiled class constructors when instantiated from evaluator paths (#1189)

### 🚀 Added

- feat(runner): add, update and verify provider package pins with an install mode (#1267)
- feat(modules): import github: packages pinned by a lockfile, under the import capability (#1266)
- feat(cli)!: merge the script loader and sandbox runner into GocciaRunner with a sandbox mode (#1265)
- feat(cli)!: require trust before a config file can grant permissions (#1264)
- feat(cli)!: grant host access with --allow-/--deny- flags and deny everything else by default (#1262)
- feat(runtime)!: enforce an engine-owned capability set for read, net, ffi and import (#1259)
- feat(test262): add native sharded runner (#1050)
- feat(sandbox): apply a sandbox run's changes with --write-back (#1248) — shipped as `--copy-rw`: name each input the run may write back with `--copy-rw` (or `"copy-rw"` in the `sandbox` section)
- feat(runtime): map goccia:ast ranges back to the original file (#1247)
- feat(runtime): expose the parse tree to JavaScript as goccia:ast (#1244)
- feat(testing): add deterministic virtual timers matching the Vitest fake-timer surface (#1207)
- feat(runtime): node:async_hooks with engine-propagated async context (#1192)
- feat(modules): opt-in bare-specifier resolution against node_modules (#1190) — the opt-in is `--allow-import=node_modules` (the interim `--allow-node-modules` flag was removed before release)

## [0.13.0] - 2026-08-19

### ⚡ Performance

- perf(gc): O(1) active-root frame ops; descriptors learn PushRoots (#1169)
- perf(objects): sort array-index keys in O(n log n) during own-key ordering (#1144)

### 🌐 Website

- docs(aeo): name GocciaScript as a JavaScript engine in citation surfaces (#1186)
- fix(website): make the installers work against the real release-archive layout (#1150)

### 🏗️ Internal

- chore(toml-test): bump pin to d168c2a4 (#1176)
- chore(skills): sync provisioned skills (#1178)
- chore(test262): bump pin to 3655e746 (#1175)
- chore(docs): enforce the no-hand-typed-test262-number rule mechanically (#1149)
- docs: sync docs and website claims to shipped reality for release prep (#1147)
- docs(sandbox): specify the out-of-process execution protocol (WP-5 Phase A) (#1138)
- docs(sandbox): record the hardening scope decisions and limit vocabulary (#1134)
- docs(contributing): record the probe invariant and the PR-title rule (#1127)
- style(pascal): quote JavaScript in star-parenthesis comments, drop the switch (#1125)
- test(cli): report every failing section instead of stopping at the first (#1123)
- chore: install run-retro, and apply its findings for stacked PR automation (#1122)
- chore(jetstream): bump pin to 7769b693 (#1121)
- chore(skills): sync provisioned skills (#1120)
- chore(tc39-mcp): bump pin to v0.6.2 (#1119)
- chore(test262): bump pin to be13516f (#1118)

### 🐛 Fixed

- fix(spec): true up TC39 stages, spec anchors, and shipped-surface claims (#1185)
- fix(ci): coverage CLI checks no longer flake on broken-pipe races (#1183)
- fix(test): pool-cancel bound asserts a design quantity, not a scheduler race (#1177)
- fix(gc): computed class keys survive collections during static initializers (#1182)
- fix(gc): builders and proxy traps root their in-flight values (#1179)
- fix(gc): root the evaluator's remaining guest-call windows (#1174)
- fix(gc): the element-storage gate roots its store window (#1172)
- fix(gc): the property-map growth gate roots its store window (#1170)
- fix(testrunner): parallel aborts report exactly once; iterator close can no longer swallow ceilings (#1165)
- fix(engine): fault unwinds no longer leak iterator roots or pending host work (#1164)
- fix(sandbox): stop promise boundaries from swallowing uncatchable faults (#1162)
- fix(vm): read a compound assignment's target before the right-hand side (#1161)
- fix(interpreter): perform compound assignment's GetValue exactly once (#1160)
- fix(gc): root evaluator temporaries and make engine-integrity faults uncatchable (#1158)
- fix(testing): replace growth-gate probe calibration with construction and measurement (#1155)
- fix: gate the install path and fuzz exits, harden the sentinel, true up vi claims (#1154)
- fix(ci): create the heaptrc -FU dir and hard-bound the fuzz timeout (#1148)
- fix(gc): attempt a collection before refusing a charged reservation (#1152)
- fix(testing): lift the parked parser-probe ceilings clear of the refusal bands (#1151)
- fix(gc): root parser and builtin containers across collecting safe points (#1146)
- fix(modules): keep expanded host paths out of script-visible module errors (#1141)
- fix(testing): detect terminal limit unwind with a flag, not ExceptObject (#1145)
- fix(sandbox): clear pending work on memory-limit unwind, bound AFL timeout, specify pipe I/O (#1142)
- fix(gc): root builtin result containers across allocation safe points (#1140)
- fix(sandbox): harden fuzz-input bounds, fetch URL validation, and resource-limit propagation (#1139)
- fix(modules): report a missing content provider as a coded JavaScript Error (#1136)
- fix(sandbox): apply engine options in the sandbox runner and classify failures (#1135)

### 🚀 Added

- feat(gc): the growth gate collects once before refusing (#1181)
- feat(testrunner): abort the run when an engine-integrity fault escapes (#1163)
- feat(memory): gate object property storage growth against the budget (#1137)
- feat(memory): gate uncharged allocation paths and add a host-catchable limit (#1132)
- feat(fetch): pin resolved addresses and add private-range and size policy (#1131)
- feat(fuzz): add fuzz harness and memory-safety CI (#1130)
- feat(vitest): close the drop-in gap in module resolution, generics, and the vi surface (#1126)

## [0.12.0] - 2026-08-10

### 🌐 Website

- feat(website): Vitest drop-in direction on VISION and the homepage (#1096)
- fix(website): vendored playground versions reach the page and stay fresh (#1087)

### 🏗️ Internal

- test(cli): look up coverage entries by basename, not native path (#1111)
- test(cli): match boundary lines in containsLine and drop the workarounds (#1110)
- docs: call them differential suites, not batteries (#1108)
- test(cli): split coverage keys on both path separators (#1100)
- ci(testing): gate testing-API suites on a pinned Vitest oracle (#1097)
- ci(testing): differential suites gate goccia against bun (#1082)

### 🐛 Fixed

- fix(changelog): require website predominance before the Website group (#1115)
- fix(review): CodeRabbit round-7 findings on the round-6 layer (#1113)
- fix(review): CodeRabbit round-6 findings across the five unreviewed layers (#1112)
- fix(review): CodeRabbit round-5 findings across the stack (#1109)
- fix(coverage): canonicalize report path keys and document the parallel bail (#1107)
- fix(testing): close the last Vitest and ECMA-262 semantic divergences (#1104)
- fix(threading): give each run its own cancellation flag after abandonment (#1103)
- fix(threading): guard the pool cancellation flag behind a lock (#1102)
- fix(review): CodeRabbit round-2 findings across the stack (#1101)
- fix(cli): print usage instead of blocking when run without input at a TTY (#1098)
- fix(gc): root builtin argument collections and re-entry temporaries (#1095)
- fix(testing): Vitest comparison parity across equality, Set/Map, and errors (#1093)
- fix(testing): count beforeAll/afterAll hook failures as failures (#1090)
- fix(parser): bound the arrow return-type probe; hard-gate web-tooling outcomes (#1089)
- fix(testing): count throwing describe callbacks as failures (#1088)
- fix(cli): keep JSON envelope stdout clean for every failure shape (#1086)
- fix(review): CodeRabbit round-1 findings across the stack (#1085)
- fix(testing): compare Error objects by value in deep equality (#1084)
- fix(coverage): imply bytecode mode, sum parallel merges, register declaration lines (#1081)
- fix(testing): bring deep-equality and property matchers to Vitest parity (#1078)
- fix(testing): apply negation and full argument semantics to toThrow (#1077)
- fix(engine): check nullish base before property-key coercion (#1076)
- fix(jsx): guarantee transformer scan progress and positioned errors (#1075)

### 🚀 Added

- feat(testing): make goccia:test importable without injecting globals (#1106)
- feat(testing): support vi.mock factory-form module mocking (#1105)
- feat(testing): goccia:test module and default-on vitest compatibility shim (#1099)
- feat(testing): abort file collection when a describe callback throws (#1092)
- feat(testing): Vitest-exact suite-error attribution and hook control flow (#1091)
- feat(runtime): WHATWG EventTarget base with AbortSignal abort events (#1080)
- feat(parser): parse TS type-syntax edges as annotations (#1079)

## [0.11.0] - 2026-08-05

### ⚡ Performance

- perf(compiler): avoid redundant this property moves (#1051)
- perf(array): fast-path guarded dense appends (#1049)
- perf(vm): avoid per-opcode instruction-limit TLS lookup (#1048)
- perf(typed-array): specialize fixed-length indexed access (#1046)
- perf(modules): retain resolved import bindings (#1045)
- perf(json): recover UTF-16 parser hot paths (#1000)

### 🌐 Website

- docs: sync release preparation claims (#1073)
- fix(security): harden untrusted execution boundaries (#1057)
- docs(positioning): lead with agent sandboxing (#1052)
- feat(website): add Homebrew install and polish navigation (#1027)

### 🏗️ Internal

- test(coverage): handle Windows LCOV line endings (#1069)
- chore(skills): sync provisioned skills (#1060)
- chore(test262): bump pin to b363f29d (#1059)
- chore(timezone): bump data to 2026c (#1058)
- chore(skills): sync provisioned skills (#1056)
- chore(test262): bump pin to 07dbcbca (#1055)
- refactor(compliance): native TOML runner and generated JSON5 tests (#1047)
- docs(examples): add experimental runtime demos (#1028)

### 🐛 Fixed

- fix(parser): parse structured function return types (#1061)
- fix(modules): root relative CLI aliases (#1068)
- fix(coverage): exclude parallel runner warm-up (#1066)
- fix(bytecode): preserve module lexical captures (#1063)
- fix(modules): preserve live import bindings across module graphs (#999)
- fix(conformance): preserve ceil boundaries and pin truthful library probes (#998)

### 🚀 Added

- feat(runtime): add fetch abort signals (#1067)
- feat(testing): add async mock helpers (#1065)
- feat(coverage): report function hits (#1064)
- feat(parser): erase TypeScript expression types (#1062)
- feat(ffi): expand native call capabilities (#1034)
- feat(iterator): implement Iterator.prototype.includes (#1026)

## [0.10.0] - 2026-07-21

### ⚡ Performance

- perf(bytecode): specialize proven numeric recursion (#994)
- perf(regexp): avoid discarded match arrays (#981)

### 🌐 Website

- docs(release): sync source truth and generated data (#995)
- refactor(website): adopt Fumadocs and Astryx (#992)
- feat(website): clarify ECMAScript compatibility positioning (#982)

### 🏗️ Internal

- chore(skills): sync provisioned skills (#996)
- chore(skills): sync provisioned skills (#990)
- chore(test262): bump pin to 9e61c128 (#988)
- test(suite): deepen coverage and enforce structure (#983)

### 🐛 Fixed

- fix(format): keep inline directives on declarations (#991)
- fix(evaluator): bound lexical for-loop roots (#984)
- fix(cli): preserve quoted arguments on Windows (#979)

### 🚀 Added

- feat(delphi): support Win32 and Win64 builds (#989)
- feat(engine): add capability audit events (#985)
- feat(sandbox): add Node-style fs callbacks (#987)
- feat(testing): add Vitest-compatible snapshots (#973)
- feat(ffi): add bidirectional ABI engine (#967)
- Wasm support (#957)
- feat(modules): add configurable virtual modules (#974)
- feat(engine): add deterministic and custom host environments (#968)

## [0.9.0] - 2026-07-15

### ⚡ Performance

- perf(vm): reduce dispatch loop overhead (#949)

### 🌐 Website

- docs: sync release preparation source truth (#969)
- feat(benchmarks): add JetStream performance barometer (#956)
- feat(benchmarks): add web tooling benchmark lane (#946)
- feat(benchmarks): add AWFY cross-engine driver (#938)

### 🏗️ Internal

- ci(web-tooling): automate weekly pin bumps (#977)
- ci(jetstream): automate weekly pin bumps (#976)
- ci(timezone): automate monthly data bumps (#975)
- chore(skills): sync provisioned skills and automate updates (#970)
- chore(timezone): bump data to 2026c (#971)
- chore(jetstream): bump pinned corpus (#972)
- chore(toml-test): bump pin to 9eef1b95 (#962)
- chore(tc39-mcp): bump pin to v0.6.1 (#963)
- chore(test262): bump pin to d1d583db (#961)
- test(cli): make GC pressure check architecture-independent (#959)
- docs(perf): record call argument overhead investigation (#954)
- test(math): allow portable hyperbolic approximations (#952)
- ci(awfy): compare PR AWFY against main (#950)
- chore(tc39-mcp): bump pin to v0.6.0 (#942)
- chore(test262): bump pin to 64ff467c (#941)
- docs(annex-b): record deferred support policy (#924)

### 🐛 Fixed

- fix(built-ins): close remaining test262 gaps (#966)
- fix(language): complete core semantics tail (#964)
- fix(temporal): complete test262 conformance (#958)
- fix(collections): complete test262 conformance (#955)
- fix(test262): make eval and disposable behavior spec-compliant (#944)
- fix(math): close Math gaps and follow-up regressions (#947)
- fix(function): close core Function conformance gaps (#940)
- fix(runtime): improve real-world library compatibility (#939)
- fix(parser): error on unsupported default syntax (#936)
- fix(map): align collection constructor iteration (#935)
- fix(proxy): close Proxy conformance gaps (#931)
- fix(typedarray): close buffer conformance gaps (#934)
- fix(iterator): complete iterator helper conformance (#932)
- fix(reflect): close remaining test262 conformance gaps (#933)
- fix(class): close class super private conformance gaps (#930)
- fix(string): complete String test262 conformance (#929)
- fix(generators): align generator prototype methods (#928)
- Complete Array test262 conformance (#926)
- fix(regexp): close remaining test262 gaps (#927)
- fix(built-ins): complete Number BigInt Boolean test262 conformance (#925)
- fix(test262): close promise, module-source, and bytecode gaps (#923)
- fix(error): complete error built-ins conformance (#922)
- fix(object): close built-ins Object test262 gaps (#919)
- fix(runtime): dispatch callable values through ES Call (#921)
- fix(json): reach full JSON test262 conformance (#920)
- fix(test262): classify engine timeouts distinctly (#918)
- fix(test262): surface thrown object messages (#917)

### 🚀 Added

- feat(sandbox): track filesystem timestamps (#965)
- feat(sandbox): add Node.js-shaped filesystem errors (#960)
- feat(benchmarks): report percentile distributions (#953)
- feat(runtime): add goccia runtime modules (#943)
- feat(benchmarks): add module microbench API (#945)

## [0.8.1] - 2026-07-01

### ⚡ Performance

- perf(engine): materialize built-ins, runtime globals, and shims lazily at boot (#790)
- perf(vm): unbox typed-array element reads and writes in the bytecode VM (#900)
- perf(engine): speed up FormatDouble shortest-representation scan (#899)
- perf(parser): keep parenthesized-group probe tokens instead of re-lexing (#896)
- perf(engine): replace O(F^2) EntryAt(I) class-field loops with the enumerator (#898)
- perf(engine): trim Date shim slot fan-out and binary-search timezone lookup (#897)
- perf(regexp): serve case-fold tables lock-free on the icase hot path (#895)
- perf(engine): back strong Map/Set with a SameValueZero-keyed ordered hash (#890)
- perf(engine): make for-in key dedup O(k) with a hash set (#888)
- perf(json): make deeply nested JSON.stringify O(depth^2) (#887)
- perf(string): ASCII byte-op fast paths for the UTF-16 string helpers (#806)

### 🌐 Website

- docs: sync release claims to shipped reality (test262 %, runtime size, unit-test count) (#915)

### 🏗️ Internal

- docs(skills): review the full retained window in profile-report-review (#914)
- docs(skills): add prepare-release skill (#909)
- refactor(engine): migrate per-thread cache clears into the cleanup registry (#893) (#903)
- chore(test262): bump pin to 020cb740 (#905)
- chore(toml-test): bump pin to 4d77658d (#906)
- chore(tc39-mcp): bump pin to v0.5.0 (#907)
- refactor(engine): unify embedded-data caches onto a lock-free publication primitive (#902)
- ci(benchmark): compare PR against a same-runner main build (#886)

### 🐛 Fixed

- fix(engine): audit object-reference threadvars and rebuild prototype members per realm (#904)
- fix(intl): discover the installed ICU version at runtime instead of a hardcoded max (#908)
- fix(parser): make speculative paren-group probes template-aware (#901)
- fix(engine): release managed threadvars on worker-thread exit (#891)
- fix(parser): skip interpolated templates in disabled-feature recovery (#889)
- fix(engine): map ShadowRealm.evaluate declaration early errors to SyntaxError (#817)
- fix(engine): map ShadowRealm eval instantiation errors to SyntaxError (#816)

## [0.8.0] - 2026-06-26

### ⚡ Performance

- perf(regexp): memoize the decoded subject across regex VM calls (#805)
- perf(engine): elide unused arguments objects and speed typed-array element-set (#818)
- perf(interpreter): skip redundant per-call hoisting work for function bodies (#804)
- perf(engine): skip GC weak-reference passes when no weak container holds data (#803)
- perf(vm): reduce bytecode-VM per-call overhead (argument arena + deferred stack frames) (#802)
- perf(regexp): optimize VM scan path (#763)
- Shape-validated inline caches for VM property reads (#757)
- Speed up global reads, lex regexes in template interpolations, make --timeout a hard deadline (#744)
- Cache bytecode RegExp literal programs (#731)
- Cache compiled RegExp programs (#677)
- Replace TRegExpr with purpose-built backtracking bytecode VM regex engine (#585)
- Optimize parser hot token dispatch (#466)
- Optimize compiler local lookup (#484)
- Optimize lexer hot paths (#458)

### ✨ Improved

- Improve test262 language feature coverage (#732)
- Improve test262 eval and resource conformance (#725)
- Make destructuring parameter binding spec-compliant (#722)
- Improve test262 high-pass built-in coverage (#716)
- Improve test262 stock harness compliance (#713)
- Make TGocciaLexerError inherit from TGocciaSyntaxError (#627)
- Make ToNumberLiteral ES2026-compliant for objects (#547)
- Make ToStringLiteral ES2026-compliant; add ToPropertyKey (#527)
- Make CLI test substring matches CRLF-tolerant on Windows (#512)
- Make `Goccia.gc` safe during active execution (#497)
- Make strict-types runtime enforcement an opt-in --strict-types flag (#479)

### 🌐 Website

- fix(website): patch Next.js and Mermaid advisories (#789)
- feat(ci): publish profile reports from main (#774)
- feat(sandbox): add GocciaSandboxRunner (#772)
- feat(website): improve seo and social metadata (#771)
- fix(website): expand test262 chart tooltips (#764)
- Update skills and documentation (#767)
- fix(website): serve test262 dashboard from blob at request time (#759)
- fix(website): unbreak test262 blob publish on public stores (#746)
- fix(website): refresh test262 blob manifest before publish (#742)
- feat(website): add test262 compatibility dashboard (#741)
- Clean up logo artifacts (#684)
- Centralize source pipeline parser policy (#682)
- Support default module imports and exports (#659)
- Sync playground gutter scroll with textarea (#481)
- Show script memory usage on the playground tail line (#478)
- Add Report issue button to playground (#477)
- Add resource management example to playground (#472)
- Cache playground runner responses (#464)

### 🏗️ Internal

- ci(workflows): scope GitHub Actions token permissions to jobs that need them (#791)
- refactor(runtime): share indexed data module loading (#781)
- test(benchmarks): add temporal intl atomics coverage (#783)
- docs: consolidate command reference (#782)
- docs(agents): document source layout search paths (#779)
- chore(test262): bump pin to de8e621c (#766)
- refactor(runtime): simplify runtime surface (#765)
- chore(test262): bump pin to 05bb0329 (#737)
- chore(ci): upgrade workflow actions to Node 24 (#736)
- chore(tc39-mcp): bump pin to v0.4.0 (#734)
- Extract shared resource container infrastructure (#715)
- chore(tc39-mcp): add project MCP config (#719)
- Update skills (#701)
- chore(agent): add tc39-mcp spec lookup workflow (#695)
- chore(toml-test): bump pin to af5f8052 (#683)
- Centralize CLI source pipeline handling (#685)
- Unify runtime terminology and executor units (#681)
- Simplify and harden lexer internals (#674)
- Split runtime globals into installable extensions (#666)
- Extract shared spawn helper from CLI test harnesses (#629)
- Centralize FExecuting re-entrancy guard into TGocciaIteratorHelperValue (#581) (#589)
- Consolidate engine semantics and test262 roadmap (#494)
- Split engine and runtime surfaces (#493)

### 🐛 Fixed

- fix(modules): reject missing named imports in bytecode mode (#799)
- fix(engine): eliminate test262 timeouts (tail calls, recursion bound, perf) (#797)
- fix(sandbox): reject host symlinks during seed imports (#793)
- fix(engine): deduplicate string-to-number across runtime and compiler (#792)
- fix(test262): close intl402 and date conformance gaps (#778)
- fix(ci): restore parallel benchmark stability (#780)
- fix(test262): close built-ins conformance clusters (#776)
- fix(test262): reach supported language conformance (#770)
- fix(sandbox): normalize Windows-style virtual paths (#773)
- fix(parser): drive slash lexing from parser context (#760)
- fix(bytecode): isolate cross-realm shape ownership (#762)
- fix(engine): remove class method fallback (#761)
- fix(json): align stringify root and array semantics (#758)
- fix(builtins): guard script-controlled Trunc sites per spec integer coercions (#750)
- fix(json): conform JSON.stringify array replacer to ES2026 §25.5.4 step 5 (#754)
- fix(json): spec-conformant boxed Number/String coercion during stringify serialization (#756)
- fix(json5): coerce boxed space, quote, and allow-list arguments in JSON5.stringify (#753)
- fix(scripts): avoid FPC ICE 200611011 in run_json5_test_suite.py builds (#755)
- fix(vm): resolve computed property access on primitive receivers (#748)
- fix(json): spec-conformant space argument coercion in JSON.stringify (#749)
- fix(test262): close language conformance gaps (#739)
- fix(test262): pin suite outside workflows (#735)
- Fix Windows CLI multiline output checks (#733)
- Fix Annex B labelled function compatibility (#730)
- fix(intl): cache supported locale resolution (#728)
- Fix concrete iterator prototype ancestry (#723)
- Fix class method destructuring params in bytecode (#718)
- fix(interpreter): collect under memory pressure (#714)
- Fix private elements on constructor return overrides (#708)
- fix(intl): format BigInt locale strings (#711)
- fix(builtins): reject nullish prototype receivers (#712)
- fix(interpreter): root loop scopes during explicit gc (#710)
- fix(typedarray): use spec descriptors for built-ins (#706)
- fix(bytecode): preserve VM roots during explicit GC (#705)
- Fix detached buffer revalidation in binary data methods (#707)
- fix(intl): delegate locale prototype methods (#700)
- fix(intl): parse Locale unicode extension keys (#696)
- fix(intl): apply Collator comparison options (#694)
- fix(intl): localize DisplayNames currency codes (#693)
- fix(intl): repair RelativeTimeFormat output (#692)
- fix(regexp): guard huge replace expansions (#691)
- Fix Intl format and compare accessors (#686)
- Fix GC roots for VM saved state and native callbacks (#680)
- Fix NumberFormat digit option resolution (#679)
- Fix bytecode top-level lexical binding semantics (#675)
- Fix for-loop update closure environments (#676)
- Fix computed class field yield evaluation (#672)
- Fix RegExp lookbehind direction (#673)
- Fix bytecode object literal define semantics (#669)
- Fix RegExp modifier word escapes (#671)
- Fix Goccia.gc test runner result rooting (#667)
- Fix static class setter assignment (#662)
- Fix TypedArray detach-safe element access (#661)
- Fix defineProperty descriptor semantics (#657)
- Fix generator loop closure resumes (#644)
- Preserve flatMap TypeError when source iterator Close throws (#628)
- Fix for-await-of IteratorClose on abrupt completion (#620)
- Fix bytecode VM Range-check error draining top-level Promise.then continuation (#588)
- Fix Function() constructor this-binding and strict-mode delete gaps (#584)
- Fix object literal accessor register clobber in bytecode compiler (#583)
- Fix console.log TypeError on prototype-less objects, add --inspect-depth (#578)
- Fix iterator helper SIGSEGV: re-entrancy guard, generator Close, AcquireExceptionObject (#514) (#579)
- Fix TOML compliance and pin TOML/YAML test suites to specific SHAs (#576)
- Fix arrow function this binding in module mode (#574)
- Route array length setter through ArraySetLength (#566)
- Handle iterable and array-like arguments in TypedArray constructor, from(), and set() (#558)
- Fix use-after-free in class field initializer scopes (#560)
- Fix ++/-- on BigInt operands; add OP_INC, OP_DEC, OP_TO_NUMERIC (#548)
- Fix performance regressions from #496 (#508)
- Fix language/types Test262 coverage (#491)
- Fix `new` on compat-function constructors (#501, #502) (#505)
- Fix built-ins Symbol test262 coverage (#490)
- Fix Test262 line terminator handling (#492)
- Fix IteratorClose for abrupt for-of completion (#488)
- Fix statementList comma expression parsing (#489)
- Fix if condition double evaluation (#487)
- Fix test262 literal conformance (#486)
- Fix benchmark failure JSON output (#485)
- Fix WeakMap/WeakSet test262 edge cases (#470)

### 📖 Other

- Skill updates (#738)
- Validate RegExp named group identifiers (#668)
- Intl: implement formatRange support (#658)
- Intl: return all ECMA-402 required fields from resolvedOptions() (#631)
- Persist for-loop iteration state across generator resumes (#633)
- Generate full Unicode property tables for regex \p{} escapes (#630)
- Reject unescaped line terminators in string literals (#623)
- Close source iterator when take limit is reached (#591) (#593)
- Emit OP_CLOSE_UPVALUE on break so closures pin per-iteration values (#573)
- Sync upvalue cell after increment/decrement on captured locals (#570)
- Honor explicit object returns from class constructors in Instantiate (#571)
- Clarify implement-issue skill to invoke /create-pr skill (#568)
- Reject `-000000` as an invalid extended year in ISO date parser (#564)
- Define prototype.constructor on native Error hierarchy (#565)
- Stop Find* scope walks at ordinary function boundaries (#559)
- Propagate newTarget through native constructors for Reflect.construct (#556)
- Propagate newTarget through class [[Construct]] for new.target (#549)
- Throw TypeError on delete with null/undefined base (#546)
- Accept all constructable function forms in Reflect.construct (#528)
- Block PR merge on test262 regression vs main baseline (#535)
- Move test262 to ScriptLoaderBare and add weekly bump (#513)
- Serialize benchmark progress output (#498)
- Expose heap memory in timing PR comment (#454)
- Extend compact-json output to TestRunner and BenchmarkRunner (#474)
- Exclude changelog update PR from generated changelog (#473)

### 🗑️ Removed

- Remove --compat-all meta-flag (#632)
- Remove disable-model-invocation from skill frontmatter (#572)

### 🚀 Added

- feat(engine): complete built-ins/ShadowRealm test262 conformance (64/64) (#814)
- feat(engine): implement ShadowRealm.prototype.importValue (#801)
- feat(engine): add ShadowRealm behind --unsafe-shadowrealm (#795)
- feat(modules): support TC39 Import Bytes with immutable backing (#794)
- feat(modules): implement test262 module import semantics (#740)
- Support literal class property names (#729)
- Implement function object intrinsics (#724)
- Implement Atomics for SharedArrayBuffer (#717)
- Implement ECMAScript DataView (#709)
- Implement ECMAScript realm execution contexts (#703)
- feat(gc): add WeakRef and FinalizationRegistry (#702)
- Add for-in compatibility flag (#697)
- Implement Intl formatToParts decomposition (#690)
- Support labeled break and continue targets (#688)
- Support dynamic import call phases (#687)
- Add GocciaScript issue validation skill (#689)
- Add top-level await while condition regressions (#670)
- Implement RegExp match indices (#664)
- Implement Intl.Locale info methods (#663)
- Implement spec RegExp symbol methods (#656)
- Add compat while loop support (#651)
- Implement non-strict arguments and with support (#645)
- Allow RegExp symbol protocol objects (#642)
- Add RegExp accessor receiver regression tests (#641)
- Add loose equality compatibility flag and test262 fixes (#638)
- Implement Unicode RegExp simple case folding (#640)
- Implement IsRegExp check via Symbol.match (#624)
- Add ECMA-402 Intl namespace with ICU-first data strategy (#542) (#590)
- Add engine to decision-log area tags and sort alphabetically (#622)
- Implement v flag (UnicodeSets) for RegExp (#621)
- Add chained-helper re-entrancy tests for iterator helpers (#582) (#587)
- Allow var/function declarations to shadow built-in globals in script mode (#577)
- Add +000000 acceptance tests for Temporal types and strengthen Date assertion (#569)
- Create per-class init scope in InitializeInstanceProperties (#562)
- Implement Error.prototype.toString (ES2026 §20.5.3.4) (#557)
- Implement @@toPrimitive probe; fix Symbol.IsPrimitive (#555)
- Add --compat-traditional-for-loop opt-in flag (#531)
- Add project command skills and contribution guidance (#525)
- Add --print flag, switch loaders to silent-by-default (#509) (#510)
- Add --compat-all meta-flag across CLIs (#507)
- Add --mode=interpreted|bytecode flag to GocciaScriptLoaderBare (#506)
- Add deterministic benchmark profile diffs to CI (#500)
- Add CLI-local print to GocciaScriptLoaderBare (#499)
- Add compile-time constant folding to bytecode compiler (#496)
- Add test262 conformance lane to CI with PR comment (#471)
- Add --multifile CLI flag for splitting inputs on --- (#468)
- Add --source-type CLI flag and config to load entry as a module (#480)
- Add own `prototype` to compat-function functions and generators (#475)
- Add --config flag to override config auto-discovery (#476)
- Add compact-json output format to GocciaScriptLoader (#463)

## [0.7.1] - 2026-04-29

### 🌐 Website

- Add version dispatch to playground engine (#467)
- Use static Vercel ignore config (#462)
- Refresh docs and website to match recent feature set (#460)
- Add website agent discovery metadata (#453)
- Scope Vercel builds to website changes (#455)

### 🏗️ Internal

- Unify stdin handling across all three runners (#461)

### 🐛 Fixed

- Fix microtask drain re-entrancy crashing async-generator yield rejection (#465)
- Fix generator loop resume and async iterator lookup (#456)
- Fix changelog website grouping (#459)

## [0.7.0] - 2026-04-29

### ✨ Improved

- Make fetch asynchronous with fetch manager (#396)
- Expand Test262 support for classes, functions, and typed arrays (#378)
- Expand typed array coverage across core methods (#367)
- Improve Temporal conformance and enable BigInt in test262 (#354)
- Include tests, benchmarks, and examples in nightly archives (#355)
- Report wall-clock timing for parallel runs (#318)
- Improve REPL object previews with depth-aware formatting (#296)
- Make import.meta tests account for Windows drive letters (#274)

### 🌐 Website

- Fix CSV and TSV header option examples (#452)
- Add agent discovery Link headers (#450)
- Declare Content Signals in robots.txt (#449)
- Enable markdown negotiation for agents (#451)
- Update playground examples and controls (#447)
- Add website Browserslist config (#446)
- Refine website landing and sandbox copy (#445)
- Update website API execution endpoints (#444)
- Fix Vercel ignore diff for shallow clones (#443)
- Fix website labels, hero console alignment, and example file extensions (#423)
- Unify website console output with shared ConsolePanel (#418)
- Skip Vercel preview builds for non-website changes (#414)
- Add Next.js 16 website (docs, playground, sandbox, install) (#407)

### 🏗️ Internal

- Extract shared text semantics utilities (#439)
- Unify CLI JSON reporting (#433)
- Update copyright year in LICENSE file (#384)
- Simplify hasOwnProperty shim binding (#347)
- Refactor engine around pluggable executors (#332)
- Update ECMAScript edition references to 2027 (#323)
- Refactor CLIs onto shared application framework (#299)
- Update docs (#302)
- Refactor GC into `Goccia.GarbageCollector` (#254)

### 🐛 Fixed

- Fix generator continuation replay (#448)
- Fix CI cross toolchain resource compiler (#442)
- Fix ZonedDateTime DST-aware diff rounding (#435)
- Fix Temporal BigInt duration overflow (#431)
- Fix Windows parser CLI output assertions (#430)
- Fix unsupported var recovery before block close (#427)
- Fix for-of `continue` raising ReferenceError instead of skipping iteration (#425)
- Thread options through Temporal *.until / *.since methods (#417)
- Fix Number toString scientific notation threshold and format (#415)
- Fix decorator wrapper this-binding test gap and misdirecting warning (#416)
- Fix `Array.prototype.slice` for high-index array-like values (#411)
- Fix Object.isFrozen and Object.isSealed integrity checks (#412)
- Fix spyOn restore descriptor for re-spying (#397)
- Fix async parser scoping for default-parameter await (#393)
- Fix property redefinition rules for objects and arrays (#381)
- Handle EOF before REPL prompt on Windows (#385)
- Fix global descriptors for NaN, Infinity, and undefined (#380)
- Fix version constant propagation in CI build (#363)
- Fix BigInt Test262 compliance gaps (#361)
- Fix implicit Symbol→string coercion gap in ToStringLiteral (#357) (#359)
- Fix trailing-dot numeric literals and spread tokenization (#345)
- Handle Infinity in Number parsing tests (#331)
- Fix Temporal invalid-input errors to RangeError (#319)
- Fix lexically aware template boundaries and line terminators (#287)
- Fix nested backtick formatting in template literal docs (#284)
- Fix template escaping at interpolation boundaries (#278)
- Fixes tagged template object identity (#275)

### 📖 Other

- Embed IANA timezone data for Temporal (#440)
- Strengthen test262 runner and ECMAScript edge-case coverage (#402)
- Skip unsupported generator methods during parsing (#388)
- Infer names for anonymous classes and object functions (#387)
- Honor root config precedence for per-file CLI options (#382)
- Apply per-file config across all CLI apps (#373)
- Integrate REPL with CLI application framework (#372)
- Integrate JSX source map for coverage branch hit positions (#202) (#364)
- Recompute ZonedDateTime UTC offset after rounding (#358) (#362)
- Expose build date in version metadata (#360)
- Require BigInt for Temporal epoch nanoseconds (#346)
- Reject mixed stdout benchmark report formats (#340)
- Suppress progress output in structured and worker paths (#334)
- Restructure sources under source/ and rename build artifacts (#333)
- Validate Temporal.Duration field magnitudes (#328)
- Use shared Temporal property names in PlainDate parsing (#315)
- Use ConstructorToIndex for ArrayBuffer length (#316)
- Align error suggestions across builtins and runners (#308)
- Suppress CLI output from worker threads (#307)
- Deduplicate JSON string escaping helpers (#305)
- Docs, compiler type rules, and VM OP_CHECK_TYPE helper (#300)
- await-using tests: add microtask-boundary ordering assertions (#298)
- Recognize LS/PS as line terminators in lexer (ES2026 §12.3) (#285)
- Restructure built-in registration (#286)

### 🚀 Added

- Implement WeakMap and WeakSet built-ins (#437)
- Implement TC39 pattern matching (#438)
- Add generator and async generator support (#432)
- Add generated sources to CI FPC search path (#441)
- Add native TLS transport backends (#428)
- Support set-like operands for Set methods (#429)
- Implement smallestUnit, roundingMode, roundingIncrement for Temporal until/since (#424)
- Add receiver brand checks to Set/Map prototype methods (#421)
- Support destructuring into member expression targets (#413)
- Add fetch host allowlist support (#395)
- Add fetch host allowlist support (#391)
- Add opt-in `function` keyword support (`--compat-function`) (#390)
- Add unsafe Function constructor support (#386)
- Add `void` operator support (#389)
- Support array methods on array-like receivers (#383)
- Add compat var declarations (#368)
- Add Function.prototype.constructor per ES spec (#370)
- Implement Function.prototype.toString (#366)
- Add BigInt64Array and BigUint64Array support (#365)
- Add call stack depth limit with bytecode VM trampoline (#356)
- Add config file discovery for CLI apps (#353)
- Add GC memory ceiling and exposed counters (#351)
- Add nightly release and update artifact actions to v7 (#352)
- Add console output callback and remove Silence() anti-pattern (#350)
- Add instruction counter / interrupt handler with configurable limit (#349)
- Add `--unsafe-ffi` CLI toggle for FFI (#348)
- Implement BigInt spec support (#343)
- Add Object.hasOwn-backed hasOwnProperty shim (#344)
- Add Test262 bytecode support gaps (#341)
- Add Goccia.gc manual garbage collection hook (#342)
- Add fcl-net and OpenSSL to cross-build toolchain (#339)
- Add native fetch, Headers, and Response support (#338)
- Add CSV and TSV built-ins with module imports (#337)
- Enable strict types by default for bytecode executor (#336)
- Add default builtin shims for legacy globals (#330)
- Support ZonedDateTime relativeTo in Temporal duration ops (#329)
- Add Temporal.Duration.round support for relativeTo (#327)
- Add Temporal.Duration.prototype.total relativeTo support (#324)
- Add standalone GocciaBundler build target and CLI (#322)
- Support iterable inputs in Map.groupBy (#317)
- Add watchdog timeout to worker-thread test runs (#314)
- Add parallel execution for multi-file runners (#306)
- Add JSONC support for structured module globals (#304)
- Add explicit resource management support (#290)
- Add per-file timeouts and test262 harness updates (#297)
- Add support for RegExp modifier groups (#295)
- Implement Source Maps (TC39 Source Map v3) (#289)
- Support regex duplicate named capture groups (#291)
- Add JSON.rawJSON and JSON.isRawJSON (#288)
- Add dynamic import support to the runtime (#282)
- Implement TC39 Template Literal Revision for tagged templates (#281)
- Add encodeURI / decodeURI / encodeURIComponent / decodeURIComponent (#280)
- Add missing Temporal built-ins and options support (#277)
- Add URL and URLSearchParams built-ins (#273)
- Add ToObject coercion for primitives across all Object.* static methods (#271)
- Add Goccia.build platform metadata (#276)
- Add TextEncoder and TextDecoder built-ins (#272)
- Implement import.meta support (#265)
- Add tagged template literal support (#267)
- Add Float16Array and Math.f16round (ES2025) (#262)
- Add resizable ArrayBuffer support and transfer APIs (#266)
- Add support for class static blocks (#264)
- Add Object.getOwnPropertyDescriptors support (#261)
- Add logical assignment operators (#259)
- Add numeric separator support in number literals (#258)
- Add Uint8Array Base64 and Hex APIs (#260)
- Add Iterator.zip and zipKeyed helpers (#257)
- Add `atob` and `btoa` global functions (#256)
- Add reviver source context to JSON.parse and JSON5.parse (#255)
- Add Iterator.concat support (#253)
- Add RegExp.escape support (#252)
- Add top-level await and for-await-of support (#251)

## [0.6.1] - 2026-04-09

### 🏗️ Internal

- Strip symbols before staging build artifacts (#245)
- Extract shared ToPropertyDescriptor helper (#239)

### 🐛 Fixed

- Route Reflect.set receiver [[DefineOwnProperty]] through TryDefineProperty (#247)
- Thread optional receiver through Reflect.get and Reflect.set (#243)
- Fix Reflect.construct prototype setup (#241)

### 📖 Other

- Streamline project docs and contributor guidance (#250)
- VM improvements including fixing AArch64 Int64-to-Double conversion paths (#242)

### 🚀 Added

- Add automated changelog generation with git-cliff (#248)
- Add Error.cause support (#249)
- Support array-like arguments for apply and Reflect (#244)

## [0.6.0] - 2026-04-09

### ⚡ Performance

- Replace per-call dynamic array allocation with contiguous register stack (#235)

### ✨ Improved

- Include zero-hit executable lines in coverage reports (#219)
- Improve parser error context and diagnostics (#205)
- Make String.prototype.matchAll return a lazy iterator (#206)
- Merge GocciaScript metadata into `Goccia` global (#204)

### 🏗️ Internal

- Build 32-bit FFI fixture DLL on Windows CI (#227)
- Strip release artifacts and bake production version info (#211)

### 🐛 Fixed

- Fix YAML harness cleanup on parse failure (#218)

### 🗑️ Removed

- Remove test262 conformance job from CI (#234)
- Remove dead code and unused imports (#212)
- Remove unused multihelper mode switch (#213)

### 🚀 Added

- Add bytecode VM profiling support (#237)
- Add unsupported-CPU guard to build_target wrapper selection (#217)
- Add Reflect API (#228)
- Implement Proxy builtin and traps (#226)
- Add a test262 conformance harness (#222)
- Add explicit FFI support for native shared libraries (#209)
- Add `onTestFinished` cleanup hook to test framework (#223)
- Add mock() and spyOn() test APIs (#210)
- Add opt-in automatic semicolon insertion (#220)
- Implement full ECMAScript Unicode RegExp semantics (#208)
- Add named capture groups and Unicode sets flag for RegExp (#207)
- Add coverage reporting to ScriptLoader and TestRunner (#201)
- Add public `Goccia.semver` API namespace (#192)

## [0.5.1] - 2026-04-07

### ✨ Improved

- Report bytecode timing phases separately (#198)

### 🏗️ Internal

- Update repository skills (#199)

### 🐛 Fixed

- Handle mixed type-only imports and exports (#194)
- Unify newline handling for text file inputs (#193)

### 🚀 Added

- Add bytecode REPL timing mode (#200)
- Add CLAUDE.md symlink to AGENTS.md (#197)
- Add pull request template checklist (#196)
- Add default GitHub issue template (#195)

## [0.5.0] - 2026-04-06

### 🏗️ Internal

- Stage CI and release artifacts from top-level dpr binaries (#169)

### 🐛 Fixed

- Preserve UTF-8 parser inputs on Windows (#188)
- Normalize TOML multiline strings to LF (#186)
- Fix cross-build linking for RegExpr units (#180)
- Fix cross builds for fcl-base units (#171)

### 📖 Other

- Enforce private static brand checks (#168)

### 🚀 Added

- Add `.txt` and `.md` text asset imports (#190)
- Ignore leading shebang lines in the lexer (#191)
- Add JSON5 parsing and stringify support (#189)
- Add namespace imports for script and data modules (#185)
- Add TOML parsing, globals, and compliance checks (#183)
- Add Vitest lifecycle and structure APIs (#184)
- Add JSONL runtime parsing and module imports (#182)
- Allow string-literal module export names (#181)
- Add RegExp support and regex-aware expect.toMatch (#172)
- Add YAML parsing and module imports (#166)

## [0.4.0] - 2026-04-02

### ⚡ Performance

- Eliminate interpreter bridge for module loading in bytecode mode (#107)
- Eliminate interpreter bridge for async/await in bytecode mode (#110)
- Update hashmap hierarchy to improve performance (#66)
- Bypass interpreter bridge for blueprint-backed class construction (#87)
- Experiment: SOUFFLE_INLINE_STRING_MAX = 13 (#96)
- Optimize bridge cache: dirty flag and single-lookup reverse map (#89)
- Eliminate redundant OP_MOVE in plain function call compilation (#86)
- Promote 10 hot opcodes into main VM dispatch loop (#81)
- Extend constant folding with boolean NOT, typeof, and logical operators (#85)
- Pre-materialize constant pool into TSouffleValue array on template load (#82)
- Replace double-negation unary + with OP_RT_TO_NUMBER (#80)
- Mark SouffleIsTrue as inline for hot-path branch elimination (#73)
- Garbage collector memory optimization (#67)
- Replace TStringBuilder with TStringBuffer (#65)
- for of array fast path (#64)
- Promise and iterator optimisations (#58)
- Inline paths where possible (#43)

### ✨ Improved

- Refresh JS conformance suite and tighten runtime parity (#147)
- Expand JSON.stringify error coverage (#145)

### 🏗️ Internal

- Extract standalone module loader for module content providers (#162)
- Use range-based benchmark comparison in PR comments (#144)
- Test JSON output via public CLI surface (#142)
- Fold Souffle VM directly into GocciaScript (#137)
- Refactor built-in object model registration (#136)
- Convert spike PDFs to Markdown, update VM docs, add optimization log (#105)
- Set prototype.constructor on native blueprint construct path (#102)
- Unify blueprint bridge on ConvertBlueprintToClassValue (#100)
- High benchmark variance (#69)
- Update Github action steps to include test matrix for bytecode and interpreter (#68)
- Unify garbage collector (#60)
- CI job independence (#59)
- GocciaScript bytecode benchmarks in PRs (#55)
- Refactor dispatch evaluator (#51)
- De-couple control flow from exception flow (#45)
- Update documentation (#44)

### 🐛 Fixed

- Fix JSON stringify round-trip precision (#163)
- Fix module alias segment boundary matching (#149)
- Harden OrderedStringMap tombstone compaction (#148)
- Fix Failed Tests summary missing assertion failures (#111)
- Fix FPC 3.2.2 internal error on CI prod builds (#98)
- Fix benchmark result reporting (#62)
- Fix to resolve Windows 32-bit Out Of Memory benchmark tests (#57)
- Fix class expression super() resolution in bytecode mode (#56)
- Fix increment/decrement for computed member expressions  (#54)
- Fix Number.parseInt crash on Linux when radix is undefined or NaN (#48)
- Fix switch default clause not participating in fallthrough (#47)

### 📖 Other

- BenchmarkRunner: exit with code 1 on benchmark failures (#90)
- Pin materialized heap strings to prevent GC sweep during benchmarks (#92)
- Bytecode endianness portability (#72)
- First draft of WAM output through Souffle VM (#53)
- Strict types in bytecode VM (#42)
- More bytecode optimisation (#40)
- Feature parity between bytecode mode and interpreter mode (#39)

### 🗑️ Removed

- Remove unused typed local opcodes from compiler and VM (#74)
- Remove dead decorator class bridge code (#75)
- Remove FPC install from CI (#61)
- Remove type annotations on enum field level (#41)

### 🚀 Added

- Add Vitest-style matcher support for test assertions (#164)
- Add ScriptLoader import maps and goccia.json discovery (#151)
- Add nullish coalescing assignment operator (#146)
- Add ScriptLoader execution timeout support (#141)
- Add ScriptLoader CLI globals injection (#140)
- Allow CRLF in ScriptLoader CLI checks (#143)
- Add structured JSON output to ScriptLoader (#139)
- Support reading ScriptLoader source from stdin (#138)
- Add Souffle-value-backed Map/Set types and native callback fast paths (#109)
- Add record fast path for OP_RT_SET_PROP in VM dispatch (#108)
- Add cross-compilation toolchain workflow (#93)
- Add record/delegate fast path for OP_RT_GET_PROP in VM (#83)
- Add Tier 1 OP_NOT and OP_TO_BOOL opcodes for inline boolean coercion (#76)
- Enable autoInline optimization (#70)
- Add Performance built-in API (#63)
- Add SuppressOutput to TGocciaTestAssertions to silence expected failure messages in native Pascal tests (#49)
- Add bytecode and vm (#38)
- Add `[Shared]ArrayBuffer` and `TypedArray` implementations (#37)
- Add `async`, `await` and `for [await] ... of` (#36)

## [0.3.0] - 2026-02-23

### ⚡ Performance

- Disable runtime checks for production builds (#28)

### 🏗️ Internal

- Refactor: Split constants (#25)
- Print LOC and SLOC as part of the build process (#22)

### 🐛 Fixed

- Fix windows build on line breaks (#27)

### 📖 Other

- Enum support (#33)
- First draft of re-ordering maps functionality (#30)
- REPL History + Color formatting (#19)
- fix import clauses (remove or move from `interface` to `implementation`) (#18)
- JSX parsing as source-to-source pre-pass (#16)
- Warning when using unsupported features (#15)

### 🗑️ Removed

- Remove the usage of interfaces (#21)

### 🚀 Added

- Add decorators (#35)
- Add `Map#getOrInsert[Computed]`, `Error.isError`, `Math.sumPrecise` (#34)
- Add wildcard, function, loose equality and label to unsupported features (#32)
- Add command-line flags to TestRunner (#31)
- Create BindingMap for Scope and pre-typed array callbacks (#29)
- Add `stucturedClone` (#24)
- Add tests for nested loops (#26)
- Add stack property for errors (#23)
- Add iterators (#20)
- Add module resolver (#17)

## [0.2.0] - 2026-02-19

### ⚡ Performance

- Switch to microsecond timing and improve benchmarks (#1)

### 🏗️ Internal

- Update ci.yml (#4)

### 🐛 Fixed

- Fix edge cases for special values (#11)
- Fixes Temporal Duration total edge case and GC collection (#10)
- Fix test suites for further ECMAScript compatibility (#5)

### 📖 Other

- Type annotations as comments (#14)
- Named exports modules (#13)
- Refine code style guide and auto-fix files (#7)
- Promises (#2)

### 🚀 Added

- Add code convention on abbreviations (#12)
- Add native tests for TestAssertions (#9)
- Add workspace settings and extensions for VSCode (#8)
- Add `queueMicrotask` functionality (#6)
- Add Temporal API (#3)

## [0.1.0] - 2026-02-17

### ⚡ Performance

- perf: use singleton values throughout the codebase instead of allocating
- perf: use TStringBuilder in Array.ToStringLiteral
- perf: fast path in fn.apply for TGocciaArrayValue arguments
- perf: return singleton ZeroValue/OneValue from Boolean.ToNumberLiteral
- Optimize GC membership checks from O(n) to O(1) with TDictionary
- Replace direct TGocciaScope.Create with CreateChild
- perf: use TStringBuilder for string and template literal scanning
- perf: use TDictionary for keyword lookup in lexer
- Optimize arrays, functions, scope & benchmark
- Inline hot paths

### ✨ Improved

- Make benchmark params configurable via env vars
- Improve module test comments with path resolution issue
- Make property access virtual and document accessors
- Improve `Number` built-in static methods
- Improve exception handling for test runner

### 🏗️ Internal

- Update build.pas
- Update AGENTS.md
- Update documentation
- Refactor: add RunScripts and centralize entrypoint
- Split out methods, class methods and arrow functions explicitly
- docs: document Boolean singleton, fn.apply fast path, and Array TStringBuilder optimizations
- Update environment variable (skip 64-bit windows build for now)
- Update Goccia.Values.FunctionValue.pas
- Update documentation
- Extract ParseObjectMethodBody helper in ObjectLiteral
- Consolidate Engine built-in registration methods
- Extract shared ParseGetterExpression/ParseSetterExpression in parser
- Extract SpreadIterableInto helpers to deduplicate spread expansion
- Simplify Engine singleton pinning and destructor cleanup
- Extract CreateArrayCallbackArgs helper for array iterator methods
- Extract EvaluateSimpleNumericBinaryOp for subtraction, multiplication, power
- Extract MarkPropertyDescriptor helper in GCMarkReferences
- Extract shared ProcessEscapeSequence in lexer
- Extract ParseBinaryExpression to deduplicate 11 binary operator parsers
- Extract EvaluateStatementsSafe to eliminate duplicated exception handling
- Update logo.png
- Update documentation
- Simplify GetProperty/SetProperty calls
- refactor: standardise argument validation in TestAssertions
- refactor: add virtual GetProperty/SetProperty on TGocciaValue base class
- refactor: extract CopyStatementList helper in evaluator
- refactor: remove DefineBuiltin legacy method from TGocciaScope
- refactor: remove unused IPropertyMethods and IIndexMethods interfaces
- refactor: extract ParseParameterList in the parser
- refactor: eliminate GlobalEvaluationContext mutable global state
- refactor: remove legacy object evaluation path in EvaluateObject
- refactor: extract GetPropertyFromValue/SetPropertyOnValue/DefinePropertyOnValue helpers
- Update build.yml
- Update README.md
- Update build.yml
- Update build.yml
- Refactor error handling; remove debug logging
- Update build.yml
- Simplify Number builtin to use FBuiltinObject
- Update error handling/throwing
- Update object creation test to be ECMAScript compatible
- Update `toThrow` assertion to compare error class names
- Update array link in global object
- Update comparisons
- Update compound-arithmetic.js
- Refactor TGocciaArguments to TGocciaArgumentsCollection
- Refactoring
- Update function and class calls
- Refactor Number values and string prototype built-ins
- Update `String.prototype` boxed methods
- Refactor method calls
- Update test debug output
- Simplify compound operation
- Update ty-catch implementation
- Update Goccia.Values.FunctionValue.Test.pas
- Refactor native function to reduce duplication
- Update `Math.clamp`
- Simplify array includes checks
- Simplify function calling further
- Simplify function calling
- Update class instantiation
- Update template evaluation and property initialization
- Update test cases
- Update expression tests
- Update tests
- Update tests and testrunner
- Update Github actions
- Update example.js
- Update initial test suite
- Simplify valid identifier check
- Update built-in constructor signature
- Update class definitions and class expressions
- Update compound assignments
- Update logger
- Update tests and script loading functionality
- Simplify MethodValue based off FunctionValue
- Update FunctionTest
- Update workflow
- Update build and build-and-run commands
- Update gitignore

### 🐛 Fixed

- Fixes method definitions
- fix: isolate module scope so module variables don't leak into global
- Fixes native test suite
- Fixes spread operator test throwing correct type error
- Fixes string conversion for arrays
- Fixes `charAt` and `charCodeAt` string tests
- Fixes property access on string boxing with shared prototypes
- Fixes compound assignments for arrays
- Fixes number literal to string literal conversion
- Fixes boolean literal to string literal conversion
- Fixes Math tests
- Fixes comparison with special values
- Fixes `ToString` calls
- Fixes getter and setter pair definition in objects
- Fixes class inheritance
- Fixes TestRunner access violation if there are no tests declared
- Fixes incorrect test expectation
- Fixes if/else comparison tests
- Fixes `Object` built-in methods
- Fixes signed zero and NaN calls in same value comparison
- Fixes NaN assignments
- Fixes `Math` methods with full IEEE 754 compatibility
- Fixes `Object.defineProperties`
- Fixes `Object.create`
- Fixes edge cases with `JSON.stringify` and `undefined`
- Fixes `.not` property for `expect(...).not`
- Fixes property order in spread operator
- Fixes an issue where `const x = undefined` would fail
- Fixes property sort order in spread operators
- Preserve property order
- Fixes `instanceof` against prototype chain
- Fixes floating point number literal parsing regression
- Fix typo
- Fixes double method call evaluation
- Fixes `Array.prototype.reduce`
- Fixes `Array.prototype.toSorted`
- Fixes `Array.prototype.pop`
- Fixes `Array.prototype.includes`
- Fixes output for template string test
- Fixes unary operators
- Fixes `toBeNaN` assertion
- Fix typo
- Fix issues for Math built-in funcitons
- Fix logical or and logical and
- Fixes issues in logger
- Fixes scope handling
- Fixes arrow functions
- Fixes `#Array.map` call
- Fixes constructor calls and prototype allocation
- Fix function tests
- Fix Integer Expect generic
- Fix typo

### 📖 Other

- Use VMT methods for type checks
- Rename variancePct to variancePercentage
- Move basic example into examples folder
- Use shared prototype
- Use StringBuilder instead of string concat
- Address TODO comments: fix, improve, or resolve 11 items
- Share string prototype singleton across all string boxing
- Standardize error handling: use ThrowTypeError in destructuring
- Use TStringBuilder for template literal evaluation
- Trying to get Windows64 build to work
- 32-bit compatibility and compile x64 on Windows
- Delete BenchmarkRunner
- Use RuntimeCopy mechanism instead of marking values permanent in the GC
- Rename Goccia.GC to Goccia.GarbageCollector
- Spread iterables in tests; disable Vitest watch
- Delete WARP.md
- Try/finally fix; function prototype and parser updates
- Updated documentation
- Uses `TGocciaArgumentValidator` for global object and array
- Uses `TGocciaArgumentValidator` where possible
- Use matrix for os and arch
- Uses `TGocciaArguments`
- Introduce TGocciaEngine
- Restructure type coercion
- More refactoring
- Restructure primitives
- Updates test files
- Add` toHaveLength` support for arrays, objects and strings
- Skip tests for unimplemented features
- Merge and fix getter and setter tests
- Merge `defineProperty` and `defineProperties` tests
- Hack to fix `this` in scope
- Separate between variable declarations and destructuring assignment
- Use `Number` static methods `parseInt`, `parseFloat`, `isNaN` and `isFinite`
- Track insertion order for `RegisterNativeMethod` and `RegisterContant`
- Adds `delete` keyword
- First round of TGocciaScope refactors
- Restructured Evaluator calls
- Updates to property descriptors
- Initial try-catch implementation
- Workaround for closure capturing
- Parser support for for statements
- Adding initial getter and setter support
- Adding spread operator
- Restructure object tests
- Updated computed properties
- Removed unnecessary casts to Array
- Restructure object tests
- Further test fixes
- Build in silent mode
- Updates tests
- Delete TestUtils.pas
- Expose built-in objects from the interpreter
- Adds native testing library
- Initial version of test handlers
- Added `instanceof`
- Spec compliance
- Small fixes
- Restructured interpreter
- Move built-ins into separate units
- Cursor rules
- Dump
- Initial commit

### 🗑️ Removed

- Remove dead code: TGocciaGlobalScope, TGocciaClassScope, unused tokens
- Remove duplicate AssignComputedProperty function
- Remove backwards compatibility in variable declarations
- Remove `substr` as we won't implement deprecated functions
- Remove `runTests` call

### 🚀 Added

- Add build clean target; simplify FunctionValue logic
- Add PR workflow and expand CI pipeline
- Add dev/prod build modes and update CI
- Add benchmark reporter and refactor runner
- Add variance and microsecond timing to benchmarks
- Add typed scope classes and keyword constants
- Create private-fields-in-callbacks.js
- Add Number shared prototype
- Add class example from README
- Add edge case tests for try-catch-finally, bitwise, optional chaining
- Add embedding guide
- Add benchmarks/tests; fix class new/super handling
- Add logo
- Add more tests
- Add first draft of GarbageCollector
- Add benchmark runner and CI integration
- Add gitattributes; display fail builds; normalize CRLF
- Add Array/Object/Number features, ToPrimitive & tests
- Add JS tests and implement optional/rest/escapes
- Add JS built-in tests and update engine behavior
- Add Symbol, Set, and Map built-ins
- Support Unicode escapes and update docs
- Support private class members and init order
- Add shortcut to access prototype in classes / class constructors
- Add Typeof for FunctionBase
- Create CLAUDE.md
- Implement `Array.prototype.slice`
- Implement `toBe` and `toEqual` to use strict equality and deep equality respectively
- Add further test assertions for `JSON.stringify`
- Add guard rails for `AssignProperty` and `DefineProperty`
- Add property descriptors
- Add `String.prototype` built-in methods
- Add skip test tracking
- Add global number object
- Add more Object built-in methods
- Allow destructuring assignment for function parameters
- Add test for block scope definition
- Add parser support for `switch - case` statements
- Add parser support for `while` and `do while` loops
- Add `in` operator
- Add destructuring syntax
- Add nullish coalescing
- Implement `SetProperty` in TGocciaArrayValue
- Allow for object methods
- Add `Array.prototype.flatMap`
- Add test for creating nested arrays
- Add `Array.prototype.toSpliced`
- Add `Array.prototype.flat`
- Add computed and compound property assignments
- Add test for `Array.prototype.filter`
- Add support for sparse arrays
- Implement `fromIndex` for `Array.prototype.includes`
- Add tests for Array prototype functions
- Implement default parameters
- Add bitwise and bitwise compound operators
- Add private static fields
- Add support for multiple variable declarations
- Add template string expressions
- Add support for simple template parsing
- Add check for creating string literal
- Add more unicode tests
- Allow unicode characters
- Add more built-in functions
- Add edge caes to `Math.abs`
- Add more test assertions
- Allow compound expressions for private fields
- Add TestRunner
- Add more tests
- Allow testparam to show exit on failure and show test results
- Allow for private properties and private methods
- Add JSON parser and stringifier
- Add more built-in functions for Array
- Add more `Math` built-in functions
- Add block comments
- Add remaining assignment operators
- Add increment and decrement
- Add instance properties
- Add support for static properties
- Add support for static methods
- Add support for `super`
- Add typeof handling
- Add and update built-in methods
- Add assertion checking for test suites
- Add helper function to help with undefined casting
- Add ExitCode functionality for CI/CD
- Add Function Test
- Add ObjectValue test
- Add fpc installation to workflow
- Add tests and test runner
- Add Github workflow
- Add optional value
- Add `TObjectValue.HasOwnProperty`
- Add logging


