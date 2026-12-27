<!-- doc-length-limit: 950 -->
# Embedding the Engine

<!-- search: run scripts from your own application, host program -->
*For Pascal developers who want to embed the GocciaScript engine in their own applications.*

## Executive Summary

- **Quick start** — `TGocciaEngine.Create` (unit `Goccia.Embed`) builds an engine on the calling thread; `Run(FileName, Source)` compiles and runs one entry as a Script or a Module, then its jobs and timers, and returns a `TGocciaRunResult` instead of raising. A host with a loop of its own [runs the engine in steps](running-in-steps.md)
- **Host surface** — The first run (or `PrepareHost`) installs the CLI hosts' globals and `goccia:` modules; `Bare` leaves only the core language, and settings such as `ExposeTimers`, `ConfigJson`, `Profile` and `Capabilities` choose what else a script sees
- **Sandboxing** — An immutable [capability set](permissions.md), empty by default, judges module reads, `fetch` and `FFI`; an `AuditSink` receives every decision; `TimeoutMs`, `MaxInstructions`, `MaxMemory` and `MaxFrames` bound a run; `TGocciaSandboxHost` runs scripts over an in-memory filesystem
- **Globals and modules** — Inject globals from JSON, data files or Pascal natives; resolve imports through a `TGocciaModuleResolver` with aliases and import maps; define virtual modules; receive parse warnings through `OnWarning` and `OnModuleWarning`
- **One engine per thread** — Every piece of engine state is a threadvar (`Goccia.Engine`), so engines on different threads run side by side and share nothing but what the host gives them, such as a [shared instruction budget](#sharing-an-instruction-budget)

Embedding is GocciaScript's primary goal ([Vision](../VISION.md#primary-an-engine-for-embedding)). The engine ([overview](engine/README.md), [design](engine/design.md)): `Goccia.Compiler` compiles the front end's syntax tree (`Goccia.Parser`, `Goccia.SourcePipeline`) to register bytecode, `Goccia.VM` runs it in an interpreter, and on Linux x86-64 a baseline JIT and an optimizing tier compile hot code. `TGocciaEngine` in `Goccia.Embed` is the API the applications in `source/app` build on, and the one this page describes.

## Building an Embedding

<!-- search: compile, compiler version, unit paths -->
The engine needs FPC 3.3.1 from fpc-toolchain; `build.pas` refuses an older compiler. Delphi cannot build it yet ([Which compilers does it support?](questions.md#which-compilers-does-it-support)). A program that embeds the engine compiles with the paths `build.pas` passes for its own engine programs (`GocciaArgs`):

- units from `source/engine`, `source/units`, `source/shared` and `source/generated` (and `source/app` for `Goccia.CLI.*` helpers such as `TGocciaSandboxHost`);
- includes from the same directories. `source/generated` holds each JS prelude of `source/engine/prelude` as a Pascal constant, an empty `Goccia.PreludeSnapshot.inc` and a version include that says `0.0.0-dev`, so a checkout compiles without running `build.pas` first (`build.pas` writes a snapshot and a version include of its own, which FPC finds first);
- the compiled resources of `source/generated` (`*.res`) in the unit output directory.

`Goccia.PreludeSnapshot.inc` holds the preludes compiled ahead of time (`Goccia.Snapshot`). `build.pas` makes it per program: it compiles the program, runs it once with `GOCCIA_SNAPSHOT_OUT` set, writes what the run recorded as an include of that name in a directory of its own, ahead of `source/generated` on the include path, and compiles again. A program compiled with the empty snapshot also works and compiles its preludes each time an engine is created. The run records only the preludes its engine loads: `<goccia:sandbox>` only when the sandbox is active, so `build.pas` runs `GocciaRunner` with `--sandbox` for its snapshot, and a program that embeds `TGocciaSandboxHost` needs the sandbox active in its snapshot run too, or each sandboxed engine compiles that prelude from source.

## Quick Start

<!-- search: hello world, first example, minimal sample, evaluate a string of code, which units to use, uses clause -->
```pascal
program Hello;

{$mode delphiunicode}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils,

  Goccia.Embed;

var
  Engine: TGocciaEngine;
  RunResult: TGocciaRunResult;
begin
  Engine := TGocciaEngine.Create;
  try
    RunResult := Engine.Run('hello.js', 'console.log("hello from GocciaScript");');
    if not RunResult.Ok then
    begin
      WriteLn(ErrOutput, UTF8Encode(RunResult.ErrorMessage));
      ExitCode := 1;
    end;
  finally
    Engine.Free;
  end;
end.
```

`Run` does not read a file. `FileName` names the entry for diagnostics, for detecting its goal (a `.mjs` name is a Module) and for resolving its relative imports; `Source` is what runs. A host that runs a file reads it and passes its text, as `GocciaScriptLoaderBare` does.

## Engine API

`TGocciaEngine` (`Goccia.Embed`) is a plain class. Its settings are properties read when the host is prepared or when a run starts:

| Group | Members |
|-------|---------|
| Life cycle | `Create`, `Destroy`, `PrepareHost`, `Run`, `RunArtifact`, `CompileArtifact`, `CaptureAbortHandle`; [in steps](running-in-steps.md) `Start`, `StartArtifact`, `Call`, `RunPending`, `WakeHandle` |
| Language | `Profile` (`TLangProfile`, from `RecommendedProfile`), `SourceKind`, `JSModuleSources` |
| Host surface | `Bare`, `ExposeTimers`, `ConfigJson`, `TestMode`, `BenchMode`, `HeapSnapshots`, `Deterministic`, `RandomRoot`, `HostEnvironment`, [`SetHostWork`](#asynchronous-host-work) |
| Results and output | `ResultForm`, `OnConsole`, `OnWarning`, `OnModuleWarning`, `FailOnUnhandledRejection`, `Memory` |
| Modules | `Resolver`, `ModuleContentCheck`, [`ModuleCacheLookup`, `ModuleCacheStore`](#module-compile-cache), `ProviderGraph`, [`DefineNativeModule`](#native-modules), [`DefineModuleProvider`](#provided-modules), [`ImportsWaiting`, `ResumeImports`, `PreloadModule`](#modules-that-arrive-later), `DefineInlineVirtualModule`, `DefineManifestVirtualModules`, `DefineConfigVirtualModules`, `DefineConfigVirtualModulesFromBytes`, `DefineModuleManifestVirtualModules`, `ModuleLoaded` |
| Globals | `InjectInlineGlobal`, `InjectDataGlobals`, `InjectModuleGlobals` |
| Capabilities | `Capabilities`, `ProjectRoot`, `AuditSink`, `Audit`, `FetchMaxResponseBytes` |
| Limits | `TimeoutMs`, `MaxInstructions`, `MeasureInstructions`, `InstructionBudget`, `MaxMemory`, `MaxFrames`, `NativeStackReserve` |
| Test and benchmark hosts | `RunTests`, `EndTests`, `LateError`, `LateRejection`, `RunBenchmarks`, `HeapSnapshotObserved`, `HeapSnapshotVerify` |
| Profiling and coverage | `ProfileOpcodes`, `ProfileFunctions`, `Coverage` |

The remaining members (`BeginGuestLoads`, `GuestScope`, `GuestReadAllowed`, `EndGuestLoads`, `HostEnvironmentGuest`, `DescribeHostError`, `ForkRandom`) serve the CLI hosts' handling of project config files and nested sandbox runs.

### Engine Constructor

<!-- search: create, free, options, settings -->
`TGocciaEngine.Create` takes no arguments. It builds the thread's heap, VM, intrinsics and realm (`Goccia.Engine` `EngineInit`) and sets the defaults: the recommended language profile, `ConfigJson` `'{}'`, `ExposeTimers` on, `Capabilities` `TGocciaCapabilities.None`, and every other setting off, empty or zero. So a script imports no module file until the host [names a folder or grants `read`](#capabilities-and-audit). `Destroy` frees the thread's engine; values and closures from it are invalid afterwards.

The host's globals and modules are installed once, by `PrepareHost(Err)` or by the first `Run`, `RunArtifact` or injection call; `CompileArtifact` needs no host. Settings that shape the host (`Bare`, `ExposeTimers`, `ConfigJson`, `TestMode`, `Deterministic`, `Capabilities`, `Profile.ShadowRealm`) must be set before that. Settings of a run (`Profile`, `SourceKind`, `ResultForm`, the callbacks and the limits) are read by each `Run`, so a long-lived engine may change them between runs. The import settings, such as `Resolver`, are in force [from when they are set](#module-resolution).

### Running a Script or a Module

<!-- search: execute or evaluate source code -->
`SourceKind` chooses the entry's goal:

| `SourceKind` | Entry runs as |
|--------------|---------------|
| `gskDetect` (default) | A Module when the file name ends in `.mjs` or the source has a top-level `import` or `export` declaration, and for ambiguous top-level `await` a Module first; otherwise a Script ([entry source type policy](language.md#modules)) |
| `gskScript` | A Script; GocciaScript's [Script imports](language.md#modules) are linked first and bound as its globals |
| `gskModule` | A Module |

A `.cjs` entry is a Script whatever `SourceKind` says, and an import or export declaration in it fails the compile with a `SyntaxError` instead of being linked as `gskScript`'s Script imports are ([ADR 0212](adr/0212-a-cjs-entry-is-always-a-script.md)).

`TGocciaRunResult.IsModule` reports the goal the run settled on. After the entry, `Run` runs the jobs the script queued, then its timers in due order on the virtual timer clock, each followed by its jobs (`Goccia.HostAPI` `RunEventLoop`; [ADR 0113](adr/0113-deterministic-virtual-timer-queue.md)), and waits for its `fetch` requests. Timers that keep starting timers end the run with an error at [the timer limit](errors.md#the-timer-limit), which each run has anew. An entry Module that is still waiting once nothing is left to settle it fails with `TypeError: await: Promise did not settle`.

An engine runs one entry at a time. `Run`, `RunArtifact`, `RunTests`, `RunBenchmarks` or one of [the steps' entries](running-in-steps.md) called while the engine runs an entry, for example from a [native function](#injecting-a-native-function), a [native module](#native-modules) factory or a [module provider](#provided-modules), runs nothing and changes nothing: it fails with the message `Run cannot be called while the engine runs an entry`, naming the method called, in `ErrorMessage` or `Err`. The outer entry goes on. To run other code from a callback, run it on an engine of its own on another thread ([Threading](#threading)), as a nested sandbox run (`runScript`) does.

### Long-Lived Engine

<!-- search: reuse one engine, keep state between runs, session -->
Runs on one engine share its realm. A Script's top-level `let`, `const` and `class` declarations become global lexical bindings (ES2026 §16.1.7 GlobalDeclarationInstantiation), so a later Script sees them, and declaring one again is a `SyntaxError`. `GocciaREPL` runs every input this way with `SourceKind := gskScript`:

```pascal
Engine.SourceKind := gskScript;
Engine.ResultForm := grfString;
Show(Engine.Run('session', 'const x = add(40, retries - 1);'));  // undefined
Show(Engine.Run('session', 'x + limits.max'));                   // 52
```

(`Show` prints `ResultText`; `add`, `retries` and `limits` are injected in [Injecting Custom Globals](#injecting-custom-globals).) A Module's declarations stay in that module.

### Reading Return Values

<!-- search: get the result of a script, return an object or an array, convert a value to a Pascal string -->
Values live on the engine's thread and never leave it. A host reads the entry's completion value as text, by setting `ResultForm` before the run:

| `ResultForm` | `TGocciaRunResult.ResultText` |
|--------------|---------------------------|
| `grfNone` (default) | Nothing; `HasResult` stays False |
| `grfString` | `ToString(value)`, as `--print` shows it; a Symbol, which has no string form, fails the run with a `TypeError` |
| `grfJSON` | `JSON.stringify(value)` by the built-in `JSON.stringify` taken when the host was installed; `undefined` reads `null`, and a function or Symbol, which JSON leaves out, its quoted `String(value)` form |
| `grfREPL`, `grfREPLColor` | The REPL's display of the value, without or with ANSI colors |
| `grfSandbox` | An encoding another engine decodes (`Goccia.Sandbox` `EncodeSandboxValue`), for a nested sandbox run |

The value is converted after the event loop, under the run's limits; a conversion that throws fails the run. Data that must reach Pascal in another shape goes through a native function of the host's own ([below](#injecting-a-native-function)).

### Timing

`TGocciaRunResult.CompileNanoseconds` is the time spent lexing, parsing and compiling the entry, and `ExecuteNanoseconds` the time spent running it with its event loop. `FormatDuration` (`Goccia.TimingUtils`) prints either.

### Upgrading from 0.14

GocciaScript 0.15.0 removed the tree-walk interpreter and folded the executor into the old `TGocciaEngine` ([ADR 0138](adr/0138-bytecode-is-the-only-way-gocciascript-executes.md)). That engine, TGocciaRuntime and the runtime extension classes are now gone as well: code written for 0.14, or for the old `TGocciaEngine` API of later releases, moves to the `TGocciaEngine` of `Goccia.Embed`, whose API differs.

| Before (no longer exists) | Now |
|--------|-----|
| The old TGocciaEngine.Create(FileName, Source), Execute, RunScript | `TGocciaEngine.Create`, then `Run(FileName, Source)` |
| TGocciaRuntime, ApplyLoaderRuntimeProfile, runtime extensions | `PrepareHost` installs the host surface; `Bare` for the core language only ([Runtime Extensions](#runtime-extensions)) |
| Engine.SourceType (stDetect, stScript, stModule) | `SourceKind` (`gskDetect`, `gskScript`, `gskModule`) |
| Compatibility, StrictTypes, WarningUnsupportedFeatures | Fields of `Profile` ([Preprocessors and Compatibility](#preprocessors-and-compatibility)) |
| GlobalBackedTopLevel | None: a Script's top-level declarations are always global bindings |
| FunctionConstructor.Enabled, EnableShadowRealm | `Profile.FunctionCtor`, `Profile.ShadowRealm` |
| EnableEval | None ([Changing the Defaults](#changing-the-defaults)) |
| GlobalScope.DefineLexicalBinding, RegisterGlobal | `InjectInlineGlobal`, `InjectDataGlobals`, `InjectModuleGlobals`, or `Goccia.VM` `InjectGlobalBinding` |
| InjectModule, InjectModulesFromJSON | `DefineInlineVirtualModule`, `DefineManifestVirtualModules` |
| AddAlias, LoadImportMap on the engine | The same calls on a `TGocciaModuleResolver` assigned to `Resolver` |
| The console's OutputCallback | `OnConsole` |
| StartExecutionTimeout, StartInstructionLimit, SetMaxStackDepth, TGarbageCollector.MaxBytes | `TimeoutMs`, `MaxInstructions`, `MaxFrames`, `MaxMemory` |
| UnhandledRejections | `FailOnUnhandledRejection` |
| Pascal exceptions from a run | Fields of `TGocciaRunResult` ([Error Handling](#error-handling)) |
| CaptureAbortHandle | [TGocciaEngine.CaptureAbortHandle](#aborting-a-run-from-another-thread) |
| Engine.FetchTransport | `FetchTransport` ([Fetch Transport](#fetch-transport)) |

## Engine Lifecycle & Realm Isolation

<!-- search: isolate scripts from each other, reset, clean state -->
Each `TGocciaEngine` owns its thread's heap, atoms, shapes, stacks, intrinsics and job queue; `Destroy` frees all of them (`Goccia.Engine` `EngineDone`). The next engine on the thread starts from fresh intrinsics, so a script that changed `Array.prototype`, even with a non-configurable property, cannot affect it.

- **Test runners and conformance harnesses** create an engine per file. `GocciaTestRunner` does, on a thread per file.
- **Hosts of untrusted scripts** create an engine per script, so each starts from a clean realm.
- **REPLs and sessions** keep one engine, so a change one input makes to the realm is seen by the next.

A `ShadowRealm` (with `Profile.ShadowRealm`) is a realm of its own inside the engine. An engine sets up Temporal and Intl on their first use, not when it is made: a script that uses neither never pays for them ([ADR 0266](adr/0266-temporal-and-intl-are-set-up-on-their-first-use.md)), and one that only compares strings, or formats numbers or a `Date`, by locale pays for Intl alone ([ADR 0326](adr/0326-intl-s-set-up-does-not-set-temporal-up.md)). Their keys, order, attributes, identity, errors and instruction counts are what they were when the engine set them up. The host's `goccia:json5`, `goccia:jsonl`, `goccia:csv`, `goccia:tsv`, `goccia:yaml`, `goccia:toml`, `goccia:semver` and `node:async_hooks` modules and its data file formats wait for their first import likewise, and what they define is unchanged; their calls count a few instructions more or fewer than before, with deferred set-up and without ([ADR 0267](adr/0267-host-modules-are-set-up-on-their-first-import.md)). So do the web platform's URL, URLSearchParams, TextEncoder, TextDecoder, DOMException, Event, CustomEvent, ErrorEvent, PromiseRejectionEvent, AbortController, AbortSignal, Blob, File, Headers, Response and `fetch`, which wait for their first use ([ADR 0269](adr/0269-the-web-platform-is-set-up-on-its-first-use.md)). A host that takes one of them before any script runs holds it rather than reading it, so that taking it builds nothing ([Holding a built-in before a script runs](#holding-a-built-in-before-a-script-runs)). The build is charged as the engine's set-up is: no instructions, its time added to the deadline, and the memory limit and an abort request held until it ends. The memory figures change, for an embedder and for a script that reads `Goccia.gc` ([Memory Limit](#memory-limit)). `SetLazySetup(False)` (`Goccia.LazySetup`), before the engine is made, or `GOCCIA_LAZY_SETUP=0` in the process environment sets the engine up eagerly as before, its memory figures aside; a realm made later (`ShadowRealm`, `$262.createRealm`) always sets up Temporal and Intl eagerly (it has no host modules).

### Threading

<!-- search: several threads, run scripts in parallel, concurrent, multithreaded, thread-safe, thread safety -->
One engine exists per thread at a time; values never cross threads. Engines on different threads run in parallel: `GocciaRunner`, `GocciaTestRunner` and `GocciaBenchmarkRunner` run each file on a thread of its own with its own engine, and `TGocciaSandboxHost` runs each nested `runScript` on a new thread, passing the child's value back as text.

- The JIT compiles on one thread at a time: the thread that loaded `Goccia.VM`, until another thread calls `JitTakeThread` (`Goccia.VM`). The CLI hosts hand it to the first file thread that claims it. A host whose runs each get a thread of their own claims it for a run's thread with `JitClaimThread` (before the thread makes its engine; `False` when another thread holds the claim) and hands it back with `JitReleaseThread` once that engine is freed; it must not run script code on the previous holder meanwhile. Code on other threads runs in the interpreter and does not enter the JIT, from the thread's next engine or run on, so it runs as fast as with `GOCCIA_JIT=0`; `JitInterpretThread(True)` asks for that on the holder too. `TGocciaSandboxHost` runs a sandbox run on a thread of its own; with `CompileRootRuns` the root run's thread claims the JIT, while a nested `runScript` run's thread never does. `GocciaRunner --sandbox` leaves it off, so its runs are interpreted.
- The baseline JIT compiles a function after 20 entries (calls and loop back edges) by default. Each engine counts afresh. Installing intrinsics and preparing the host do not count. A host can set the process-wide threshold with `JitSetCompileThreshold` (`Goccia.VM`) before any engine runs code. `GOCCIA_JIT_HOT` in the environment wins over it.
- The VM checks the native stack (`Goccia.Core` `NativeStackLow`) and throws `RangeError: Maximum call stack size exceeded` before it runs out, on any stack of 128 KiB or more. The check keeps 512 KiB free, or a quarter of a stack of 1 MiB or less (all but 768 KiB of one between that and 1.25 MiB). A smaller stack than 128 KiB is not supported: a script can still end the process there. The CLI hosts give a file thread a 64 MiB stack (`FILE_THREAD_STACK`), so native recursion reaches deeper there than on the main thread at the usual `ulimit -s` of 8 MiB.
- `-dPRODUCTION` compiles `Goccia.NativeStackBounds` without Free Pascal's stack checking, and the VM may then use a thread's whole stack. Code compiled with stack checking raises `EStackOverflow` past the stack the Free Pascal runtime recorded for the thread: at most `ulimit -s` on Linux, and the executable's stack reserve on Windows, whatever the thread's size. Without `-dPRODUCTION` the VM's check therefore stops at that size too. A host that compiles its own units with stack checking has to keep its threads' stacks within that size: where the VM has gone deeper, a callback of the host raises `EStackOverflow`.

### Engine Templates

<!-- search: start engines faster, clone, pool, reuse the set-up -->
A host that makes many engines with the same settings can make them from a template ([ADR 0274](adr/0274-engine-clone-from-a-verified-image.md)): the template captures an image of an engine with its host installed once (about half a second), and `NewEngine` copies it into a new engine, which skips set-up. The engines are separate, as built ones are.

```pascal
Settings := DefaultHostSettings;
Settings.Deterministic := True;
Template := TGocciaEngineTemplate.Create(Settings);
Engine := Template.NewEngine;   // a clone, or built when not Template.Available (Template.Reason says why)
```

- **Settings.** `TGocciaHostSettings` fixes the profile, `ConfigJson`, `ExposeTimers`, `TestMode`, `Bare`, `Deterministic` and `Sandbox`; change one on an engine from the template and its `PrepareHost` builds it instead. Limits, callbacks, capabilities and the resolver are set after `NewEngine`, as on a built engine, and each clone gets a fresh `Math.random` seed (or the deterministic stream).
- **Sandbox hosts.** `TGocciaSandboxHost.OnEngineTemplate` gives the root run and each nested `runScript` run an engine from a template made with `ExposeTimers := False` and `Sandbox := True`.
- **Memory.** A template holds its image. On Linux the process also keeps the memory of up to eight ended engines, about 2 MB each with the host installed, so the next engines of the same template start in it without new pages ([ADR 0328](adr/0328-a-clones-arena-is-kept-for-the-next-clone.md)). Freeing the template gives its share back.
- **Threads and platforms.** Engines from a template can be made on any thread, one per thread at a time, while the template lives. Templates work on 64-bit Linux and macOS; elsewhere `Available` is `False` and `NewEngine` builds. `GOCCIA_CLONE=1` makes every `TGocciaEngine.Create` a clone of a bare engine's image, to test a host on clones.

## Preprocessors and Compatibility

`Profile` is a `TLangProfile` (`Goccia.Core`). `RecommendedProfile` returns the recommended profile: `Restricted` set and every switch off. A host changes switches on a copy and assigns it before the run:

```pascal
Profile := RecommendedProfile;
Profile.WarningUnsupported := True;
Engine.Profile := Profile;
```

| Field | Turns on | CLI equivalent |
|-------|----------|----------------|
| `Asi` | Automatic semicolon insertion (ES2026 §12.10) | `--compat-asi` |
| `VarDecl`, `FuncDecl` | `var` declarations, `function` declarations | `--compat-var`, `--compat-function` |
| `ForLoop`, `WhileLoop`, `ForIn`, `Labels` | `for(;;)`, `while` and `do...while`, `for...in`, labeled statements | `--compat-traditional-for-loop`, `--compat-while-loops`, `--compat-for-in-loop`, `--compat-label` |
| `LooseEq` | `==` and `!=` | `--compat-loose-equality` |
| `NonStrict`, `ArgumentsObject` | Sloppy-mode code, the `arguments` object | `--compat-non-strict-mode`, `--compat-arguments-object` |
| `AnnexB` | The Annex B globals `escape` and `unescape` (read when the host is installed; an unrestricted profile has them without the switch), and HTML-like comments in Script code, in an unrestricted profile too ([ADR 0222](adr/0222-html-like-comments-are-read-in-script-code-only-under-compat-annex-b.md)) | `--compat-annex-b` |
| `StrictTypes` | Runtime checks of type annotations | `--strict-types` |
| `WarningUnsupported` | Warn about unsupported or disabled syntax and recover, instead of a `SyntaxError` | `--warning-unsupported-features` |
| `FunctionCtor` | The `Function` constructor | `--unsafe-function-constructor` |
| `ShadowRealm` | The `ShadowRealm` global (read when the host is installed) | `--unsafe-shadowrealm` |

With `Restricted` False the profile is the whole language, as the conformance host runs it, on every path a source takes: `Run` and `CompileArtifact` as a Script, a Module or a detected entry, the modules it imports and `Function` code ([ADR 0306](adr/0306-unrestricted-profile-reads-an-entry-as-the-whole-language.md)). Every compatibility switch reads as on without being set (`Goccia.Core` `ProfileNonStrict` and the rest, `Goccia.Eval` `ProfileOptions` and `HostPipelineOptions`), and so do `FunctionCtor` and the globals `escape` and `unescape`; HTML-like comments still need `AnnexB`, `WarningUnsupported` and `StrictTypes` change nothing, identifiers are the standard's (ES2026 §12.7: no emoji identifiers), no JSX is read, and a Module is still strict code. `ShadowRealm` stays a switch of its own. The CLI hosts keep `Restricted` set. `JSModuleSources` turns on GocciaScript's experimental JavaScript module source objects (`--experimental-js-module-source`). TypeScript-style type annotations apply in either profile, and JSX and the front end's other preprocessing under a restricted one, as the [Language](language.md) page describes; the engine uses the shared front end (`Goccia.SourcePipeline`) with these options.

## Changing the Defaults

An engine starts with the recommended language profile and without dynamic code generation. Three settings change that, each off by default:

| Setting | What it turns on | CLI | Audit event |
|---------|------------------|-----|-------------|
| `Profile` compatibility fields | The ECMAScript forms the recommended profile leaves out ([table above](#preprocessors-and-compatibility)) | `--compat-*` | none |
| `Profile.FunctionCtor` | The `Function` constructor, which throws while it is off | `--unsafe-function-constructor` | `function.constructor` |
| `Profile.ShadowRealm` | Installs `globalThis.ShadowRealm` | `--unsafe-shadowrealm` | `shadow-realm.construct` |

A `TGocciaEngine` host has no global `eval`: the host deletes it from every realm it creates (`Goccia.HostAPI` `CLIRealmInit`), and no setting installs it. The `Function` constructor and `ShadowRealm.prototype.evaluate` run any source text the script builds, with the engine's full capability set, so a host that runs untrusted code leaves them off.

## Runtime Extensions

<!-- search: which globals and web APIs a script gets -->
The engine has no runtime extension classes. Its host surface is a set of JS preludes (`source/engine/prelude`) that `PrepareHost` installs with the natives they need (`Goccia.HostAPI` `InstallHostGlobals`):

- **Globals**: `console`, `performance`, the timer functions, `queueMicrotask`, `URL` and `URLSearchParams`, `fetch` with `Headers` and `Response`, `AbortController`, `structuredClone`, `TextEncoder` and `TextDecoder`, `atob` and `btoa`, `DOMException`, `PermissionDenied`, and the `Goccia` object.
- **Modules**: `goccia:csv`, `goccia:tsv`, `goccia:json5`, `goccia:jsonl`, `goccia:toml`, `goccia:yaml`, `goccia:semver`, `goccia:timers` and `node:async_hooks`; `goccia:ast` when `ConfigJson` sets `"experimental-ast": "true"`.

Settings choose the rest:

| Setting | Effect |
|---------|--------|
| `Bare` | Only the core language with `print`, `Goccia`, `DOMException`, `atob`, `btoa` and `PermissionDenied`: no console, timers, web APIs or default host modules. Hosts can register [native modules](#native-modules). With no module content provider, an import of a file [the script may read](#capabilities-and-audit) fails with `ERR_MODULE_LOADING_UNSUPPORTED` (`GocciaScriptLoaderBare`) |
| `ExposeTimers := False` | No timer globals and no `goccia:timers`; the timer queue still serves the host's own users, such as `AbortSignal.timeout` |
| `ConfigJson` | The host config as a JSON object of strings (`goccia.json`'s keys), read by the preludes |
| `TestMode` | The test framework's host: an uncaught error does not end the process; `InstallTestingAPI` (`Goccia.HostAPI`) then installs `describe`, `test`, `expect` and `goccia:test`, and `RunTests` runs the suites |
| `ConfigJson` with `"vitest-compat": "true"` | Enables imports from `vitest` outside `TestMode`, with no testing globals. `goccia:test.runTests()` stays synchronous and tests are available by import. Requires the standard host with timers enabled; module mocks (`vi.mock`, `vi.unmock` and their helpers) throw, as nothing hoists them ([the `vitest` shim](testing-api.md#the-vitest-compatibility-shim)) |
| `BenchMode` | The benchmark runner's host: `InstallBenchmarkAPI` installs `goccia:microbench`, and the limits `Run` armed stay armed for `RunBenchmarks` |
| `Capabilities` granting `ffi` | Installs the `FFI` global; `FFI.open` judges each library by the `ffi` scopes |

### Asynchronous host work

<!-- search: async native function, return a promise, resolve it later or from another thread -->
Install a `TGocciaEmbedderWork` instance with `Engine.SetHostWork` before running code. Keep the
instance alive until it is removed with `SetHostWork(nil)` or the engine is destroyed. A bare
engine can use this hook as well.

- `HasPending` reports outstanding work such as a native request holding a JavaScript promise.
- `Pump(TimeoutMs)` takes ready results and settles their promises on the engine thread. Zero
  means return immediately. A positive value bounds the wait for a wake from the work source.
  Return `False` with an engine exception pending when the pump stops the run.
- `Discard` drops outstanding requests and clears their temporary roots without executing guest
  code. The engine calls it when discarding pending work after failure, replacing the handler or
  ending the engine.
- `Mark` records the current request boundary. `DiscardFrom(Mark)` drops requests added after
  that boundary when an individual test times out, leaving earlier work in place.

Background producers send native data to the work source. Keep JavaScript values and promise
settlement on the engine thread. Root storage registered with `AddRoot` or `AddRootRange` follows
the [Garbage Collector](#garbage-collector) section's rule, even when the work source is detached
first: keep such slots in the engine owner's storage and clear them to `VUndefined` when releasing
their values.

The event loop checks deadlines and cancellation before and after the pump. Results a pump
delivers after the deadline passed are late: their promises settle, but their reactions do
not run, so a value derived from one never settles. While host work is pending, virtual
timers do not jump ahead: only a timer already due runs. In test mode a pump that returns
`False` fails the current test and the suite goes on, even when the failing request belongs
to work another test started. Idle pumps do not spend the instruction budget, and neither do timers that cannot
fire while host work waits. JavaScript callbacks and native work explicitly charged by the
host still spend it. The [event loop's order](architecture.md#synchronous-microtask-queue) and
[ADR 0195](adr/0195-the-event-loop-pumps-embedder-host-work-in-bounded-turns.md) describe the
scheduling.

### Sandbox filesystem

<!-- search: virtual files in memory, restrict file access -->
`TGocciaSandboxHost` (`Goccia.CLI.SandboxHost`) runs a program over an in-memory filesystem, as `GocciaRunner`'s sandbox mode does: each run gets a thread and an engine of its own, imports and data files come from the virtual filesystem, and scripts see the import-only `"fs"`, `"goccia"` and `goccia:search` [sandbox modules](built-ins.md#sandbox-modules). The embedder fills `Host.Context.Fs` (a `TSandboxVirtualFileSystem`) before the run.

```pascal
Host := TGocciaSandboxHost.Create(DEFAULT_SANDBOX_BYTE_QUOTA, DEFAULT_SANDBOX_NODE_QUOTA);
try
  Host.TimeoutMilliseconds := 5000;
  Host.Context.Fs.MakeDirectory('/data', True);
  Host.Context.Fs.WriteAllText('/data/input.json', '{"items": [1, 2, 3]}');
  Host.Context.Fs.MakeDirectory('/out');
  Host.Context.Fs.AddReadOnlyPath('/data');
  Host.Context.Fs.WriteAllText('/main.js',
    'import fs from "fs";' + LineEnding +
    'const input = JSON.parse(fs.readFileSync("/data/input.json", "utf8"));' + LineEnding +
    'fs.writeFileSync("/out/sum.txt", String(input.items.reduce((a, b) => a + b, 0)));');
  Host.CaptureBaseline;
  RunResult := Host.Run('/main.js');
  // RunResult.Ok, RunResult.FailureKind, RunResult.Output (the console's lines)
  WriteLn(Host.Context.Fs.ReadAllText('/out/sum.txt'));  // 6
  WriteLn(Host.DiffText(sdfUnified));                    // unified diff against the baseline
finally
  Host.Free;
end;
```

`AddReadOnlyPath` makes a path and everything under it read-only, whether or not it exists yet: an `fs` call that would change something there fails with an `Error` whose `code` is `"EROFS"` ([Sandbox filesystem errors](errors.md#sandbox-filesystem-errors), [ADR 0144](adr/0144-read-only-paths-are-enforced-by-the-virtual-filesystem.md)). Mark paths after filling them, because the marks refuse the embedder's writes too. `RootCapabilities` is the root run's capability set (`TGocciaCapabilities.None` by default); a nested `runScript` inherits its parent's set and at most the time its parent has left. `OnConfigureEngine` sets up each run's `TGocciaEngine` (profile, settings, audit) before it runs, on that run's own thread. [Sandbox run outcomes](#sandbox-run-outcomes) lists how `Run` reports the ways a run ends.

The third constructor argument is an optional `TSandboxFsClock` that stamps every file of the host's filesystem and of every isolated nested run; `nil` reads the wall clock, and the host does not own it. `TGocciaSandboxFsHostClock.Create(TGocciaHostEnvironment.DeterministicClock)` stamps every file with the epoch, in step with an engine that uses the [deterministic profile](host-environment.md#deterministic-profile); `GocciaRunner --deterministic` does this in sandbox mode.

### Sandbox run outcomes

`Run` returns a `TGocciaSandboxRunResult` whose `FailureKind` tells a script error, a resource ceiling, a timeout and a host error apart (`SandboxFailureKindName`). A host error (`sfkHostError`) is a run the host could not carry out, such as one whose `OnConfigureEngine` raised an exception, or a run the embedder stopped. `Run` raises an exception only for an audit the sink could not take.

- **The embedder's abort.** An abort handle that `OnConfigureEngine` captures ([Aborting a Run from Another Thread](#aborting-a-run-from-another-thread)) stops that run, which `Run` returns as `sfkHostError` with the abort's message, so the embedder that requested it decides what it was.
- **The embedder's ceiling.** A native the embedder installs can end the run at a ceiling of its own, such as its native memory budget, with `SandboxCeiling(Msg)` (`Goccia.Sandbox`), as the sandbox's own natives end it at the nesting depth: past every handler, reported as `sfkResourceLimit` with `Msg`.
- **A failed audit.** An audit sink that cannot take an event makes `Run` raise `EGocciaCapabilityAuditDeliveryError` instead of returning a result, whether the sink is the run's own or a `runScript` or shell child's. The sandbox tells the two apart: `TGocciaEngine.AuditDeliveryFailed` covers only that engine's own sink, and `TakeSandboxAuditFailure` a child's.

The first cause that ends a run stays its cause. A ceiling after a failed audit changes nothing. Neither does an audit or a ceiling while the work of a run that already ended is discarded, whether the run was stopped, even by a request that came after its last check, or failed with a script error.

## Console Output Capture

<!-- search: redirect or capture what a script logs, stdout -->
Without `OnConsole`, console lines go to standard output. `OnConsole` (a `TGocciaConsoleEvent`, `Goccia.HostAPI` `TConsoleSink`) receives each line with the console method that wrote it instead. `Line` is the text the console would print, including the prefix the console gives some methods, such as `Warning:` for `console.warn`:

```pascal
type
  TMyHost = class
  public
    procedure Console(const Method, Line: UnicodeString);
  end;

procedure TMyHost.Console(const Method, Line: UnicodeString);
begin
  WriteLn('[', UTF8Encode(Method), '] ', UTF8Encode(Line));
end;

Engine.OnConsole := Host.Console;
```

`GocciaRunner` captures the console this way for its JSON output (`Goccia.CLI.FileEngine` `TGocciaConsoleCapture`), and `TGocciaSandboxHost` collects each run's lines in its result's `Output`.

## Parse Warnings

Under a restricted profile the front end reports what it recovered from: unsupported or disabled syntax when `Profile.WarningUnsupported` is set, and JSX in a file whose extension is not a JSX one. An unrestricted profile recovers from nothing and reads no JSX, so it reports neither. `OnWarning` receives the entry's warnings before it runs; `OnModuleWarning` receives an imported module's as the module compiles, from the run and from the host's own loads (virtual modules, globals modules). Set `OnModuleWarning` on the engine's thread.

```pascal
procedure TMyHost.Warning(const Message, Suggestion: UnicodeString; Line, Column: Integer);
begin
  WriteLn(ErrOutput, 'warning ', Line, ':', Column, ' ', UTF8Encode(Message));
end;

procedure TMyHost.ModuleWarning(const FileName, Message, Suggestion: UnicodeString; Line, Column: Integer);
begin
  WriteLn(ErrOutput, UTF8Encode(FileName), ':', Line, ':', Column, ' warning: ', UTF8Encode(Message));
end;

Engine.OnWarning := Host.Warning;
Engine.OnModuleWarning := Host.ModuleWarning;
```

## Injecting Custom Globals

<!-- search: add, create, define, set or expose a global variable, constant or object; pass data into a script -->
Prefer [virtual modules](#virtual-modules) for host-provided dependencies; inject globals when code must consume an implicit binding. Each injected global is a `const` global lexical binding, mirrored as a non-enumerable property of the global object. A name a built-in or a script already binds is refused; a name injected before into the same engine takes the new value. Injected globals belong to their engine: the next engine on the thread starts without them (`scripts/engine/injected-globals-test.pas`). What a script of an earlier run did to `JSON`, `JSON.parse` or `Object.prototype` changes none of the data they inject, runs none of its code, and reaches no manifest, config or inline module descriptor the host defines: the host parses JSON with the engine's own `JSON.parse` and reads a config's keys and a descriptor's `type` only as the data's own ([ADR 0352](adr/0352-the-host-reads-its-data-with-the-realm-s-own-json-parse-and-by-its-own-properties.md), `scripts/engine/host-data-parse-test.pas`). The injection calls install the host first if it is not installed, and report failure through their `Err` argument:

```pascal
Err := '';
if not Engine.PrepareHost(Err) or
   not Engine.InjectInlineGlobal('appName', 'demo', Err) or
   not Engine.InjectInlineGlobal('retries', '3', Err) or
   not Engine.InjectDataGlobals('{"limits": {"max": 10}}', '.json', 'settings.json', Err) then
  WriteLn(ErrOutput, 'setup failed: ', UTF8Encode(Err));
```

| Call | Injects |
|------|---------|
| `InjectInlineGlobal(Name, ValueText, Err)` | One global: `ValueText` read as JSON, or as that string when it is not JSON (`--global name=value`) |
| `InjectDataGlobals(Text, Ext, Path, Err)` | Each own enumerable property of the object `Text` parses to, by the parser for `Ext` (`.json`, `.json5`, `.jsonc`, `.toml`, `.yaml`, `.yml`) |
| `InjectModuleGlobals(Path, Err)` | Each named export of the JavaScript or TypeScript module at `Path`, evaluated in this engine |

`InjectInlineGlobal('Math', '1', Err)` fails with `Cannot override built-in global "Math" via globals injection.`

### Injecting a Native Function

<!-- search: expose, register, add or define a custom host function in Pascal; call Pascal from JavaScript; callback, method, global function, host object -->
A host exposes a Pascal function to its scripts with the `Goccia.VM` routines the host's own natives use (`Goccia.HostAPI`), after `PrepareHost`, on the engine's thread. A native is a `TNativeFn` (`Goccia.Core`): `Args[0]` is `this`, `Args[1..Argc]` the arguments; it writes its result and returns True, or returns False with an exception pending. The function value must stay rooted while anything allocates:

```pascal
{$POINTERMATH ON}

uses
  Goccia.Core,
  Goccia.Embed,
  Goccia.VM;

{ add(a, b) }
function NativeAdd(Args: PValue; Argc: Integer; var Res: TValue): Boolean;
var
  A, B: Double;
begin
  if Argc < 2 then
    Exit(ThrowTypeError('add expects two arguments'));
  if not ToNumberV(Args[1], A) or not ToNumberV(Args[2], B) then
    Exit(False);
  Res := MkNumber(A + B);
  Result := True;
end;

function DefineHostFunction(const Name: UnicodeString; Fn: TNativeFn; Length: Integer): Boolean;
begin
  PushRoot(NewNativeFunction(Fn, Name, Length));
  try
    Result := InjectGlobalBinding(Name, RootAt(TempTop - 1));
  finally
    PopRoots(1);
  end;
  if not Result then
    Pending := VUndefined;  // the TypeError a refused name leaves pending
end;
```

`DefineHostFunction('add', @NativeAdd, 2)` then makes `add(40, 2)` return 42, and `add(1)` throws the `TypeError`. `ToStringV`, `StrFromUnicode` and `StrToUnicode` convert strings; `NewNativeFunctionData` attaches a value of at most 24 bits (`MAX_NATIVE_DATA`, 16,777,215), which the native reads from `NativeData` before it calls anything else; a larger one is refused with `EArgumentOutOfRangeException`. For more than that, attach an index into a table of the host's own. The capability set governs only what the engine does itself; a native is host code the engine does not check, so it authorizes what it reaches itself. Nothing exposes a Pascal class or record as a whole: define a function for each thing a script may do with one.

### Calling a script function

<!-- search: call or invoke a JavaScript function from Pascal, event handler, hook -->
To call a function whose value the host has, such as an event handler a script passed to a native, use [`Engine.Call`](running-in-steps.md), which takes and returns values and has the run's limits. To call one by name with data as text, run a second entry on the same engine. A Script's top-level declarations are still there ([Long-Lived Engine](#long-lived-engine)), an injected global carries the arguments, and `ResultText` has the answer. The call has the run's limits, jobs and error fields, as any run:

```pascal
Engine.ResultForm := grfJSON;
R := Engine.Run('app.js', 'const onOrder = (order) => ({ total: order.price * order.count });');
if R.Ok and Engine.InjectInlineGlobal('order', '{"price": 4, "count": 3}', Err) then
  R := Engine.Run('call.js', 'onOrder(order)');  // R.ResultText: {"total":12}
```

Injecting `order` again replaces its value for the next call. A Module's functions stay in the module: the script exposes one with `globalThis.onOrder = onOrder`.

A native that receives a function calls it with `CallValue(F, This, Args, Argc, Res)` (`Goccia.VM`). It returns `False` with the exception pending when the function throws, and the native returns `False` to pass that on. `Args` points to the arguments only, without the `this` a native's own `Args[0]` holds. Root what the native keeps across the call. Use it only while an entry is under way: after `Run` has returned, no timeout, instruction limit or abort handle stops the function (in test and benchmark mode, the limits hold until `RunTests` or `RunBenchmarks` has returned), and `Engine.Call` is the way to call it.

### Holding a built-in before a script runs

A native that builds values of the realm's own classes, such as a `Blob` it returns or a `DOMException` it throws,
takes each class before any script runs, so that a script that replaces the global cannot change what the native
makes. Reading a global the engine sets up on its first use is that first use: it builds the global's group in every
engine, whether its script reaches the native or not ([ADR 0269](adr/0269-the-web-platform-is-set-up-on-its-first-use.md)).
Hold such a global instead (`Goccia.LazySetup`, [ADR 0273](adr/0273-an-embedder-holds-a-deferred-global-without-building-it.md)),
after `PrepareHost`, on the engine's thread:

```pascal
uses
  Goccia.Core, Goccia.LazySetup, Goccia.VM;

threadvar
  BlobHold: TLazyHold;

// after PrepareHost, before any script: builds nothing
if not LazyHold(GlobalObj, AtomOf('Blob'), BlobHold) then Exit(False);

// in a native, at its first need: the realm's own Blob, built now if nothing has built it yet
if not LazyHeld(BlobHold, BlobCtor) then Exit(False);  // the exception is pending
```

- `LazyHold(O, K, H)` keeps the place of `O`'s own property `K` when it is a deferred placeholder, without running
  its build; for any other property, the global object's `Uint8Array` or a name it does not have, it reads the value
  now (undefined for a missing one), as a script's read does, so an inherited deferred property is built, and returns
  False with the exception pending when a getter throws. A deferred property held twice gives the same `H`; an `O`
  that is not an object is refused with `EArgumentException`.
- `LazyHeld(H, V)` gives the value the build defined, running the build first when it has not run, uncharged as every
  build. A hold on an own deferred property runs no build: the first use of anything its group defines runs it,
  whether it is the host's `LazyHeld` or the script's own use, such as reading, assigning or defining the global while
  its placeholder is in place (a delete first builds nothing), using `File`, which shares `Blob`'s group, or `Headers`,
  whose group's build builds it, or an `atob` that throws a `DOMException`. A script that assigned, deleted or redefined the property before its first use keeps its change, and `V` is
  still the realm's own value. It returns False with the exception pending only when the build could not start
  (the run's limit or the host has ended it), as a placeholder's own read does.
- The engine roots the held values; `H` is a `TLazyHold`, two integers: the engine that gave it, by a number no other
  engine in the process has, and its place in that engine's holds. Root `V` as any value before anything allocates.
  Holds belong to their engine: the next engine on the thread starts with none, and `LazyHeld` raises
  `EArgumentOutOfRangeException` for a hold its engine did not give, including `Default(TLazyHold)`. A deferred accessor property is refused with
  `EArgumentException`.
- With deferred set-up off (`SetLazySetup(False)`) every hold reads the property at the hold.
  `scripts/engine/lazy-hold-test.pas` exercises the contract.

### Sharing native bytes with a script

<!-- search: zero copy, buffer, binary data -->
A native object that keeps its bytes in a Pascal `TBytes`, such as a pixel surface its native code draws into, can give a script those bytes without a copy. `ExternalArrayBuffer(Bytes, V)` (`Goccia.TypedArrays`, on the engine's thread after `PrepareHost`) sets `V` to an ordinary fixed-length `ArrayBuffer` of the running realm whose bytes are `Bytes`' own memory: a view's write changes `Bytes`, and a native write shows in every view. The bytes never move, unlike an engine-allocated buffer's, whose cell a collection can move.

The buffer holds a reference to `Bytes` (its reference count), so the memory lives as long as either the embedder or the buffer holds it. The engine drops that reference when the buffer is collected, when it is detached, and when the engine ends. Keep the object that owns `Bytes` from replacing them while the buffer exists. `slice` and `structuredClone` copy the bytes, `resize` is refused as for any fixed-length buffer, and `transfer` copies them into an ordinary buffer and detaches this one. The bytes count against the engine's memory limit only as the embedder charged them (`THeapExternalCharge`); wrapping them charges nothing more. An empty `Bytes` gives an ordinary empty buffer. Past 1 GiB (`Goccia.Typed` `MAX_BUFFER_BYTES`, the limit a script's own `ArrayBuffer` allocation has too), it returns `False` with a `RangeError` pending and keeps nothing. While a native call through FFI holds the buffer's address, the bytes stay alive even if a callback detaches the buffer. A pointer field of an FFI struct refuses such a buffer, and a view of it, with a `TypeError`: the field would outlive the call that keeps the bytes alive. Access the bytes from the engine's thread only, or serialise every access across threads yourself: the engine treats the buffer as one no other thread touches, so one- and two-byte `Atomics` on its views update exactly their own bytes with plain loads and stores, not atomically.

```pascal
if not ExternalArrayBuffer(Surface.Pixels, V) then Exit(False);  // a RangeError is pending
PushRoot(V);
try
  Result := InjectGlobalBinding('pixels', RootAt(TempTop - 1));   // False: a TypeError is pending
finally
  PopRoots(1);
end;
```

### Reading a closure

<!-- search: inspect a function, captured variables, serialize a function -->
A host that runs a script function somewhere else, in another engine or on another thread, starts from the function's source and the values of the bindings it captured. `Goccia.VM` answers both for a script function, which is any function, arrow, method or class the engine compiled. They are inspection data for the host's own reconstruction, not all of a function's state: a method that uses `super` also has a home object, which the engine keeps apart from its captures.

- `ScriptFunctionTemplate(F)` is the function's template (`PFuncTemplate`, `Goccia.Instructions`), or `nil` when `F` is not a script function. A native function, a bound function, a proxy, a plain object and a primitive are not.
- `ClosureCaptureCount(F)` is the number of bindings it captured (its upvalues), or -1 when `F` is not a script function.
- `ClosureCaptureName(F, I)` is the name of the binding capture `I` is, such as `counter`. A name that starts with `%` is the engine's own: `%this` is an arrow's `this`, `%modcells` is a module's cell table, an `okModCells` object that gives no path to its cells, and `%modcache <slot>` is the cache of an import's value (the hole until a read of an `export const` fills it).
- `ClosureCaptureValue(F, I)` is capture `I`'s current value, which is what the function would read now. It is `VHole` while the binding is in its temporal dead zone.
- `ScriptFunctionSource(F, Text)` gives the source text `Function.prototype.toString` returns. It returns `False` for a built-in that a prelude wrote, which has no source.

A name or index outside the function's captures gives `''` and `undefined`. An index belongs to the template that compiled the function: pair each value with the name at the same index, and look a capture up by name, never by a position learnt from another compilation. A lazily compiled function keeps its indices and names through its first call. A function run from a bytecode file has its own compilation's, which the file stores ([Binary Format](bytecode-vm.md#binary-format)), and they can be in another order than a lazy function's from the same source. Each value is the binding's at the moment it is read.

These functions only read: they allocate nothing in the engine's heap and change nothing. Call them on the engine's thread while `F` is reachable. A capture's value is the binding's own value, and the collector moves strings as well as objects: root any value you keep before anything that can collect, and read it back from the root afterwards. The captures are upvalues only. A binding the function reaches through global lookup is not a capture: a property of the global object, or a top-level `let` that another Script declared. A top-level `let` of the function's own Script can be one. A host that needs the globals can scan a compiled template's instructions (`Goccia.Instructions`) for the global operations. A lazily compiled function that has not run yet (its template's `Lazy` is set) has no instructions until its first call. `scripts/engine/closure-capture-test.pas` exercises the contract.

```pascal
for I := 0 to ClosureCaptureCount(F) - 1 do
begin
  V := ClosureCaptureValue(F, I);
  if V = VHole then Continue;            // not initialised yet
  KeepCopy(ClosureCaptureName(F, I), V); // the host's own copy, made before anything collects
end;
```

### Compiling code you do not run

A template lives as long as the engine: `ParseAndCompileModule` and `ParseAndCompile` (`Goccia.Eval`) register every template they make with the thread's list, and `EngineDone` frees the list, since a closure or a running frame can point at any of them. A host that compiles source only to read its bytecode, and never runs it, can give the templates back sooner. It takes `TemplateMark` (`Goccia.Instructions`) before the compile and calls `FreeTemplatesFrom(Mark)` once it has read the result. That frees the templates registered since the mark, as `EngineDone` would, and leaves every earlier one untouched.

The host must keep nothing made from those templates: no function, and no running frame. Between the mark and the release the thread must run no script and compile nothing else. A lazy compile of older code, `eval`, `Function`, an import or a prelude would register templates after the mark that live code then points at, and the release would free them. So take the mark right before the compile and release right after reading its result. Release marks in the reverse order you took them. A mark outside the list raises `EArgumentOutOfRangeException`. A lazy compile's release frees its stubs, but the source a lazy compile records (the whole source text, with its records) stays until the engine ends. So a host that will not run the code compiles eagerly, with `SetEagerCompile(True)` (`Goccia.Eval`) around the compile, and then the release gives back everything the compile made. `scripts/engine/free-templates-test.pas` exercises the contract.

## Module Resolution

<!-- search: import paths, path aliases -->
`Resolver` is the engine's import resolution (a `TModuleResolver`, normally a `TGocciaModuleResolver` from `Goccia.Modules.Resolver`); the engine does not own it. With none, imports resolve relative and absolute paths only, trying the extensions of `ModuleImportExtensions` (`Goccia.FileExtensions`), and a bare specifier is refused. A resolver of the host's own starts with no extensions:

```pascal
Resolver := TGocciaModuleResolver.Create(Root);
Resolver.SetExtensions(ModuleImportExtensions);
Resolver.AddAlias('@/', 'src/');
Engine.Resolver := Resolver;
```

The resolver finds files; `Engine.ProjectRoot := Root;` lets literal imports read them ([Capabilities and Audit](#capabilities-and-audit)). Aliases follow WHATWG import map matching: a key without a trailing `/` matches exactly, a key with one is a prefix, and the longest matching prefix wins. Relative alias targets resolve against the resolver's base directory. `LoadImportMap(Path)` reads an import map, and `DiscoverProjectConfig(StartDirectory)` finds a `goccia.json`. The CLI hosts configure their resolver with `ConfigureModuleResolver` (`Goccia.Modules.Configuration`); see [Module Resolution](module-resolution.md) and [Configuration File](build-system.md#configuration-file-gocciajson).

The import settings (`Resolver`, `ModuleContentCheck`, `ModuleCacheLookup`, `ModuleCacheStore`, `ProviderGraph`, `Capabilities` and `ProjectRoot`) are in force from when they are set, on the engine's thread, until they change or the engine is freed. A `Capabilities` set after the host is prepared reaches module reads only: `fetch` and `FFI` keep the set the host was prepared with, so set it before. An `import()` loads its module when its job runs, which can be between two runs, such as while a globals module waits. So keep an object you assigned alive, or assign `nil` before you free it. The modules a host loads to set the engine up between runs (`InjectModuleGlobals`, a module manifest) reach none of these settings: they resolve relative and absolute paths only, and no check, cache or audit sink hears of them. Three things still apply: a bytecode file's own checks, the read capability for what a config names, and the engine's settings for an `import()` in code made from a string (`eval`, `Function`). A file such a load brought in stays loaded: a script that imports it is judged by the read capability, but its bytes do not go through `ModuleContentCheck` again ([ADR 0346](adr/0346-a-module-load-follows-the-rules-of-whoever-asks-for-it.md)).

### Bare Specifiers and node_modules

A bare specifier walks `node_modules` only when the resolver's `NodeModulesGrant` callback grants the walk; a resolver without one refuses it. The CLI hosts answer it from the `import` capability (`Goccia.CLI.FileEngine` `TGocciaImportGrant`), which also grants and audits provider packages (`ProviderGrant`, `ProviderAudit`) and checks their files against their pins through `ModuleContentCheck` and `ProviderGraph`.

### Native modules

<!-- search: register or add a module written in Pascal, host module, plugin, export native functions -->
`TGocciaEngine.DefineNativeModule(Specifier, Factory, Err)` registers a native implementation under a virtual
address such as `host:sample`. Configure the engine first and register on its owning thread before running
source or an artifact. Registration refuses an existing module key and the runtime's `goccia:` namespace, including the modules a test or
bench host installs later. It also works with `Bare`.

The `TGocciaNativeModuleFactory` callback runs on the engine thread in the importing realm when its module first
loads: while the import graph loads, before any module in it evaluates, even if linking the graph fails afterwards and
under `import defer` too. A factory with side effects must not rely on another module of the same graph having run. Return a dense array of alternating export names and values through `ExportList`. Each name is a unique
string. Build the list with `NewArray` and `ArrayPush` and release temporary roots after setting `ExportList`.
Return `False` with a pending error when initialization fails, and never let a Pascal exception escape the callback;
`False` with nothing pending fails the import with a `TypeError`. A later import calls the factory again. The module
loader retains the exports for that realm, and repeated imports use the same namespace object. A load that reaches
the same module in the same realm while its factory is still running fails with a `TypeError` instead of calling
the factory again. Keep the callback's owner live until the engine is
destroyed. Registrations end with that engine.

```pascal
Base := TempTop;
PushRoot(MkPtr(NewArray(0, 2)));
try
  PushRoot(StrFromUnicode('answer'));
  ArrayPush(ObjOf(RootAt(Base)), RootAt(Base + 1));
  ArrayPush(ObjOf(RootAt(Base)), MkInt(42));
  ExportList := RootAt(Base);
finally
  PopRoots(TempTop - Base);
end;
Result := True;
```

### Provided modules

<!-- search: load modules on demand, from a database or the network -->
`TGocciaEngine.DefineModuleProvider(Specifier, Provider, Err)` registers a module that the engine asks the embedder for when a script first imports it. Until then the registration keeps only the callback and the specifier, and the module's content stays out of the engine's heap, so an embedder that creates one engine per run can offer many library modules without each run paying for the ones it does not import. A virtual module's inline content, by contrast, is a string in the heap from the moment it is defined. The specifier follows the [native modules](#native-modules)' rules: a virtual address outside the runtime's `goccia:` namespace that no other module uses, registered on the engine's thread before the run, also with `Bare`.

The `TGocciaModuleProvider` callback runs on the engine thread when the module first loads, with the specifier, and fills a `TGocciaModuleProviderAnswer` (`Goccia.HostAPI`):

- `Kind = mpaSource` with `Source`, the module's JavaScript source text, compiled as an imported source module is.
- `Kind = mpaBytecode` with `Bytecode`, a bytecode file `CompileArtifact` wrote with `SourceKind = gskModule`. It is loaded and verified as an imported `.gbc` file is, and checked against the engine's settings: a file compiled under another profile, or a damaged one, fails the import with `Cannot load bytecode module '<specifier>': <reason>` before any of its code runs, and never falls back to source. Compile one file for each profile the embedder runs scripts under, and answer with the one that matches the engine's settings.
- `Kind = mpaLater`, for a module the embedder has asked for and does not have yet, such as one it fetches over a network ([Modules that arrive later](#modules-that-arrive-later)).

A source or bytecode answer links like any other module: its imports, cycles, live bindings and top-level `await` behave alike, and every later import in the same realm shares its namespace without asking again. A provided module has no source phase: `import source` and typed imports fail as they do for a native module, without asking the provider. Return `False` with a pending error when the module cannot be supplied, and never let a Pascal exception escape the callback; `False` with nothing pending fails the import with a `TypeError`. After `False` a later import asks the provider again. An answer the engine refuses (source that does not compile, a bytecode file that fails its checks) stays that module's error for the engine, as a module file's does, and is not asked for again. An answer whose compile the run's deadline stopped is no refusal: the run ends as a timeout, and the next import asks the provider again and loads the module ([Module Evaluations an Abort Cut Short](#module-evaluations-an-abort-cut-short)). A load that reaches the same module in the same realm while its provider is still running fails with a `TypeError` instead of asking again. So does a link that reaches a module whose imports are still loading, such as the parent of the module being supplied. A provider may define virtual modules while it runs; those calls keep the run's bytecode check and module-source setting. `InjectModuleGlobals`, which arms and disarms the engine's limits, is refused while `Run`, `RunTests` or `RunBenchmarks` is under way. Keep the callback's owner live until the engine is destroyed. Registrations end with that engine.

```pascal
function TLibraries.Provide(const Specifier: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
begin
  Answer.Kind := mpaBytecode;
  Answer.Bytecode := FStreamsBytecode;  // CompileArtifact's bytes for this engine's profile
  Result := True;
end;

if not Engine.DefineModuleProvider('host:streams', Libraries.Provide, Err) then
  WriteLn(ErrOutput, 'provided module: ', UTF8Encode(Err));
```

#### Modules that arrive later

An `import()` whose provider answers `mpaLater` waits instead of failing, and timers, promises and other host work go on meanwhile. Each module that can come later is registered with `DefineModuleProvider` under its exact specifier before the run; a relative import resolves to a file and never asks a provider, unless the engine's `Resolver` maps it to a specifier that has one. Fetch modules this way:

1. The provider starts the request the first time it is asked, and answers `mpaLater`. The import still asks for every other module of its graph that it can name so far, so their requests run in parallel.
2. The [work source](#asynchronous-host-work) reports the requests in `HasPending`. When one ends, it calls `Engine.ResumeImports` from its `Pump`, on the engine's thread.
3. The waiting imports try again, each in a job of its own. The provider answers with the module it now has, and `mpaLater` again for the ones still under way: it can be asked for the same module many times, so it must not start a second request. For a module that cannot be had it returns `False` with an error, which rejects the import without waiting for the rest.

```pascal
function TPageModules.Provide(const Specifier: UnicodeString; var Answer: TGocciaModuleProviderAnswer): Boolean;
begin
  if FFailed.Contains(Specifier) then Exit(ThrowTypeError('Cannot fetch ' + Specifier));
  if not FArrived.TryGetValue(Specifier, Answer.Source) then
  begin
    StartRequestOnce(Specifier);
    Answer.Kind := mpaLater;
    Exit(True);
  end;
  Answer.Kind := mpaSource;
  Result := True;
end;

function TPageModules.Pump(TimeoutMs: Cardinal): Boolean;
begin
  if TakeEndedRequests(TimeoutMs) then Engine.ResumeImports;  // each ended one is in FArrived or FFailed now
  Result := True;
end;
```

`Engine.PreloadModule(Specifier)` loads a module and everything it imports without running any of it, and answers with a promise. A host uses it to fetch a graph before its turn to run, such as a page's deferred module script, whose modules must not run before the page is parsed. `import.defer()` is no substitute there: it runs the modules with a top-level `await` at once. Call it on the engine's thread during a run, such as from a [native function](#injecting-a-native-function), and root the promise if you keep it past the next allocation. Its specifier is resolved as an entry's would be, so give a specifier with a provider or an absolute path.

Only an `import()` and a preload can wait. A static import in the entry fails the run with a `RuntimeError` whose message names the module, so let the entry import such a module with `import()`; that module's own static imports then wait with it. A load that starts inside a host callback cannot wait either and throws a `TypeError`. `Engine.ImportsWaiting` says whether an import waits. An entry that awaits an import nothing resumes fails as one that awaits any promise that never settles. A failed run drops every waiting import of the engine. After a run that succeeded, an import nothing awaited still waits. `ResumeImports` between two runs queues it, and it goes on in the next run or [step](running-in-steps.md), as a part of it: under that run's limits, and with a rejection nothing handles counted as that run's. [ADR 0321](adr/0321-an-import-waits-for-a-module-its-provider-supplies-later.md) has the reasons.

### Virtual Modules

<!-- search: module from a string, module in memory -->
Virtual modules supply modules that are not files ([Virtual Module Configuration](virtual-modules.md)). Define them before the run:

```pascal
if not Engine.DefineInlineVirtualModule('host:config=export const answer = 41;', UnicodeString(Root), Err) then
  WriteLn(ErrOutput, 'virtual module: ', UTF8Encode(Err));
```

A definition is `address=source` or `address=` followed by a JSON descriptor; relative addresses resolve from the base directory. The content is held in the engine's heap from the definition on, and counts against its memory limit whether a script imports the module or not; a [provided module](#provided-modules)'s content stays out of the heap until it is imported. `DefineManifestVirtualModules(Path, Err)` reads a module map in JSON, JSON5, TOML or YAML, `DefineModuleManifestVirtualModules(Path, Err)` takes the default export of a JavaScript or TypeScript module, and `DefineConfigVirtualModules(ConfigPath, Err)` applies a config file's `"modules"` and `"module"` keys. `DefineConfigVirtualModulesFromBytes(ConfigPath, Bytes, Err)` does the same for a config the host has read already, such as a pipe, which cannot be read again: `ConfigPath` still names its format and the directory its paths resolve from.

### Custom Content Provider

<!-- search: custom module loader, read modules from memory, a database or an archive -->
`TGocciaEngine` reads module files from the host filesystem through `Resolver`'s result, and has no content-provider property. `ModuleContentCheck` sees each module file's bytes before they are compiled and refuses a file by raising. For module text that is not on disk, use virtual modules, or a [provided module](#provided-modules) to supply source text or a bytecode file when it is first imported; to serve a whole tree from memory, use the [sandbox filesystem](#sandbox-filesystem), which installs a thread file reader (`Goccia.Modules` `SetFileReadHook`) and a resolver over the same tree (`TGocciaSandboxModuleResolver`). With `Bare` set the engine refuses to load a file-backed module ([Errors](errors.md)); registered native and provided modules still load.

### Bytecode Files

<!-- search: precompile, compile once and run many times, ahead of time -->
`CompileArtifact(FileName, Source, Bytes, R)` compiles a source as `Run` would and writes it as a bytecode file (`Goccia.Artifact`) without running it; `RunArtifact(FileName, Bytes)` runs such a file as the entry after checking its recorded profile against the engine's settings. `GocciaBundler` and `GocciaRunner` use them; see [Precompiled bytecode modules](bytecode-loading.md).

### Module Compile Cache

<!-- search: load modules faster, reuse compiled code -->
An embedder that runs the same modules on many fresh engines can keep their compiled code and skip compiling them again. Set `ModuleCacheLookup` and `ModuleCacheStore` (types `TModuleCacheLookup` and `TModuleCacheStore` in `Goccia.Modules`) on the engine before a run:

- **When the engine asks.** For the entry, whose text is the source `Run` was given, and for each module file the run loads for the first time in the engine. A module file is read through the usual reader first, so `ModuleContentCheck` sees its bytes, and the module keeps its modification time and reloads when the file changes (ADR 0139). The engine never asks for virtual, native or provided modules, typed imports, `.gbc` files or Scripts, nor while coverage is on.
- **Lookup.** `Lookup(Path, Source, Completion, Bytes)` gets the module's diagnostic path, its source text, and whether its code keeps the entry's completion value (for a `ResultForm` other than `grfNone`, or for an opcode or compile profile). Answer `True` with the bytes `Store` was given for the same three values, or `False`. The key is the embedder's: one that covers the text completely, the text itself or a cryptographic hash of it, is what makes a hit match the source.
- **A hit.** The engine uses an answer only when its SHA-256 is that of bytes this process handed to a store, among the most recent 16,384 it stored, which makes them intact. Then their header must record the module's path and the run's profile (and pass `ArtifactCheck`, which sees the header before anything is decoded). Their code keeps the compiler's liveness at each suspension, so a suspended generator or async function holds what a compile from source holds. Any other answer compiles from source, and the import never fails because of the cache. So entries do not outlive the process: bytes from another process are a miss, except in a process forked after it stored them, which keeps the record of the same build's bytes.
- **Store.** `Store(Path, Source, Completion, Bytes)` gets a bytecode file of a module that compiled from source. Such a module compiles every function at once, as for a bytecode file, which the filling run pays for. A module whose compile reported warnings is not stored, so every run reports them. Nor is a template the format cannot hold, or a module whose bytecode file would pass the 64 MiB limit a file may have ([Validation](bytecode-loading.md#validation)): it compiles from source on every run.
- **Callbacks.** Neither may run script code. One that raises an ordinary exception counts as a miss, or as a store that did not happen. Both are [import settings](#module-resolution): they stay in force after a run, until you assign `nil` or free the engine, and a load that sets the engine up asks neither.
- **Isolation.** The engine keeps nothing across engines but the digests of what it stored: each hit is loaded into the engine that asked. Which runs may share an entry, how much to keep and for how long are the embedder's to decide.

`scripts/engine/module-compile-cache-test.pas` exercises the contract.

## Capabilities and Audit

<!-- search: allow, deny, block or disable network, fetch and file access; security, permissions -->
`Capabilities` is the run's `TGocciaCapabilities` (`Goccia.Capabilities`, [Permissions](permissions.md), [ADR 0122](adr/0122-unified-capability-model.md)). Set it before the host is prepared:

```pascal
Engine.Capabilities := TGocciaCapabilities.None.Allow(gcFFI, '/usr/lib').Allow(gcRead, '/etc');
Engine.AuditSink := Log.Record_;
```

| Capability | Granted | Not granted (`TGocciaCapabilities.None`, the default) |
|------------|---------|---------|
| `read` | An import may read files the grant covers | A literal import may read files inside `ProjectRoot`, when the host set it. A computed import (`import(variable)`) and anything outside throw `PermissionDenied` |
| `net` | `fetch` checks each destination, before the lookup and against the address it resolved to | Every network request is refused; a [`data:` URL](built-ins-fetch.md#data-urls) is answered locally |
| `ffi` | The `FFI` global is installed; `FFI.open` judges each library path | No `FFI` |
| `import` | Answered by the resolver's callbacks ([above](#bare-specifiers-and-node_modules)) | The same |

`ProjectRoot` is empty until the host sets it; until then no folder is exempt. A host that runs scripts with files of their own adds `Engine.ProjectRoot := DiscoverProjectRoot(FileName);`, or names the folder itself ([ADR 0348](adr/0348-a-pascal-host-names-the-folder-a-script-s-imports-may-read.md)). `DiscoverProjectRoot` is the folder the command-line programs use: that of the nearest `goccia.json`, `goccia.json5` or `goccia.toml` above the entry, else the entry's own. A refusal's `ErrorSuggestion` names the file and what to set; with a `ProjectRoot` set it gives the grant as the command line spells it, where `--allow-read=<dir>` is `Allow(gcRead, '<dir>')` here. Modules the host supplies (native, provided and virtual ones), the loads it makes to set the engine up between runs and a sandbox's files need neither; what a config names is judged ([Module Resolution](#module-resolution)). A provider package's files need a check in `ProviderGraph`, or a `read` grant for the folder they are installed in. `FetchMaxResponseBytes` caps a response body (0: 8 MiB).

`AuditSink` (a `TGocciaCapabilityAuditSink`, `Goccia.CapabilityAudit`) receives every decision made for a script, during a run or between two, at the script's call site: the `Function` constructor's, a `ShadowRealm`'s, an `FFI.open`'s, a `fetch`'s and the read policy's ([Capability Audit](capability-audit.md)). `TGocciaCapabilityAuditEvent.ToJSON` gives the audit log's line:

```json
{"schemaVersion":1,"kind":"net.fetch","decision":"deny","subject":"example.com","reason":"the net capability does not allow this host","source":{"file":"/app/caps.js","line":3,"column":13}}
```

`Audit(Kind, Allow, Subject, Reason)` reports a decision of the host's own the same way. A sink that raises ends the run past every handler, with `Aborted = gaHostAbort`.

## Error Handling

<!-- search: catch a JavaScript exception in Pascal, line number, syntax error -->
`Run` reports how a run ended in its `TGocciaRunResult`; a script error, a syntax error or a spent limit never raises a Pascal exception. See [Errors](errors.md) for the error types and their display, and [JSON Output](json-output.md) for the CLI's report.

| Field | Meaning |
|-------|---------|
| `Ok` | The run completed |
| `Compiled` | The entry compiled; False for a syntax error |
| `Aborted` | `gaNone`, or the limit or host abort that ended the run ([Execution Limits](#execution-limits)) |
| `HasInstructionCount`, `InstructionCount` | Whether the entry's execution was counted and the number of units charged in that entry and its event loop; with a shared [instruction budget](#sharing-an-instruction-budget), the whole job's count so far |
| `ErrorMessage` | The uncaught value as text (`TypeError: bad input`), or the limit's message |
| `ErrorIsError` | The thrown value had a string `name` or `message`, or was an error the runtime made with a recorded name and message (a `DOMException`: [Reports, workers and the audit log](engine/README.md#reports-workers-and-the-audit-log)), or the source did not compile |
| `ErrorName`, `ErrorText` | Its name and message |
| `ErrorFile`, `ErrorLine`, `ErrorColumn` | Where it was made: the first frame of its stack, or where the source was rejected (`ErrorLine` 0 when unknown); for a limit the host environment module spent, that module's file |
| `ErrorSuggestion` | The parser's or the host's suggestion |
| `ErrorResolvedPath` | For a static import that failed to load, the path its resolution tried |

```pascal
if not R.Ok then
  if R.Aborted <> gaNone then
    WriteLn('stopped: ', UTF8Encode(R.ErrorMessage))
  else if not R.Compiled then
    WriteLn('syntax error at ', R.ErrorLine, ':', R.ErrorColumn, ': ', UTF8Encode(R.ErrorText))
  else if R.ErrorIsError then
    WriteLn(UTF8Encode(R.ErrorName), ': ', UTF8Encode(R.ErrorText), ' (', UTF8Encode(R.ErrorFile), ':',
      R.ErrorLine, ':', R.ErrorColumn, ')')
  else
    WriteLn('uncaught: ', UTF8Encode(R.ErrorMessage));
```

`FailureText` (`Goccia.CLI.FileEngine`) formats a failed run as `GocciaRunner` prints it, with a code frame.

**Unhandled rejections.** A promise left rejected with no handler (ES2026 §27.2.1.9 HostPromiseRejectionTracker) fails the run only when `FailOnUnhandledRejection` is set; its reason is then the uncaught error. It is off by default, so an embedder that wants the CLI behaviour ([ADR 0124](adr/0124-unhandled-rejections-fail-the-run.md)) sets it, as `GocciaRunner`, `GocciaREPL` and `TGocciaSandboxHost` do. Where the host's global events are installed, such a promise fires `unhandledrejection` at the global object first, and one whose event a listener canceled does not fail the run ([ADR 0282](adr/0282-global-object-fires-promise-rejection-events.md)). What a run left rejected is cleared with it, so the next run on the engine is not blamed; a run that fails also takes its other pending work with it ([Execution Limits](#execution-limits)).

**Timer callbacks.** A timer callback that throws, whether a script's `setTimeout` or the host's own `AbortSignal.timeout`, fails the run with its exception, as a throwing queued callback does: `Run` returns it as the run's uncaught error, located where it was thrown, with no completion value, and the work still pending goes with the run, so no later timer fires. Only a test runner keeps it for the test, hook or file that scheduled the timer, until the file's report is done ([Errors — Timer callbacks](errors.md#timer-callbacks)).

**Host exceptions.** Pascal exceptions can still reach the host from host-level failures, such as a constructor that cannot build the engine (see [Building an Embedding](#building-an-embedding)). One that a host's own callback raises, such as `OnConsole`, goes through the script to the host and ends the entry's calls without running their `catch` and `finally` blocks; the engine stays usable.

## Execution Limits

<!-- search: stop a runaway script, quota, resources -->
Four limits bound a run (`NativeStackReserve` is [no limit of a run](#call-stack-depth-limit)). Each is a property read by `Run` and by each set-up step ([Timeout](#timeout)), so set them before the first; 0 means none (`MaxMemory` 0: the default ceiling). Every limit leaves the JIT on: compiled code charges its instructions as the interpreter does (the count is the same with the JIT on and off), polls the timeout's interrupt and the abort handle at its back edges and checks the frame bound at its calls ([ADR 0276](adr/0276-compiled-code-keeps-a-runs-limits.md)). The optimizing tier does not run under an instruction budget or a frame bound, and an engine that installed one of its regions runs such runs in the interpreter. A run with `Coverage` or a profile runs without the JIT.

When `Run` or `RunArtifact` returns an `Aborted` reason, fails with an uncaught exception, or its entry does not compile or load, the engine discards the work pending when the run ends, including work the host queued before it: queued jobs, [imports that wait for a module](#modules-that-arrive-later), timers and intervals, finalization work, asynchronous waits and [asynchronous host work](#asynchronous-host-work). It stops waiting for outstanding fetches and drops their completions. A request already dispatched may finish on its worker. After an uncaught exception, a module whose asynchronous evaluation the run started and did not finish records the uncaught value as its evaluation error, so a later import rejects with it as it would had the module thrown (ES2026 §16.2.1.6.1.3.5 AsyncModuleExecutionRejected). After an abort of any kind (a timeout, the instruction or memory limit, the abort handle's cancellation), the module evaluations the run started and did not finish load again on a later run instead, whichever run made their records: a later import evaluates such a module afresh, its top-level code and that code's side effects included ([Module Evaluations an Abort Cut Short](#module-evaluations-an-abort-cut-short)). `InjectModuleGlobals`, `RunTests` and `RunBenchmarks` discard the same work when they fail or abort (a globals module that fails between [steps](running-in-steps.md) leaves the steps' work, and one that aborts does not), as any set-up step does when a limit stops it, and `RunTests` also when the work the tests left ends with an uncaught error after their report, which `LateError` then returns (`LateRejection` is then empty: the discard takes pending rejections with it); a module their failure leaves unfinished records the error they failed with, one their abort cut short loads again, and their `Err` is the limit's message after an abort. Globals and changes made before the failure remain visible to later runs on the same engine. A nested sandbox run (`runScript`) runs on an engine of its own, so a child that fails leaves its caller's work alone.

`ErrorMessage` of an aborted run is the limit's error (`Error: Execution timed out after 2000ms`), wherever in the run the limit was met, and `ErrorName` and `ErrorText` give its name and message.

```pascal
Engine.TimeoutMs := 2000;
Engine.MaxInstructions := 100000000;
Engine.MaxMemory := 256 * 1024 * 1024;
Engine.MaxFrames := 5000;
```

### Timeout

<!-- search: stop or kill a script that runs too long, infinite loop, deadline, maximum execution time -->
`TimeoutMs` arms a timer thread that interrupts the engine thread at the deadline (`Goccia.VM` `LimitsArm`); on a host without threads the instruction counter looks at the deadline instead ([WebAssembly](webassembly.md#what-the-host-lacks)). The run ends past every handler with `Aborted = gaTimeout` and `Execution timed out after Nms`, where N is `TimeoutMs`. That holds in test mode too, where a test or a describe callback can run under a sooner deadline of its own ([GocciaTestRunner](engine/README.md#gocciatestrunner)): a run that `TimeoutMs` ends reports `TimeoutMs`, not what was left of it when that deadline ended. The deadline counts from the moment `Run` hands the entry's source to the compiler, or `RunArtifact` starts loading its bytecode file, and covers the entry's parse and compile, its code, its event loop and, in test and benchmark mode, the suites ([ADR 0277](adr/0277-a-runs-deadline-covers-its-compile.md)). In test mode the test runner's `vi.mock` hoisting runs inside it too. The lexer, the parser, the JSX transform and the compiler look at the deadline as they go, at the places [ADR 0277](adr/0277-a-runs-deadline-covers-its-compile.md#decision) lists, so a source that takes longer to compile than the run has ends as a timeout before any of it runs, with the same `Aborted`, message and result a timeout met while running gives. Each of those looks reads the clock, so a compile stops at its first look past the deadline, also one that running code starts (the `Function` constructor, a dynamic `import()`); other running code stops when the timer thread fires, as does a wait the run is in. [Execution limits](engine/README.md#execution-limits) has what that timer means for a host: the waits its fire ends, how late it can wake, and on macOS the file descriptor it holds. Measured on an idle machine with sources that each repeat one construct, a run stopped in its compile ended within 160 ms of its deadline, most within 100 ms; [ADR 0277](adr/0277-a-runs-deadline-covers-its-compile.md#consequences) names the spans behind the largest figures, which read to their end. A bytecode file's load is not looked at while it runs; a module the run imports is compiled under the same deadline, and an import inside a `try` does not catch it. The engine's setup before that point is not counted: `PrepareHost` runs under no deadline, and each step that reads or evaluates what the host gives the engine before the entry (the [host environment](host-environment.md) module, `InjectModuleGlobals`, `InjectDataGlobals`, `InjectInlineGlobal`, `DefineModuleManifestVirtualModules`, `DefineManifestVirtualModules`, `DefineConfigVirtualModules` and `DefineInlineVirtualModule`) runs under a deadline and an instruction budget of its own, of the same length, armed when it starts, with the frame bound and the audit hook; a [shared instruction budget](#sharing-an-instruction-budget) is charged for it, as for the entry. Its allocations count against `MaxMemory`, and what it keeps alive stays counted while the entry runs ([ADR 0367](adr/0367-every-step-before-the-entry-runs-under-the-runs-limits.md)). A step a limit stops returns False with the limit's error; `SetupAborted` says which limit and `SetupAbortFile` which file spent it. A step called from inside an entry, from a callback of another step, or between a test or benchmark file's entry and its suites, runs under the limits in force; `InjectModuleGlobals` is refused inside an entry and inside another step, which runs as an entry does. A native data file's parse (a JSON, YAML or TOML import) is counted, and looks at the deadline as `JSON.parse` does ([Execution limits](engine/README.md#execution-limits)).

### Instruction Limit

<!-- search: limit CPU, count steps, gas, fuel -->
`MaxInstructions` counts dispatched instructions; a native loop whose trip count the script controls charges one step per poll (`PollInterrupt`), as `Array.prototype.fill`, the element loops of the typed-array built-ins and the own-key loops of `Object.keys` and its kin (one step per key listed, and one per key a built-in then walks) do. `repeat`, `padStart` and `padEnd` charge one step per 65,536 code units they write. The JSON, YAML and TOML parsers charge their work too, and a parse under way stops at the deadline, the budget or the abort handle at its next poll ([Engine § Execution limits](engine/README.md#execution-limits) has what each charges and when it polls). A `set` or the constructor between typed arrays of one element type copies their bytes in one move and charges no steps; a same-type `slice` copies element by element and charges one step per element. The run ends with `Aborted = gaInstructionLimit` and `Execution exceeded instruction limit of N`.

A capped entry reports its count in `TGocciaRunResult`, including the charge that found an exhausted cap.
Set `MeasureInstructions` to count the same units in an uncapped entry. Both modes count the entry and its event
loop on that engine thread, including native work charged there. Engines that share one job count against a
[shared budget](#sharing-an-instruction-budget) instead. Set neither setting to keep the ordinary fast
path and leave `HasInstructionCount` false. Counter-enabled entries keep the JIT; compiled code charges the same units.

### Memory Limit

<!-- search: out of memory, heap size, RAM -->
`MaxMemory` sets the thread's heap ceiling (`Goccia.Core` `HeapCeiling`, per thread). Without it the ceiling is half the physical memory, at most 8 GB, or 700 MB on a 32-bit build (`DefaultHeapCeiling`). A full collection that leaves the heap over the ceiling refuses at the next back edge or call with a catchable `RangeError` (`Allocation failed: GC heap size exceeds the configured memory limit`), so a script can drop what it holds and go on. When refusals keep coming without the script freeing memory, the run ends with `Aborted = gaMemoryLimit`: `ErrorText` says how much was live (`Live heap of N bytes exceeds the memory limit of M bytes`), or, when the refusals were of reservations, which request did not fit (`An allocation of N bytes does not fit under the memory limit of M bytes`) ([ADR 0185](adr/0185-g2-refuses-memory-at-the-next-safe-point.md), [ADR 0210](adr/0210-a-refused-reservation-counts-toward-the-memory-limits-end.md)). `Memory` returns a `TGocciaMemoryStats`: live, peak and allocated bytes, the limit, and the number of collections, not counting the minor collections that end the engine's and the host's set-up. Temporal and Intl are allocated at their first use ([ADR 0266](adr/0266-temporal-and-intl-are-set-up-on-their-first-use.md)), so the figures before it, `Goccia.gc`'s included, do not include them, and a collection the build causes counts in the run's collections. The memory limit is held while they are built: when the heap is then past the limit, the next allocation check refuses, and a refusal already waiting for the next back edge or call is still thrown there. Measured on a 64-bit build against the engine before deferred set-up: a run that never uses them is refused at a limit about 420 KB lower; once both are built a run needs a limit about 100 to 180 KB higher (about 85 KB of it the shapes the placeholders leave on the built-in prototypes; the rest varies with the script); an engine set up eagerly (`SetLazySetup(False)`) and each realm made later (`ShadowRealm`, `$262.createRealm`), which declare and build at once, need about 80 to 100 KB more each. Deferring the web platform's globals ([ADR 0269](adr/0269-the-web-platform-is-set-up-on-its-first-use.md)) lowers a short run's limit by about 320 KB more; a group's first use allocates its objects then.

### Module Evaluations an Abort Cut Short

An abort is the host stopping the run, not the module failing, so it leaves no evaluation error in the modules it interrupted ([ADR 0242](adr/0242-every-abort-leaves-cut-short-module-evaluations-to-load-again.md)). After any abort (`gaTimeout`, `gaInstructionLimit`, `gaMemoryLimit`, `gaHostAbort`), whether `Run`, `RunArtifact`, `RunTests`, `RunBenchmarks` or a set-up step such as `InjectModuleGlobals` or `DefineModuleManifestVirtualModules` met it, and whether a cancellation was observed during the run or only reported after it:

- A module evaluation the aborted work started and did not finish loads again on the next request: a later import
  evaluates the module afresh, its top-level code included, so its side effects (a global it sets, a file it writes)
  happen again. That holds whichever run made the record: an entry, its imports, and a module an earlier run linked
  and the aborted run evaluated, such as an `import.defer` namespace's.
- A cycle member whose cycle root loads again does too. A finished module stays, and so does one the run only loaded
  or linked (a source phase import's, an unread `import.defer` namespace's) with its source object, unless a module it
  links loads again.
- A record that loads again is no longer found by imports. One that evaluated (the abort ended it, or it was a cycle
  member that finished first) releases its environment, its namespaces, its evaluation promise, its error (unless a
  deferred namespace may still read it) and its `import.meta` (unless one of its functions may), so what nothing else
  holds is collected. A namespace, a function or a deferred namespace taken from it before the abort keeps
  working as that record, and reading such a deferred namespace throws the abort's error.

### Aborting a Run from Another Thread

<!-- search: cancel, stop, kill or interrupt a running script -->
On the engine's thread, call `Engine.CaptureAbortHandle` before `Run`, `RunArtifact` or [a step](running-in-steps.md). Hold the returned
`IGocciaAbortHandle` in the thread that may call `Request`. A request made before the run prevents it from starting.
A request during execution ends it past guest handlers with `Aborted = gaHostAbort`, even when a native function
that made the request returns an error. The engine interrupts its fetch and Atomics waits and a stalled provider
package download, whose worker is left to finish without the engine
([ADR 0211](adr/0211-a-provider-download-runs-on-a-worker-the-run-stops-waiting-for.md)), then discards pending guest
work under the same rules as a timeout. The module evaluations the request cut short load again on a later run, as
after a limit's abort ([Module Evaluations an Abort Cut Short](#module-evaluations-an-abort-cut-short)). A run
cancelled before it started made nothing, so it leaves what earlier runs queued in place.

The handle targets one entry. A late request cannot affect the next run, even if the same engine is reused.
Use a fresh handle for every run. Capturing again before the run replaces the earlier handle, whose requests then do
nothing. A request that lands while the run finishes still reports `gaHostAbort`, unless the run already ended at
one of its limits, which it then reports. A cancelled run has no completion value. The handle holds nothing of the engine once its run ended, so the requesting thread and the engine's
thread may each release their reference whenever they are done with it.
A run with an armed handle keeps the JIT: compiled code polls the handle at its back edges and after each native call ([ADR 0276](adr/0276-compiled-code-keeps-a-runs-limits.md)). The handle has expired by the time `RunTests` or
`RunBenchmarks` runs. A nested sandbox run another thread executes does not see the request; the caller observes it
when that run returns. `TGocciaSandboxHost` returns a cancelled run as a result ([Sandbox run outcomes](#sandbox-run-outcomes)).
The compile of the entry, of a module it imports and of a `goccia:ast` parse looks at the request as it looks at the
deadline ([Timeout](#timeout)), and a request that arrives before the deadline is reported as `gaHostAbort`. Custom
blocking native functions can reach the abort only when they return or encounter an engine checkpoint. [ADR 0198](adr/0198-an-abort-handle-belongs-to-the-next-run.md) records the design.

### Sharing an instruction budget

Create `NewInstructionBudget(Limit)` from `Goccia.InstructionBudget` and assign it to
`Engine.InstructionBudget` on every engine in the job before running them, on one thread or
several. A positive limit caps their combined work. Zero measures the combined work without setting a cap. While attached, the shared budget supplies the limit and the reported count, and
the engine's own `MaxInstructions` and `MeasureInstructions` are ignored; every set-up step (a globals module or data file, a manifest, a config's modules, a `--global` value, a `--module` definition, the host
environment) is charged to it as well ([ADR 0367](adr/0367-every-step-before-the-entry-runs-under-the-runs-limits.md)). Set a fresh budget for each job.

Each engine takes units from the budget in reserves and spends them on its own counter, so the
dispatch loop does no shared write per instruction. Each engine holds at most one reserve at a
time, of up to 1,024 units and, under a cap, about an eighth of what is left when it takes it
([ADR 0197](adr/0197-engines-share-an-instruction-budget-through-reserves.md) gives the exact
rule). The reserves several engines hold unspent at once add up, so a job of many engines that
pause while holding them can be refused well below the cap: with an 8,192-unit cap, five engines
can be refused after about 4,800 units of work. The job never spends more than the limit. An engine learns
of a cap another engine spent when its own units run out, or at a zero charge. An engine returns
what it did not spend when its run ends. For a job that was never refused, `Budget.Count` is
exact once every engine has ended; a refused job reports `Limit + 1`, and an uncapped total that
overflowed `High(QWord)` stays saturated at `High(Int64)`. A run's reported count is
the job's count so far without that engine's unspent units: read `Budget.Count` for the job
rather than adding up the engines' counts.
[ADR 0197](adr/0197-engines-share-an-instruction-budget-through-reserves.md) records the design.

Native code on an engine's thread can call `PollInstructionUnits(N)` in `Goccia.VM` before a
bounded chunk of work. An accepted charge counts the whole chunk. A refused charge returns
`False` with the limit's abort pending: the caller must return `False` at once without starting
the chunk, and the run ends at its limit when control returns to the VM. A zero charge checks the
limits, a shared one included, without spending an instruction.

### Call Stack Depth Limit

<!-- search: recursion limit, maximum depth, stack overflow, recursive native, stack left for a host function -->
`MaxFrames` bounds the nested calls of a run (`Goccia.VM` `SetMaxFrames`); past it a call throws `RangeError: Maximum call stack size exceeded`. With 0 the bound is the VM's frame stack, about 200,000 frames (`FRAME_MAX`). Calls in tail position (ES2026 §15.10.3 PrepareForTailCall) reuse their frame once the stack is past a depth floor, so tail recursion runs in bounded space and ends only at another limit ([ADR 0187](adr/0187-g2-reuses-a-frame-for-a-tail-call-only-past-a-depth-floor.md)). Independently of `MaxFrames`, native recursion (Proxy traps, bound function chains, re-entries from built-ins) throws the same `RangeError` once the thread's native stack is nearly used up ([Threading](#threading), [ADR 0182](adr/0182-linux-thread-stack-bounds-come-from-pthread-getattr-np.md)). A script can call a host's native at the bottom of such a recursion, where about 600 KiB of the stack is left (less on a stack of 1.25 MiB or less). For natives that recurse on their own, such as one that walks a nested document, set `NativeStackReserve` on the engine's thread, for example to `16 * 1024 * 1024` on a 64 MiB stack: that many bytes stay free besides the engine's own margin, and a call from the script that would leave less throws the `RangeError`. Source nested too deep for the stack above the reserve is a `SyntaxError`. The property takes effect at once, so set it outside a realm's set-up, and lasts as long as the engine; one from a [template](#engine-templates) starts without it. The most is half the thread's stack, or less so that 2 MiB remain: a stack of 2 MiB or less keeps no reserve, and neither does a thread whose stack bounds are unknown, as on WebAssembly. The default is 0 ([ADR 0357](adr/0357-a-host-s-native-stack-reserve-is-capped-and-lasts-as-long-as-its-engine.md)).

## Fetch Transport

<!-- search: use your own HTTP client, mock, intercept or replay requests -->
Without a transport, `fetch` (`Goccia.Fetch`) performs each network request on a worker thread with the shared network client (`HTTPClient`), at most 16 of a thread's requests in flight, and checks the `net` capability on every hop before the name is looked up and again against the resolved address. A host that must keep scripts off the network leaves `net` ungranted; `fetch` then rejects a network destination with `PermissionDenied` ([`data:` URLs](built-ins-fetch.md#data-urls) need no network). See [Fetch](built-ins-fetch.md).

A host that answers requests itself, to record what a run received and replay it without the network, to route requests through its own client, or to give a test fixed answers, sets `TGocciaEngine.FetchTransport` (`IGocciaFetchTransport`, `Goccia.FetchTransport`) before the host is prepared ([ADR 0146](adr/0146-embedder-fetch-transport.md)). It belongs to the engine, as the capability set does: a sandbox `runScript` child gets none unless its host gives it one, and the next engine on a pooled thread gets only its own.

- **What still happens first.** `fetch` makes every check it makes for the network: the URL parsed, the host checked against `net` by name and audited, the method `GET`, `HEAD`, `POST`, `PUT`, `PATCH`, or `DELETE` (with no body on `GET` or `HEAD`), an aborted signal rejecting at once, and the cap of 16 requests in flight, past which a request waits its turn ([ADR 0193](adr/0193-fetch-requests-past-the-worker-cap-wait-their-turn.md)). A request the built-in client would refuse before it connects fails as the client fails it and never reaches the transport: an unsupported scheme, a host of the normalized URL that `net` does not allow (`PermissionDenied`, not audited, as the worker's own check of it is not), the client's refusals of a host before it resolves it (an empty host, a scoped IPv6 literal, a DNS name with a non-ASCII code unit, which only a name UTS #46 ToASCII refused can still have), or a control character in the request target or a header (`TypeError`).
- **The request.** `Fetch` is called on the engine's thread, when the request would start a worker: inside the `fetch()` call, or for a request that waited when an earlier one leaves. `TGocciaFetchTransportRequest` carries the method, the normalized URL, the headers, the body bytes (empty for `GET`, `HEAD`, or a request without a body), the redirect mode, the milliseconds left before the run's deadline or the signal's timeout (0: neither), the resolved response ceiling and the capability set. `Fetch` must not run script or call into the engine.
- **The answer.** `IGocciaFetchResponder.Respond` gives the final response and `Fail` a network error (`TypeError`), or with a denied scope a refusal by the capability (`PermissionDenied`). Either may be called inside `Fetch` or later from any thread; the first answer wins, and a later one returns `False`. The promise settles at the engine's next completion pump on its own thread, after the script's microtasks, never inside the `fetch()` call, and the run waits for an unanswered request as for a network one, until its deadline or the request's signal ends the wait. A signal whose deadline passed is observed before an answer is delivered, so an answer that came too late rejects with the signal's reason. An answer the script never receives (the run ended before it was delivered) leaves the responder cancelled; the engine drops its copy of an answer once it is delivered or dropped.
- **The response rules.** A status from 200 to 599, status text that is a reason phrase, header names that are tokens, header values without NUL, CR, LF or a character past U+00FF, a final URL that is an absolute http(s) URL, and a body within the ceiling; anything else rejects with `TypeError`. The script reads the body as the transport gives it: a transport that asks for a [compressed response](built-ins-fetch.md#compressed-responses) decodes it, as `FetchOverNetwork` does, and may leave `Content-Encoding` in the headers. Header values lose their surrounding tabs and spaces, a `HEAD` response's and a 204, 205 or 304 response's body is dropped, and `Response.url` is the final URL normalized as the built-in client's is, or the request's URL.
- **Leaving.** A request holds its slot until it leaves the pending set: settled, aborted by its signal, or discarded when the run fails or the engine ends. An abort or a discard cancels the responder (`IsCancelled`), even when an answer was taken but not yet settled, and an answer given after that is refused. A transport that raises from `Fetch` cancels its request, which rejects with `TypeError` (`fetch failed: <message>`).
- **Forwarding.** `FetchOverNetwork` (`Goccia.Fetch`) performs a request as a worker does, with the hop and address checks, the ceiling, the timeout and the redirect mode, and answers a responder; it blocks, so a recording transport calls it from a thread of its own and wraps the responder to record what it answers. The hops it allows are not audited, the destination it refuses is (as any transport's refusal is), and an abort does not stop it: the request runs to its own deadline, and its answer is refused once the responder is cancelled, unless the caller passes a `TNetworkCancellation` and cancels it. Each request closes its connection when it ends, and asks the server to when it can follow no redirect; a host that passes `CreateHTTPConnections` (`HTTPClient`) lets its requests share them, also across engines ([ADR 0315](adr/0315-requests-share-idle-connections-within-an-engine.md)), and several at once when a server speaks HTTP/2 ([ADR 0316](adr/0316-requests-to-one-origin-share-an-http-2-connection.md)); engines that share them must trust each other, because a request's time shows which servers another one used, and a server that signs in a connection rather than a request (NTLM, Negotiate) takes a later request on it for the same user. To show what the request did, it takes an optional event (`THTTPExchangeEvent`, `HTTPTypes`) that it calls once for every hop, a failed or refused one included, before it answers the responder; the last hop carries the error of a request that failed ([ADR 0313](adr/0313-the-http-client-reports-each-hop-it-makes-to-its-caller.md)). `THTTPExchange` carries the hop's URL and method, the header fields as they were sent, those that arrived (their names in lower case), the address connected to, whether the connection was reused, the response's protocol, the sizes of the headers and the bodies before decoding, when the hop started, and how long the lookup, the connection, the TLS handshake, the send, the wait for the first byte and the receive each took, from which a host can write a HAR entry (its `connect` includes the handshake). The event runs on the calling thread, one that raises fails the request, and the record carries credentials and cookies as they were sent. A script sees none of it.
- **What the transport owns.** A transport that performs I/O itself checks every redirect hop and resolved address against `Capabilities`, bounds the request by `TimeoutMilliseconds`, and stops when `IsCancelled` turns true; the worker's guarantees ([Fetch](built-ins-fetch.md#runtime-behavior-and-limits)) are the worker's.

A transport's request records the `net.fetch` name check and the `net.dispatch` that `fetch` makes before the hand-over. The hops a transport allows are not audited; a destination it refuses (`Fail` with a denied scope) is, as a `net.fetch` deny of the scope's host when the answer settles, with the message as its reason ([Capability Audit](capability-audit.md)). `scripts/engine/fetch-transport-test.sh` exercises the contract.

On a host without sockets, the applications install one transport of their own, `TGocciaFetchDeviceTransport` (`Goccia.CLI.FetchDevice`), which hands each request to the host through the file `/.goccia/fetch` when the host offers it. An embedder building for WebAssembly can install it too ([WebAssembly — Fetch through the host](webassembly.md#fetch-through-the-host)).

## FPU Exception Mask

`TGocciaEngine.Create` masks every FPU exception on the calling thread (`Goccia.Engine` `EngineInit`), so arithmetic yields `NaN`, `Infinity` and `-0` as IEEE 754 requires instead of raising. The mask is per thread and is not restored when the engine is freed; a host that relies on FPU exceptions on that thread sets its own mask again. Each entry (`Run`, `Start`, `Call`, `RunPending`, the test and benchmark suites) then computes with the engine's exception mask, rounding, precision and subnormal handling, and puts the host's back when it returns.

## Event Loop

<!-- search: promises, microtasks, timers, pending jobs -->
Promise jobs, timers, `Atomics.waitAsync` waits and `fetch` completions are run by `Run` itself; a host drains nothing. A host that cannot give its thread away until all of that is done [runs the engine in steps](running-in-steps.md). The [architecture guide](architecture.md#synchronous-microtask-queue) lists the loop's order, including the virtual timer clock. A host with native work of its own settles it through [`SetHostWork`](#asynchronous-host-work).

## Garbage Collector

<!-- search: root a value, lifetime of values, dangling reference -->
Each engine has a generational heap (`Goccia.Core`): a nursery of 8 MiB by default (`EngineNurseryBytes`; `GOCCIA_NURSERY_KB` or `GOCCIA_NURSERY_MB` in the process environment replaces the default at start-up, and a host that assigns `EngineNurseryBytes` itself afterwards keeps its own; `GOCCIA_GC_VERIFY` turns on [heap verification](garbage-collector.md#gc-stress-and-verification) the same way), collected by `CollectMinor`, and an old generation collected by `CollectMajor`. Collection is automatic. Pascal code that holds a `TValue` across anything that allocates roots it with `PushRoot` and reads it back with `RootAt`, since a collection may move or free an unrooted value; `PopRoots` releases it. `AddRoot` (one slot) and `AddRootRange` (consecutive slots) root a variable for the life of the engine, so its storage must stay writable until the engine ends: the engine's end sets every slot still registered to `VUndefined`, which keeps the thread's next engine from scanning a value the freed heap held. Storage the host frees before the engine ends is unregistered first with `RemoveRoot`, one call per slot (each call removes every registration of that address).

## Existing Embeddings

Every application in `source/app` embeds the engine through `TGocciaEngine`, except `GocciaTest262Runner`, which runs each test in a worker process of its own (forked on POSIX, started again on Windows) on the engine's conformance host (`Goccia.Test262`):

| Program | File | How it embeds |
|---------|------|---------------|
| `GocciaRunner` | `source/app/GocciaRunner.dpr` | Each entry file on a thread with its own engine: settings, capabilities, audit, globals, virtual modules, `ResultForm` for `--print` and JSON, `RunArtifact` for `.gbc` entries; sandbox mode through `TGocciaSandboxHost` |
| `GocciaScriptLoaderBare` | `source/app/GocciaScriptLoaderBare.dpr` | The smallest host: `Bare`, a profile from compatibility flags, the limits, `OnWarning` |
| `GocciaREPL` | `source/app/GocciaREPL.dpr` | One engine for the session on its own thread, each input a Script run, `ResultForm := grfREPL` |
| `GocciaTestRunner` | `source/app/GocciaTestRunner.dpr` | `TestMode`, `InstallTestingAPI`, `RunTests`, heap snapshot checks |
| `GocciaBenchmarkRunner` | `source/app/GocciaBenchmarkRunner.dpr` | `BenchMode`, `InstallBenchmarkAPI`, `RunBenchmarks` |
| `GocciaBundler` | `source/app/GocciaBundler.dpr` | `CompileArtifact` on a thread per file, nothing run |
| `GocciaFuzzHarness` | `source/app/GocciaFuzzHarness.dpr` | Two fresh engines per input, one under every limit and one with the JIT |

`Goccia.CLI.FileEngine` holds what the file-running hosts share (settings, globals, virtual modules, console capture, the import grant, failure text), and `source/engine/goccia.dpr` is the engine's own development and conformance CLI.

## Application Base Class

`TGocciaApplication` (`Goccia.Application`) gives a host application the standard lifecycle without a CLI dependency: `RunApplication` creates it, calls `Execute`, routes an exception to the virtual `HandleError`, and returns the exit code (0 success, 1 error, 2 for a `TCLIUsageError`).

```pascal
type
  TMyApp = class(TGocciaApplication)
  protected
    procedure Execute; override;
  end;

procedure TMyApp.Execute;
begin
  // create a TGocciaEngine and run scripts here
end;

begin
  ExitCode := TGocciaApplication.RunApplication(TMyApp, 'MyApp');
end.
```

For CLI tools, `TGocciaCLIApplication` (`Goccia.CLI.Application`) adds argument parsing, help, config files, the trust gate, the capability policy and the audit log; `GocciaRunner`, `GocciaREPL`, `GocciaTestRunner`, `GocciaBenchmarkRunner` and `GocciaBundler` build on it.

## Minimal Embedding Checklist

1. Compile with FPC 3.3.1 and the unit and include paths of [Building an Embedding](#building-an-embedding)
2. `uses Goccia.Embed;` (add `Goccia.Core` for `TLangProfile`, `Goccia.Capabilities` for capability sets)
3. Create a `TGocciaEngine` on the thread that will run it, one per thread at a time
4. Set the host surface (`Bare`, `ExposeTimers`, `ConfigJson`, `Capabilities`) before `PrepareHost` or the first run, and `ProjectRoot` when scripts import files
5. Set the run's settings: `Profile`, `SourceKind`, `ResultForm`, `OnConsole`, `Resolver`, the limits
6. Inject globals and virtual modules, then `Run(FileName, Source)` with the source text
7. Read `TGocciaRunResult`: `Ok`, `Aborted`, the error fields, `ResultText`
8. Free the engine on the same thread; free the resolver after it
