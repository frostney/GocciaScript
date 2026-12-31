# GocciaScript Context

GocciaScript is a FreePascal implementation of ECMAScript for embedding, with sensible recommended defaults and opt-in compatibility/runtime surfaces. This glossary is the canonical language for project-specific terms used in code, docs, issues, and reviews.

## Language

### Project And Layers

**GocciaScript**:
An ECMAScript engine for embedding, with sensible defaults that are easy to customize, an explicit host-defined capability model, and generated test262 evidence. It is implemented in FreePascal, with Delphi support planned for a later release, and ships a toolchain of CLI hosts; `GocciaRunner`'s sandbox mode for AI agents is a reference host built on the engine.
_Avoid_: JS engine when the recommended defaults or host-tooling shape matters.

**Recommended defaults**:
The recommended out-of-the-box way to use GocciaScript: modern, without dynamic code generation, and intentionally conservative about legacy JavaScript forms. It describes guidance for new code, not the limit of what the engine or runtime can support: a host changes it through the knobs in [Embedding — Changing the Defaults](docs/embedding.md#changing-the-defaults), and there are no presets.
_Avoid_: Language ceiling, hard limit.

**Recommended profile**:
The default-on feature configuration that realises the recommended defaults: the forms and globals GocciaScript exposes without a compatibility or unsafe opt-in. Also written _recommended language profile_. See [Language](docs/language.md) for the profile and its compatibility paths.
_Avoid_: Language ceiling, hard limit, runtime profile.

**Engine**:
The core language execution layer. It owns language semantics, source type, bytecode compilation and the Goccia VM it runs on, and core language built-ins.
_Avoid_: Runtime when referring only to core language behavior, executor.

**Runtime**:
The host integration layer attached to an engine. It installs optional globals, file-backed helpers, and runtime extensions.
_Avoid_: Engine, VM.

**Runtime extension**:
An installable host or special-purpose feature added to a runtime, such as console, fetch, data-format globals, testing, benchmarking, or FFI.
_Avoid_: Core language built-in when the feature belongs to the optional runtime surface.

**Virtual module**:
An ECMAScript module whose content is supplied explicitly through host configuration instead of loaded from the ambient filesystem. Virtual modules use the same resolution, linking, evaluation, and caching semantics as other modules.
_Avoid_: Global module, in-memory module when the configuration mechanism is the defining property.

**Host module**:
An ECMAScript module or module provider registered programmatically by an embedding host. A host module may expose host-created values while participating in the ordinary module lifecycle.
_Avoid_: Global module, runtime module when the module is registered directly by an embedder.

**Runtime module**:
An import-only module installed by a runtime extension, such as a `goccia:` data-format module.
_Avoid_: Runtime global, host module.

**Module content provider**:
The host-installed component that retrieves a module's text or bytes once an address has been resolved. Resolution and retrieval are separate concerns: a resolver decides which address to load, a content provider decides how its content is obtained. An engine with no provider installed is not a broken engine — it refuses every retrieval with a script-catchable error carrying a stable code, which is a different condition both from an installed provider that cannot produce a particular module and from a specifier that never resolved, since resolution runs first and fails on its own terms.
_Avoid_: Module resolver, module loader, filesystem when the retrieval mechanism is the defining property.

**Runtime profile**:
A named bundle of runtime extensions used by a CLI host or embedding host.
_Avoid_: Mode, preset.

**Loader runtime profile**:
The runtime profile that `GocciaRunner`, `GocciaREPL`, `GocciaTestRunner`, and `GocciaBenchmarkRunner` apply: console, fetch, the data-format modules, and the other runtime extensions of a normal CLI host. The name predates the 0.14 rename of the Script Loader to the Runner.
_Avoid_: Loader profile, Runner profile.

**Runtime surface**:
The aggregate set of JavaScript-visible APIs installed by a runtime profile or by individual runtime extensions. Use it when discussing what a host exposes overall; use runtime global, runtime extension, or runtime profile when naming the concrete mechanism. What those APIs may reach outside the process is the capability set, not the runtime surface.
_Avoid_: Runtime, built-in surface, host surface, capability set.

**Capability set**:
The engine-owned, immutable `TGocciaCapabilities` value that decides what source may reach outside the process: host reads (`read`), the network (`net`), native libraries (`ffi`), and non-local module sources (`import`). Fixed when the engine is created — `None` when the host passes none — and consulted by every capability-gated operation. A deny always wins over an allow. See `docs/permissions.md`.
_Avoid_: Permissions object, runtime surface, allowlist, sandbox policy.

**Capability scope**:
One allow or deny entry of a capability: an absolute path for `read` and `ffi`; a host, `host:port`, `*.domain`, IP, CIDR range, or `private` for `net` (optionally prefixed with `GET`, `HEAD`, `POST`, `PUT`, `PATCH`, `DELETE`, or a `+`-joined combination such as `GET+HEAD`); `node_modules[=<dir>]`, `github`, `github:<owner>`, or `github:<owner>/<repo>` for `import`. An entry with no scope covers every scope of its capability.
_Avoid_: Rule, pattern, allowed host when the capability is not `net`.

**Narrowing**:
Deriving a nested context's capability set from its parent's by appending a layer; a request is allowed only when every layer allows it, so a narrowed set never allows more than its parent. ShadowRealm children, sandbox `runScript` children, and test262 realms inherit their parent's set.
_Avoid_: Widening, override, child permissions.

**Module-graph exemption**:
The one kind of host read that needs no `read` grant: a static import with a literal specifier (including `json`, `text`, and `bytes` imports and a literal `import()`) of a file inside the project. The command-line programs take the directory of the nearest goccia config above the entry as the project, else the entry's own; a Pascal host names it, and has none until it does. A deny removes it.
_Avoid_: Trusted imports, implicit read.

**Grant**:
An allow entry for a capability, given on the command line (`--allow-<cap>[=<scope>]`), by a trusted config file's `permissions` block, or by an embedding host. A **deny** (`--deny-<cap>`, or any config deny, which needs no trust) always wins over a grant.
_Avoid_: Permission (for one entry), allowlist.

**Config trust**:
The user's recorded approval of a config file's requests: its `allow-*` permissions, its `unsafe-*` keys, and its `sandbox` section. A config's requests are not grants until it is trusted; an untrusted config that requests anything stops the run with status 2, and `-P` accepts the requests for one run without recording trust. See [Permissions](docs/permissions.md#config-trust).
_Avoid_: Trusted config (for a config that only denies), auto-grant.

**Trust store**:
The per-user `trust.json` file, kept in the user's configuration directory rather than in any project, that records each trusted config by its path and a hash of its permission requests.
_Avoid_: Allowlist, trust file in the project.

**Provider package**:
A package named by a `github:<owner>/<repo>@<ref>[/<path>]` import-map entry, materialized into the project's package cache, verified on load, and reachable only under an `import` grant. See [Provider Imports](docs/provider-imports.md).
_Avoid_: Remote import, dependency (unqualified), npm package.

**Lockfile**:
`goccia.lock.json` beside the import map: it pins each provider package to a commit and each of its files to a SHA-256. A run reads it and never writes it.
_Avoid_: Package manifest, lock (unqualified).

**Host environment**:
The engine-owned module that supplies JavaScript-observable time, time zone, and randomness. Hosts may inject its clock and RNG adapters; infrastructure timing is not part of the host environment.
_Avoid_: Runtime surface, global clock, `Goccia.TimingUtils` when referring to script-visible values.

**Virtual timers**:
`setTimeout` and `setInterval` over the engine's virtual clock, which jumps to the next due timer instead of waiting. `GocciaRunner --virtual-timers` gives them to a script and moves the clocks it reads by what they waited. See [Virtual timers](docs/virtual-timers.md).
_Avoid_: Fake timers (the test runner's mock, whose clock a suite moves), real timers.

**Value handle**:
A host's counted hold on one value of one engine (`TGocciaHandle`, `Goccia.Handles`). The value lives until its last hold is released, and every build checks the handle's engine, thread and lifetime at each use. See [Embedding](docs/embedding.md#values).
_Avoid_: Reference (unqualified), root, raw value (a `TValue`, which nothing keeps alive).

**Capability audit event**:
A versioned structured host event emitted when source reaches a capability boundary. It records the capability kind, allow-or-deny decision, subject, reason, and active source location. The decision describes capability policy, not the eventual success of the requested operation.
_Avoid_: Console log, operation result, security policy callback.

**Capability audit sink**:
The engine-owned host callback that receives capability audit events synchronously. Sink failures propagate and stop execution; CLI hosts provide a thread-safe JSONL sink through `--audit-log`. A sink is one delivery route for capability audit events, not the only one: sandbox hosts may also receive the same events in the structured run result alongside the filesystem diff.
_Avoid_: Runtime extension, script-visible logger, best-effort telemetry, effect log.

**Resource limit**:
The umbrella for engine-enforced execution ceilings: instruction limit, execution timeout, and the memory budget's native-growth gate. A resource limit is enforced by the engine against the running program as a whole, is configured by the host rather than the program, and is not catchable from source. Exceeding one ends execution rather than producing a value source can handle. Only the native-growth gate makes the memory budget a resource limit in this sense; the budget's _charged_ allocation failures are the deliberate exception — they surface as an ordinary catchable `RangeError`, so they are not part of this umbrella (see Memory budget below). (Capability budget is a separate concept, realised per capability rather than as a program-wide ceiling — see below — so it is not part of this umbrella.) A host's abort (see Abort handle) ends a run through the same uncatchable channel but is not a resource limit: it is a stop the host asks for, not a ceiling the program crossed.
_Avoid_: Sandbox permission, capability, quota, script error.

**Memory budget**:
An engine's ceiling on allocated bytes, configured through `--max-memory`. Each engine has a heap, a count of its bytes and a ceiling of its own, also where several share a thread; only the blocks of `SharedArrayBuffer`s and a sandbox search's working memory are counted once for the process, against every ceiling. It is enforced two ways, with different failure semantics: allocation sites whose owner can reserve and release the native storage through a reliable hook charge against it and release on destruction, and a refused charge surfaces as an ordinary catchable `RangeError` (the bytecode VM's call stacks are charged this way too, so a refused stack growth is `RangeError: Maximum call stack size exceeded`); growth points that have a container owner but no such release hook — array element buffers and object property storage — are gated instead — checked before allocating, never charged — and a refused gate raises the uncatchable resource-limit ceiling. Gating bounds any single allocation but not the aggregate of many small ones, so a memory budget bounds peak allocation requests rather than guaranteeing steady-state residency. The budget also decides when the collector runs: the pressure checkpoints collect as either `BytesAllocated` or the heap manager's in-use total nears it ([ADR 0129](docs/adr/0129-heap-triggered-collection.md)), which keeps collectable garbage near the budget, while refusal still compares `BytesAllocated` only.
_Avoid_: GC heap size, resident set limit, virtual filesystem quota.

**Capability budget**:
A bound on how often or how much an installed capability may be exercised — at most N invocations, or up to M bytes — after which further use is refused. It narrows a grant that would otherwise be unlimited once installed, and is distinct from whether the capability is installed at all.
_Avoid_: Capability audit event, rate limit, allowlist.

**Seed baseline**:
An explicitly imported snapshot used to initialise a sandbox-visible filesystem. At the top level it is built from the copy inputs and the entry file; a nested child sandbox's baseline is its `runScript` `copy` entries, copied from the parent virtual filesystem or given inline. A seed baseline is not a live mount and does not make the source path ambiently available to running source.
_Avoid_: Mount, host filesystem access, import baseline.

**Copy input**:
A host file or directory the Runner copies into the sandbox filesystem before a sandbox-mode run, named with `--copy`, `--copy-rw`, or the `sandbox` section of the root config. A script may change any copy input inside the sandbox; only a `--copy-rw` input is written back to its host path, after a successful run. See [Permissions](docs/permissions.md#sandbox-mode).
_Avoid_: Seed, mount, write-back target, read-only input.

**Metadata diff**:
A sandbox diff dimension that reports timestamp changes independently from content and namespace changes. It compares a path's access, modification, change, and birth timestamps against the seed baseline without turning timestamp-only activity into a content modification. JSON diffs always include it; unified diffs never do.
_Avoid_: Content diff.

**Read-only path**:
A sandbox virtual-filesystem path, with everything under it, that an embedder has marked so that every change there fails with `EROFS`; reads are unaffected. See [Running Programs over Files in Memory](docs/sandbox-host.md#the-files).
_Avoid_: Read-only mount, `--copy` input.

**Sandbox filesystem error**:
A JavaScript `Error` reported by a sandbox runtime extension when a virtual filesystem operation fails. It carries a stable error code and operation/path context plus a target-appropriate numeric errno. It is shared by synchronous and promise APIs, and by callback APIs when installed.
_Avoid_: Raw virtual filesystem exception, host filesystem error.

**Out-of-process sandbox**:
An isolation mode in which an isolated sandbox run executes the engine in a separate child process reached over stdio, instead of in the host process. Process separation buys crash containment and turns a wedged native loop into a parent-enforced deadline and hard kill; it is not a syscall jail, which is deferred. The parent materialises the seed baseline into bytes and sends it in the run request, so the child is given no host paths and a well-behaved run needs no host-filesystem access; OS-level confinement that would stop a compromised child from reaching the host filesystem remains deferred.
_Avoid_: Sandbox jail, syscall confinement, worker thread.

**Child run**:
One entry program executed in one out-of-process sandbox child, under the child-per-run model where each isolated run spawns a fresh child that runs exactly one program and exits. A child run reports its own outcome in-band as a failure kind; only the parent, observing the child process, sets the reserved child-process-crash classification.
_Avoid_: Nested sandbox run, pooled child, worker task.

**WinterTC compatibility**:
The open product direction of aligning selected runtime globals and host behavior with web-interoperable server runtime standards, especially WinterTC's Minimum Common Web API. It is distinct from Node.js host compatibility, CommonJS support, and `node:` built-ins.
_Avoid_: WHATWG API compatibility, browser host environment, Node.js host compatibility.

**WHATWG API compatibility**:
The open product direction of implementing selected WHATWG browser and web-platform APIs when they serve an embedding use case, such as the APIs React server rendering needs. It does not imply a full browser host environment.
_Avoid_: WinterTC compatibility, browser host environment, DOM compatibility.

**Built-in**:
An API supplied by GocciaScript rather than by user source or a host application. Built-ins include both core language built-ins and runtime globals.
_Avoid_: Native function when the implementation mechanism is the point.

**Core language built-in**:
An always-available global object, function, constructor, or constant registered by the engine as part of the language core.
_Avoid_: Runtime global.

**Runtime global**:
An optional global object, function, constructor, or namespace installed by a runtime extension.
_Avoid_: Core language built-in, runtime surface when referring to one global.

**FFI callback type**:
An FFI type descriptor that declares a native function's argument and return types: of a user-defined function that native code calls, on the callback's owning runtime thread, and of a native function that an FFI function pointer calls.
_Avoid_: Bare callback type when the signature is not known.

**Call-scoped FFI callback**:
A temporary native callback created when a user-defined function is passed to an FFI callback-typed argument. Its lifetime ends when the enclosing native call returns.
_Avoid_: Persistent callback, retained callback.

**Persistent FFI callback**:
An explicitly created, closable callback handle whose native entry point remains valid across native calls until the handle is closed.
_Avoid_: Call-scoped callback, raw callback pointer.

**FFI library guard**:
A shared lifetime record retained by an open native library and every bound function or symbol derived from it. It separates logical closure from physical library unloading.
_Avoid_: Raw library handle, owning bound function.

**Logical FFI close**:
The immediate invalidation of a native library and its derived values; physical unloading occurs later when no FFI library guards remain.
_Avoid_: Immediate unload, delayed close.

**FFI aggregate type**:
A compositional FFI type descriptor for a structure, union, or fixed-length array. Aggregate types may nest and may appear in native by-value argument and return positions.
_Avoid_: Buffer layout when the value participates in native ABI marshalling.

**FFI view**:
An FFI aggregate value over native memory rather than an `ArrayBuffer`, made by a type's `at`; every field access goes through its pointer.
_Avoid_: Live struct, external buffer, copy.

**FFI function pointer**:
A callable made of a native code address and an FFI callback type, called with that type's signature.
_Avoid_: Raw callback pointer, bound function (one `library.bind` made).

**Fetch transport**:
An embedder-supplied answerer for an engine's `fetch` requests, used in place of the network once `fetch` has made its own URL, capability and method decisions. See [Embedding](docs/embedding.md#fetch-transport).
_Avoid_: HTTP client, network mock, proxy.

**Fetch device**:
The file `/.goccia/fetch` a WebAssembly build's host offers, through which the applications' fetch transport hands each request to that host. See [WebAssembly](docs/webassembly.md#fetch-through-the-host).

**Host device**:
The file `/.goccia/host` a WebAssembly build's host offers, through which a sandbox run gets functions of that host's program and gives back its completion value. See [WebAssembly](docs/webassembly.md#functions-of-the-host).
_Avoid_: Callback bridge, native binding.

**Shim**:
A GocciaScript-provided legacy ECMAScript surface layered over a newer native capability so conformance can include old names without making them the recommended path for new code.
_Avoid_: Polyfill, compatibility flag.

### Execution

**Deterministic execution**:
An engine profile in which JavaScript-observable time is frozen at the Unix epoch (and so are sandbox file timestamps in `GocciaRunner`'s sandbox mode, or when an embedder passes the profile's clock to its sandbox), the time zone is UTC, the default locale is `en-US`, and randomness comes from a portable stream that a seed picks (0 unless one is given). With `--virtual-timers` the clocks start at the epoch and go on by what the timers wait. Infrastructure clocks remain live, and child realms receive distinct reproducible random streams. `GocciaRunner`'s `--profile-deterministic` runs the program under this profile and also zeroes the profile's timing fields; `GocciaBenchmarkRunner`'s flag of the same name does neither.
_Avoid_: Deterministic profiling, frozen timeout clock, seeded sandbox filesystem.

**Heap snapshot**:
The written state of what a paused run's heap reaches, which a fresh engine of the same build restores to resume the run. Built-ins are named rather than written, and a run whose state a snapshot cannot express refuses it. See [Heap Snapshots](docs/heap-snapshots.md).
_Avoid_: Core dump, checkpoint file, memory-profiler heap snapshot.

**Pause checkpoint**:
The point at which a run waits on nothing but host calls, with no frame running and no job queued, so the host may pause it and take a heap snapshot.
_Avoid_: Breakpoint, suspension point, idle callback.

**Abort handle**:
A host-held token, captured on an engine's thread before a run, through which any other thread asks that run to end. The run ends uncatchably, like a resource limit, but the stop comes from the host rather than from a ceiling the program crossed. See [Embedding](docs/embedding.md#aborting-a-run-from-another-thread).
_Avoid_: Cancellation token, `AbortController` or `AbortSignal` (the script-visible web APIs), timeout.

**Idle wait**:
The wait at the end of a run that repeats until no runtime extension reports pending work. A module entry still pending when it ends fails the run.
_Avoid_: Event loop, microtask drain, promise wait.

**Promise wait**:
The wait that drives one promise to settlement in the middle of a run — an async `goccia:test` test, `.resolves` or `.rejects`, an async hook, or a synchronous `await` — servicing fetch, timers and runtime extensions' host work until the promise settles.
_Avoid_: Idle wait, microtask drain.

**Source pipeline**:
The shared source-processing pipeline that turns source text into an AST before execution. It owns parser policy and exposes purpose-specific parse entry points for full source, module source, dynamic Function parsing, and expression fragments.
_Avoid_: Source frontend, CLI host when discussing lexer/parser/AST behavior.

**Parser policy**:
The source-pipeline settings that determine how source text is parsed, including source type and the compatibility flag set.
_Avoid_: Separate parser booleans when discussing the policy as a whole.

**CLI host**:
A command-line program that hosts the engine or runtime for a specific workflow.
_Avoid_: CLI frontend, source pipeline.

**CLI option**:
A named command-line control such as `--source-type=module`, `--output=json`, or `--print`. Use it as the umbrella term for named CLI controls, whether they take a value or not.
_Avoid_: CLI flag when the option takes a value.

**CLI flag**:
A boolean CLI option that toggles behavior by its presence, such as `--print`, `--compat-asi`, or `--unsafe-shadowrealm`. A flag takes no value: `--print=false` is a usage error. Only `--deterministic` can carry one, its seed.
_Avoid_: CLI flag for value-taking controls.

**Positional argument**:
A non-option CLI input whose meaning comes from position, such as an entry file, test path, benchmark path, or `-` stdin marker.
_Avoid_: CLI option, CLI flag.

**Entry file**:
The initial script or module file path that starts a single program run. It anchors entry-specific behavior such as script-vs-module source type, root config discovery, and default relative module resolution.
_Avoid_: Input file when only the initial program path matters.

**Input file**:
Any file processed by a CLI host, especially batch-capable tools such as the Test Runner, Benchmark Runner, Bundler, or multifile processing.
_Avoid_: Entry file when referring to a batch member or per-file result.

**Config key**:
A field name in a GocciaScript config file, such as `"source-type"`, `"strict-types"`, or `"permissions"`. Capability grants are keys inside the `permissions` object (`"allow-net"`), never top-level config keys.
_Avoid_: Config option when referring to the field name.

**Config value**:
The value assigned to a config key and the selected setting it carries, such as `"module"`, `true`, or `["api.example.com"]`.
_Avoid_: Config option when referring to the serialized value.

**Bytecode execution**:
Execution by compiling the AST to Goccia bytecode and running it on the Goccia VM. Since 0.15.0 it is the only way GocciaScript executes source.
_Avoid_: VM mode, bytecode mode, execution mode, interpreted mode, tree-walk execution.

**Goccia bytecode**:
The GocciaScript-owned instruction format used by bytecode execution and stored in `.gbc` artifacts.
_Avoid_: Generic VM bytecode.

**`.gcbundle`**:
The planned bytecode artifact a host ships instead of source, part of 1.0 ([Vision](VISION.md#performance)). It is not shipped yet and is distinct from today's `.gbc` artifact.
_Avoid_: `.gbc`, bundle, snapshot.

**Goccia VM**:
The virtual machine that executes Goccia bytecode for GocciaScript.
_Avoid_: Generic VM layer.

**Inline cache**:
A per-site cache on a function template that lets the Goccia VM re-read a previously resolved global binding or property by entry index instead of by name. Global-read entries validate scope identity and binding-map version; property-read entries validate interned shapes. A site whose receivers keep changing becomes megamorphic and reads through the uncached fast path instead.
_Avoid_: Hidden class, polymorphic inline cache — GocciaScript property caches are monomorphic per site.

**Shape**:
The interned, per-realm identity of an object's own-property layout: the sequence of property keys added to its property map. Two objects with the same shape store the same key at the same entry index. A shape records keys only — not the prototype, not attribute flags, not values. If a property map is asked to materialize its shape from a non-owner realm, it leaves shape tracking instead of interning the owner's layout into the foreign realm's table.
_Avoid_: Hidden class, map (overloaded with the property map and the Map built-in).

**Dictionary mode**:
The state a property map enters when its layout stops being shape-tracked (after a property delete or clear, or after a non-owner realm tries to ensure its shape). Dictionary-mode objects stay fully functional but are invisible to shape-validated inline caches.
_Avoid_: Slow mode, deoptimized object.

### Source And Tools

**Source text**:
The UTF-16 textual contents of GocciaScript code, independent of whether it came from a file, stdin, or an embedding host. Source text is ECMAScript text, not encoded file bytes.
_Avoid_: Source file when referring to in-memory contents.

**Source file bytes**:
The encoded bytes of a source file before decoding into source text.
_Avoid_: Source text, UTF-8 string.

**ECMAScript text**:
Text represented as UTF-16 code units according to ECMAScript string semantics, including the ability to preserve lone surrogate code units. Source text, identifiers, property keys, and runtime string values are ECMAScript text.
_Avoid_: UTF-8 string, byte string.

**Canonical text representation**:
The single in-memory form of ECMAScript text, preserving every UTF-16 code unit including lone surrogates.
_Avoid_: Internal UTF-8 representation, byte-backed string, text mode.

**ECMAScript semantic boundary**:
A text operation whose behavior is defined by ECMA-262 or ECMA-402. Its indexing, lone-surrogate handling, normalization, casing, encoding, parsing, and error behavior follow the applicable specification; host encoding policy applies only where the specification delegates the choice to the host.
_Avoid_: Generic Unicode behavior, platform string behavior, host text policy.

**Encoded text bytes**:
A byte sequence in a named external encoding, such as UTF-8, before decoding into ECMAScript text or after encoding it for output. Encoded text bytes exist only at host, file, network, serialization, or binary-data boundaries and are not a kind of in-memory string.
_Avoid_: String, UTF-8 string, source text, ECMAScript text.

**Strict UTF-8 input**:
Encoded text bytes that must decode as well-formed UTF-8 before entering the source pipeline or a structured-text parser. Invalid input is rejected rather than repaired.
_Avoid_: Best-effort text, replacement decoding.

**Replacement decoding**:
UTF-8 decoding that substitutes U+FFFD for malformed byte sequences because the governing API contract explicitly requires recovery, as with a non-fatal `TextDecoder`.
_Avoid_: Default file decoding, strict UTF-8 input.

**Text API**:
A host-facing or internal API whose text parameters and results are ECMAScript text rather than encoded bytes.
_Avoid_: UTF8String overload, encoded text API.

**Encoded-text API**:
An API whose parameters or results are encoded text bytes and whose contract identifies the encoding operation.
_Avoid_: String overload, implicit encoding adapter.

**FFI UTF-8 string**:
A NUL-terminated native `char*` whose payload is well-formed UTF-8 and contains no embedded NUL. It is distinct from ECMAScript text and from an arbitrary byte pointer.
_Avoid_: cstring, ANSI string, native string.

**Text buffer**:
A mutable builder whose elements and length are UTF-16 code units.
_Avoid_: Byte buffer, AnsiString buffer.

**Byte buffer**:
A mutable builder for encoded or binary data whose elements and length are bytes.
_Avoid_: Text buffer, byte string.

**Delphi parity**:
The supported-compiler state in which every executable in the Delphi project group compiles and runs across the declared Delphi target matrix and the complete applicable local test inventory passes with the expected semantics.
_Avoid_: Delphi compatibility, representative Delphi smoke test, core-engine-only support.

**Delphi project group**:
A repository-owned set of IDE project definitions that builds the Delphi application matrix: the REPL, Runner, Bare Script Loader, Test Runner, Benchmark Runner, and Bundler. The old engine's group was removed with it, and a new one starts from the engine's sources when Delphi support returns ([ADR 0188](docs/adr/0188-the-delphi-projects-and-the-wasm-test-runner-leave-with-the-old-engine.md)); the internal harnesses (the test262 runner and the fuzz harness) build with FreePascal only.
_Avoid_: Opening individual DPR files as the supported build, compliance harness group.

**Compliance runner**:
An internal native application that coordinates execution of a prepared, pinned external conformance suite, verifies the suite revision, isolates individual cases, and emits human-readable and machine-readable results. A compliance runner is not a shipped runtime tool or a single-input decoder harness.
_Avoid_: Test runner, compliance harness, suite downloader.

**Host path**:
A Unicode path interpreted by the host operating system or embedding filesystem rather than by ECMAScript.
_Avoid_: Encoded text bytes, source text, UTF-8 path.

**Source span**:
A zero-based half-open range of UTF-16 code-unit offsets within source text. Token and AST locations use source spans as their canonical coordinates; line and column values are derived at reporting boundaries. Source maps expose zero-based UTF-16 columns as required by ECMA-426, while user-facing errors and stack traces expose one-based line and column values.
_Avoid_: Byte range, character range, independently tracked line and column.

**Source character**:
A Unicode code point consumed by the ECMAScript lexical grammar from source text. A valid UTF-16 surrogate pair contributes one source character while an unpaired surrogate contributes one source character of width one code unit; source spans continue to count the underlying code units.
_Avoid_: Pascal `Char`, byte, grapheme, source span.

**Statement view**:
The default `goccia:ast` tree: statements and the statements nested beneath them, with kinds and ranges but no expressions, names, or literal values.
_Avoid_: AST, ESTree output.

**Expression view**:
The `goccia:ast` tree with `expressions: true`: the statement view plus every expression, property, parameter, class member and module specifier beneath each statement, and the erased type syntax the parser records, such as annotations, generics and overload signatures. An ambient declaration other than `declare module` still has no children. See [AST Built-ins](docs/built-ins-ast.md#the-expression-view).
_Avoid_: Full AST, parser AST.

**Token stream**:
The tokens and comments a parse committed to, in source order, under the lexical goal the parser chose at each point, as `goccia:ast` returns them with `tokens: true`.
_Avoid_: Lexer output, independent tokenization.

**Type-level declaration**:
A `type` alias, `interface`, ambient `declare` declaration, or overload signature, or an exported form of one. It is erased at run time but keeps a kind of its own in `goccia:ast`.
_Avoid_: Type annotation, empty statement.

**RegExp index**:
A zero-based UTF-16 code-unit offset used by RegExp capture slots, match indices, `lastIndex`, replacement operations, and `d`-flag index pairs. Unicode-aware matching may consume a valid surrogate pair as one code point, but externally observable RegExp indices always remain code-unit offsets.
_Avoid_: Byte index, code-point index, character index.

**String index**:
A zero-based UTF-16 code-unit offset into an ECMAScript String. Ordinary indexed String operations use string indices; only operations explicitly defined in terms of Unicode code points combine valid surrogate pairs.
_Avoid_: Byte index, grapheme index, implicit Pascal string index.

**Template token value**:
The semantic payload of a template token: exact raw text, cooked text, and whether the cooked value is valid. Invalid escapes in tagged templates retain their raw value while making the cooked value unavailable.
_Avoid_: Packed template string, separator character, decoded template text.

**Embedded resource artifact**:
A committed binary resource container generated by a pinned update workflow and consumed unchanged by supported native compilers.
_Avoid_: Delphi-generated resource copy, string resource buffer, runtime-generated resource.

**Numeric text conversion**:
The conversion between exact decimal text and ECMAScript binary64 Number values, including ties-to-even parsing and shortest-roundtrip formatting.
_Avoid_: `FloatToStr`, `StrToFloat`, presentation formatting, locale formatting.

**Native number arithmetic**:
Ordinary binary64 arithmetic over ECMAScript Number values, including NaN, infinities, signed zero, rounding, overflow, and underflow.
_Avoid_: Shadow arithmetic backend, custom IEEE-754 engine, manual special-value arithmetic.

**ECMAScript numeric guard**:
An explicit special-case step required by an ECMA-262 numerical algorithm before or after native number arithmetic. It applies consistently across compilers even when a particular compiler's routine happens to produce the same result.
_Avoid_: Compiler workaround, NaN subsystem, defensive arithmetic branch.

**Numeric compatibility adapter**:
A narrowly scoped, probe-backed bridge to platform numerical functionality used when the supported Pascal RTL routines cannot implement one ECMAScript operation across the target matrix. It supplies that operation without replacing native number arithmetic.
_Avoid_: Arithmetic backend, speculative workaround, compiler-specific number mode.

**Number remainder**:
The exact ECMA-262 `Number::remainder` operation over two binary64 Number values, including its NaN, infinity, signed-zero, normal, and subnormal results. It is distinct from BigInt remainder and from similarly named host-language or RTL operations.
_Avoid_: Modulo, `Math.FMod`, floating-point `mod`, BigInt remainder.

**Floating-point execution scope**:
A bounded execution context that establishes ECMAScript-compatible floating-point rounding and exception behavior while preserving the host's inherited state.
_Avoid_: Custom Win32 arithmetic backend, permanent process FPU mutation, blanket forced-store wrapper.

**Preprocessor**:
A source-to-source transformation applied before the source pipeline lexes and parses source text. JSX is the current preprocessor.
_Avoid_: JSX flag when referring to the general mechanism.

**Source type**:
The setting that chooses whether an entry file is evaluated as script source or module source. It may be explicit, or inferred from the entry file name and, since 0.15.0, from a top-level `import` or `export` in the entry ([ADR 0140](docs/adr/0140-an-entry-with-module-syntax-runs-as-a-module.md)).
_Avoid_: Mode, module mode, script mode.

**Script source**:
Source evaluated with script entry semantics.
_Avoid_: Module source.

**Module source**:
Source evaluated with module entry semantics, including module `this`, imports, exports, and import metadata.
_Avoid_: Script source.

**Runner**:
The CLI host (`GocciaRunner`, named `GocciaScriptLoader` before 0.14) that executes source files, stdin, or `.gbc` artifacts in host mode, or one entry in sandbox mode.
_Avoid_: Script Loader, script executor.

**Host mode**:
The Runner's default mode: source runs against the host filesystem, and what it may reach outside the process is its capability set.
_Avoid_: Loader mode, normal mode.

**Sandbox mode**:
The Runner mode, enabled by `--sandbox`, a copy input, or a trusted `sandbox` config section, in which the entry runs inside an isolated sandbox virtual filesystem initialised from a seed baseline, can import `fs`, `goccia` and `goccia:search`, and may reach only the `net` capability. It reports a structured run result and, on request, a diff. It is the reference host for code that AI agents generate, built on the capability model and runtime extensions any embedder can install. See [Permissions](docs/permissions.md#sandbox-mode) and [Build System](docs/build-system.md).
_Avoid_: Sandbox Runner, `GocciaSandboxRunner`.

**Reference host**:
A host the project ships as an example of what an embedder can build on the engine's capability model and runtime extensions; it is neither the limit of the engine nor its primary audience. Sandbox mode is one.
_Avoid_: Primary product, headline, agent runtime.

**Install mode**:
The Runner mode, enabled by `--add`, `--remove`, `--install`, or `--update`, that resolves provider-package refs and writes the lockfile and then the import map. It runs no script and takes no input files.
_Avoid_: Package manager, install command.

**Bare Script Loader**:
The CLI host that executes through the core engine without attaching the runtime surface.
_Avoid_: Loader profile.

**Test Runner**:
The CLI host (`GocciaTestRunner`) that discovers and runs GocciaScript test files against the built-in Vitest-compatible testing API and reports per-file and aggregate results. See [Testing](docs/testing.md).
_Avoid_: Compliance runner, test harness.

**Benchmark Runner**:
The CLI host (`GocciaBenchmarkRunner`) that runs benchmark files and reports timing and score measurements for one or more suites. See [Benchmarks](docs/benchmarks.md).
_Avoid_: Performance Barometer, profiler.

**REPL**:
The interactive CLI host (`GocciaREPL`) that evaluates entered source in one persistent realm across inputs.
_Avoid_: Runner, shell.

**Differential suite**:
A shared test suite executed both on GocciaScript and on an external runtime in continuous integration, so a behavioral disagreement in either direction fails the build. See [Differential Testing](docs/differential-testing.md).
_Avoid_: Conformance suite, compatibility test.

**Semantics oracle**:
The external runtime whose observed behavior decides the expected result for a differential suite — Vitest for the testing-API suites, Bun for the language suites. An advisory runtime informs a suite without deciding it.
_Avoid_: Reference engine, baseline runtime.

**Drop-in replacement**:
The stated direction of the testing API: that existing Vitest suites run unchanged on the Test Runner. It is the direction, not a finished claim — the current divergences are recorded in [Test Framework API](docs/testing-api.md).
_Avoid_: Vitest compatible as an unqualified claim, full parity.

**Test262 host capability**:
A JavaScript-visible hook exposed on the `Goccia` namespace only by the dedicated `GocciaTest262Runner` conformance host. It is not a core language built-in and not part of the normal runtime surface.
_Avoid_: Runtime global, compatibility flag.

**test262 run**:
One execution of one test262 file in one test262 mode. A file that allows both modes has two runs, non-strict then strict, and a report's pass, fail and timeout counts are counts of runs, not of files.
_Avoid_: Test or case when counting results.

**test262 mode**:
The strictness a test262 run executes in, `non-strict` or `strict`. Every run records its mode, and a report gives per-mode results beside the combined figure.
_Avoid_: Execution mode, strict flag.

**Grading contract**:
The versioned rules that decide whether a test262 run passes, recorded in every report. A grading change that can move a run between pass and fail without an engine change gets a new contract version.
_Avoid_: test262 version, suite pin.

**Compatibility dashboard**:
The `/compatibility` page on the project website, rendered from the generated test262 reports. It is the canonical home of conformance figures; documentation and website copy link to it instead of quoting a pass rate.
_Avoid_: Conformance table, hand-typed pass rate, Performance Barometer.

**Wrapper infrastructure failure**:
A test262 result class for a run that failed outside the conformance contract — a signal-killed engine process, a runner or harness protocol error outside engine execution, or a harness Script that failed before the test ran. It is distinct from a conformance failure and from a timeout, and is gated to zero in continuous integration. See [test262](docs/test262.md).
_Avoid_: Conformance fail, flaky test, harness error.

**Performance Barometer**:
The public view of GocciaScript performance against selected reference engines using retained, versioned benchmark reports. It shows each engine relative to QuickJS, on one CPU at a time, and measures GocciaScript twice: as the interpreter (`GOCCIA_JIT=0`) and as the default build, which runs its JIT on Linux x86-64. Its page is the Performance page, `/performance`. See [ADR 0226](docs/adr/0226-the-barometer-measures-goccia-with-its-jit-and-as-the-interpreter.md) and [ADR 0318](docs/adr/0318-the-performance-page-compares-on-one-cpu-and-sends-one-view.md).
_Avoid_: Leaderboard, competitor ranking.

**Reference engine**:
An independently developed JavaScript engine or runtime measured beside GocciaScript, each with its own reference ratio, to provide external scale and trend context; benchmark reports and ADRs also call it a comparator. A reference engine is not assumed to share GocciaScript's goals or constraints.
_Avoid_: Competitor, baseline engine, target engine.

**Interpreter-class comparator**:
A reference engine that runs with its JIT disabled, `node --jitless` or `jsc --useJIT=false`. It gives interpreter-to-interpreter context ([ADR 0178](docs/adr/0178-awfy-is-timed-warm-engines-alternate-and-interpreter-class-comparators-run-beside-quickjs.md)).
_Avoid_: Target engine.

**Warm timing**:
The AWFY protocol that times a window of measured iterations after in-process warm-up iterations, so a sample is the steady-state time of one iteration. The first warm-up iteration is kept as the cold figure, which no ratio uses ([ADR 0178](docs/adr/0178-awfy-is-timed-warm-engines-alternate-and-interpreter-class-comparators-run-beside-quickjs.md)).
_Avoid_: Cold sample, single-call timing.

**Alternating engine order**:
The benchmark repetition scheme in which each repetition runs the engines in the reverse order of the one before, so over an even number of repetitions each engine of a pair runs first equally often ([ADR 0178](docs/adr/0178-awfy-is-timed-warm-engines-alternate-and-interpreter-class-comparators-run-beside-quickjs.md)).
_Avoid_: Randomized order, fixed order.

**Reference ratio**:
A dimensionless comparison normalized so `1.00×` means aligned performance and a value above `1.00×` means GocciaScript was proportionally slower. For elapsed-time suites it is Goccia time divided by reference time; for score suites it is reference score divided by Goccia score. The Performance Barometer shows the same comparison with QuickJS as the reference and each engine in Goccia's place, so QuickJS is the `1.00×` line ([ADR 0226](docs/adr/0226-the-barometer-measures-goccia-with-its-jit-and-as-the-interpreter.md)).
_Avoid_: Speedup, ranking score.

**Performance trend**:
GocciaScript's time relative to QuickJS over the retained runs on one CPU. A trend line breaks where the corpus, subset, driver, QuickJS version, measured engine set or measurement protocol changed, where the default build gained its JIT, and at a run that did not finish, rather than implying continuity across different measurement contracts.
_Avoid_: North-star trend, per-PR gate, competitive ranking.

**Compile profile**:
The profiler mode (`--profile=compile`) that reports, per source function, lex, parse and compile time and the compiler's work, recorded before execution. It is not part of `--profile=all`. See [Profiling](docs/profiling.md#compile-profile---profilecompile).
_Avoid_: Opcode profile, function profile.

**Profile report**:
A retained performance-review artifact published by main-branch test262 and benchmark runs. It pairs an aggregate entry point — provenance, rollups, ranked hotspots — with detailed per-area profiles that explain a ranked row. A profile report is review material, not conformance evidence and not a gate. See [Profiling](docs/profiling.md) and [test262](docs/test262.md).
_Avoid_: Conformance report, benchmark result, compatibility dashboard input.

**Bundler**:
The CLI host that compiles source to `.gbc` artifacts without executing the program.
_Avoid_: Compiler when referring to the user-facing tool.

### Values And Bindings

**Value**:
The runtime representation of JavaScript data in GocciaScript.
_Avoid_: Object when primitives are included.

**Literal**:
Source syntax that directly denotes a value.
_Avoid_: Runtime value when discussing stored or computed data.

**Scope**:
The lexical context used to resolve bindings and contextual values such as `this`, `super`, and `new.target`.
_Avoid_: Object, namespace.

**Binding**:
A named association in a scope. Most bindings hold a value directly; an import binding indirectly names an exported binding in another module.
_Avoid_: Raw variable.

**Import binding**:
An immutable indirect binding created by a module import that refers to an exported binding in another module. Each read observes the target binding's current value and initialization state.
_Avoid_: Imported value, import snapshot.

**Define**:
Create a new binding in the current scope.
_Avoid_: Assign.

**Assign**:
Change the value of an existing binding.
_Avoid_: Define.

**Realm**:
The ECMAScript execution domain for code: its own intrinsics, global object, global environment, loaded code state, and host-associated resources.
_Avoid_: Runtime, process-wide singleton, prototype cache.

### Functions And Objects

**Native function**:
A GocciaScript-callable function whose body is implemented in Pascal. It may come from the engine, a runtime extension, or an embedding host.
_Avoid_: Built-in when the function is host-provided rather than language-provided.

**User-defined function**:
A function whose body is written in GocciaScript source. This includes arrow functions and opt-in compatibility functions.
_Avoid_: User function, if arrow-only behavior is not intended.

**Arrow function**:
A source-level `=>` function with lexical `this`.
_Avoid_: User-defined function when lexical `this` is the important distinction.

**Ordinary function**:
A non-arrow source-defined function with call-site `this` semantics.
_Avoid_: Arrow function, method.

**Method**:
A class or object shorthand function that receives its call-site receiver as `this`.
_Avoid_: Arrow method.

**Compatibility flag**:
An explicit boolean switch, a field of the engine's `Profile` and a canonical `compat-*` CLI flag or config key on the CLI hosts, that enables an ECMAScript form the recommended profile leaves out or a new Annex B surface ([ADR 0177](docs/adr/0177-annex-b-is-part-of-the-test262-conformance-target.md)). It is supported customization, not an escape hatch.
_Avoid_: Feature flag when the option exists for compatibility semantics.

**Compatibility flag set**:
The aggregate source-pipeline setting that carries enabled compatibility flags together, such as `compat-asi`, `compat-var`, `compat-function`, or `compat-non-strict-mode`.
_Avoid_: Separate compatibility booleans when a caller is passing the whole parser compatibility policy.

## Flagged Ambiguities

**Runtime**:
Use **Runtime** for the host integration layer. Use **runtime value**, **runtime behavior**, or **runtime error** when speaking generically about behavior during execution.

**Execution mode, executor, tree-walk execution**:
Retired in 0.15.0, when the tree-walk interpreter, the `--mode` option and the executor were removed. Use them only for releases up to 0.14 and in historical records such as ADRs; say **bytecode execution**, **engine**, or **Goccia VM** for current behavior.

**test262 mode vs execution mode**:
Use **test262 mode** only for the strictness of a test262 run. It is unrelated to the retired execution mode (`--mode`, still rejected), to the Runner's host, sandbox and install modes, and to `--profile-mode`.

**Read-only path vs copy input**:
Use **read-only path** only for a virtual-filesystem path whose changes fail with `EROFS`. A `--copy` input is not read-only: the script may change it, and the change is discarded rather than written back.

**Option vs flag**:
Use **CLI option** as the umbrella term. Use **CLI flag** only for boolean options; call value-taking controls such as `--source-type=module`, `--output=json`, and `--timeout=1000` options.

**Config key vs config value**:
Use **config key** for the field name in a config file. Use **config value** for the assigned value and the selected setting it configures.

**Entry file vs input file**:
Use **entry file** for the initial script or module file path that starts a single program run. Use **input file** for files processed by batch-style tools or per-file result envelopes.

**Native vs built-in**:
Use **native function** for Pascal-backed callables. Use **built-in** for APIs supplied by GocciaScript. Use **core language built-in** or **runtime global** when availability matters.

**Runtime surface vs runtime global vs capability set**:
Use **runtime surface** for the aggregate host-exposed set of APIs. Use **runtime global** for one JS-visible global installed by a runtime extension. Use **capability set** for what those APIs may reach outside the process.

**Function vocabulary**:
Use **user-defined function** for source-defined functions in general. Use **arrow function**, **ordinary function**, or **method** only when that semantic distinction matters.

**Runner**:
Use **Runner** for `GocciaRunner`, and **host mode** or **sandbox mode** when the distinction matters. Use **Script Loader** only for the pre-0.14 name and for `GocciaScriptLoaderBare`. Avoid **script executor** except when describing the generic act of executing source.

**Frontend/backend terminology**:
Avoid frontend/backend terminology in GocciaScript architecture. Use **source pipeline** for lexer/parser/AST work and **CLI host** for command-line programs.

## Example Dialogue

Dev: Should `fetch` be registered by the engine?
Domain expert: No. `fetch` is a runtime global installed by a runtime extension, usually through the loader runtime profile.

Dev: Is this an executor bug?
Domain expert: GocciaScript has no executor since 0.15.0. If the AST is right but the bytecode is wrong, it is a compiler bug; if the bytecode is right but running it goes wrong, it is a VM bug. If Vitest or Bun disagree with GocciaScript on the same test, check the language behavior against the spec first.

Dev: Is `--source-type=module` a flag?
Domain expert: No. It is a CLI option because it takes a value. `--print` is a CLI flag because it is boolean.

Dev: Is `"source-type"` a config option?
Domain expert: Call `"source-type"` the config key. Call `"module"` the config value.

Dev: Should this JSON envelope say entry files?
Domain expert: If it reports every file a batch run processed, say input files. Use entry file only for the initial program path.

Dev: Is `--source-type=module` module mode?
Domain expert: No. It sets the source type to module source.

Dev: The callback is a built-in function because it is written in Pascal, right?
Domain expert: It is a native function because it is Pascal-backed. It is only a built-in if the engine or runtime surface provides it as part of GocciaScript.

Dev: Can this test say "user function"?
Domain expert: Prefer "user-defined function" unless the test specifically means an arrow function, ordinary function, or method.
