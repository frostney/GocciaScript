# Contributing to GocciaScript

**This is the contributing guide for every contributor**—human or AI. One standard; no separate "agent rules" vs "human rules" for what may be merged.

## Guides

| Guide | What it covers |
|-------|---------------|
| [Workflow](docs/contributing/workflow.md) | Local setup, GocciaScript change steps, PR-title/changelog rule, review and CI specifics, verification, where `main` is delivered after a merge |
| [Code Style](docs/contributing/code-style.md) | Pascal naming, constants, spec annotations, generics, hash maps, file organization |
| [Tooling](docs/contributing/tooling.md) | Auto-formatting, Lefthook, editor config, platform-specific pitfalls |
| [Benchmark Driver Temp Directories](docs/contributing/temp-directories.md) | How the benchmark drivers remove their temp directories, and how to remove a leftover safely |
| [Memory Caps on a Shared Linux Machine](docs/contributing/memory-caps.md) | How to cap and budget heavy runs so a runaway is unlikely to reach the machine-wide OOM killer, and how to read a kernel OOM report |
| [The C Interface's Definition](docs/contributing/library-interface.md) | How libgoccia's C interface is defined, generated, changed and numbered |
| [CLI Conventions](docs/contributing/cli-conventions.md) | Stdin and no-argument rules, exit codes, stdout/stderr discipline, help output |

## Documentation

When your change affects behavior visible to users or contributors, update the relevant documentation:

| Change type | Update |
|-------------|--------|
| New language feature | [docs/language.md](docs/language.md) + [docs/built-ins.md](docs/built-ins.md) if it adds API surface |
| New built-in type | [docs/built-ins.md](docs/built-ins.md) + follow the [Adding Built-in Types](docs/adding-built-in-types.md) checklist |
| New `goccia:` module | [Adding a `goccia:` Module](docs/adding-host-modules.md) |
| Architecture change | The relevant `docs/` file ([architecture.md](docs/architecture.md), [bytecode-vm.md](docs/bytecode-vm.md), [core-patterns.md](docs/core-patterns.md), etc.) |
| New design decision | ADR under [docs/adr/](docs/adr/), its number taken with `npx tsx scripts/adr.ts new "<title>"` ([Numbering](docs/adr/README.md#numbering)) |
| User-facing feature | [README.md](README.md) |
| New page under `docs/`, other than an ADR | Its place in the site's docs menu, in [`docs-groups.ts`](website/src/lib/docs-groups.ts) |
| Workflow or style change | The relevant file under [docs/contributing/](docs/contributing/) |

**Documentation standards:**

- **Executive summary** — Every `docs/` file except ADRs and spikes must include a `## Executive Summary` heading with 3–6 bulleted key points, placed after the title and subtitle. Root-level files (README, CONTRIBUTING, AGENTS) are navigation entry points and are exempt. An italic subtitle alone does not satisfy this requirement.
- **No duplication** — Each topic has one authoritative document with the full detail. Other documents that reference it use a one-liner and link back. Do not maintain the same content in two places.
- **No hand-typed conformance numbers** — Never type a test262 pass rate, pass count, or percentage into documentation or website copy. Link the [compatibility dashboard](https://www.gocciascript.dev/compatibility) or render the figure from the generated reports; a frozen number is stale by the next main-branch run. `scripts/check-conformance-claims.ts` enforces this in the pre-commit hook and in CI (pull requests and pushes to `main`). The script's header lists what it scans: markdown anywhere, the website, `scripts/` and the workflows. A deliberate version-stamped figure needs an explicit `conformance-claim-ok: <reason>` comment, placed on the claim line or on the nearest non-blank line above it.
- **No performance targets** — Public text (the README, `VISION.md`, `docs/`, the website, issues and release notes) reports measured performance and sets no performance target.
- **Spikes are snapshots** — Files under `docs/spikes/` are point-in-time investigation records. Do not update them after the initial creation; if findings change, add a new ADR and link to it.
- **Decision records are immutable** — Each ADR under `docs/adr/` records what was decided at that point in time. Do not retroactively update ADRs to match the current implementation. If the implementation changes, add a new ADR with the new decision. Links from ADRs to other docs may be updated if targets are renamed.

### How we describe GocciaScript

These rules apply to the README's first screen, the website and `llms.txt`:

- **Lead with what it is for, then the evidence.** First what it is (a configurable JavaScript engine to embed, where the host sets the language features, the capabilities and the limits; [VISION.md](VISION.md) says the same at length), then what a reader can check: the live test262 result, the tests and differential suites, the nightly fuzzing and memory checks, the weekly GC stress, the prebuilt binaries, and that it runs in production behind [Shotcup](https://shotcup.dev). Stars and the implementation language are never the only signals on a page.
- **State each trade-off as a choice and what it buys.** FreePascal gives native binaries with GocciaScript's own compiler, VM and collector and nothing underneath; the recommended profile keeps new code explicit, and each core form it disables has a flag a host can turn on.
- **The agent sandbox is a reference host, not the headline.** `GocciaRunner`'s sandbox mode is described as a reference host and an example of what an embedder can build on the capability model; it is never the lead, and no page outside the sandbox host's own pages presents agents as the primary audience.
- **State the capability boundary as a rule.** For Node.js compatibility, CommonJS, `node:` modules and Web APIs, say that GocciaScript provides a capability when it fits the vision and cannot be shimmed in userland, and leaves what userland can shim to userland, and state only that rule: how-to detail such as bringing a package in belongs in [Module Resolution](docs/module-resolution.md), not in positioning copy. Never word it as Node compatibility being a non-goal or GocciaScript not being a Node.js host.
- **Say only what CI enforces.** Check the workflow before you write a claim, and word it to match: test262 runs on every pull request that changes the engine and fails it only on a regression against main, not on the failures main already has; fuzzing and the memory checks run nightly, not per change.
- **Status is one neutral line with what it means.** Pre-1.0: the host API and command-line flags may change between releases, so pin a version.
- **Figures stay live.** A conformance figure comes from the published reports (the dashboard, a rendered value or the badge), as the rule above requires.

`docs/` files are about the GocciaScript project (engine, language, runtime). Contributing guides are about FreePascal contribution standards. Match the voice and structure of the target document.

## Readiness and Completion

Before implementation, use [DEFINITION_OF_READY.md](DEFINITION_OF_READY.md) to confirm the work is ready to start. Before handoff or PR, use [DEFINITION_OF_DONE.md](DEFINITION_OF_DONE.md) to confirm the change is complete.

## Implementation principles

- **Change the owning layer, not a parallel path** — Follow the known-good-route [`deliver` skill](.agents/skills/deliver/SKILL.md), which sets the engineering bar. In GocciaScript, the owning layer and any shared helper must fit [Architecture](docs/architecture.md), [Core Patterns](docs/core-patterns.md), and [Code Style](docs/contributing/code-style.md).
- **Verify against the official spec** — For ECMAScript behavior, check the current official ECMA-262 text before implementing or reviewing semantics. Use spec comments as described in [Code Style](docs/contributing/code-style.md#ecmascript-spec-annotations), but do not treat comments as a substitute for reading the spec. When behavior is ambiguous or bug reports appear to conflict with the spec, compare against other JavaScript engine implementations such as V8, SpiderMonkey, JavaScriptCore, or Node.js before deciding the expected behavior.

## Critical rules

These rules **must** be followed when modifying the codebase:

### 1. An Engine Belongs to Its Thread

The engine's state (heap, atoms, shapes, stacks, built-ins, the job queue) lives in thread variables (`Goccia.Engine`): an engine (`TGocciaEngine`) stays on the thread that created it and shares nothing with any other, so a value never crosses threads or engines. A thread can have several engines, whose thread variables are saved and loaded as calls change between them ([Thread State](docs/core-patterns.md#thread-state) says how to mark one). Code outside `source/engine` keeps its state in explicit parameters and objects rather than in global mutable state. See [Architecture](docs/architecture.md) and [Engine design](docs/engine/design.md).

### 2. Root Values Across Allocations

The collector moves young cells, so a `TValue` held only in a Pascal local is stale after any allocation. Root it on the temporary root stack (`PushRoot`, read back with `RootAt`, released with `PopRoots`) or re-read it from a rooted place:

```pascal
// Correct
PushRoot(Value);
Other := StrFromUnicode('text');   // may collect
Value := RootAt(TempTop - 1);
PopRoots(1);

// WRONG — Value may point at a moved or freed cell
Other := StrFromUnicode('text');
UseValue(Value);
```

`scripts/engine/gcstress.sh` finds the misses ([Tooling — GC stress](docs/contributing/tooling.md#gc-stress)), and the engine's [working rules](docs/engine/README.md#working-rules) list the rest.

### 3. Testing Requirements

JavaScript end-to-end tests are the **primary** way of testing GocciaScript. When implementing a new feature or fixing a bug:

- Add JavaScript tests under the `tests/` directory, following the existing directory structure.
- For real-network fetch behavior that needs a live listener, use the existing
  `scripts/fetch-e2e.sh` JavaScript runner and `scripts/fetch_test_server.py`
  loopback fixture instead ([Testing](docs/testing.md) names the one for
  HTTP/2). The `cli` job runs this check on main (not on
  Windows) and on every pull request that changes a file it reads; the
  ordinary `tests/` suite has no server fixture. Add native HTTP client tests
  for the shared transport boundary as well.
- **One method per file** — each test file focuses on a single method or operation.
- **Edge cases are co-located** — edge case tests belong in the same file as the happy-path tests.
- **Pascal unit tests leave nothing in the temp folder** — remove a tree with `RemoveTempTree` and check with `lwpt test` ([Temp Directories in Pascal Tests](docs/testing.md#temp-directories-in-pascal-tests)).
- Always verify changes by running the JavaScript suite:

  ```bash
  bash fixtures/ffi/build.sh   # once in a new checkout: the library the FFI tests load
  lwpt build testrunner
  ./build/GocciaTestRunner -P tests
  ```

  `-P` accepts the test configs' permission requests for that run only and
  never touches the trust store. AI assistants always use it and never run
  `--trust`, which writes the user's per-user trust store and is the user's
  decision. If you prefer to trust the suite once, run
  `./build/GocciaTestRunner --trust tests/` per checkout or worktree (again
  after a permission block changes) and drop `-P`. See
  [Permissions: Config trust](docs/permissions.md#config-trust).

See [docs/testing.md](docs/testing.md) for the full testing guide including directory structure, naming conventions, and platform-specific rules.

### 4. Language Profile and Restrictions

GocciaScript's recommended profile deliberately keeps selected implemented
ECMAScript forms behind compatibility or unsafe opt-ins, and new Annex B
surfaces go behind a compatibility flag
([ADR 0177](docs/adr/0177-annex-b-is-part-of-the-test262-conformance-target.md)).
Do **not** remove those gates or add deferred features without an explicit
project decision. See
[docs/language.md](docs/language.md) for the implementation, profile, and
compatibility-path detail.

### 5. Speculative Parser Probes Must Be Able to Back Out

The parser decides several constructs by trying one reading, then rewinding when
it does not fit — generic arrow functions, arrow return types, and call-site type
arguments all work this way. A probe runs over source whose shape is not yet
known, so **code reached from inside a probe must never raise**. Report the
problem from the committed parse instead, once the parser has decided what it is
looking at.

Raising inside a probe turns valid JavaScript into a `SyntaxError`. The
arrow-return-type probe reaches the ternary `c ? (a, b) : d << 2`, collects
`d << 2` as a would-be return type, and rewinds; a validator that rejected
`<<` there failed the whole file. Minified bundles are full of such shapes, so
the first sign of this is usually a third-party corpus that stops parsing rather
than a first-party test.

Type annotations already carry the committed/probed distinction: pass
`ARequireType` when the call site has consumed a `:` and is no longer guessing,
and validate only then. See [docs/type-annotations.md](docs/type-annotations.md).

## Quick reference

See [Build System](docs/build-system.md) for the full build, run, test,
benchmark, bundler, and configuration command reference.

## Further reading

- **[README.md](README.md)** — What GocciaScript is, how to get started, and the [documentation index](README.md#documentation)
- **Engine docs** — [Architecture](docs/architecture.md), [Bytecode VM](docs/bytecode-vm.md), [Core patterns](docs/core-patterns.md)
- **[AGENTS.md](AGENTS.md)** — Agent-only operating manual for coding assistants
