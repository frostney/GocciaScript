# Build System

<!-- doc-length-limit: 1040 -->
<!-- This is the authoritative command reference (build targets, CLI options,
     config-file behaviour) and grows with each runtime feature, so it carries
     a higher line budget than a human-narrative doc. Keep it dense and
     reference-shaped rather than splitting the single source of truth. -->

*For contributors setting up their development environment or troubleshooting builds.*

## Executive Summary

- **One tool** — [lwpt](https://github.com/frostney/lwpt) builds, tests and formats the project from `lwpt.toml`; no Make, CMake or npm required ([ADR 0355](adr/0355-gocciascript-is-an-lwpt-package.md))
- **Two modes** — development (the default) and `--mode release` (stripped, smart-linked); the engine's programs are optimized in both
- **CI/CD** — `ci.yml` for main/tags (full platform matrix; a merge that changes only the website or documentation [starts none](#which-merges-start-ci-and-engine)), `pr.yml` for PRs (ubuntu-latest x64, with benchmark comparison, plus the i386-win32 programs with a check of their SafeSEH inputs and that target's Pascal tests)
- **Auto-formatter** — `lwpt format`, which a Lefthook pre-commit hook runs
- **No clean builds** — lwpt compiles into directories of its own and reuses a result only when the compiler, the options and every source are the same

What this page says of lwpt is what this repository sets; lwpt's [build guide](https://github.com/frostney/lwpt/blob/main/docs/user/build-system.md) describes the commands, the cache and the manifest in full. Win32 builds also apply [audited SafeSEH metadata](contributing/win32-safeseh.md).

This file is the authoritative command reference for local builds and CLI usage. Root-level files such as `README.md`, `CONTRIBUTING.md`, and `AGENTS.md` link here instead of duplicating the complete command list. On Linux and macOS a path on the command line (a positional file, a path option, an import scope's `node_modules=<dir>`, an `--alias`, `--add`, `--remove` and `--update`, and `--module`'s name) is read as the UTF-8 of its bytes in every locale, as every file name is: an argument whose bytes are not UTF-8 fails with status 2 and `[<option>] <value>: the path's bytes are not UTF-8, and a file name is UTF-8 in every locale`, and a run from a working directory whose name is not UTF-8 with status 2 and `the working directory's name is not UTF-8: <path>; run from a directory whose name is UTF-8`, each byte outside UTF-8 shown as `\xHH`, and a run from one whose name the system does not give (deeper than the 4,096 bytes Linux gives) with status 2 and `the working directory's name cannot be read: <reason>; run from another directory`; `--help` answers before each ([ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md), [ADR 0366](adr/0366-a-module-name-or-import-map-key-argument-is-utf-8-in-every-locale-and.md)).

## Prerequisites

See [Build from source](../README.md#build-from-source) in the README for the commands that install both.

- **lwpt** 1.0 or later on the `PATH`. Its packages are committed in `.lwpt/`, so a checkout builds without a network.

- **FreePascal 3.3.1** from [fpc-toolchain](https://github.com/frostney/fpc-toolchain), the build [`toolchain.lock`](../toolchain.lock) pins: the engine needs its native-TLS threadvars and code generator fixes. Install it with fpc-toolchain's `install.sh --lock toolchain.lock` ([Build from source](../README.md#build-from-source)). lwpt compiles with the `fpc` on the `PATH` and stops when it is not version 3.3.1. Every build of 3.3.1 answers that version, so `scripts/hooks/check-toolchain.pas` runs before each build and test run and warns when `fpc -iW` is not the build the lock pins. Moving to another build follows the paragraph under [Compiler in CI](#compiler-in-ci). The applications also build for WebAssembly ([WebAssembly](webassembly.md)).

- **instantfpc** — comes with FreePascal and runs `safeseh.pas` and the scripts in `scripts/hooks/`. lwpt gives each script it starts a cache directory of its own. A script you start yourself uses the per-user cache (`~/.cache/instantfpc`), which names an entry after the script's file, so two worktrees that start one at the same time can collide: pass `--set-cache` with a directory in the checkout, as `safeseh.pas`'s first line does.

The applications run on the engine, which builds with FreePascal only; Delphi support is planned for a later release ([ADR 0188](adr/0188-the-delphi-projects-and-the-wasm-test-runner-leave-with-the-old-engine.md)).

## Build Commands

### Build Modes

```bash
lwpt build runner                     # Development build (the default)
lwpt build --mode release runner      # Release build
lwpt build --mode release             # Release build of all programs
```

`--mode release` strips a program and links only the code it uses; a development build keeps line numbers. The engine's programs are optimized and without range, stack and assertion checks in both modes ([Compiler Flags](#compiler-flags)). The engine's binaries take `--gc-stress` and `--gc-verify` at run time, and `scripts/engine/gcstress.sh` runs them under small nurseries (see [Engine](engine/README.md)). For a program linked with its code at other addresses, as a placement control, build `benchmarkrunner-layouts` or `runner-layouts` ([Code layouts](code-placement.md#code-layouts)).

### Build Everything

```bash
lwpt build                  # Development build of all programs
lwpt build --mode release   # Release build of all programs
lwpt build --list           # Name every entry
```

`lwpt.toml` has an entry (`[build.<name>]`) for each program. A build without names builds each entry except those with `default = false`: the recorders below, the fault-injection, fuzzing and layout variants, the Win32 exception probes and the WebAssembly programs. Name one to build it.

Each application embeds the engine's JavaScript preludes compiled. lwpt builds `<name>-recorder` first, the program for this machine without them; `scripts/hooks/prelude-snapshot.pas` runs it once and writes the include `<name>` compiles in. The variants of a program, such as `<name>-faults`, share its recorder and its include, and one `lwpt build` can name them together.

### What a Build Writes First

Five scripts run before every build (`[prebuild]`), and all but the last before every test run (`[pretest]`):

| Script | What it does |
|--------|--------------|
| `scripts/hooks/check-toolchain.pas` | Warns when the compiler is not the build `toolchain.lock` pins |
| `scripts/generate-preludes.pas` | Brings each prelude's [committed include](adding-built-in-types.md#a-new-prelude-file) in `source/generated` up to date |
| `scripts/hooks/version-include.pas` | Writes git's version, the commit and the date to `build/generated/Goccia.Version.Generated.inc` |
| `scripts/hooks/test262-corrections.pas` | Brings the test262 corrections in `source/generated/Goccia.Test262Corrections.inc`, which is committed, up to date |
| `scripts/library/generate-interface.pas` | Brings the [library interface's](contributing/library-interface.md) committed files up to date |

`build/generated` comes before `source/generated` on the include path, so this repository's programs carry the version from git, and a project that compiles the engine from source gets the committed include with the last release's version. The date is today's, or `GOCCIA_BUILD_DATE` (`yyyy-mm-dd`) when it is set.

After a program is linked, `scripts/hooks/finish-program.pas` applies and checks a Win32 program's [SafeSEH table](contributing/win32-safeseh.md) and keeps its map in `build/maps/<mode>/`, runs `scripts/engine/tlsscan.py` over an engine program for Linux x86-64, and gives GocciaRunner and GocciaREPL for macOS a main thread with the 64 MiB stack a file's thread has.

### Build Specific Components

```bash
lwpt build repl             # Interactive REPL
lwpt build runner           # Runner (host mode and sandbox mode)
lwpt build loaderbare       # Bare Script Loader (core engine only)
lwpt build fuzzharness      # Fuzz harness
lwpt build testrunner       # JavaScript test runner
lwpt build test262runner    # Native Test262 conformance runner
lwpt build tomlcompliancerunner yamlcompliancerunner # Native TOML and YAML compliance runners
lwpt build benchmarkrunner  # Performance benchmark runner
lwpt build bundler          # Bundler (compile to .gbc)
lwpt build engine           # The engine's own command-line binary, build/engine/goccia
```

During development, always name the needed entries and run only the relevant test files or directories; the contribution gate still requires the full JavaScript suite.

### Run Pascal Tests

```bash
lwpt test                                          # Compile and run every *.Test.pas program
lwpt test source/shared/Goccia.HashMap.Test.pas    # Selected programs
lwpt test --mode release                           # With the release flags, as CI does
lwpt test --bail=1                                 # Stop at the first failure
```

Each program runs with an empty temp folder of its own and fails when it leaves anything there ([Temp Directories in Pascal Tests](testing.md#temp-directories-in-pascal-tests)). The FFI tests load `fixtures/ffi/libfixture.*`: build it first with `bash fixtures/ffi/build.sh`, which needs a C compiler.

### Cross-compiling

`FPC_TARGET_CPU` and `FPC_TARGET_OS` select another target the toolchain has units for (`install.sh --targets`):

```bash
FPC_TARGET_CPU=i386 FPC_TARGET_OS=win32 lwpt build --mode release runner
```

The prelude snapshot holds the same bytes on every platform, so its recorder is still built for this machine. A target's library directories belong in FPC's own configuration file, which `PPC_CONFIG_PATH` can replace: `.github/actions/setup-lwpt/link-config.sh` writes one for CI. The WebAssembly entries name their target themselves ([WebAssembly](webassembly.md#building)).

### No Clean Builds

lwpt compiles each program into a private directory and publishes it when it is linked. A reused result or unit has the compiler, the options and the content of every source in its key, so a branch switch, a merge or another compiler build cannot leave a stale one behind. A failed compile is a problem in the reported source line. `--clean` compiles everything again from empty directories, and `--no-cache` neither reads nor writes the cache.

### Compile and Run

```bash
lwpt build runner && ./build/GocciaRunner ./example.js
printf "const x = 2 + 2; x;" | ./build/GocciaRunner
printf 'import { bench, group } from "goccia:microbench"; group("stdin", () => { bench("sum", () => 1 + 1); });\n' | ./build/GocciaBenchmarkRunner --source-type=module
```

`GocciaRunner` and `GocciaScriptLoaderBare` are silent about the script's last evaluated value unless you pass `--print`. For local dev that's fine; for CI scripts and shell pipelines that previously parsed `Result: <value>` from the runner's stdout, pass `--print` and parse the bare value on the line after the timing banner — or switch to `--output=json` and read the `result` field, which is always populated regardless of `--print`. In `GocciaRunner`, host and sandbox mode alike, the value is converted while the run's engine is still alive and counts as part of the run: a `toString`, `valueOf`, `Symbol.toPrimitive` or `toJSON` it calls runs under `--timeout` and `--max-instructions`, and an error it throws fails the run like the script's own (a Symbol, which has no string form, fails `--print` with a `TypeError`). The timing banner's `Total` (and `timing.total_ns` in JSON) is end to end: from before the engine is created to the end of the run, so it includes engine boot as well as the lex, parse, compile, and execute phases listed beside it.

Leading Unix shebang lines such as `#!/usr/bin/env goccia` are treated as comments by the lexer, so executable scripts can be run directly without preprocessing.

For a smaller runtime surface without the loader runtime profile, build and run the Bare Script Loader:

```bash
lwpt build loaderbare && ./build/GocciaScriptLoaderBare example.js
printf "Goccia.version;" | ./build/GocciaScriptLoaderBare --print
```

Run a pinned Test262 checkout with the dedicated native runner:

```bash
lwpt build test262runner
./build/GocciaTest262Runner \
  --suite-dir=/path/to/test262 \
  --jobs=4 \
  --output=test262-results.json
```

See [Test262 Harness Contract](test262.md) for shard, profile, host, and report
semantics.

Coverage and profiling output are available from the runner:

```bash
./build/GocciaRunner example.js --coverage --coverage-format=lcov --coverage-output=coverage.lcov
./build/GocciaRunner example.js --profile=all --profile-output=profile.json
```

### Compile and Test

```bash
lwpt build testrunner
bash fixtures/ffi/build.sh  # once in a new checkout: the library the FFI tests load
./build/GocciaTestRunner -P tests
```

The folder-configured FFI JavaScript tests need the fixture library for the
current platform: build it with `bash fixtures/ffi/build.sh`, which needs a C
compiler.

Useful test-runner forms:

```bash
./build/GocciaTestRunner -P tests --heap-snapshots --silent --no-progress
./build/GocciaTestRunner -P tests --no-progress --exit-on-first-failure --silent
./build/GocciaTestRunner -P tests --output=results.json --log=test-console.log
./build/GocciaTestRunner -P tests --coverage --coverage-format=lcov --coverage-output=coverage.lcov
```

### Execution Mode

Every execution tool compiles source to Goccia bytecode and runs it in the Goccia VM; there is no other execution mode to select. GocciaScript 0.15.0 removed `--mode` and the `"mode"` config key without an alias. Any `--mode` option, with or without a value, fails with status 2, as does a `"mode"` key in a config file, and the message names the release. `GocciaScriptLoaderBare` and `GocciaTest262Runner` reject `--mode` the same way:

```text
Error: --mode was removed in GocciaScript 0.15.0; bytecode is the only execution mode, so drop the option
Error: /repo/goccia.json: "mode" was removed in GocciaScript 0.15.0; bytecode is the only execution mode, so drop the key
```

The capability flags and keys removed in 0.14.0 are listed in [Permissions — Removed flags and keys](permissions.md#removed-flags-and-keys).

```bash
# Execute a script
./build/GocciaRunner example.js
printf "const x = 2 + 2; x;" | ./build/GocciaRunner --print

# Load and execute a pre-compiled .gbc file
./build/GocciaRunner output.gbc

# Emit structured JSON for programmatic consumers
printf "console.log('hi'); 2 + 2;" | ./build/GocciaRunner --output=json
# Emit a smaller JSON envelope without build, memory, stdout, or stderr.
# Console output remains in the normalized `output` array; errors stay in `error`.
printf "console.log('hi'); 2 + 2;" | ./build/GocciaRunner --output=compact-json

# `compact-json` is recognised by every runner that emits JSON.
# - GocciaTestRunner: pass it as the value of --output. `--output=json` and
#   `--output=compact-json` emit JSON to stdout (suppressing the human-readable
#   summary); any other --output value is treated as a file path that receives
#   the full JSON envelope.
./build/GocciaTestRunner -P tests --output=compact-json
# - GocciaBenchmarkRunner: pass it as the value of --format alongside the
#   existing console/text/csv/json options. `--output=<path>` still selects the
#   destination file when provided.
./build/GocciaBenchmarkRunner benchmarks --format=compact-json --output=out.json

# Inject globals from the CLI
printf "x + y;" | ./build/GocciaRunner --global x=10 --global y=20 --print
printf "name;" | ./build/GocciaRunner --globals=context.json --output=json
printf "name;" | ./build/GocciaRunner --globals=context.json5 --output=json
printf "name;" | ./build/GocciaRunner --globals=context.toml --output=json
# `--global name=value` parses the value as JSON and keeps it as a string when that fails; `--globals=file` accepts JSON, JSON5, TOML, or YAML by file extension, and a JavaScript or TypeScript module, each of whose named exports becomes a global. GocciaTestRunner accepts both — that is how a suite gets `process` (docs/testing-api.md).
# Injected globals can override earlier injected values, but not built-in globals like console

# Load an explicit import map
./build/GocciaRunner app.js --import-map=imports.json

# Add one-off import-map-style aliases from the CLI (relative targets use the invocation directory, a config's "alias" the config's own)
./build/GocciaRunner app.js --alias @/=./src/ --alias config=./config/default.js

# Grant capabilities beyond the project's own imports (all denied by default;
# see docs/permissions.md for scopes, config blocks, and what each binary honors)
./build/GocciaRunner app.js --allow-read=../shared --allow-net=api.example.com
./build/GocciaRunner app.js --allow-ffi=./libs/libcalc.so

# Import lockfile-pinned github: packages named in the import map, and refuse
# the network when one is not cached (see docs/provider-imports.md)
./build/GocciaRunner app.js --allow-import=github:acme --cached-only

# Pin a provider package, or re-check every pin in CI (install mode)
./build/GocciaRunner --add lib=github:acme/lib@v1.0.0/index.js
./build/GocciaRunner --install --frozen --check-refs --allow-import=github:acme

# Resolve bare specifiers against node_modules (see docs/module-resolution.md).
# The plain scope walks up from each importing file; =<dir> caps the walk at that directory.
./build/GocciaRunner app.js --allow-import=node_modules
./build/GocciaRunner app.js --allow-import=node_modules=./project

# The same module-resolution and virtual-module flags are available on the shared CLI hosts.
./build/GocciaTestRunner -P tests --import-map=imports.json --alias @/=./tests/helpers/
./build/GocciaBenchmarkRunner benchmarks --import-map=imports.json
./build/GocciaREPL --import-map=imports.json

# REPL supports the same engine options as the runner:
./build/GocciaREPL --log=repl.log           # Console log capture
./build/GocciaREPL --max-stack=5000          # Custom call stack depth limit
./build/GocciaREPL --max-memory=10MiB        # GC heap limit
./build/GocciaREPL --timeout=5s              # Applied to each evaluated input

# When no import map is named, the CLI walks up from the entry file's directory
# and uses the imports of the first goccia.json it finds.
printf 'import { add } from "@/math"; add(1, 2);' | ./build/GocciaRunner

# Abort long-running scripts, their parse and compile included (500ms, 5s, 2m, or plain milliseconds): "Fatal error: file timed out after 100ms"
printf "const f = () => Promise.resolve().then(f); f();" | ./build/GocciaRunner --timeout=100ms

# Abort after a fixed number of bytecode instructions
printf "const f = () => Promise.resolve().then(f); f();" | ./build/GocciaRunner --max-instructions=1000000

# Set call stack depth limit (default and 0: the engine's bound of 200,000 nested calls)
./build/GocciaRunner example.js --max-stack=5000
./build/GocciaRunner example.js --max-stack=0

# Write .map source map alongside execution
./build/GocciaRunner example.jsx --source-map

# Control parallel worker threads (default: CPU count, GocciaBenchmarkRunner one file at a time)
./build/GocciaRunner example.js --jobs=4
./build/GocciaTestRunner -P tests --jobs=4
./build/GocciaBenchmarkRunner benchmarks --jobs=4

# Split a single input file (or stdin) on `---` separator lines and dispatch
# each section as an independent file across the worker pool
./build/GocciaRunner scenarios.js --multifile
./build/GocciaTestRunner suites.js --multifile --jobs=4
mkdir -p dist   # the output root must already exist
./build/GocciaBundler scenarios.js --multifile --output=dist/
printf '1;\n---\n2;\n---\n3;\n' | ./build/GocciaRunner --multifile

# Run benchmarks
./build/GocciaBenchmarkRunner benchmarks
printf 'import { bench, group } from "goccia:microbench"; group("stdin", () => { bench("sum", () => 1 + 1); });\n' | ./build/GocciaBenchmarkRunner - --source-type=module
```

### `--multifile` (split a single input on `---` separators)

When `--multifile` is set, each input — whether a file or stdin — is scanned for lines whose trimmed content equals exactly `---`. If any such separator is present, the input is split at those lines and each section is dispatched through the regular worker pool as if it were its own input file. Sections execute in fully isolated `TGocciaEngine` instances, so per-section state (intrinsic prototype mutations, top-level bindings) cannot leak across sections.

**Section naming.** The `[partN]` suffix (1-indexed) is appended to the input name:

- File `foo.js` with three sections produces `foo[part1].js`, `foo[part2].js`, `foo[part3].js`. The suffix is inserted *before* the extension so `ExtractFileExt`, `ChangeFileExt`, JSX/`.tsx` dispatch, and the bundler's `.gbc` output naming continue to work without any per-site changes.
- Stdin with three sections produces `<stdin>[part1]`, `<stdin>[part2]`, `<stdin>[part3]`. The suffix is appended (no extension to insert before).
- Section names appear as the `fileName` field in JSON output, in error messages, in coverage reports, and in source maps.

**Separator semantics.** A line is a separator iff its trimmed content equals `---` exactly; a line ends at LF, CR, CR LF, U+2028 or U+2029, as it does for an error's position. `----`, `--- comment`, and `---abc` are not separators. Empty leading and trailing sections are dropped silently (a file that starts or ends with `---` does not produce empty sections), as are sections between consecutive separators. A file with no separator is treated as a single section, so `--multifile` is safe to enable globally via `goccia.json`.

**Per-runner behaviour.**

- `GocciaRunner` runs each section in a fresh engine; results appear separately in human-readable output and as separate `files[]` entries in `--output=json`.
- `GocciaTestRunner` runs each section as a separate test file; the aggregate counts (`totalFiles`, `totalTests`, etc.) include every section.
- `GocciaBundler` emits one `.gbc` per section. `--output=<file>` is rejected with `--multifile` because the input may expand to multiple outputs; pass a directory instead.
- `GocciaBenchmarkRunner` produces one file entry per section in the report.
- `GocciaREPL` accepts `--multifile` for symmetry but ignores it (the REPL takes no file arguments).

**Combining with other options.** `--source-map=<file>` is rejected with `--multifile` for the same reason as the bundler's `--output=<file>` — a single source-map output cannot represent multiple section sources. All other options compose normally, including `--jobs` for parallel section dispatch and `goccia.json` integration via `"multifile": true`.

### Configuration File (`goccia.json`)

Most command-line options can also be set in a project configuration file. Permissions and a sandbox's files have sections of their own there, `permissions` and `sandbox`. An option that only works on the command line, such as `--trust` or `--frozen`, is refused in the file with an error that says so. The CLI discovers the file by walking up from the **entry file's directory** and checking for (in priority order):

1. `goccia.toml`
2. `goccia.json5`
3. `goccia.json`

The first file found is loaded and applied as the **root config**. When running multiple files (e.g. via `GocciaTestRunner` or `GocciaBundler`), a **per-file config** is also discovered from each file's directory. The full precedence is:

1. **CLI options** (highest priority — always win)
2. **Per-file config** (`goccia.toml`, `goccia.json5`, or `goccia.json` nearest to the file being processed), limits included: its `timeout`, `max-memory`, `max-instructions`, `max-stack`, and `max-fetch-bytes` bound the files it governs in `GocciaRunner`, `GocciaTestRunner`, and `GocciaBenchmarkRunner`, so a directory can set an instruction budget for its own tests; `timeout` counts from the moment each file is handed to the engine, its parse and compile included, as `--timeout` does; what a file's engine parses or evaluates before it (a `modules` manifest, `globals`, `--global` and `--module` values, a `host-environment` module) runs under every limit too, each step with a time and instruction budget of its own and the file's one memory limit ([Virtual Modules § Limits](virtual-modules.md#limits))
3. **Root config** (discovered from the entry file's directory at startup, or supplied via `--config`)
4. **File extension default** (`.mjs` and `.mts` infer module source; a `.cjs` entry is always script source, above every other level, and an import or export declaration in it is a `SyntaxError`, see [Entry source type](language.md#modules))
5. **System default** (engine defaults; `GocciaTestRunner` gives a file 30 s when no `timeout` is set)

`GocciaTestRunner` keeps explicit multi-file test invocations isolated: when you pass more than one input path and do not pass `--config`, the first file's auto-discovered config is not promoted to a root config for the rest of the list. Each file still gets its nearest per-file config. Pass `--config=<path>` when you intentionally want one shared root config across an explicit test file list.

**`--config=<path>`** — Override auto-discovery and load the root config from an explicit location. Available on every `TGocciaCLIApplication` binary (`GocciaRunner`, `GocciaTestRunner`, `GocciaBenchmarkRunner`, `GocciaBundler`, `GocciaREPL`); `GocciaScriptLoaderBare` and `GocciaTest262Runner` do not take it.

The path may be either a **file** (any registered extension — `.json`, `.json5`, `.toml`; the parser is selected by extension), or a **directory**, in which case the CLI looks for `goccia.toml` → `goccia.json5` → `goccia.json` in that directory only (same priority as auto-discovery). The directory form does **not** walk upward — that's the point of the explicit override.

```bash
# File form (use this exact file)
./build/GocciaRunner example.js --config=./configs/strict.toml
./build/GocciaTestRunner -P tests --config=./configs/ci.json

# Directory form (find goccia.{toml,json5,json} inside, no walk-up)
./build/GocciaRunner example.js --config=./configs/
```

Relative paths are resolved against the current working directory. A missing file or a directory with no recognised `goccia.*` is a hard error so a typo is not silently ignored. CLI options still take precedence over values from the file, and per-file configs continue to be discovered normally for individual files: the nearest `goccia.*` to an entry file is that file's per-file config and outranks the `--config` file.

`source-type` follows that same precedence. Without an explicit CLI or config value, `.mjs` and `.mts` entry files are parsed and evaluated as module source, and any other entry, stdin included, uses [automatic source-goal detection](language.md#modules), including Module-first detection of ambiguous top-level `await`. `"source-type": "script"` keeps such an entry script source, and `detect`, on the command line or as a per-file value, asks for the default again for one run or one directory. The REPL runs script source unless `--source-type=module` names otherwise. A `.gbc` entry adopts its recorded compile-time goal unless an explicit source type is supplied; a conflicting explicit goal is rejected. A `.cjs` entry is script source whatever any of these name.

```json
{
  "source-type": "module",
  "warning-unsupported-features": true,
  "compat-asi": true,
  "compat-non-strict-mode": true,
  "compat-arguments-object": true,
  "compat-loose-equality": true,
  "compat-label": true,
  "compat-traditional-for-loop": true,
  "compat-for-in-loop": true,
  "compat-while-loops": true,
  "experimental-js-module-source": true,
  "strict-types": true,
  "unsafe-shadowrealm": true,
  "deterministic": true,
  "timeout": "5s",
  "max-memory": "10MiB",
  "max-stack": 2200,
  "inspect-depth": 5,
  "permissions": {
    "allow-net": ["api.example.com", "cdn.example.com"],
    "allow-ffi": true
  },
  "imports": {
    "@/": "./src/"
  }
}
```

Config keys mirror CLI option names (e.g. `--source-type` -> `"source-type"`, `--max-memory` -> `"max-memory"`). A config value is the value assigned to a config key and the setting it carries: boolean flags must be exactly `true` or `false` (`deterministic` also takes a seed), and array-valued options like `alias` use JSON arrays. Capability grants and denies go in a `permissions` object, never at the top level; limits take the same units as on the command line. See [Permissions](permissions.md#config-files) for the `permissions` block, how its relative scopes resolve, and the removed keys that now fail with status 2. `warning-unsupported-features` is a parser diagnostic policy flag, not a compatibility flag: it restores warning/recovery behavior for disabled syntax without enabling that syntax's runtime semantics. The `imports` object is handled by the module resolver and coexists with CLI option keys. `--deterministic` (or `"deterministic": true`) freezes JavaScript-visible time at the Unix epoch, uses UTC, and starts a portable seeded random stream (`--deterministic=42` or `"deterministic": 42` [picks the seed](host-environment.md#seeds)), and in sandbox mode stamps every virtual-filesystem timestamp at the epoch too; `--host-environment=./provider.js` (or the `"host-environment"` config key) supplies custom providers instead. Timeouts, profiling, and benchmark measurement remain live; see [Host Environment](host-environment.md) for the provider contract. `--virtual-timers` (or `"virtual-timers": true`) gives a script of `GocciaRunner` `setTimeout` and `setInterval` on a virtual clock: no real time passes while it waits, and `Date` moves on as if it had, so it is not for a script that waits for a server or another program ([Virtual timers](virtual-timers.md)). `--hide-paths` (or `"hide-paths": true` in a config) shows every host file a run prints (stack traces, error locations, error messages and `Suggestion:` lines, progress lines and `--output=json`'s file names) relative to the root config's directory, or the working directory without one, and any file outside it as `<external>/<name>`; the program's own values such as `import.meta.url` keep the real path. It resolves per file like any other option, so a per-file config's `"hide-paths": false` turns it off for the files it governs; lines that belong to no single file, such as a config's warning, follow the command line and the root config ([Errors — Hidden paths](errors.md#hidden-paths)).

**`extends`** — A config file can inherit from a base config using the `extends` key. The path is resolved relative to the config file's directory. A path the system would receive as another name is reported as `Config extends target not found`, with the reason after the path, instead of loading another file: one written with an embedded NUL or an unpaired surrogate. Every other path is opened by its UTF-8 bytes in every locale ([ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md)). A target that is not a regular file, such as a named pipe, is refused as `Config extends target is not a regular file`, with its path: the config's options and its virtual modules would each read it. Child values override parent values:

```json
{
  "extends": "../goccia.json",
  "source-type": "module"
}
```

- **A single value** is the nearest config's, `false`, `0` and `""` included, in every mode and through any number of `extends` levels. `"coverage": false` also holds against a `coverage-format` or `coverage-output` that the same config or one it extends sets, either of which turns coverage on by itself.
- **A list** such as `alias`, `global` or `globals` has the values of every config. Those of the base come first, so the child's win where both define the same name. `GocciaBenchmarkRunner`'s `format` is a list too, and a config's `output` is the file of the last format that this config or one it extends names. Lists inside `permissions` and `sandbox` work the other way: the child's replaces the base's ([Permissions](permissions.md#config-files)).
- **An empty array** for `alias`, `global`, `globals`, `format`, `modules` or `module` clears the values of the configs it extends. The empty object `"modules": {}` defines nothing and clears nothing.

This is useful for test subdirectories that need specific flags. For example, `tests/language/asi/goccia.json` can enable ASI for all tests in that folder:

```json
{
  "compat-asi": true
}
```

Likewise, `tests/built-ins/FFI/goccia.json` grants `ffi` only for the FFI tests, scoped to the fixture libraries (relative to the config file):

```json
{
  "permissions": {
    "allow-ffi": ["../../../fixtures/ffi"]
  }
}
```

**Inputs named in config** — A `modules` manifest, a `globals` file or module, and a `host-environment` module named in a config are read under the capability set of the script the config governs, judged with the directory of the config that names them as the project: relative paths resolve from that config file, and outside its directory they need a read grant. Under `extends`, a file a base config names is judged against the base's own directory. A JavaScript or TypeScript manifest or globals module runs in an engine of its own, so an error it throws is reported as it is for the same module passed with `--globals`. Only data crosses back, so a globals module a config names may export only values JSON carries as they are, at any depth; a function, symbol, BigInt, or other non-JSON value fails the run, naming its export path. A host-environment module is loaded as a guest module, never host-owned. A path with an embedded NUL never reaches the file named before the NUL: a manifest or module fails as a missing file would, and a `globals` data file with `Unable to open file "<path>": the path has an embedded NUL or an unpaired surrogate` ([ADR 0296](adr/0296-a-path-with-an-embedded-nul-opens-nothing.md)). A `globals`, `modules` or `alias` entry with an unpaired surrogate fails the run as the config is read, with `<config>: "<key>" names <path> (the path has an embedded NUL or an unpaired surrogate)`, and a `global` value with one with `"<key>" holds an unpaired surrogate`: those options would hold U+FFFD in its place. A `module` definition keeps it, and its virtual module is registered under the address as written: a scheme address such as `v:a\uD800e` imports it, while a relative specifier from a file on disk does not reach it ([ADR 0360](adr/0360-an-import-with-an-unpaired-surrogate-is-a-missing-module.md)). A `host-environment` module or an import map with one fails as a missing file would, saying why (`Module not found: "<path>" (the path has …)`, `Import map not found: <path> (the path has …)`), and so does a path that holds one in a segment a later `..` would fold away ([ADR 0372](adr/0372-a-path-with-an-unpaired-surrogate-names-no-file.md)). The same options on the command line are unchanged. See [Permissions](permissions.md#config-files) and [Virtual Modules](virtual-modules.md).

**Import map in config** — A relative `import-map` names a file in the directory of the config that declares it, also when another config extends that one. Only the root config's is read, with those of the configs it extends, not a per-file config's. `--import-map` on the command line resolves from the working directory.

**Output paths in config** — A config may set the options that write host files — `log`, `audit-log`, `coverage-output`, `profile-output`, `source-map`, the test runner's, benchmark runner's, and bundler's `output` (when it names a file), and, in `GocciaRunner`'s `sandbox` section, the `copy-rw` inputs and `diff-file` — only to a path inside its own directory. A relative value resolves against the directory of the config file that declares it, existing directories along the path are resolved, and a symbolic link at the name itself is refused; paths with an embedded NUL or an unpaired surrogate are refused in every locale ([ADR 0292](adr/0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md)), and every other path is written as its UTF-8 bytes in every locale ([ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md)); anything else fails with status 1, naming the key and the config. The write itself is opened from the config's directory, checked to be the same directory it was, and walked one component at a time without following links (`openat` with `O_NOFOLLOW` on POSIX hosts), so a directory on the path swapped for a link during the run refuses the write rather than redirecting it; Windows re-checks the path just before writing instead. When `GocciaBundler`'s `output` comes from a config and `source-map` derives its default path beside it (`"source-map": ""` or bare `--source-map`), the derived `.map` path is checked and pinned against that config's directory the same way as the `.gbc` beside it; a source map derived from a command-line `--output` or an input file stays unconfined. Sandbox write-back and the diff file are pinned the same way whether a config or the command line names them ([Permissions — Write-back](permissions.md#write-back)). The same options on the command line write wherever they are told to.

**Aliases in config** — A relative `alias` target names a path in the directory of the config that declares it, also when another config extends that one. What it maps to is imported under the same [read rules](permissions.md#the-module-graph-exemption) as a path the script writes, so a target outside the project needs a read grant. In sandbox mode a target names a sandbox path instead, whichever config declares it.

**Config trust** — A config's `allow-*` permissions and `unsafe-*` keys are requests: they take effect only once trusted, while every other key (`compat-*`, limits, import maps, aliases, and `deny-*` permissions) applies automatically. Before any file runs, the CLI checks every config that governs its inputs; an untrusted one fails the run with status 2 and a report naming each config and the command that would fix it. Trust is recorded in a per-user store outside the repository:

```bash
./build/GocciaTestRunner --trust tests/          # review and trust every config under tests/
./build/GocciaTestRunner --list-trusted          # what is trusted, and what changed since
./build/GocciaTestRunner --untrust tests/        # forget it again
./build/GocciaTestRunner -P tests                # accept the requests for this run only (CI)
./build/GocciaTestRunner --ignore-config-permissions tests   # command-line grants only
```

The trust options (`--trust`, `--untrust`, `--list-trusted`, `--yes`, `-P`/`--accept-config-permissions`, `--ignore-config-permissions`, `--trust-store=<path>`) are command-line-only and available on every `TGocciaCLIApplication` binary (`GocciaRunner`, `GocciaTestRunner`, `GocciaBenchmarkRunner`, `GocciaBundler`, `GocciaREPL`); `GocciaScriptLoaderBare` and `GocciaTest262Runner` read no config. See [Permissions — Config trust](permissions.md#config-trust) for the store location and format, what a hash covers, and the report.

TOML equivalent (`goccia.toml`):

```toml
compat-asi = true
timeout = "5s"
max-memory = "10MiB"
max-stack = 2200
inspect-depth = 5

[permissions]
allow-ffi = true
```

**CLI vs. embedding** — Config file discovery is automatic for all CLI applications (`GocciaRunner`, in host and sandbox mode, `GocciaTestRunner`, `GocciaBenchmarkRunner`, `GocciaBundler`, `GocciaREPL`) because they inherit from `TGocciaCLIApplication`. When embedding the engine directly, config file loading is not automatic. Use the shared `Goccia.CLI.ConfigFile` unit to get the same behavior; it uses lwpt's `cli` package, so the build needs [`-dCLI_UNICODE_STRINGS`](embedding.md#building-an-embedding).

**Note:** `ApplyConfigFile` only handles `.json` out of the box. To support `.json5` and `.toml` config files, call `EnsureConfigParsersRegistered` (in `Goccia.CLI.Application`) first, as `TGocciaCLIApplication.Execute` does, or register your own parsers with `RegisterConfigParser`.

```pascal
uses Goccia.CLI.ConfigFile, CLI.Options, Goccia.CLI.Application;

// Register the JSON5 and TOML parsers (required before discovery)
EnsureConfigParsersRegistered;

// Discover a config file from a starting directory
ConfigPath := DiscoverConfigFile(EntryDir,
  ['goccia'], ['.toml', '.json5', '.json']);

// Parse it (with extends resolution) and apply to your options
if ConfigPath <> '' then
  ApplyConfigFile(ConfigPath, YourOptions);
```

For import-map resolution only (without CLI option loading), use the module resolver API directly:

```pascal
uses Goccia.Modules.Resolver;

ConfigPath := TGocciaModuleResolver.DiscoverProjectConfig(EntryDir);
if ConfigPath <> '' then
  Resolver.LoadImportMap(ConfigPath);
```

### GocciaBundler (Bundler)

GocciaBundler is a dedicated tool for compiling source files to `.gbc` bytecode without executing them. Module-goal artifacts also satisfy imports with `GocciaRunner --prefer-bytecode`; see [Precompiled bytecode modules](bytecode-loading.md) for profile checks, companions and source fallback. It accepts the same input modes as GocciaRunner (file, multiple files, directory, stdin):

```bash
# Compile a single file (output: example.gbc alongside the source)
./build/GocciaBundler example.js

# Custom output path (the directory must already exist)
mkdir -p dist
./build/GocciaBundler example.js --output=dist/example.gbc

# Compile all source files in a directory (1:1 .gbc output alongside each source)
./build/GocciaBundler src/

# Compile a directory to a specific output directory
./build/GocciaBundler src/ --output=dist/

# Compile from stdin (--output required)
printf "const x = 2 + 2; x;" | ./build/GocciaBundler --output=out.gbc

# Multiple positional input files
./build/GocciaBundler a.js b.js c.js

# Write source map alongside .gbc
./build/GocciaBundler example.jsx --source-map

# Explicit source map path (single file only)
./build/GocciaBundler example.jsx --source-map=out.map

# Enable automatic semicolon insertion during parsing
./build/GocciaBundler example.js --compat-asi

# Parallel compilation (default: CPU count)
./build/GocciaBundler src/ --jobs=4
```

The `--output` root must already exist; directory inputs preserve their relative
paths below it. See [output layout and collision checks](bytecode-loading.md#output-layout-and-collision-checks)
for nested directories, multifile sections, source maps and invocation preflight.

See [bytecode-vm.md](bytecode-vm.md) for the bytecode VM architecture and binary format.

### GocciaRunner sandbox mode

In sandbox mode `GocciaRunner` runs one entry inside an isolated in-memory
virtual filesystem instead of against the host. `--sandbox`, any `--copy` or
`--copy-rw` input, or a trusted `sandbox` section in the root config turns it
on. The guest sees only that filesystem and may import `"fs"` and `"goccia"`
([Sandbox Modules](built-ins.md#sandbox-modules)).
[Permissions — Sandbox mode](permissions.md#sandbox-mode) specifies what it may
reach, how inputs are copied in and written back, and the config section.

```bash
lwpt build runner

# Empty filesystem; the entry is copied to /main.js.
./build/GocciaRunner main.js --sandbox

# Copy inputs to /task.txt and /fixtures (never written back), then print a JSON diff.
./build/GocciaRunner main.js --copy task.txt --copy fixtures --diff

# An entry inside a copied directory runs there: /src/main.js.
./build/GocciaRunner src/main.js --copy src

# Run a path that exists only in the sandbox.
./build/GocciaRunner --copy tree=/ --entry=/main.js

# Keep the changes a successful run makes under /src.
./build/GocciaRunner fix.mjs --copy-rw src --diff=unified

# Bound the run and its filesystem; fetch reaches only api.example.com.
./build/GocciaRunner main.js --sandbox --max-memory=64MiB \
  --max-fs-bytes=4MiB --allow-net=api.example.com
```

| Option | Effect |
|---|---|
| `--sandbox` | Run in sandbox mode with an empty virtual filesystem; the entry file is copied to `/<name>` |
| `--copy <host>[=<sandbox>]` | Copy a host file or directory into the sandbox (default `/<basename>`); the script may change the copy, but it is never written back; enables sandbox mode. Repeatable |
| `--copy-rw <host>[=<sandbox>]` | Copy like `--copy`, then write changed files back to the host after a successful run |
| `--entry <sandbox-path>` | Run a path inside the sandbox instead of a host file |
| `--cwd <sandbox-path>` | Directory inside the sandbox where relative paths given to `fs`, `$`, the searches and `runScript` start (default: `/`); imports stay relative to their file |
| `--diff[=json\|json-contents\|unified]` | Print sandbox filesystem changes after the run (default: `json`); `json-contents` adds each changed file's bytes |
| `--diff-file <path>` | Write the diff to a host file instead of printing it; the format comes from `.json` or `.diff` unless `--diff=<format>` names it |
| `--max-fs-bytes=<bytes>` | Maximum bytes in the sandbox filesystem (default: `16MiB`) |
| `--max-fs-nodes=<N>` | Maximum files and directories in the sandbox filesystem (default: 4096) |

The engine options and limits apply as in host mode: `--source-type`,
`--timeout`, `--max-memory`, `--max-instructions`, `--max-stack`, and
`--max-fetch-bytes` all bound the sandboxed program, and configuration is
discovered as for any other run. Options that only make sense against the host
are usage errors (exit 2) in sandbox mode: standard input or `-`, a directory,
more than one positional input, a `.gbc` entry, `--multifile`, `--output`,
`--coverage*`, `--profile*`, `--source-map`, `--host-environment`, and
`--global` / `--globals`, also when only the config's `sandbox` section turns
sandbox mode on. `--entry`, `--cwd`, `--diff`, `--diff-file`, and `--max-fs-*` on the
command line without sandbox mode are usage errors that name `--sandbox` and
`--copy`; `max-fs-bytes` and `max-fs-nodes` in a config file apply in sandbox
mode and are ignored, unvalidated, in host mode. A config's `modules`,
`globals`, and `host-environment` are not applied in sandbox mode, while
`--module` and `--modules` on the command line, the user's explicit choice, are.
Errors the host reports in sandbox mode, an invalid option value included, go
to standard error.

Standard output carries only what the guest prints — `--print` prints the last
value, `undefined` included, as in host mode — followed by a printed diff.
Without `--print` the last value is not read at all, and its getters do not
run. There is no timing banner. The `write-back:` report goes to standard error.

Diff output is explicit. JSON is the default format; it always includes a
separate `metadataChanges` array whose per-path `changes` object contains only
changed `atimeMs`, `mtimeMs`, `ctimeMs`, and `birthtimeMs` fields, so
timestamp-only changes never appear as content modifications; under
`--deterministic` it is empty ([Deterministic Profile](host-environment.md#deterministic-profile)).
`--diff=json-contents` is the same JSON with a `contents` string, the file's bytes in base64, on every change that
leaves a file. The diff is written however the run ended, so a host can keep what a failed run wrote, which
`--copy-rw` never does.
The unified format never includes metadata and lists files only. It shows a changed file's whole old text, each line
after `-`, and then its whole new text, each line after `+`. Where only one of the two ends with a line break,
`\ No newline at end of file` follows the other. Every list names a path once, as the sandbox names
it, so paths that differ in any character, case included, are separate entries: created and changed paths first, then
removed ones, each in code point order of the paths whatever the locale: the order of their UTF-8 bytes, with an
unpaired surrogate, which has none, after every character up to U+FFFF. JSON writes an unpaired surrogate in a name
as a `\uXXXX` escape; the unified format, which has no escape, writes U+FFFD. `--diff-file=<path>`
writes the diff to a host file instead of printing it, choosing JSON for `.json` and unified for `.diff`. An explicit
`--diff=<format>` wins over the extension, and any other extension (`.patch` included) without one is an error.

The `sandbox` config section, the removed `GocciaSandboxRunner` flags, and the
rules for copy targets, entries, and write-back are in
[Permissions — Sandbox mode](permissions.md#sandbox-mode).

## Shared Library

`lwpt build goccia` builds the engine as a shared library for programs in other languages. [Its C interface](../source/library/goccia.h) says how
to use it. Releases and nightlies carry it as [a download of its own](installation.md#the-shared-library).

```bash
lwpt build --mode release goccia           # build/library/libgoccia.so.1, libgoccia.1.dylib or goccia-1.dll
scripts/library/library-test.sh            # use it from C; needs cc, or the compiler CC names
scripts/library/package-test.sh x86_64-linux   # use it as a download holds it
scripts/library/languages-test.sh build/library/package-test/libgoccia-test-linux-x64   # and from Rust, Nim and C#
scripts/library/guide-test.py build/library/package-test/libgoccia-test-linux-x64   # and as the guide says
```

- **Not in a plain `lwpt build`.** The entry has `default = false`, so name it.
- **Compared with the programs.** Its flags in [`lwpt.toml`](../lwpt.toml) are those of the engine's programs. The code is position-independent, as a library's has to be. A library cannot run itself, so `GocciaRunner`'s recorder writes its prelude snapshot, the sandbox's prelude included ([What a Build Writes First](#what-a-build-writes-first)). On Linux x64 the build also checks the library's threadvar addresses, as [it does for the programs](engine/README.md#build). On 32-bit Windows the library has no SafeSEH table.
- **File name.** It has the interface's own number, `interface-version` in `lwpt.toml`: `libgoccia.so.1` with that soname, `libgoccia.1.dylib` with the install name `@rpath/libgoccia.1.dylib`, or `goccia-1.dll`. The build fails when the header has another number.
- **What the build checks.** `scripts/hooks/finish-library.pas` reads the finished file, for other targets too. The build fails when the library does not export exactly the functions that `goccia.h` lists, or when a Linux library has text relocations.
- **Import library.** Microsoft's linker takes no DLL. For Windows the build writes `build/library/goccia-1.lib` with the first of `llvm-lib`, `lld-link` and `lib` on `PATH`, and only prints a note without one.
- **ICU on Windows.** The library takes the newest [ICU](built-ins-intl.md) that it finds in its own directory or on `PATH`. When both have that version, its own directory's is taken. `scripts/fetch-windows-icu.sh i386-win32 build/library` puts it there.
- **Unloading.** `goccia_shutdown()` ends the threads that the library made. Without that call the library holds itself, so unloading it keeps it in memory.
- **As a download holds it.** `package-test.sh` packages the library as a release does, and compiles and runs [the C programs in `examples/libgoccia`](../examples/libgoccia/c) with nothing but what the package holds. It also compiles `checkout.c` with a header of another interface version, and the program has to refuse the library. On Windows, `engine.yml` also builds it with Microsoft's compiler. `ci.yml` runs `package-test.sh` on each system, with the files that a release ships.
- **Other targets.** `FPC_TARGET_CPU` and `FPC_TARGET_OS` select one, as for the programs.
- **The JIT.** On Linux x64 the library runs compiled code as the programs do, also when the host opened it with `dlopen`, and several threads compile and run it at the same time ([ADR 0399](adr/0399-every-thread-compiles-its-own-code.md)). `goccia_uses_jit` gives 1 then. It gives 0 where the engine only interprets: on another target, with `GOCCIA_JIT=0`, and when there is no free address space within 2 GB of the thread's variables, or the system refuses the mapping or the right to execute it. The host's registers, `gs` included, are as it left them.
- **Exports.** They are generated from the interface's one definition, which `lwpt build` does first ([The C Interface's Definition](contributing/library-interface.md)). The host gets its floating-point settings back from every call, no exception leaves the library, and freeing a thread's last engine frees everything the library keeps for that thread. Only the place of the library's thread variables, 84 KiB on Linux x64, stays until the thread ends.
- **The C test.** `library-test.sh` compiles [`library-test.c`](../scripts/library/library-test.c) twice, once linked with the library and once loading it with `dlopen` or `LoadLibrary`, and runs both. Each prints whether the JIT is on. The first failed check ends the run with status 1 and says what was expected. Given an engine program (`library-test.sh build/engine/goccia`), it also checks that the program computes the same numbers, and with `build/GocciaBundler` there it runs a file that the bundler compiled.
- **Engine faults.** The library leaves the program's signal handlers as they were. `lwpt build --mode release goccia-fault-injection` builds the library with [the hook that causes faults](testing.md#cli-behavior-tests-ci-integration) into `build/library/faults`, and `library-test.sh --faults` checks with it what a program's fault callbacks are told before the program ends. It also runs the system out of memory where the library copies a text for a callback and where a script starts a nested run or a shell command, and checks that the engine goes on. It also checks that a bad memory access in the library, or in a callback, stays the program's own fault: a signal, or on Windows an exception that the program's handlers get. A last test has a request end late, and checks that `goccia_shutdown()` waits for it. `library-test.sh` without `--faults` also fails when the library compiles a prelude that its snapshot should hold.
- **From Rust, Nim and C#.** On Linux x64, `languages-test.sh` builds the programs `rust`, `nim` and `csharp` in [`examples/libgoccia`](../examples/libgoccia) with `cargo`, `nim` and `dotnet` against the unpacked package, and compares what they print. `scripts/library/install-nim.sh build/nim` installs the Nim that CI uses. The tests in `scripts/library/languages` then run each program over and over, on one thread and on threads that end, and fail when memory stays behind or when an exception or a panic in a callback does not become an error in the script. Nim's C code includes the header, and the test has the C compiler refuse a wrong pointer. Rust and C# believe what the program says, so `check-declarations.py` compares each function, callback, struct and constant that the two declare with `goccia.h`.
- **The pages.** `guide-test.py` follows [the tutorial](libgoccia-tutorial.md) and [the guide](libgoccia.md) as a reader does: it runs their commands from top to bottom with the unpacked package, the first that fails ends the page, and it compares the output with the page. It does so on every system but 32-bit Windows. The command that downloads the library is left out. With `--code`, in the documentation checks, it fails for a block of C, Rust, C# or Nim that doesn't stand word for word in one of the example programs.
- **To add a case,** write a function in `library-test.c` and add a line to its `CASES` table.
- **A program of the engine's as a library.** On Linux, `scripts/library/program-as-library.sh <name in [build]> <program source>` builds a program or a test program as a shared library, with the flags of that entry of `lwpt.toml`, and `build/library/<source file without its extension>` runs it: a launcher opens the library with `dlopen` and passes the arguments on. So what tests the program tests the engine in a library. The script's header has the details.
- **In CI,** `engine.yml` builds the library and runs the test on every target: Linux x64 in the `engine` job, with Rust, Nim and C#, and the others in `platform-build` and `platform-test`, where the pages' commands also build the Rust and C# programs. The `suite` job runs the JavaScript tests and the JIT's own tests with the engine in a library. The commands stand in `scripts/engine/ci` ([Adding an engine test](contributing/workflow.md#adding-an-engine-test)).

## Build Output

All compiled binaries go to the `build/` directory:

| Binary | Source | Description |
|--------|--------|-------------|
| `build/GocciaREPL` | `source/app/GocciaREPL.dpr` | Interactive read-eval-print loop |
| `build/GocciaRunner` | `source/app/GocciaRunner.dpr` | Execute `.js` files or stdin input, with optional JSON output; in sandbox mode, run one entry inside a virtual filesystem |
| `build/GocciaScriptLoaderBare` | `source/app/GocciaScriptLoaderBare.dpr` | Execute file or stdin source with the core engine and CLI-local `print`; no loader runtime profile or conformance-only host hooks |
| `build/GocciaTest262Runner` | `source/app/GocciaTest262Runner.dpr` | Discover, shard, execute, classify, and report the pinned Test262 corpus using isolated native workers |
| `build/GocciaTestRunner` | `source/app/GocciaTestRunner.dpr` | JavaScript test runner |
| `build/GocciaTOMLComplianceRunner`, `build/GocciaYAMLComplianceRunner` | `source/app/compliance/Goccia{TOML,YAML}ComplianceRunner.dpr` | Native pinned `toml-test` and `yaml-test-suite` runners |
| `build/GocciaFuzzHarness` | `source/app/GocciaFuzzHarness.dpr` | Crash harness that drives one input through the lexer, parser, compiler, and VM |
| `build/GocciaBenchmarkRunner` | `source/app/GocciaBenchmarkRunner.dpr` | Performance benchmark runner for files or stdin input |
| `build/GocciaBundler` | `source/app/GocciaBundler.dpr` | Bundler (source to `.gbc`) |

lwpt compiles in a directory of its own for each run, under `.lwpt/sessions/`, and leaves no unit files in `build/`. `build/generated/`, `build/recorders/`, `build/snapshots/` and `build/maps/` hold what the scripts of a build write ([What a Build Writes First](#what-a-build-writes-first)).

## Compiler Configuration

### Compiler Flags

`units` in `lwpt.toml` gives the unit and include search paths. The flags of a program are the mode's, which lwpt adds, and then the entry's `flags`, which win:

| Flag | Development | `--mode release` |
|------|-------------|------------------|
| Optimization | `-O-` (disabled) | `-O4` |
| Debug info | `-gw -godwarfsets` (DWARF), `-gl` (line numbers) | — |
| Stack, range and assertion checks | `-Ct -Cr -Sa` | — |
| Strip symbols, smart linking | — | `-Xs`, `-CX -XX` |
| Define | — | `-dPRODUCTION` |

The Pascal test programs and the TOML and YAML compliance runners take the mode's flags as they are. The engine is not written for the development checks, so its programs' entries add `-O4 -dPRODUCTION -Ct- -Cr- -Sa-` in both modes. An entry's flags must not ask for debug info: FPC strips nothing from a program that has any, so a release build would grow from 15 to 50 MB. A WebAssembly entry adds `-g- -Xs`, since `wasm-ld` cannot link FPC's debug info ([WebAssembly](webassembly.md#building)). `python3 scripts/lwpt-flags.py <entry>` prints an entry's flags.

### `Goccia.inc`

Compiler settings and defines live in `source/shared/Goccia.inc`, which every unit outside `source/engine` includes. It includes `HostPlatform.inc`, which names what the target host lacks ([WebAssembly](webassembly.md#what-the-host-lacks)).

It provides:

```pascal
{$IFDEF FPC}
  {$mode delphiunicode} {$H+}      // Delphi syntax and UTF-16 `string`
  {$codepage utf8}                 // Source files are UTF-8, also for a compiler that runs on Windows
{$ENDIF}
{$IFNDEF PRODUCTION}
  {$overflowchecks on}            // Runtime arithmetic overflow detection
  {$rangechecks on}               // Runtime array bounds checking
{$ENDIF}
{$modeswitch advancedrecords}     // Records with methods
```

Under the current project settings, `string` and `Char` are UTF-16 under both FreePascal and Delphi. `Length`, `Copy`, indexing, source spans, and ordinary ECMAScript String operations therefore count UTF-16 code units. Encoded data uses `TBytes` and the explicit adapters in `Goccia.TextEncoding.pas`.

Overflow and range checks are enabled in development mode for safety. In production builds, the `-dPRODUCTION` define disables these checks for maximum performance.

### Compiler in CI

Every workflow that compiles installs FPC 3.3.1 with the [`frostney/fpc-toolchain`](https://github.com/frostney/fpc-toolchain) action, pinned by commit, which caches the toolchain between runs. CI installs the build [`toolchain.lock`](../toolchain.lock) pins: no workflow names a version, so the action reads the lock, and `pr.yml`'s `build-main` and `benchmark-layouts` put the PR's lock over their base checkout so the PR and `main` builds they compare use one compiler. A bump changes `identity` and `sha256sums` there and also requires the [Win32 manifest re-audit](contributing/win32-safeseh.md#re-auditing-a-toolchain-update). In `ci.yml` the `build` job asks the action for its matrix target: the Linux runner cross-compiles the Linux and Windows targets and the macOS runner the Darwin ones, with `fpc -P<cpu> -T<os>` picking the compiler and the toolchain's `fpc.cfg` supplying the units and binutils. The toolchain's Apple Silicon build carries its own x86_64 cross compiler, so the macOS runner compiles `x86_64-darwin` without Rosetta 2. The Linux targets link against the pinned Ubuntu 20.04 (x86_64) and 18.04 (aarch64) glibc libraries that the job downloads and checks by SHA-256, not the runner's own, so a release needs glibc 2.29 on x86_64 and 2.17 on aarch64. The job then runs [`check-glibc-floor.sh`](../.github/scripts/check-glibc-floor.sh), which fails it when a Linux binary needs a newer glibc than its target's limit: 2.34 for x86_64, the glibc of the image the website builds on, which runs those binaries; 2.17 for aarch64. The script holds the limits and their reasons ([ADR 0248](adr/0248-linux-release-binaries-start-on-the-website-build-image-glibc.md)). The source outside `source/engine` builds on FPC 3.2.2 and 3.2.4 as well; `Goccia.inc` defines the symbols that cover the three RTL interfaces 3.2.4 changed.

## Project Structure for Compilation

```text
GocciaScript/
├── lwpt.toml          # Package, build entries, tests and formatter
├── lwpt.lock          # The exact versions of lwpt's packages
├── .lwpt/             # Those packages (cli, httpclient, semver, testing), written by lwpt install
├── scripts/hooks/     # What a build runs before and after compiling
├── source/
│   ├── app/              # CLI applications
│   │   ├── GocciaREPL.dpr              # REPL program source
│   │   ├── GocciaRunner.dpr            # Runner program source (host and sandbox mode)
│   │   ├── GocciaScriptLoaderBare.dpr  # Core-engine-only script loader
│   │   ├── GocciaTest262Runner.dpr      # Native Test262 conformance runner
│   │   ├── GocciaTestRunner.dpr        # Test runner program source
│   │   ├── GocciaBenchmarkRunner.dpr   # Benchmark runner program source
│   │   ├── GocciaBundler.dpr     # Bundler
│   │   ├── Goccia.CLI.Application.pas  # CLI application base class
│   ├── library/          # The shared library and its exports
│   ├── shared/           # Shared infrastructure
│   │   ├── Goccia.inc    # Compiler settings and defines
│   │   ├── Goccia.CLI.Arguments.pas # Command line, over lwpt's cli package
│   │   ├── Goccia.TestSupport.pas   # What every Pascal test program brings in
│   │   ├── Goccia.TimingUtils.pas   # Cross-platform timing and duration formatting
│   │   ├── Goccia.HashMap.pas       # Purpose-built hash maps
│   │   ├── Goccia.OrderedMap.pas    # Ordered hash maps
│   │   ├── Goccia.OrderedStringMap.pas  # String-keyed ordered maps
│   │   ├── Goccia.StringHash.pas    # Per-process seeded hash of text a program chooses
│   │   ├── Goccia.StringBuffer.pas  # String buffer
│   │   ├── Goccia.FileUtils.pas     # File utilities
│   │   ├── Goccia.BaseMap.pas       # Base map type
│   │   └── Goccia.JSONParser.pas    # JSON parser
│   ├── generated/        # Generated runtime data and prelude includes (scripts/generate-*)
│   │   ├── Generated.TimeZoneData.pas # Timezone resource metadata/link unit
│   │   └── Generated.TimeZoneData.res # Embedded IANA TZif resource
│   └── units/            # Goccia engine units
│       ├── Goccia.Bytecode*.pas # Bytecode definitions, templates, modules, binary I/O
│       ├── Goccia.VM*.pas       # Bytecode VM, frames, closures, upvalues, exceptions
│       ├── *.pas         # All engine unit source files
│       └── *.Test.pas    # Pascal unit test programs
└── build/             # All output (gitignored)
    ├── generated/     # Version include
    ├── recorders/     # Programs that record the prelude snapshots
    ├── snapshots/     # Prelude snapshots
    ├── maps/          # Win32 link maps
    └── (binaries)     # Executable output
```

### Generated Timezone Data

`source/generated/Generated.TimeZoneData.pas` and `source/generated/Generated.TimeZoneData.res` are produced by `scripts/generate-timezone-data.js`. By default, the generator downloads the latest IANA `tzdata-latest.tar.gz`, compiles it with `zic`, packs the resulting TZif files into a single resource payload, and emits a small Pascal unit that links the resource. Pass a local zoneinfo directory, a local `tzdata` tarball, or an explicit URL to generate from a different source. `.github/workflows/timezone-data-bump.yml` resolves the latest immutable IANA release URL on the first day of each month, regenerates both files, and opens an automated PR only when the generated output changes.

The generator requires `zic`, `tar`, and `fpcres`. `fpcres` writes the FreePascal resource consumed by `{$R Generated.TimeZoneData.res}`.

Temporal embeds this generated timezone resource by default through `source/shared/Goccia.inc`. Define `GOCCIA_TEMPORAL_NO_EMBEDDED_TZDATA` to build without the resource fallback.

### Generated Intl Data

`source/generated/Generated.IntlData.pas` and `source/generated/Generated.IntlData.res` are produced by `scripts/generate-intl-data.js`. By default, the generator downloads the CLDR 49.0.0 JSON data (`node scripts/generate-intl-data.js [cldr-version] [output-file]` takes another release), packs it into a single resource payload, and emits a small Pascal unit that links the resource. CLDR stopped publishing its `-modern` JSON packages after 45.0.0, so the generator reads the `-full` packages. For text directions it keeps the locales `cldr-core`'s `coverageLevels.json` rates at modern coverage, the set the `-modern` packages held. For numbering systems it reads every locale and writes an entry where a locale's list differs from the one the lookup by tag prefix gives it (`uz-Arab` from `uz`), and for a language and region that imply another script than the language does (`uz-AF`).

The generator requires `fpcres`. `fpcres` writes the FreePascal resource consumed by `{$R Generated.IntlData.res}`.

Intl embeds this generated CLDR resource by default through `source/shared/Goccia.inc`. Define `GOCCIA_INTL_NO_EMBEDDED_CLDR` to build without the resource fallback.

### Generated Unicode Data

`source/generated/Generated.UnicodeData.pas` and `source/generated/Generated.UnicodeData.res` are produced by `scripts/generate-unicode-data.js`. By default, the generator downloads the Unicode Character Database (UCD) files of Unicode 18.0.0 (`node scripts/generate-unicode-data.js [unicode-version]` takes another version), packs the range tables of General_Category, Script, Script_Extensions and the binary properties, the case mappings of the RegExp `i` flag, and the emoji sequences of the properties of strings into a single resource payload, and emits a small Pascal unit that links the resource.

`source/generated/Generated.UnicodeCaseData.pas` and `source/generated/Generated.UnicodeNormalizationData.pas` are produced by their namesake scripts. They keep ECMAScript default casing and normalization semantics identical across FPC and Delphi without making ICU or an operating-system locale service a runtime dependency. `source/generated/Generated.IDNAData.pas` is produced by `scripts/generate-idna-data.js` from the same version's `idna/IdnaMappingTable.txt` and the `ucd/extracted` Bidi_Class, Joining_Type and General_Category files: constant tables of each code point's UTS #46 status and mapping and of the properties UTS #46's validity criteria read, which `source/units/Goccia.URL.IDNA.pas` runs ToASCII over for the URL host parser ([ADR 0216](adr/0216-idna-tables-are-generated-constants.md)), and through it for `fetch()` and `net` scopes ([ADR 0221](adr/0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)).

The generator requires `fpcres`. `fpcres` writes the FreePascal resource consumed by `{$R Generated.UnicodeData.res}`.

RegExp embeds this generated UCD resource by default through `source/shared/Goccia.inc`. Define `GOCCIA_REGEXP_NO_EMBEDDED_UCD` to build without it. A `\p{...}` property escape and the identifier check read the embedded tables first, and ask the system's ICU only for a property or value the tables do not hold, or for every one in a build without the resource, where a property of strings such as `RGI_Emoji` has only a short built-in list; an answer from ICU follows the system ICU's Unicode version. All four units come from one Unicode version, 18.0.0, set as `DEFAULT_UNICODE_VERSION` in each of the four generators. Moving to a new version changes all four defaults and regenerates every unit in the same change, together with `tests/built-ins/URL/wpt-idna.js` ([command](testing.md)), whose left-out cases depend on the IDNA data's version.

### Generated Encoding Data

`source/generated/Generated.EncodingData.pas` is produced by `scripts/generate-encoding-data.js` from `encodings.json` and `indexes.json` at one commit of the Encoding Standard's repository (whatwg/encoding; the commit is the script's default and is recorded in the unit): the labels of every encoding but the replacement encoding, sorted for the label lookup; each single-byte encoding's index, with the one the script writes for x-user-defined (U+F780 to U+F7FF for the bytes 0x80 to 0xFF); and the indexes the legacy multi-byte decoders read (index gb18030 and its ranges, index Big5, index jis0208, index jis0212 and index EUC-KR), each trimmed to the pointers from its first to its last with a code point, which `TextDecoder` decodes with ([Built-ins](built-ins.md#textdecoder)). Run it again with a newer commit to take the standard's changes.

## CI/CD

GitHub Actions CI is split into `ci.yml`, `pr.yml` and `engine.yml`, with the documentation checks on `main` in `docs.yml`, plus `nightly.yml`, which checks every three hours whether a newer commit has passed `ci.yml` on `main` and publishes it as the nightly prerelease if so. The scheduled `fuzz.yml` and `gc-stress.yml` runs are described in [Tooling](contributing/tooling.md#fuzzing-and-memory-safety). The daily `live-fetch.yml` run, which fetches the project's site with the nightly macOS build, is described in [Testing](testing.md#ci-integration).

Every artifact upload in `ci.yml`, `pr.yml`, `engine.yml`, `fuzz.yml`, `gc-stress.yml` and `npm-publish.yml` goes through the repository's composite action `.github/actions/upload-artifact` ([#3167](https://github.com/frostney/GocciaScript/issues/3167)), which runs the pinned `actions/upload-artifact` (v7, or v4 where a step passes `action-version: v4`, as `fuzz.yml`'s do) with the step's own inputs, and every artifact download in `ci.yml`, `pr.yml`, `engine.yml`, `nightly.yml` and `npm-publish.yml` through `.github/actions/download-artifact` ([#3233](https://github.com/frostney/GocciaScript/issues/3233)), which runs the pinned `actions/download-artifact` (v8, or v7 where a step passes `action-version: v7`, as `pr.yml`'s do). The upload client's requests to the artifact service (`CreateArtifact`, `FinalizeArtifact`) fail at once on a network error such as `ETIMEDOUT` or `ENOTFOUND`, with no retry of their own. So when the first try fails, for any reason, the action waits ten seconds and tries once more with `overwrite: true`, which replaces any artifact of that name in the run, a half-finished first try's included: a name another step of the run already used, which failed the step with `409 Conflict`, now replaces that artifact with the warning below. A second try that uploads ends the step with a warning, `Artifact upload retried`, that names the artifact; when it fails too, the step fails with the error `Artifact upload failed`, which says both tries failed. A missing file under `if-no-files-found: error` fails both tries, so its job still fails, ten seconds later and with the error twice. The first try runs whenever the calling step runs, as a direct upload did: a step under `always()` still uploads in a job that was cancelled or hit its `timeout-minutes`, which GitHub reports as cancelled, so a timed-out job keeps its diagnostics; it gets that one try, and when it fails the step fails with the same error, saying the job was cancelled before a second try. A cancel that arrives during a try stops it at once, whatever the step's `if:`. The runner checks a running step's `if:` again when the job is cancelled and stops the step when it is false, and the first try's condition is true in a cancelled job only when a marker step, which runs only under `cancelled()`, ran before it, that is when the job was cancelled before the calling step started; a direct upload under `always()` kept running instead. In a cancelled job the pause and the second try do not start, and a cancel during the pause ends it: the pause runs as `exec sleep 10`, so the interrupt the runner sends reaches `sleep` itself, where a shell would wait for its `sleep` to finish (on Windows the interrupt does not reach it, and the pause runs its ten seconds). A step without `always()` is skipped before the action starts. An upload under `always()` or `failure()` after a failed checkout adds its own error, `Can't find 'action.yml'`, since the action comes from the checkout. A job runs the action from its checkout, so `pr.yml`'s `build-main` and `benchmark-layouts`, which check out the `main` commit the pull request is merged into, first check the action out from the pull request's commit (`git checkout "$GITHUB_SHA" -- .github/actions/upload-artifact`) beside its `toolchain.lock`. The download action keeps these rules for its first try, pause, second try, cancel and checkout, with a warning, `Artifact download retried`, and an error, `Artifact download failed`, that name the artifact or pattern. In both actions the report runs in a cancelled job too, so a first try that failed fails the step whenever the cancel came, and escapes `%`, CR and LF in what it names, as `core.warning` does. On a network error its client's `ListArtifacts` and `GetSignedArtifactURL` requests fail at once too (`ETIMEDOUT` after 75 s on the Intel macOS runners); only the read of the artifact itself is tried again, up to five tries. The client writes each file as it reads it, so a first try that failed part-way can leave some of the artifact's files; the second try writes every one again. A missing artifact fails both tries: a step under `continue-on-error`, as the comment jobs' optional downloads are, goes on ten seconds later with four errors (each try's, the report's and its exit status's), and any other fails its job. `pr.yml`'s `timing-comment` checks out only the action, since it reads nothing else of the repository. `test-structure` runs `.github/scripts/test-artifact-actions.js`, which checks that no workflow step calls `actions/upload-artifact` or `actions/download-artifact` directly and that both actions keep these rules.

### `ci.yml` — Push to main + tags

Job graph: `supersede -> build -> test / test262 -> test262-merge / awfy / jetstream / web-tooling-workload -> web-tooling / benchmark / cli -> artifacts (main) / release -> homebrew / npm (tags)`; `fault-build` runs beside `build`, and `cli` needs both. `web-tooling-plan` feeds its workload matrix, `wasm` ([WebAssembly](webassembly.md#testing)) runs after `supersede` beside `build`, and `release` needs it too; `test-structure` runs on its own. A push to `main` starts the workflow only when it changes more than the website or documentation ([Which merges start CI and Engine](#which-merges-start-ci-and-engine)).

All matrix strategies use `fail-fast: false`, so one platform failing does not cancel other platforms. The lanes that fan out from `build` (`test`, `test262`, `awfy`, `jetstream`, `web-tooling-workload`, `benchmark`, `cli`) do not depend on each other; only the merge jobs wait for their own lane (`test262-merge` for `test262`, `web-tooling` for `web-tooling-workload`). The first job, `supersede`, cancels superseded `main` runs as a whole so their builds stop holding macOS runners. GitHub does not process runs in push order, so it compares commits rather than relying on a concurrency group. On a push to `main`, it lists the workflow's other queued or in-progress `main` push runs and compares each run's commit with its own. It cancels runs whose commit is an ancestor of its own, and cancels its own run when its commit is an ancestor of another run's. Runs for the same commit and diverged commits are left alone, and a failed API call only logs a warning. `build` waits for `supersede`, so cancellation happens before any macOS work. Tag runs and every `workflow_dispatch` run, including one on `main`, are never cancelled. The shard-merging report jobs (`test262-merge`, `web-tooling`) and the AWFY and JetStream publish steps use `!cancelled()` rather than `always()`, so they still run after a failed shard or workload but a cancelled run publishes nothing. Each Blob publisher uploads the report before the daily pointer that makes it visible, so an interrupted publish leaves either the previous pointer or one to a complete report.

Runs on the full platform matrix:

| OS | Architecture |
|----|-------------|
| Ubuntu Latest | x64, ARM64 |
| macOS (`macos-latest`, `macos-15-intel`) | ARM64, x64 |
| Windows Latest | x64 (x86_64-win64), x86 (i386-win32) |

Every job on the Intel macOS runner (`macos-15-intel`: `build`, `fault-build`, `test`, `benchmark` and `cli` here, `platform-build` and `platform-test` in `engine.yml`) runs `.github/scripts/disable-spotlight.sh` right after its checkout, which switches Spotlight indexing off for the rest of the job ([#3200](https://github.com/frostney/GocciaScript/issues/3200)). The runner image leaves it on, and in a job's first minutes Spotlight indexes the runner's own install tree (`actions-runner/`) whatever the job does: 127 to 468 processor seconds of the 4-core runner during the measured steps, and 408 in a job that only slept. Run twice in one job, the second run of fault-build's compile took 23 to 49 % less time when indexing was switched off between the runs, against between 6 % less and 3 % more with it off for both. The JavaScript suite's took 24 to 35 % less, against 2 to 10 % less with it off for both and 6 to 26 % less with it on for both, as Spotlight did most of its work during the first run (381 and 458 processor seconds, then 29 and 86); across jobs, its first run took 263 to 344 s with indexing on (five jobs) and 179 to 218 s with it off (three). Both CLI check jobs with indexing off took longer (663 and 985 s) than the two with it on (653 and 505 s); with two jobs each and a spread this wide, that is not a measured difference either way. Spotlight is busy on the ARM runners too, but there the same work takes 43 to 90 processor seconds and switching it off changed no step time beyond the spread, so they keep indexing on. The switch leaves the benchmark spread that pull requests compare alone, since that same-runner comparison is `pr.yml`'s Linux `benchmark` job and the macOS `benchmark` lane's single round feeds no comparison. The switch only saves time, so when it fails the job goes on and the step ends with a warning naming the exit status of `sudo -n mdutil -a -i off` and each volume's state; `test-structure` runs `.github/scripts/test-disable-spotlight.py`, which checks that the script warns whenever a volume is not off afterwards and never fails the job.

**`build`** — Installs FPC 3.3.1 with its matrix target (see [Compiler in CI](#compiler-in-ci)). `.github/scripts/build-programs.sh` builds every program and the [shared library](#shared-library) with `lwpt build --mode release`, builds them all again without lwpt's cache, and fails the job when a program differs between the two, since one compile in a CI run left an instruction out of `Goccia.VM` that the job's other compiles of it, and every compile of that commit elsewhere, kept ([#3027](https://github.com/frostney/GocciaScript/issues/3027)); rerunning the failed job compiles again. The staged Linux binaries must pass `check-glibc-floor.sh` ([Compiler in CI](#compiler-in-ci)), and the staged binaries are uploaded as intermediate artifacts, the library as `libgoccia-<target>`.

**`test`** (needs build) — Runs all JavaScript tests and, with `lwpt test --mode release`, the Pascal unit tests on all platforms, compiled on the platform they run on, then the three data-format compliance suites, which take seconds each and so share the job instead of waiting for runners of their own. They run after a failed step before them too, so each reports on its own. The FFI fixture library it builds on each target's runner (`fixtures/ffi/libfixture.so`, `.dylib` or `.dll`) is uploaded as `gocciascript-ffi-fixture-<target>`, which the release and the nightly pack into that target's archive; on Linux it is first held to the same glibc limit as the binaries (`check-glibc-floor.sh`).

**TOML** — prepares the pinned `toml-test` checkout, runs `GocciaTOMLComplianceRunner` over it, trusts the runner exit status, validates the report envelope, and uploads the per-platform JSON report. The pin is bumped weekly by `.github/workflows/toml-test-bump.yml`. **YAML** — runs `.github/scripts/run-yaml-compliance.sh`, which checks out the `yaml-test-suite` commit in `tests/compliance/yaml-test-suite.pin` and runs `GocciaYAMLComplianceRunner` over it; the job trusts the runner exit status and uploads the per-platform JSON report. The pin is bumped weekly by `.github/workflows/yaml-test-bump.yml`.
**JSON5** — verifies that the committed generated parser suite names the SHA in `tests/compliance/json5.pin`, and runs that suite together with the local stringify suite in `GocciaTestRunner`. The workflow trusts TestRunner's exit status, validates its JSON report shape, and uploads that report.

**`test262`** (needs build, ubuntu-latest x64 only, **non-blocking**) — Downloads the `gocciascript-x86_64-linux` build, checks out [`tc39/test262`](https://github.com/tc39/test262) at the SHA pinned in `scripts/test262-suite-sha.txt`, and runs a matrix of native `GocciaTest262Runner` shards. GitHub's strategy index and total define each shard; the merge step discovers the shard reports by glob and uses `scripts/run_test262_suite.ts --merge-shards` to produce the canonical report. The run step uses `continue-on-error: true` because the conformance lane is allowed to carry known steady-state failures while the engine closes compatibility gaps. On main, the JSON is also stashed via `actions/cache/save` under `test262-baseline-<sha>` so the PR workflow can compute Δ vs main, and `cd website && bun run publish-test262 ../test262-results.json` publishes the compressed run report plus its UTC daily dashboard pointer to Vercel Blob when `BLOB_READ_WRITE_TOKEN` is configured. Main runs also upload the `test262-profile` artifact and publish matching aggregate/detail profile payloads under the separate `test262-profiles/` Blob namespace for weekly performance review. The one-off `cd website && bun run backfill-test262` command seeds retained artifact reports and reruns expired historical days directly into Blob. The pin is bumped weekly by `.github/workflows/test262-bump.yml`. See [docs/test262.md](test262.md) for the harness and profile report contracts.

**`awfy`** (needs build, ubuntu-latest x64 only) — Downloads the `gocciascript-x86_64-linux` build, installs QuickJS, installs the JavaScriptCore shell from Ubuntu's `libjavascriptcoregtk-bin` (`.github/scripts/install-jsc.sh`), installs the latest Node Current release via `actions/setup-node` for the Node reference engine, checks out `smarr/are-we-fast-yet` at the SHA pinned in `perf/awfy/manifest.json`, and runs `node scripts/awfy-ci-report.js --awfy-dir awfy-suite/benchmarks/JavaScript --output awfy-report.json`. The report set is `ciReport` from the manifest: all pinned AWFY JavaScript benchmarks under Goccia with its JIT, the Goccia interpreter (the same binary with `GOCCIA_JIT=0`, [ADR 0226](adr/0226-the-barometer-measures-goccia-with-its-jit-and-as-the-interpreter.md)), QuickJS, `node --jitless`, `jsc --useJIT=false`, Node Current and `jsc --useJIT=true` ([ADR 0234](adr/0234-the-barometer-also-measures-jsc-with-its-jit.md)) (the manifest's `ciReport.engines`), with six interleaved samples per engine, each timed warm under the manifest's `warmProtocol` and with the engine order alternating from one repetition to the next ([ADR 0178](adr/0178-awfy-is-timed-warm-engines-alternate-and-interpreter-class-comparators-run-beside-quickjs.md)). The job uploads `awfy-report` as a 30-day artifact. On main, `cd website && bun run publish-awfy ../awfy-report.json` publishes the compressed report plus its per-run pointer (`awfy/daily/<YYYY-MM-DD>/<runId>.json`) and runner hardware summary to the separate `awfy/` Vercel Blob namespace when `BLOB_READ_WRITE_TOKEN` is configured ([ADR 0254](adr/0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)).

**`jetstream`** (needs build, ubuntu-latest x64 only) — Downloads the `gocciascript-x86_64-linux` build (run with its JIT and as the interpreter, `GOCCIA_JIT=0`), installs QuickJS, the JavaScriptCore shell (run as `jsc --useJIT=false` and as `jsc --useJIT=true`) and Node Current via `actions/setup-node` (run both as `node` and as `node --jitless`), and sparse-checks out the exact upstream files at the pinned JetStream 3.0 commit. All six pinned workloads run on one runner so every workload in the report shares the same CPU model and machine class ([ADR 0254](adr/0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)), with six interleaved process repetitions per engine, alternating the engine order from one repetition to the next, and checkpointing `jetstream-report.json` after every sample. The job uploads `jetstream-report` as a 30-day artifact, publishes complete or degraded reports on main unless the run was cancelled, then preserves any validation failure as the job result. The compressed report and per-run pointer live under the independent `jetstream/` Blob namespace. The website combines retained JetStream and AWFY summaries at `/performance`, compares trends within each runner CPU class, and fetches only the latest full reports for workload detail.

**`web-tooling-workload` / `web-tooling`** (needs build, ubuntu-latest x64 only) — The workload matrix downloads the `gocciascript-x86_64-linux` build, installs the latest Node Current release as the upstream build runtime, checks out `v8/web-tooling-benchmark` at the SHA pinned in `perf/web-tooling/manifest.json`, and installs upstream dependencies without running postinstall. Each matrix job runs one pinned workload under Goccia bytecode and uploads its report shard. Each workload bundle contains one upstream benchmark module and only its declared `third_party` payloads; the Goccia harness times one direct `fn()` invocation per process sample. The `web-tooling` merge job requires one structurally complete shard for every manifest workload and uploads the normalized all-workload `web-tooling-report` as a 30-day artifact. On main, `cd website && bun run publish-web-tooling ../web-tooling-report.json` publishes the compressed report plus its UTC daily pointer to the separate `web-tooling/` Vercel Blob namespace when `BLOB_READ_WRITE_TOKEN` is configured.

**`benchmark`** (needs build) — Runs all benchmarks on all platforms for one round (`GOCCIA_BENCH_ROUNDS=1`): nothing reads these timings, and one round shows every benchmark still runs. On main (ubuntu-latest x64), it additionally emits JSON and validates the report shape. PR comparison no longer reads a cached baseline from here — each PR builds and benchmarks `main` on its own runner ([ADR 0076](adr/0076-same-runner-benchmark-comparison.md)). The main bytecode benchmark lane also captures deterministic VM profile details, uploads the `benchmark-profile` artifact, and publishes aggregate/detail profile payloads under the separate `benchmark-profiles/` Blob namespace when `BLOB_READ_WRITE_TOKEN` is configured.

**`cli`** (needs build + fault-build) — Downloads pre-built binaries and runs CLI behavior smoke tests on all platforms via Bun, through `scripts/run-cli-checks.ts`, whose list is the inventory of checks, after building the FFI fixture library; it runs them three at a time, each in a process of its own (see [Testing — CLI Behavior Tests](testing.md#cli-behavior-tests-ci-integration)). Among them, `scripts/test-engine-faults.ts` runs every application from `fault-build` and checks that a real engine fault stops it with exit `70` ([ADR 0201](adr/0201-every-application-stops-on-an-engine-fault.md)). `fault-build` builds those applications for each target with the fault-injection hook (the `-faults` entries of `lwpt.toml`), on the runners and with the link libraries `build` uses, and uploads them as `fault-injection-<target>`, a name nothing that packages a build matches. Windows runs additionally assert that `GocciaRunner` does not link OpenSSL DLLs (HTTPS must use the platform TLS stack statically).

**`artifacts`** (needs test + awfy + jetstream + web-tooling + benchmark + cli, main only) — Uploads production binaries after all checks pass, deriving the executable names from the `source/app/*.dpr` entrypoints. The rolling `nightly` prerelease is not a `ci.yml` job: `.github/workflows/nightly.yml` runs on a schedule, every three hours, and looks for the newest commit on `main` with a `CI` run that concluded `success`, either for a push (of the commit or of a tag on it) or started by hand (`workflow_dispatch`) on `main`. Each uploads every artifact the nightly needs. A newer merge cancels the push runs of older `main` commits, but never a tag's run or one started by hand. A cancelled or failed run is never published, nor is one started by hand on another branch or a tag. A commit is a candidate when `main`'s head or a `nightly-workflows/` branch has its `.github/workflows` tree: GitHub refuses to move a tag to a commit with a workflow file that no branch has at its head ("refusing to allow a GitHub App to create or update workflow … without `workflows` permission"), and the job token can never have that permission. The branches come from the same workflow: its `keep` job runs on each push to `main` that changes a workflow file and makes the branch `nightly-workflows/<tree SHA>` at that commit, so a build that passes CI after a later workflow change can still be published. A nightly deletes the branches of the commits before its own, except the one with its own workflow files. They start no workflow, and hold no work: don't build on them or delete them by hand. A nightly looks at every commit on `main` back to the one the `nightly` release names, or at the newest 300 when that one is not among them, which the log says. `.github/scripts/test-nightly-check.js` tests this choice against a simulated GitHub. When none of them qualifies, the run ends successfully with a notice and leaves the published nightly as it is. It publishes when that run's commit is ahead of the commit the `nightly` release names in its notes (or has diverged from it, after a rewritten `main`), or when there is no release or it names no full commit, and does nothing when no newer commit has passed or the run's one-day artifacts have expired; a manual run on `main` publishes the newest passing build at once. It checks out the run's `head_sha` and downloads that run's `gocciascript-<target>` artifacts, the six native targets' `gocciascript-ffi-fixture-<target>` included. If any of the seven target artifacts (the six native ones and `wasm32-wasip1`, which the `wasm` job uploads), a native target's FFI fixture library or a packaged archive is missing, the job fails without touching the existing release; otherwise it packages the seven targets with `.github/scripts/package-release-archive.sh`, the same script the tagged `release` job uses, moves the `nightly` tag to that commit with `git push`, and only then deletes and recreates the `nightly` prerelease from the tag, under the non-cancelling `nightly-release` concurrency group. The tag is pushed with git because `gh release create --target <sha>` asks the Releases API to create it, and for a commit that is no branch head GitHub requires a `workflows` permission the job token cannot have; a refused tag push stops the job with the published release unchanged. The published commit is read from the release rather than the tag, so a publish that stopped after moving the tag, or after deleting the release, is published again by the next run. A commit newer than that run's, still in CI or failed, does not hold the nightly back: the newest build that passed is what gets published. Keeping the job out of `ci.yml` means a cancelled `main` run can never stop between deleting and recreating the release. A scheduled workflow uses the default branch's copy of `nightly.yml`, so changes to it take effect only after merge.

The nightly publishes the shared library too. It packages each native target's `libgoccia-<target>` artifact with `.github/scripts/package-library-archive.sh`, the script the tagged `release` job uses, and a missing one fails the job in the same way.

**`release`** (needs test + awfy + jetstream + web-tooling + benchmark + cli + wasm, tags only) — Downloads all platform build artifacts, the `wasm32-wasip1` modules included, and packages each target with `.github/scripts/package-release-archive.sh`, which owns the target list and the asset names shared with the nightly: it stages only the shipped binaries derived from the `source/app/*.dpr` entrypoints and restores their executable bit (artifacts do not keep file modes), bundles them with `tests/`, the `fixtures/` those tests import, read and load, `benchmarks/`, and `examples/` into per-platform archives (`.tar.gz` for Linux, `.zip` for macOS and Windows), with the `test` job's FFI fixture library for the target in a native archive's `fixtures/ffi/`, so the suite a native archive ships can run from the unpacked archive, and runs `.github/scripts/check-release-archive.sh`, which fails the job if an archive lacks a shipped binary, a licence, a tracked file of `fixtures/` or a native archive's fixture library, or records a non-Windows binary without the executable bit. The `wasm32-wasip1` archive (`.tar.gz`) holds the two WebAssembly modules as `.wasm` instead, with ICU's data file under `icu/` and ICU's license, each checked for presence ([WebAssembly](webassembly.md#publishing)). `.github/scripts/package-library-archive.sh` packages the shared library beside them, for each target it lists. The `pr.yml` job `release-packaging` runs `package-release-archive.sh` on the `build-pr` binaries without publishing anything: as the Linux x64 `.tar.gz`, as the `x86_64-darwin` target's macOS `.zip`, and as the `wasm32-wasip1` archive. It skips the usual `chmod` after the download, as this job does, so the check fails if packaging stops restoring the bit, and it then runs `GocciaRunner` from the extracted Linux and macOS archives and the bundled suite with the extracted Linux archive's own `GocciaTestRunner`, from that archive's directory. The `release` job then generates categorized release notes via [git-cliff](https://git-cliff.org/) (`cliff.toml`), and creates a GitHub release using `softprops/action-gh-release`. The `homebrew` job (needs release) then calls `.github/workflows/homebrew.yml`, which opens or updates the pull request in [frostney/homebrew-tap](https://github.com/frostney/homebrew-tap) that moves the formula to the highest released version: `.github/scripts/update-homebrew-formula.py` sets the archive URLs, the checksums and the list of installed programs from the published macOS and Linux archives. It waits for the tap's own checks, which install and test the formula, and merges the pull request when they pass ([CI Integration](#ci-integration)). For a dry run, make a branch in the tap from a commit with an older formula and name it: `gh workflow run homebrew.yml -f tap-branch=<branch>`. On a branch with the current formula there is nothing to merge, and the run ends without testing anything. The `npm` job (needs release) starts `npm-publish.yml` on the tag, which publishes the [npm package](webassembly.md#publishing-the-npm-package) with the release's module.

### `pr.yml` — Pull requests

Job graph: `plan -> build (+ build-main, benchmark-layouts, fault-build) -> test / benchmark -> benchmark-comment / awfy-report -> awfy-comment / jetstream-report -> jetstream-comment / web-tooling-workload -> web-tooling-report -> web-tooling-comment / test262 -> test262-merge -> test262-comment / boot-timing / cli`. `test`, `benchmark`, and `boot-timing` feed `timing-comment`; `docs`, `test-structure`, `website`, `wasm`, `win32-link` and `win32-tests` need only `plan`. `npm-package` needs `wasm`, whose module it packs into the [npm package](webassembly.md#the-npm-package) and uses from fresh projects. Which of these jobs a pull request runs is in [Which jobs a pull request runs](#which-jobs-a-pull-request-runs). `website` runs the site's Biome check and `bun run test` in `website/`, which nothing ran before, and type-checks it without a build (`next typegen && fumadocs-mdx && tsc --noEmit`, so route types are checked too). Loading `next.config.mjs` makes Fumadocs regenerate `.source/` without waiting for the write, and `next typegen` can exit with a file truncated, so `fumadocs-mdx` writes `.source/` again, to completion, before `tsc` reads it; Vercel's `next build` type-checks as well, but only on Vercel. The `website` job's last step fails when the pull request records more [Astryx findings](../website/README.md#getting-started) of any kind than the source has on its base branch. A new push to the pull request cancels its previous run (`cancel-in-progress`). The merge jobs (`test262-merge`, `web-tooling-report`) and the comment jobs (`awfy-comment`, `jetstream-comment`, `web-tooling-comment`, `timing-comment`, `test262-comment`) use `!cancelled()` rather than `always()`. They still run after a failed shard or workload, and a missing shard fails its merge job with the missing shards or workloads named. A cancelled run skips them, so the replaced commit shows cancelled instead of failing on artifacts the cancellation never produced, and its missing reports do not overwrite the PR comments. `.github/scripts/test-report-publishing.js` fails if a job-level `if:` in any workflow uses `always()`. The six steps that post a comment, `benchmark-comment`'s included, call GitHub's API through `actions/github-script` with `retries: 3`: a failed request, such as a `5xx` answer, a `429` or a connection that closes without an answer, is tried again after 1 s, 4 s and 9 s, and the step fails only when all four attempts do, where one such failure used to fail it. A `400`, `401`, `403`, `404` or `422` gets no pause: the action sends that request again at once, up to three times, and then fails. The same test fails if an `actions/github-script` step in any workflow sets no `retries` of 1 or more.

Runs on **ubuntu-latest x64 only**, except that `win32-tests` runs on Windows and `npm-package` also uses the package there; workload suites may fan out through matrices on that platform. `wasm` builds `wasm32-wasip1` modules there, and `win32-link` cross-compiles for `i386-win32`.

**`win32-link`** — Installs the `i386-win32` units and builds the production programs and the Win32 exception probes for that target, each with SafeSEH applied and checked ([Win32 exception metadata](contributing/win32-safeseh.md)). A program that links a toolchain object the manifest has not reviewed fails it, as it would fail `ci.yml`'s `build` on `main`. `ci.yml`'s fault-injection build stays on `main`. It runs beside `build`, and nothing waits on it.

**`win32-tests`** — Compiles every Pascal test for `i386-win32` on `windows-latest`, with the same SafeSEH check, and runs it: lwpt compiles a test where it runs.

**`build`** — Installs FPC and lwpt, compiles all programs with `--mode release`, runs the YAML compliance suite with the `GocciaYAMLComplianceRunner` it built (`.github/scripts/run-yaml-compliance.sh`, as `ci.yml`'s `test` job does), stages the `source/app/*.dpr` binaries, and uploads that staged set as `build-pr`.

**`test`** (needs build) — Runs all JavaScript tests and Pascal unit tests.

**`benchmark`** (needs build + build-main + benchmark-layouts) — Compares the PR against a `main` build measured **on the same runner**. The `benchmark-layouts` job, one leg for the `main` commit the PR is merged into (`$GITHUB_SHA^1`, [ADR 0406](adr/0406-the-pr-benchmark-comparison-builds-main-at-the-commit-the-pr-is-merged.md)) and one for the PR, builds each benchmark runner with the PR's `toolchain.lock`, so a compiler change never shows up as a PR's delta, and links each four more times with its code at other addresses ([Code layouts](code-placement.md#code-layouts), [ADR 0243](adr/0243-pr-benchmark-runs-measure-other-code-layouts.md)); the `benchmark` job then warms up the runner (discarded) and measures both builds with [`scripts/benchmark-ab.js`](../scripts/benchmark-ab.js), each run on another layout of each and with its stack at another place ([ADR 0397](adr/0397-each-pr-benchmark-run-starts-its-stack-at-another-place.md)), and `benchmark-comment` posts the comparison; [Benchmarks](benchmarks.md#pr-benchmark-comparison) describes the method and the comment (issue #815, [ADR 0240](adr/0240-pr-micro-benchmarks-run-one-file-at-a-time-interleaved-with-a-measured.md)). The comparison is advisory (comment-only, never merge-blocking). The deterministic profile diff (opcode/allocation counts) is regenerated from `build-main`'s benchmark runner. If no `main` build is available, shows results without comparison.

**`test262`** (needs build, **non-blocking**) — Checks out `tc39/test262` at the pinned SHA and runs a matrix of native `GocciaTest262Runner` shards. GitHub's strategy index and total define each shard, and `scripts/run_test262_suite.ts --merge-shards` validates and merges every downloaded shard report. Failing tests do not fail the job. The downstream `test262-comment` job (under `!cancelled()`, when the plan runs it) restores the most recent `test262-baseline-` cache entry from main, then `bun scripts/run_test262_suite.ts --comment test262-results.json <baseline>` builds the markdown body and the workflow posts/updates a comment using marker `<!-- test262-results -->`. [Testing](testing.md#pr-workflow-githubworkflowspryml) describes the comment's contents. PR CI does not generate or upload the full-corpus test262 profile artifact.

**`awfy-report`** (needs build + build-main) — Runs the same `ciReport` AWFY set as full CI on the PR x64 build, running the PR's and `build-main`'s Goccia runners, each with its JIT and as the interpreter (`GOCCIA_JIT=0`), beside QuickJS, `node --jitless`, `jsc --useJIT=false`, the latest Node Current release and `jsc --useJIT=true` with six interleaved warm samples per engine. It uploads the normalized `awfy-report` JSON artifact. The downstream `awfy-comment` job posts or updates an `AWFY Results` comment with median timings, a column per engine, a PR-vs-main Δ for each Goccia mode, and geomean ratios; min/max/CV and raw samples remain in the artifact.

**`jetstream-report`** (needs build + build-main) — Runs all six frozen JetStream workloads on one runner under the main and PR Goccia runners, each with its JIT and as the interpreter (`GOCCIA_JIT=0`), QuickJS, `node --jitless`, `jsc --useJIT=false`, Node Current and `jsc --useJIT=true` ([ADR 0254](adr/0254-barometer-records-runner-hardware-and-compares-within-cpu-classes.md)). Engine samples remain interleaved, with the order alternating from one repetition to the next, within each workload across six repetitions, and the job uploads the normalized `jetstream-report` JSON artifact. The downstream `jetstream-comment` job posts or updates a `JetStream 3 Performance Barometer` comment with separate QuickJS, Node.js --jitless, JSC (no JIT), Node.js and JSC (JIT) reference ratios for the PR's build with its JIT and as the interpreter, plus the runner hardware summary.

**`web-tooling-workload` / `web-tooling-report`** (needs build) — Runs the same direct-invocation workload matrix as full CI on the PR x64 build, using Goccia bytecode only, then validates and merges the shards into the normalized `web-tooling-report` JSON artifact. The downstream `web-tooling-comment` job posts or updates a `Web Tooling Benchmark` comment with per-workload build/execution status and Goccia `runs/s` where available; full stdout/stderr for failures and min/max/CV remain in the artifact.

**`cli`** (needs build + fault-build) — Builds the FFI fixture library and runs CLI behavior smoke tests via Bun through `scripts/run-cli-checks.ts`, as `ci.yml`'s `cli` job does (see [Testing — CLI Behavior Tests](testing.md#cli-behavior-tests-ci-integration)); that script's list is the inventory of checks, and its `scripts/test-engine-faults.ts` runs on the applications `fault-build` builds with the fault-injection hook. `test-cli-permissions.ts` covers the capability flags, limits, and permission defaults. `test-cli-apps.ts` includes `GocciaScriptLoaderBare` coverage for stdin, `-`, input files, CLI-local `print`, module source type, and absence of the loader runtime profile, plus `GocciaRunner` sandbox-mode coverage for `--copy` / `--copy-rw` inputs, the `sandbox` config section, virtual `fs`, `$`, shared and child-sandbox `runScript` / shell `goccia`, diff output, the engine resource and fetch-policy options, and the `runScript` failure kinds for every guest-reachable failure and every host-set ceiling.

FPC is installed only in the `build`, `fault-build`, `test` and `wasm` jobs of both workflows and `pr.yml`'s `build-main`, `benchmark-layouts`, `win32-link` and `win32-tests`. In `ci.yml`, the AWFY, JetStream, Web Tooling, benchmark, cli, and test262 conformance jobs reuse the pre-built binaries and artifacts from that job; in `pr.yml`, the AWFY, JetStream, Web Tooling, benchmark, test262, and cli jobs do the same.

Report publication uses `.github/scripts/publish-website-report.sh` for the optional Blob token check and one website dependency installation per CI job. The workflow retains report arguments, timestamps, artifact conditions, and profile archive creation. Checked-out PR report jobs share `.github/scripts/upsert-pr-comment.js`; report builders retain their markdown and comment markers.

### Which jobs a pull request runs

On a pull request, `pr.yml` and `engine.yml` each start with a `plan` job. It lists the files the pull request changed and runs only the jobs that read one of them. Every other job needs `plan` and shows on the pull request as skipped.

Every other event runs every job. The planner plans only `pull_request` events; `pr.yml` runs on no other, and `engine.yml` also runs on [most pushes to `main`](#which-merges-start-ci-and-engine) and `feat/g2-**` and when dispatched.

What each job reads is written once, in [`.github/job-plan.yml`](../.github/job-plan.yml). A job's `reads` are the files it, or what it builds or measures, depends on. Every job that needs it reads them too, since it runs that job's output: a change to `source/` runs `build` and every job that tests or measures what `build` built.

A job's `checks` are files only its own steps read, such as `build`'s formatter check. A job that runs takes every job it needs with it, so `benchmark` always has `build`'s and `build-main`'s artifacts.

The lists come from each job's steps and the scripts they run. They were checked against the files the jobs opened in an instrumented run of both workflows ([#3191](https://github.com/frostney/GocciaScript/issues/3191)). `benchmark`, `benchmark-comment` and `timing-comment` were not traced, so theirs come from their scripts alone.

The plan errs towards running. A change to `pr.yml` or `engine.yml`, to `.github/actions/` or `.github/scripts/`, to the plan, to `.gitattributes` or to a `.gitignore` runs every job.

A changed path that no job reads, and that the plan's `read-by-none` list does not name, runs every job too. A new kind of file is never left out unseen.

The rest of `.github/` (the other workflows, the templates, the settings) is read only by the `docs` check, and the other workflows also by `test-structure`, so a change to it runs those. The `read-by-none` list holds what no job reads: editor and agent settings, the release-notes settings, the git hooks, the logo sources, the APT packaging files and `vitest.config.js`.

The changed files are those between the merge base of the pull request's base and head commits and its head (`git diff --name-only --no-renames`). A renamed file counts under both names, and a deleted file counts too.

`main`'s newer commits are not in that range. A branch that is behind `main` runs the jobs its own changes need. After a merge of `main` into the branch, the merge base moves up to it, so none of `main`'s changes count, only what the merge itself changed, such as a resolved conflict. If the run's `github.event.pull_request.base.sha` is older than the merged `main`, what `main` changed in between counts too, which normally only adds jobs. A stacked pull request compares with the branch below it.

The planning job reads the names from git, from the whole history fetched without file contents. It has no file-count limit, where GitHub's API lists at most 3,000 files of a pull request. It needs no token, so a pull request from a fork plans the same way.

When git cannot list the changed files, the plan job warns and every job runs. When the plan job fails on a pull request, every job that needs it is skipped and the run fails, never passing with jobs left out.

The merge and comment jobs that run under `!cancelled()` also require `needs.plan.result == 'success'`. They still run after a job they need failed, and that job still counts as failed.

A skipped comment job posts nothing, so the pull request keeps its earlier comment. That comment can describe an earlier head: a later push that undoes the change it measured leaves it in place.

`bun .github/scripts/job-plan.ts check` holds the plan to the workflows. It fails when a workflow gains a job the plan does not name, when the plan names a job that is gone, when a job's `if:` no longer asks the plan or no longer needs `plan`, and when a path in the plan matches no tracked file.

It also fails on a plan it cannot read (an unknown key, a list where a map belongs), an unknown or self-including group, a `read-by-none` path that a job reads, and a `plan` job that no longer plans: one with a condition, a need, another output, or a step that may continue on error or runs the planner only in a comment, or a step given other commits to compare than the pull request's base and head, which would compare a commit with itself and skip every job.

The `plan` job runs that check, and the planner's own tests (`--self-test`), on every run of both workflows, so they are never left out. On a pull request a failure fails the run. On any other event it warns and every job runs, so a push to `main` that starts `engine.yml` never loses its jobs to a broken plan. `replay --workflow <file>` prints the plan for a list of changed paths on its input.

### Which merges start CI and Engine

A push to `main` starts `ci.yml` and `engine.yml` when it changes any file other than these ([ADR 0421](adr/0421-a-merge-that-changes-only-the-website-or-documentation-starts-no-engine.md)):

- everything under `website/` and `docs/`
- Markdown anywhere, except under `tests/` and `fixtures/`

A merge that changes only such files starts neither, so it also cancels no run of an earlier merge. Its pull request has already run the jobs that read those files.

`docs.yml` runs the documentation checks on Linux, with the same steps as `pr.yml`'s `docs` job, for every push to `main`. Only the length check differs: `main`'s pages are held to their limits without the 40 lines a pull request keeps free on a page it grows ([Tooling](contributing/tooling.md#markdown-lint)). Tags and runs started by hand are not filtered.

The filter is `on.push.paths` in both workflows, and `job-plan.ts check` fails when the two lists differ. To test `main` after a merge that started nothing, for example when it repairs a failed run, use `gh workflow run ci.yml --ref main`, or `engine.yml`.

## Changelog

The project maintains a `CHANGELOG.md` generated from git history using [git-cliff](https://git-cliff.org/). The configuration lives in `cliff.toml` at the project root.

### How It Works

Commits are categorized by their leading verb into groups:

| Verb prefix | Category |
|-------------|----------|
| `Add`, `Implement`, `Support`, `Allow`, `Create`, `Enable` | 🚀 Added |
| `Fix`, `Fixes`, `Route`, `Thread`, `Harden`, `Handle` | 🐛 Fixed |
| `Improve`, `Include`, `Make` | ✨ Improved |
| `Replace`, `Optimize`, `Promote`, `Eliminate`, `Bypass`, `Inline` | ⚡ Performance |
| `Remove` | 🗑️ Removed |
| `Refactor`, `Extract`, `Update`, `Strip` | 🏗️ Internal |
| Commits whose changed paths are at least half under `website/` | 🌐 Website |

This table shows common prefixes. See `cliff.toml` for the complete list of patterns, which includes additional verb-specific and phrase-specific matchers. Website commits are detected by changed path before prefix grouping so site changes stay separate from language/runtime changes. The path check requires the website to be the *predominant* surface — at least half the commit's changed paths — so a cross-stack change that happens to touch one file under `website/` still lands in its prefix group rather than 🌐 Website. Release sections are generated only for semver-style tags such as `0.7.0` or `v0.7.0`; moving tags such as `nightly` are ignored.

### Generating the Changelog

```bash
# Install git-cliff
brew install git-cliff           # macOS
cargo install git-cliff          # Any platform with Rust

# Add the section of a new version. Do not regenerate the whole file: a patch
# release tagged outside main, such as 0.24.1, would be missing from it.
git-cliff --unreleased --tag <version> --prepend CHANGELOG.md

# Preview unreleased changes
git-cliff --unreleased

# Preview the latest release notes
git-cliff --latest --strip header
```

### CI Integration

Releases are cut with the `/create-release` flow, and **publishing is owned by CI**. `/create-release`'s job **ends at pushing the tag**: the changelog and version bump (`version` in `lwpt.toml` and `BAKED_VERSION` in `source/generated/Goccia.Version.Generated.inc`, which `scripts/test-build-hooks.py` compares) land on a `release/<version>` branch through a squash-merged release PR *before* the tag is created, so the tag always contains its own changelog (the release commit is `chore(release): <version>`, which `cliff.toml` skips). Do **not** run `/create-release`'s own publish step (`gh release create`) for this repo — pushing the tag triggers the `ci.yml` `release` job, which is the only place the built platform archives exist. That tag-triggered job *only publishes*: it renders the latest release section with [`orhun/git-cliff-action`](https://github.com/orhun/git-cliff-action) (`--latest`) and creates the GitHub release with the archives via `softprops/action-gh-release`. It does **not** regenerate or commit the changelog — that already happened before the tag, which keeps each release self-contained. The tag's `homebrew` job then opens a pull request in [frostney/homebrew-tap](https://github.com/frostney/homebrew-tap) that moves the formula to the release, waits for that repository's checks and merges it; only then does `brew install` give the new version. When a check fails, or the checks take longer than two hours, nothing is merged and the tag's run is red. Rerun a flaky check in the tap, or fix the cause on the tap's `main`, not on the pull request's branch, which each run writes anew; then rerun the tag's `homebrew` job. A rerun takes the tag's copy of `.github/scripts/update-homebrew-formula.py`, so after a fix to that script on `main` here, run `gh workflow run homebrew.yml` instead. The tag's `npm` job starts `npm-publish.yml`, whose result the tag's own run does not show: **check that it passed** (`gh run list --workflow npm-publish.yml`), and otherwise [start it again](webassembly.md#publishing-the-npm-package). GitHub's auto-generated release notes (`.github/release.yml`) provide an additional PR-label-based view.

#### Patch release without the rest of `main`

To release a fix alone while `main` already holds changes for the next version, as 0.24.1 did:

1. Push a branch `release/<major>.<minor>` that starts at the released tag, and cherry-pick the fix's commit from `main` onto it. Give the version a milestone with the fix's issue only: the other issues closed since the tag ship with the next version.
2. Open the release PR against that branch instead of `main`, with the changelog section, its highlight in `cliff.toml` (the release notes are rendered from the tag's copy), and the version in `lwpt.toml`, `source/generated/Goccia.Version.Generated.inc` and the example of `docs/embedding.md`.
3. Squash-merge it and tag the merged commit. The tag's run tests every platform before it publishes; to find a platform's failure before tagging, start that run by hand with `gh workflow run ci.yml --ref release/<major>.<minor>`.
4. After the release is published, open a PR to `main` with the same section, highlight and version, titled `chore(release): …` so that `cliff.toml` skips it. The tag is not in `main`'s history, so git-cliff would list the fix again in the next version: add its `main` commit to `commit_parsers` in `cliff.toml` as `{ sha = "<full SHA>", skip = true }`, before the entries that match by message, because the first match wins.
5. Delete the release branches. The tag keeps the commits.

### PR Labels

PRs should be labeled for the GitHub release notes categorization:

| Label | Category |
|-------|----------|
| `new feature` | 🚀 New Features |
| `spec compliance` | 📐 Compliance |
| `bug`, `os specific` | 🐛 Bug Fixes |
| `performance` | ⚡ Performance |
| `documentation` | 📖 Documentation |
| `internal` | 🏗️ Internal |

## Auto-Formatter

`lwpt format` rewrites the project's Pascal files outside `source/engine`: PascalCase routine names, the parameter `A` prefix, stray spaces before `;`, `)` and `,`, and grouped, sorted `uses` clauses. `[format]` in `lwpt.toml` sets what it covers.

```bash
lwpt format              # Format all project Pascal files
lwpt format --check      # Check only (exit 1 if changes needed)
lwpt format file.pas     # Format specific files
```

### Pre-Commit Hook

The formatter runs automatically on staged `.pas`/`.dpr` files before each commit via [Lefthook](https://github.com/evilmartians/lefthook). To enable this after cloning:

```bash
# Install Lefthook (see CONTRIBUTING.md for all platforms)
brew install lefthook     # macOS
sudo snap install lefthook  # Linux
scoop install lefthook    # Windows

# Register git hooks
lefthook install
```

The hook configuration is in `lefthook.yml`. It auto-stages formatting fixes (`stage_fixed: true`) so you don't need to `git add` after the hook reformats files.

## Direct FPC Compilation

To compile one program or unit with `fpc` itself, against units that stay between runs:

```bash
lwpt install   # writes lwpt.cfg, FPC's search paths of the project and its packages
bash scripts/engine/unit-fpc.sh runner -FEbuild source/app/GocciaRunner.dpr
```

The script passes the entry's flags and keeps the units in `build/units/<entry>`.
