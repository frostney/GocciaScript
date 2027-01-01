# Precompiled bytecode modules

<!-- search: precompile, compile once and run many times, ahead of time, gbc -->
## Executive Summary

- GocciaBundler compiles a source file to a `.gbc` file without running it; GocciaRunner runs a `.gbc` entry and, with `--prefer-bytecode`, takes a `.gbc` companion for an import.
- A file records its compile profile and goal; a run with other settings refuses it before any of its code runs, and a present but invalid companion is an error, never a silent fallback to source.
- Every file is read as untrusted input: bounded, verified instruction by instruction, and checked at run time where the code cannot show what a register holds.
- Bytecode modules link through the same module records as source modules: imports, cycles, live bindings and top-level `await` behave alike.

## Command line

```bash
./build/GocciaBundler library.mjs
./build/GocciaRunner --prefer-bytecode app.mjs
./build/GocciaRunner library.gbc
```

GocciaBundler writes `library.gbc` beside the source. Each input file is compiled on a thread of its own by a fresh engine (`TGocciaEngine.CompileArtifact`) under that file's settings; `--jobs` bounds how many run at once. Every function is compiled with its code, not lazily, and nothing runs. A `.gbc` input is refused (`Cannot compile bytecode file`). The bundler grants no capabilities: a config's `permissions` block is validated and any grant it requests reported as ignored. `--source-map` writes the JSX transform's map beside the bytecode file. A file whose bytecode would pass the 64 MiB limit below is not written: the bundler reports `the bytecode file would be <size> bytes, which exceeds the 67108864 byte limit` for it, exits 1 and does not write its output path (a file already there stays as it was). As after any other error in one file, the other files of a directory are still compiled when more than one job runs (`--jobs` above 1, or no `--jobs` on a machine with more than one processor); with one job the run stops at that file.

GocciaRunner runs a `.gbc` entry through `TGocciaEngine.RunArtifact`. The entry takes the goal recorded in the file; an explicit `--source-type` that names the other goal is rejected. A Module entry links its imports as a source module would. A Script entry keeps GocciaScript's acceptance of import declarations: the file holds their text, which runs as a module of its own before the Script ([Engine README § Script entries with imports](engine/README.md#script-entries-with-imports)).

`--prefer-bytecode`, or the `prefer-bytecode` config key, makes an import of `library.mjs` select `library.gbc` when that file exists, even if the source has been removed. Extensionless and directory-index imports find companions the same way. Without the option, imports select source; an explicit `.gbc` import loads bytecode either way. A source-phase import (`import source x`) never takes a companion, since it needs the source text.

A file that compiles as a Script by default (no static `import` or `export`, not `.mjs`) can be compiled as a Module with `--source-type=module`. Only Module files can be imported: importing a Script's `.gbc` fails with `Imported bytecode requires a linked module artifact`.

## Profiles and addresses

A `.gbc` file records the compile profile of the engine that wrote it (`CurrentArtifactProfile`): the compatibility flags, the preprocessors, strict-types, unsupported-feature warning recovery and the goal, in `TGocciaCompileProfile`'s fields (`Goccia.Bytecode.Profile`), plus whether the engine was unrestricted. `TGocciaEngine.CheckArtifact` compares them with the running engine's settings, for the entry and, through `SetArtifactCheck` in `Goccia.Modules`, for every imported file. A mismatch fails with `Bytecode compile profile does not match the engine` before anything in the file runs. Pass the same compatibility and strict-types options to the bundler and the runner.

A loaded file becomes the module record of its logical address (`ArtifactModulePath`), which uses the bytecode file's directory and name with the extension of the source it was compiled from (`.js` when that had none). The loader uses the canonical source path for module identity and relative imports if that source exists. A standalone artifact resolves relative imports from its canonical directory. An import of `library.mjs` and an import of `library.gbc` share one record, and the same rule applies to a `.gbc` entry, a Script entry's imports included. `import.meta` names the address relative imports resolve from: the canonical source path, or the logical address in the artifact's canonical directory.

Companions are held to the same rules as their sources. The resolver probes the source path through the read policy before it takes the companion (`PreferBytecodeCompanions` on the module resolver), the read capability judges the `.gbc` file it resolved to, and a companion of a CommonJS file is refused as the file itself would be. In sandbox mode imports take companions from the virtual filesystem too, but the entry must be a source file (`sandbox mode runs source files, not bytecode`).

A present companion that fails to load (a damaged file, another engine's or build's file, another profile) fails the import with `Cannot load bytecode module '<path>': <reason>`. It never falls back to the source.

## Validation

A bytecode file is untrusted input. Before reading, a file over 64 MiB (`GOCCIA_GBC_MAX_FILE_BYTES`) is refused. The writer keeps to the same bound, so that it never hands out a file no reader takes: `SaveArtifact` refuses one with its size and the limit. A file takes 16 bytes for each instruction with its line and column, so the limit is reached at about 4,190,000 instructions, for example an array literal of 2,100,000 elements; such a source still runs when it is compiled from source. `LoadArtifact` then:

- checks the `GBC\0` magic, the format version ([Bytecode VM, Binary Format](bytecode-vm.md#binary-format)), the runtime tag `goccia-engine` and the instruction-set fingerprint, so a file from the old engine or from a build with other opcodes is refused with a message telling you to recompile
- bounds every length and count against the bytes left, nesting to 256 functions, and rejects unknown flags, constant kinds, opcodes and trailing bytes
- rebuilds constants from explicit kinds, so a file cannot forge a pointer or a hole
- verifies every template (`Goccia.ArtifactVerify.inc`; with `aloLazyBodies`, an option for hosts, that of a function's body on its first call, [Embedding](#embedding)): operands, an inline cache for each instruction of its own (but for the pairs the compiler makes for one reference), jump targets, a terminator at the end, consistent exception handler depth, the prologues, and direct-eval descriptions
- refuses a module record (`VerifyModuleInfo`) whose parts disagree, in ways the compiler never writes:
  - a request that is malformed, named twice or named by nothing; an import, re-export, `export *` or evaluation-order entry naming a request the module does not have;
  - an evaluation order that names a request twice in one phase, leaves out a request an entry needs (a deferred namespace import's request in the deferred phase, which an eager entry does not stand for), or defers a request no deferred namespace import names (it does not check the order of its entries, which links in any order);
  - an import outside cell *n* of the *n*th import, under a name another import has, or with an export name; a local export of an imported name, with a request, an import name or a place, or in a cell other than the one the compiler gives its binding (the next after the imports for each new binding); a re-export with a local name or a cell; an export name declared twice;
  - a cell count other than the one those entries add up to, or above the compiler's limit (`MODCELL_CONST`); a name that is not well-formed UTF-16, such as an import name with the U+DC00 that marks a name spelling a kind of import ([Bytecode VM § Binary Format](bytecode-vm.md#binary-format)) before any other text; a request, import or re-export with no place, or a place that is negative or half given;
  - a module function that is not a generator, or whose top-level `await` disagrees with the record.

  Linking then refuses a module whose code makes no cell for one of its local exports, naming the file, before a namespace or an importer reads it

Instructions whose safety depends on a register holding a particular kind of value are checked at run time in code read from a file. [Bytecode VM § Binary Format](bytecode-vm.md#binary-format) describes the layout and the checks.

Files are versioned with the engine: rebuild them after upgrading GocciaScript.

## Embedding

`TGocciaEngine` (`Goccia.Embed`) exposes the same operations the applications use:

| API | Behaviour |
|-----|-----------|
| `CompileArtifact(FileName, Source, Bytes, R)` | Compiles `Source` as `Run` would (the engine's `SourceKind`, `Profile` and module-source setting) and returns the file's bytes; `False` with `R`'s error fields set for source that does not compile, or whose file would pass the 64 MiB limit |
| `RunArtifact(FileName, Bytes)` | Runs the bytes as the entry, with the profile and goal checks above, and returns a `TGocciaRunResult` like `Run` |
| `DefineModuleProvider(Specifier, Provider, Err)` | Registers a virtual address whose module the provider supplies when it is first imported, as source text or as a Module file's bytes, loaded with the checks above ([Provided modules](embedding.md#provided-modules)) |
| `ModuleCacheLookup`, `ModuleCacheStore` | A host's cache of compiled modules, handed over and loaded back as Module files ([Module compile cache](embedding.md#module-compile-cache)) |

Imports of `.gbc` files go through the module loader (`Goccia.Modules`): an explicit `.gbc` specifier, or the companion a resolver with `PreferBytecodeCompanions` selects. The loader reads files through the engine's file reader, which a host can replace with `SetFileReadHook`, as sandbox mode does for its virtual filesystem. A bytecode buffer the host holds in memory is imported under a virtual address through a module provider.

Lower down, `Goccia.Artifact` provides `SaveArtifact` (a compiled Script or Module to bytes; it raises `EGocciaArtifact` for a template the format cannot hold, such as a lazy function not compiled yet, and for a file over the 64 MiB limit, [Validation](#validation)) and `LoadArtifact` (read and verify; the templates join the calling thread's current engine and live as long as it). Load and run bytecode on the engine's own thread, and where that thread has several engines, after `TGocciaEngine.MakeCurrent`.

`LoadArtifact` takes options (`TGocciaArtifactLoadOptions`), none by default:

- `aloLazyBodies` leaves each function for its first call: the load reads its name, parameters, registers and captures, and the call reads and verifies its code, tables and the functions in it. It is for bytecode a host links into its program and that a run calls little of, such as a large library loaded into each of several realms. The bytes are not copied: they must stay in place, unchanged, until the engine is freed. A class constructor and the class's field initializers are read with the function that makes the class. A body the reader or the verifier refuses is a `SyntaxError` at each call of its function, always the same one, and nothing of it runs. The call itself throws, also when the function is async and would have returned a promise. The run's limits stop the reading and verifying of a called function's body, and a later call reads it again; a load takes no look at them. Without the option, the whole file is refused at the load ([ADR 0404](adr/0404-lazy-bytecode-bodies.md)).
- `aloWithoutSource` leaves out the functions' source texts, so they count as built-ins wherever a function's text tells the two apart: `Function.prototype.toString` answers `function name() { [native code] }`, a pattern that names a plain function matches its instances (as one that names a class does), and the console prints a class as a function.
- `aloKeepSuspensionLiveness` trusts the file's live register counts at suspensions. Only for bytes this process wrote itself and kept intact: the compiled module cache uses it.

Not supported yet: `.gbc` test files in GocciaTestRunner and `.gbc` benchmark files in GocciaBenchmarkRunner.

## Output layout and collision checks

`--output` names a directory when one is there or the path ends with `/`, and
otherwise a file. The bundler creates missing directories for a file that
compiled. Directory inputs preserve their relative tree below the output root:
`src/nested/index.js` becomes `dist/nested/index.gbc` for `src/ --output=dist/`.
Generated source maps go beside their bytecode files.
Each positional directory supplies its own relative root; explicit file inputs use
their basenames. Without `--output`, companions go beside their sources. With
`--multifile` on stdin, each section is written to the output directory under its
section name, with characters that are not valid in file names replaced by `_`.

Before compiling or writing, the bundler expands every positional input and
multifile section and checks all bytecode and requested map destinations. Two
outputs resolving to the same destination fail the invocation with both source
names and the destination; existing files remain untouched. This includes
same-stem inputs such as `index.js` and `index.ts`, overlapping input roots,
and an explicit map path shared by multiple inputs or by the bytecode output.
An output file also cannot occupy a directory needed by another output.
Destinations compare case-insensitively on macOS and Windows. Rename the
conflicting input or compile it separately to a distinct output.

Configured output directories keep the [config output confinement](build-system.md#configuration-file-gocciajson)
checks for every descendant. Creating nested parents does not permit following
a symbolic link outside the configured tree.

## Verification

`scripts/test-cli-aot.ts` compares source and bytecode execution through the
bundler and runner: module graphs with cycles, live bindings, deferred imports
and top-level `await`, entries in a cycle with their own imports,
extensionless and directory-index companions after the sources are removed,
package entries and CommonJS policy, read denials, sandbox companions, and
refusals of invalid, oversized and mismatched-profile files. The CLI
application suite (`scripts/test-cli-apps.ts`) runs it in PR and platform CI.

`GOCCIA_ARTIFACT_ROUNDTRIP=1` sends every compiled Script and module through a
bytecode file before it runs, and `scripts/engine/artifact-roundtrip-tests.py` and
`scripts/engine/artifact-tamper-tests.py` run the test suite that way and against
tampered files ([Engine README § Bytecode files](engine/README.md#bytecode-files)).
