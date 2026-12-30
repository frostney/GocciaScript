# On macOS a run's only script runs on the main thread

**Date:** 2026-12-29
**Area:** `cli`, `build`
**Refines:** [ADR 0229](0229-hidden-paths-resolve-per-file.md), which says every runner runs a file's engine on a thread
of its own
**Related:** [#3895](https://github.com/frostney/GocciaScript/issues/3895),
[ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md)

## Context

Since 0.18.0 GocciaRunner runs every file on a thread of its own with a 64 MiB stack, also when the run has one file,
and GocciaREPL its session. On macOS AppKit works on the main thread only: a script that opened a window through FFI
ended the process with `NSUpdateCycleInitialize() is called off the main thread`. The same script worked in 0.14.0.

The thread was there for its stack. The main thread of a macOS program has 8 MiB, and a script reaches its frame limit
of about 200,000 nested calls only with more.

## Decision

- **On macOS the only script of a GocciaRunner run, and GocciaREPL's session, run on the main thread.** The script may
  come from a file, standard input, a directory with one script or a `--multifile` input with one section. The files of
  a run with several keep a thread each, as an engine's state belongs to its thread. A sandbox run keeps its thread too:
  it has no FFI.
- **`scripts/hooks/finish-program.pas --main-stack` gives both programs a 64 MiB main stack.** It writes the size into
  the linked program's `LC_MAIN` command and signs the program again as the linker does. FPC does not hand `$M` to
  Apple's linker, and `[build]` flags in `lwpt.toml` are the same for every target and take no response file.
- **A program without that stack keeps the thread** (`Goccia.ThreadLaunch` `MainThreadRunsOnlyWork`), so a build that
  skips the hook runs scripts as deep as before.
- **Other systems keep the thread.** Only macOS ties its windows to the main thread.

## Consequences

- Scripts for macOS can use a windowing library through FFI again, one script to a run.
- The run's end releases the main thread's engine state as a file thread's end does, which is what the WebAssembly
  build without threads has always done.
