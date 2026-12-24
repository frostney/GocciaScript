# One npm package runs the engine as WebAssembly

**Date:** 2026-12-24
**Area:** `wasm`, `embedding`, `tooling`
**Refines:** [ADR 0236](0236-playground-runs-webassembly-modules-in-the-browser.md) and [ADR 0237](0237-webassembly-fetch-goes-through-a-host-device-file.md): the playground's WASI host and fetch device are in `packages/gocciascript/src` now.
**Related:** [ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md)

## Context

A release has a `wasm32-wasip1` archive, but a program that wants to run a
script with it needs a WASI host, workers, a time limit that holds, a `fetch`
device and ICU's data. The website's playground had such a host of its own.
Agent sandboxes such as just-bash and eve are where people want the engine,
and each of them would have to write that host again.

## Decision

- **One package, `gocciascript`,** with the engine's version. Its entry points
  are the package itself (`run`, `runFile`), `gocciascript/just-bash`,
  `gocciascript/eve` and the command `gocciascript`. just-bash and eve are
  optional peer dependencies.
- **WebAssembly only.** The package never downloads a native binary, and runs
  the same bytes on Node, Bun and in browsers: those of the release archive.
- **One host.** `packages/gocciascript/src` holds the WASI host, and the
  playground's worker imports it from there.
- **A run is one GocciaRunner process in sandbox mode.** The engine isolates
  the script, and its `--diff=json-contents` carries the files back, also after
  a failure or a stop. The host has no isolation of its own beside it.
- **Nothing is open by default.** A script has no network and no file its host
  did not name. The one rule checked twice is the host's network list: in the
  engine, and again in the code that makes the request.
- **The engine's default syntax stays the default.** The package has the text
  that tells a model about it (`guidance`), and `compat` switches older forms
  on by the engine's own option names.
- **A stop goes through the clock.** A cell of shared memory makes the module's
  clock read past the time limit, so the engine ends the run its usual way and
  still writes the diff. The host ends the worker only when that does not
  happen within two seconds, or where memory cannot be shared.
- **The package has the module and ICU's data twice:** as files, and compressed
  inside JavaScript files. A bundler that leaves the files behind takes the
  JavaScript ones along, and the code falls back to them.

## Consequences

- An application needs no configuration for a bundler, at the cost of 7.6 MB
  more in the package.
- Options of GocciaRunner that the package uses are an interface now. The
  `npm-package` job uses the packed tarball for every change to them.
- Node releases 22.12 to 24.14 have the module's exceptions behind a V8 flag,
  which the package switches on at run time for the whole process.
