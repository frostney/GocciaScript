# A program that runs the module gives a script functions through a device file

**Date:** 2026-12-29
**Area:** `wasm`, `embedding`, `sandbox`
**Refines:** [ADR 0319](0319-one-npm-package-runs-the-engine-as-webassembly.md): a program extends what a script can do,
and gets the script's value.
**Related:** [ADR 0237](0237-webassembly-fetch-goes-through-a-host-device-file.md)

## Context

A program that embeds the engine natively gives a script functions of its own
and reads its completion value. A program that uses the npm package `gocciascript`
could give a script files and network addresses and read its output, and
nothing else.

The module imports only `wasi_snapshot_preview1`
([ADR 0235](0235-applications-build-for-webassembly-with-freepascal.md)), runs in a worker and blocks it. The program's
functions are on another thread, and may return promises.

## Decision

- **A second device file, `/.goccia/host`,** beside `fetch`. `GocciaRunner` opens it for the run its command line names.
  It asks for the names of the functions, calls them, waits for their promises and hands over the script's completion
  value. [Functions of the host](../webassembly.md#functions-of-the-host) has the requests.
- **Values cross as copies,** in one text form that nested sandbox runs use too (`Goccia.ValueCopy`): primitives with
  BigInt, arrays, own enumerable properties, `Date`, bytes, and an error's name and message. An argument or a result
  without a copy, such as a function or a cycle, is a `TypeError`; in a completion value it is `undefined`.
- **A script's memory limit bounds what it makes the program hold:** each copy, the arguments of all calls whose promises
  are pending together, and the results the script has not taken. A copy counts its characters and a cost for each value,
  as a million references to one empty object are few characters and a million objects once they are read.
- **An error crosses without its stack or its other properties,** which could tell a script about the program.
- **A function's promise is a promise in the script,** and the run goes on until it is settled. A call that is not
  answered by the run's deadline ends the run as the deadline does.
- **A script has only what it was given.** The names are refused, not replaced, where the engine has a global or a module
  of that name. What the script starts with `runScript` or the shell gets none of the functions: a script could not keep
  one from code it trusts less.
- **Node blocks the worker; a browser suspends the module.** A page cannot answer a blocked worker without shared
  memory, which needs cross-origin isolation, so a run with functions uses JavaScript Promise Integration there,
  on isolated pages too. Runs without functions do not, and keep the browsers they had.

## Considered options

- **An import of our own.** The modules would stop being plain WASI programs (ADR 0237).
- **JSON.** It loses `undefined`, BigInt, `-0`, `NaN`, dates and bytes without a word.
- **Shared memory on isolated pages and suspension elsewhere.** It would run in browsers without JavaScript Promise
  Integration, on isolated pages alone, with a second way to wait that behaves differently.
- **Data values as globals.** `files` carries data already, and a function can return any value.

## Consequences

- A package needs the engine file of a release that has this device. An older one ignores the file.
- The result of `runScript` keeps BigInt, dates, bytes and errors now. What has no copy, such as a `Map`, is `undefined`
  in it, where it was an empty object, and it nests at most 1,000 deep.
- A run with functions in a browser needs Chrome or Edge 137, Firefox 153 or Safari 27.
