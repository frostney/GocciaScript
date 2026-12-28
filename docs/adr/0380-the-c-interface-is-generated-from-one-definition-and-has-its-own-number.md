# The C interface is generated from one definition and has its own number

**Date:** 2026-12-27
**Area:** `library`, `embedding`
**Related:** [The C Interface's Definition](../contributing/library-interface.md),
[ADR 0381](0381-in-c-an-engine-is-a-number-and-a-value-a-struct-passed-by-value.md),
[ADR 0382](0382-a-failed-c-call-returns-a-status-and-gives-an-error-that-the-caller-owns.md),
[ADR 0359](0359-pending-work-in-steps.md), [ADR 0362](0362-a-host-holds-an-engine-s-values-through-counted-handles.md),
[#864](https://github.com/frostney/GocciaScript/issues/864), [#865](https://github.com/frostney/GocciaScript/issues/865),
[#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

libgoccia needs a C interface. C has no way to check that a library and the header a program was compiled with agree: a
wrong parameter reads a wrong register, and nothing says so. The same facts are needed in three places: the header, the
Pascal declarations and the export list. And no Pascal exception may leave the library, because the frames above it are
another language's.

## Decision

**`source/library/goccia.interface` is the one definition.** A generator makes the header and the Pascal files from it.
They are committed, `lwpt build` runs the generator first, and CI fails when one of them is out of date.

**The generator also writes each function's guard.** Free Pascal has no macros, so a hand-written guard is copied for
every function and forgotten once. The generated one finds the engine and checks the thread, checks and converts the
parameters, calls the body, turns any exception into a status, and sets the results to nothing when there was one. It
runs the body under the engine's floating-point settings and gives the host its own back.

**The interface has a version and a level, apart from GocciaScript's version.** The version goes up when something can
break, and is in the library's file name. The level goes up when something is added. Both can be read at run time, and
`goccia_interface_version` itself never changes. There is no table of functions to ask for: `dlsym` and `GetProcAddress`
answer whether a function is there.

**Everything a host sets has a function of its own.** An engine's settings are collected in a config object first, since
they must be known before the engine starts. Adding one breaks nobody.

**What a script calls is a function value.** `fetch` and the loader for unknown modules take one instead of a callback
type of their own. A host then has one way to answer, late or early, with a value, a promise or an error. The loader's
answer becomes one of the engine's module fallback ([#3516](https://github.com/frostney/GocciaScript/issues/3516)). It is
asked for names and never for a path, so a program that is not in files starts with an entry that imports its first
module by name.

**A host that answers `fetch` checks what only it can see.** The engine checks the name in the request's URL and in the
answer's, and refuses an answer from a place it does not allow, as it does for a host that answers through the fetch
device. Redirects in between, and the address that a name stands for, are the handler's to check
([ADR 0146](0146-embedder-fetch-transport.md)).

**There is no function to group many small calls.** A use from outside an entry costs an entry
([ADR 0362](0362-a-host-holds-an-engine-s-values-through-counted-handles.md)). On Linux x64 a property read with its
conversion to text took 468 ns there and 74 ns inside a host function, and an empty call of a host function took 434 ns.
So a host function that is called with `goccia_call` pays from the second small read on, and it already has the limits,
the promise callbacks and the way out for an error that a group would need. `goccia_parse_json`, `goccia_to_json` and the
functions for bytes move many values in one call.

## Alternatives

- **The header as the definition**, read by the generator: C has no words for "may be NULL", "the caller frees it" or
  "any thread", so these would become comments with a syntax of their own.
- **One number for everything**, as Node-API has: a program would refuse a library that only lacks something it does not
  use.
- **A struct of options with its size or version in it** (QuickJS's `JSEvalOptions`): the library must know every size it
  ever had, and each binding copies the struct by hand.
- **A table of function pointers** (Hermes's C interface): another order of its fields breaks a host without a word, and
  a debugger or a linker no longer sees which function is missing.

## Consequences

- A change to the interface is one edit and the function's body. A binding for another language can be generated from the
  same file.
- The generator has a small format of its own to learn.
- While #865 is open, the definition says which functions the library has.
