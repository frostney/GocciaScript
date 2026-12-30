# The shared library holds itself in memory until goccia_shutdown

**Date:** 2026-12-28
**Area:** `embedding`
**Issue:** [#865](https://github.com/frostney/GocciaScript/issues/865)
**Related:** [ADR 0380](0380-the-c-interface-is-generated-from-one-definition-and-has-its-own-number.md)

## Context

An engine can leave threads behind when it is freed. A time limit's timer waits
for the next engine, and a request on the network waits for its answer or for
the system's name lookup. Both run the library's code, the timer for as long as
the process lives.

A program that unloads the library takes that code away. The next time such a
thread runs, the process ends with a bad memory access, in a place that says
nothing of the cause.

`goccia_shutdown()` ends these threads. A program can forget to call it, and a
host such as an application with plug-ins may unload a library without knowing
what is in it.

## Decision

**With its first engine, the library takes a reference to itself.** On Unix it
opens its own file again without loading it, and on Windows it asks for the
module of one of its own addresses. The system then keeps it in memory when the
program unloads it.

**`goccia_shutdown()` gives the reference back**, once it has waited for every
thread that the engines started. The next engine takes a new one.

**Unloading without it is not an error.** The system's functions for unloading
cannot be refused by the library, and only the library's own threads would
notice.

## Consequences

- Forgetting `goccia_shutdown()` costs the memory of the library and of its idle threads, and nothing else.
- Loading the library again finds the one that is there, with its engines' numbers going on.
- `goccia_shutdown()` waits for a name lookup that the system does not let it cancel, which can take many seconds.
- The rule cannot cover the program's own threads: one that has called the library must not be inside a call, or be ending, while the library is unloaded.
- On macOS a library with thread variables stays in memory in any case.
