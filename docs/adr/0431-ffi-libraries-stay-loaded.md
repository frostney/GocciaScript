# A library a script used stays loaded until the process ends

**Date:** 2026-12-29
**Area:** `ffi`, `runtime`
**Refines:** [ADR 0095](0095-custom-bidirectional-ffi-abi-engine.md), which says a closed library is unloaded once its last
bound function or symbol pointer is released
**Related:** [#3971](https://github.com/frostney/GocciaScript/issues/3971)

## Context

An engine unloaded every library its script had opened when the engine ended, also one the script never closed. That is
the point where the last bound function is released, so an explicit `close()` came to the same.

The engine cannot know that the library's code is no longer needed then:

- A library can keep a value per thread, with a function that cleans it up when the thread ends (`pthread_key_create`,
  `FlsAlloc`, GLib's `GPrivate`). A script usually runs on a thread that ends after its engine. GTK 4 crashed every
  script that called `gtk_init` this way, after the script had finished.
- A library can start threads. They crash when their code is removed, but only if one runs before the process ends.

Neither can be asked about: the C library lists no owner for such a value or thread.

## Decision

**Once a script has bound a function or taken a symbol from a library, the library stays loaded until the process
ends.** The end of an engine unloads nothing.

- `library.close()` keeps its meaning for scripts: the library, its functions and its pointers throw from then on.
- A library nothing was taken from is still unloaded by `close()`: no script called into it.
- The library guard no longer counts the functions and pointers made from it, as nothing waits for them.

Alternatives considered:

- **Unload only what the script closed.** Rejected because a script that closes GTK before it ends would still crash.
- **Keep libraries loaded only when the process is ending.** Rejected because a worker thread and an embedder's thread
  end while the process goes on, and crash in the same way.

## Consequences

- A library's own end-of-process code runs when the process ends, as in a C program linked to it. On ARM Linux it does
  not yet ([#4067](https://github.com/frostney/GocciaScript/issues/4067)).
- An embedder that frees an engine keeps the libraries its scripts used in memory, once each: opening a library again
  gives the copy that is loaded. On Windows their files stay in use until the process ends.
- A library rebuilt while the process runs is loaded anew only under another file or path.
- C code that still runs after an engine has ended must not call that engine's callbacks. They are closed by then, and
  another engine can get their code, as after any `close()`.
