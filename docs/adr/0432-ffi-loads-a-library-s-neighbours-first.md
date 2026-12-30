# A library's neighbours are loaded before it on Linux

**Date:** 2026-12-29
**Area:** `ffi`, `capabilities`
**Related:** [#3977](https://github.com/frostney/GocciaScript/issues/3977), [#3976](https://github.com/frostney/GocciaScript/issues/3976),
[ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md)

## Context

On Linux `FFI.open` opens the library, judges the opened file's path, and gives the loader the open descriptor as
`/proc/self/fd/N`. The file that was judged is then the file that loads, also when its path is swapped in between.

The loader takes a library's directory from the name it is given. Prebuilt libraries often come in a folder with the
libraries they need and find them with the run path `$ORIGIN`, their own directory. That became `/proc/self/fd`, so such
a library did not load, and the error did not say why.

## Decision

**`FFI.open` reads from the library which others it needs, finds them in its run path, and loads those first.** The
loader then takes the ones it has. The library itself still loads by its descriptor.

- The search is that of glibc's loader: `DT_RUNPATH` for what a library needs itself, or `DT_RPATH` and those of the
  libraries that led to it, with `$ORIGIN` as the real directory. What `LD_LIBRARY_PATH` finds before a `DT_RUNPATH`,
  and what no run path finds, is left to the loader.
- A library inside a provider package gets its neighbours by their pinned bytes too, as the lockfile holds them. Each is
  checked before the libraries it names are looked for.
- The `TypeError` gives the loader's reason, unless diagnostics hide paths.

Alternatives considered:

- **Give the loader the real path.** Every library would load as in other programs, but a file swapped between the check
  and the load would run its start-up code before a later check could refuse it. macOS has that gap for want of a way to
  load a descriptor; Linux has not.
- **Give it the open directory and the file's name.** A directory swap is then caught, a swap of the file is not, so a
  provider's library could be other bytes than the ones its lockfile pins.

## Consequences

- A neighbour is not judged by the `ffi` scopes, as no library that another one needs is, on any platform: a grant for a
  library covers what it loads.
- The loader recognises a loaded neighbour by the name it gives itself (`DT_SONAME`). One built without it still does not
  load, and the error names it.
- Two libraries of one provider package that need each other do not load: each would have to be there before the other.
  Outside a provider package they do, as a neighbour then loads by its real path.
- A library that opens another one by itself later, from `$ORIGIN`, still looks in the wrong place.
