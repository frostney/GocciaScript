# On Windows a library's own directory is searched first

**Date:** 2026-12-31
**Area:** `ffi`, `capabilities`
**Related:** [#4035](https://github.com/frostney/GocciaScript/issues/4035),
[ADR 0432](0432-ffi-loads-a-library-s-neighbours-first.md), [ADR 0122](0122-unified-capability-model.md)

## Context

Prebuilt libraries often come as a folder of DLLs that need each other. A DLL names what it needs, never where that
lies. A plain `LoadLibrary` looks in the program's directory, the system directories, the working directory and `PATH`,
so a script could open such a library only after opening what it needs. Linux loads the neighbours since ADR 0432, and
macOS follows the path that the library names itself.

## Decision

**`FFI.open` loads a library given by a path with `LOAD_WITH_ALTERED_SEARCH_PATH`, as Node does.** Windows then looks in
the library's own directory in place of the program's; the rest of the order is the same.

- **When something is still missing, it loads the library the plain way.** A library that needs one from the program's
  directory loaded before and still does.
- A bare name still goes to the plain load alone.
- **A library inside a provider package gets the plain load alone.** Windows would load its neighbours without a check
  against the lockfile. The package can open them first, each checked, and Windows then takes the loaded ones.
- **The programs turn Windows' error boxes off when they start** (`TGocciaApplication.RunApplication`). Windows reports
  a library that does not fit in one, such as "Entry Point Not Found", and the script waits until somebody closes it.
  It gets the error at once instead.

Alternatives considered:

- **The plain load first.** Nothing that loads today would change, but a stranger's DLL on `PATH` would win over the one
  that came with the library.
- **The plain load after every failure.** It would pass over a DLL beside the library that does not fit, and hide which
  one is broken.
- **Turn the boxes off around each load, for its thread** (`SetThreadErrorMode`). Tried on Windows Server: the script
  still waited. For the whole process, only its host can decide.
- **`LOAD_LIBRARY_SEARCH_DLL_LOAD_DIR` with the default directories.** It covers the library's and the program's
  directory at once, but leaves out the working directory and `PATH`, where libraries are found today.
- **Read what the library needs and load that first, as on Linux.** The engine does it there for want of a path to give
  the loader. Windows has the path, and does the search itself.

## Consequences

- A DLL beside the library wins over one of the same name in the program's directory, a system directory, the working
  directory or `PATH`, also when it does not fit. A library that found another copy before now gets the one beside it.
- Windows still takes a library that the process has loaded, and its own system libraries, before it looks anywhere.
- A library that needs one DLL from its own directory and another from the program's does not load, as before.
- A host that does not start through `RunApplication` keeps the boxes until it turns them off itself.
- What a provider package's library needs and the package has not opened is found, unchecked, where the plain load
  looks.
