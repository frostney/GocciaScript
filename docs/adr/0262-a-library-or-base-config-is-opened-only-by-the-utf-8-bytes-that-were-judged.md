# A library or base config is opened only by the UTF-8 bytes that were judged

**Date:** 2026-12-08
**Area:** `ffi`, `permissions`, `runtime`, `cli`
**Related:** [ADR 0099](0099-canonical-utf16-text-boundaries.md),
[ADR 0122](0122-unified-capability-model.md), [Permissions](../permissions.md#read-and-ffi-paths),
[Build System](../build-system.md), [Tooling](../contributing/tooling.md),
[#2843](https://github.com/frostney/GocciaScript/issues/2843)

## Context

A path is text in the engine, UTF-16 code units that may include an unpaired surrogate, and the host takes bytes.
ADR 0099 makes strict UTF-8 the byte form of a path on the Unix family, and the capability model of ADR 0122 judges a
path that way: a scope and a requested path are resolved with `realpath`, whose result is read as UTF-8 whatever the
locale (`CanonicalHostPath`).

Two host calls did not send those bytes. `FFI.open` hands its path to the platform loader, and a config's `extends`
opens its file, through the compiler runtime's AnsiString calls, which convert text to the process code page. On
macOS and Linux that code page follows the locale (`ProcessEncoding`): UTF-8 as a rule, ASCII under `C` and `POSIX`,
ISO-8859-1 or ISO-8859-15 when the locale names one. In a single-byte code page the conversion drops an unpaired
surrogate, writes `?` for a character the code page lacks, and writes one byte for a character it has. So the file a
call opened could be another than the one the capability judged:

- Under `LC_ALL=C`, `FFI.open("./lib-\uD800e.dylib")` with `--allow-ffi=. --deny-ffi=./lib-e.dylib` loaded the denied
  `lib-e.dylib`, and `"extends": "./ext-\uD800e.json"` loaded `ext-e.json`.
- Under `LC_ALL=C`, a name with `é` opened a file named with `?` in its place when one existed.
- Under ISO-8859-1, `FFI.open("./denied-Ã©/lib-e.so")` with `--allow-ffi=. --deny-ffi=./denied-é` loaded the library
  in `denied-é`: `Ã©` is the bytes C3 A9 in Latin-1, and those bytes are `é` in UTF-8, which is how the deny scope
  was resolved.
- On Linux, `FFI.open` also judges the path of the file it has opened, read from the descriptor, and read that path
  in the locale's encoding. Under ISO-8859-1 a library in a directory named with the single byte E9, reached through
  a link with an ASCII name, loaded when a directory named `ok-é` was granted, although no grant covered the
  directory the library is in.

Three answers are possible:

1. Accept a path when converting it to the process code page and back gives the same text. That stops the dropped
   surrogate and the `?`, and it is not enough: the Latin-1 spelling above survives the round trip and still names
   the denied directory, because the judge reads bytes as UTF-8 and the loader receives Latin-1 bytes.
2. Judge paths in the locale's encoding. Every scope, every canonical path and every audit subject would then depend
   on the locale, against ADR 0099, and a scope written in one locale would mean another directory in the next.
3. Compare bytes: a path goes to the host only when the bytes the runtime will send are exactly the UTF-8 bytes of
   the path that was judged.

## Decision

The third. A path that would reach the host under another name than the one judged is refused, in two parts
(`HostPathRefusal` in `FileUtils`):

1. **As written.** A path with an embedded NUL or an unpaired surrogate is refused in every locale and on every
   platform (`HostPathIsWellFormed`). This is checked on the path as the script or the config wrote it, because a
   `..` or a link can remove the component that holds the surrogate before anything reaches the host.
2. **As resolved, on the Unix family.** The resolved path's conversion to the process code page must be byte for
   byte its UTF-8 encoding (`HostPathSurvivesEncoding`). Under a UTF-8 code page that always holds. Under an ASCII,
   ISO-8859-1 or ISO-8859-15 locale it holds only for a path that is ASCII throughout, so a path with any non-ASCII
   character is refused there, its working directory and parent directories included, and so is a bare library name
   with one. Windows makes no such conversion, and only the first part applies.

Both run after the capability decision and its audit record, so a path the capability denies is still
`PermissionDenied`. A refusal is the failure the caller already has for a file that cannot be opened, with the reason
after the path, because under these locales the name an error shows may be that of a file that exists:
`TypeError: Failed to load library: <path> (<reason>)` and `Config extends target not found: <path> (<reason>)`.

On Linux the opened library's own path is read as strict UTF-8, as every scope is. A path that is not UTF-8 cannot
be compared with a scope, so the load is denied and audited as
`the opened library's own path is not UTF-8, so no ffi scope describes it`.

## Consequences

- Under every locale, the file `FFI.open` loads and the base config `extends` reads is the one that was judged, or
  the call fails.
- Under an ASCII, ISO-8859-1 or ISO-8859-15 locale, a library or base config below a directory with a non-ASCII
  name no longer loads, where under ISO-8859-1 and ISO-8859-15 one with a character the code page has did. A file
  named in the locale's own single-byte encoding on Linux (`é` as the byte E9) cannot be opened by these two calls:
  no text names it by the same bytes for the judge and for the loader. Running under a UTF-8 locale is the remedy;
  no variable set at all is UTF-8.
- The check compares bytes and names no locale, so it follows the process code page: were that UTF-8 under `C` as
  well, the second part would refuse nothing there and need no change.
- The two parts guard the two calls named here, not every host call that takes a path. A config's `log` and
  `sandbox.copy-rw` paths, `import`, the sandbox's `fs` and a config's `globals` entry still convert a path with an
  unpaired surrogate to another name (#2851, #2852), which is separate work.
- The `read` capability has no check of the opened file's own path. On Linux a link whose target's real path is not
  UTF-8 is judged where the link is, not where it points (#2864).
