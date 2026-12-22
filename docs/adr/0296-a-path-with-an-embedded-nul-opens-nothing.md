# A path with an embedded NUL opens nothing and is judged by the text before the NUL

**Date:** 2026-12-22
**Area:** `modules`, `permissions`, `cli`, `runtime`
**Related:** [ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[ADR 0263](0263-a-path-whose-real-path-is-unknown-is-refused-not-judged-by-its-spelling.md),
[ADR 0292](0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md),
[Module Resolution](../module-resolution.md), [Permissions](../permissions.md#read-and-ffi-paths),
[#2879](https://github.com/frostney/GocciaScript/issues/2879)

## Context

A path is UTF-16 text, and text may hold U+0000. The host takes a name as bytes ending at the first NUL: `realpath`,
`open`, `stat` and the compiler runtime's file calls all read a name only up to it. So a path whose text goes on past
a NUL reached the file named by the text before it:

```js
await import("./data/key.txt\0zzz", { with: { type: "text" } }); // read ./data/key.txt
await import("./data/mod.js\0"); // evaluated ./data/mod.js
import "./data/key.txt\0.js"; // parsed ./data/key.txt as JavaScript
```

The same held for a module a config names (`imports`, `host-environment`), for a config `globals` data file
(`"./data/secret.json\0.json"` read `secret.json` as JSON), and for every host file helper the module loader and the
CLI share. [ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md) refused
such a path for `FFI.open` and `extends`, and
[ADR 0292](0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md) for config outputs and sandbox
paths; every other call still read the shorter name.

The `read` capability judged such a path by what `realpath` answered, which is the real path of the text before the
NUL, so a `--deny-read` on `./data/key.txt` denied `./data/key.txt\0zzz`. Answering "missing" instead, as for a name
with an unpaired surrogate, would judge the path by its spelling: `/p/data/key.txt\0zzz` is not below the scope
`/p/data/key.txt`, so the deny would no longer cover it while any reader that still stopped at the NUL read the
file. A scope was resolved the same way: `"deny-read": ["./data/key.txt\0zzz"]` in a config denied `key.txt`, and
`"allow-read": ["./data\0zzz"]` granted `./data`.

## Decision

1. **No host call opens a path with an embedded NUL.** `HostPathHasNul` in `FileUtils` names the check. The host file
   calls there (existence and type checks, listing, reads, writes, replacements and the calls that walk from a pinned
   directory), `TryEncodeUTF8NullTerminated`, the module content provider, the engine's own file reads,
   `HostOutputFiles` and the CLI's `globals` reader refuse it as they refuse a file that is not there: a check answers
   false, a read raises `Unable to open file "<path>": the path has an embedded NUL or an unpaired surrogate`, a write
   `Unable to create file "<path>": ...`, and a call that returns an error gives that reason, the one ADR 0292 uses.
2. **A module request with a NUL is a missing module.** A specifier with one, or an alias, `imports` entry or package
   target that gives one, fails with `Module not found: "<specifier>"` before any file is probed or any registered
   module is looked up; a resolver trying candidates never tries one that holds a NUL. A static import fails the module
   graph the same way.
3. **A capability judges the text before the NUL.** On every platform, the Lakon lane included, where a path with a NUL
   reaches a capability check, as from `FFI.open` or a config `globals` data file, `CanonicalCapabilityPath` judges it
   as the file a host call reading the name would reach. A deny scope covering that file covers the path, and a grant
   covering it lets the call go on to the refusal of the first point. The decision and its audit record come first, as
   ADR 0262 orders them: a denied path is `PermissionDenied`, and `FFI.open` of a granted one still fails with `Failed
   to load library: <path> (<reason>)`. An import never reaches a capability check: the second point refuses it first,
   so it is `Module not found` under a deny scope as without one, and no read is decided or audited.
   `ResolveHostRealPath` itself answers that the host could not resolve the path, so a caller that confines a write or a
   package by real path (ADR 0263, point 4) refuses it, on Windows too. This refines ADR 0263, which judges a path the
   host reports missing by its existing ancestor and leaves Windows and the Lakon lane as they were: a path with a NUL
   is not missing, since the file before the NUL may exist.
4. **A scope with a NUL is an invalid value.** A `read` or `ffi` scope with an embedded NUL, a scope of NULs alone and
   one ending in a NUL included, raises `EGocciaCapabilityScopeUnresolved` with the reason, and a config reports it as
   an invalid scope (one of NULs alone as an empty scope), as ADR 0263 refuses a scope whose real path is unknown: it
   names neither what was written nor anything a request could match. A command line cannot carry a NUL, so only a
   config or an embedder can give one.

## Consequences

- An import that named a file before a NUL fails as a missing module would; a config path does the same as a
  missing file: `Import map not found`, `Cannot read the module manifest`, `Module not found` for an `imports` entry,
  a `globals` module and a `host-environment` module, and `Unable to open file` for a `globals` data file.
- A `deny-read` still covers a path whose text before the NUL names the denied file wherever a capability judges it
  (`FFI.open`, a `globals` data file); an import with a NUL is `Module not found` whatever the scopes. A config scope
  with a NUL, which used to deny or grant the text before it, now fails the run at start.
- `import.meta.resolve` of such a specifier still returns a URL with `%00` and opens nothing.
- A specifier with U+0001 is a separate defect in the engine's module request key
  ([#3116](https://github.com/frostney/GocciaScript/issues/3116)).
