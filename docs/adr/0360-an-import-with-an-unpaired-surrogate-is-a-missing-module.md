# An import whose specifier has an unpaired surrogate is a missing module

**Date:** 2026-12-26
**Area:** `modules`, `permissions`
**Refines:** [ADR 0296](0296-a-path-with-an-embedded-nul-opens-nothing.md)'s second point, which makes a module
request with a NUL a missing module; this record decides the same for an unpaired surrogate.
**Related:** [ADR 0263](0263-a-path-whose-real-path-is-unknown-is-refused-not-judged-by-its-spelling.md),
[Module Resolution](../module-resolution.md), [#3116](https://github.com/frostney/GocciaScript/issues/3116)

## Context

A specifier is UTF-16 text and may hold an unpaired surrogate. UTF-8 cannot spell one, so no host file has such a
name: [ADR 0263](0263-a-path-whose-real-path-is-unknown-is-refused-not-judged-by-its-spelling.md) already has the
host answer "missing" for it. The module resolver did not ask. It turned the specifier into a host path, and that
conversion dropped the surrogate, so the import reached the file named by the rest of the text:

```js
await import("./m\ud800.js"); // evaluated ./m.js
import { v } from "./mod-\uD800e.js"; // with --deny-read=./mod-e.js: PermissionDenied naming ./mod-e.js
```

A `--deny-read` on that file did refuse the read, because the capability judged the shortened name too, but the
import still named a file its specifier does not name. #3116 asks that a specifier be resolved as written, whatever
characters it holds.

## Decision

1. **A module request with an unpaired surrogate is a missing module.** A static import, `import()`,
   `import.defer` and a typed import with such a specifier fail with `Module not found: "<specifier>"`, the
   specifier named with every code unit it has, before any file is probed. Under `--hide-paths` an absolute one is
   shown as that option shows any host path ([ADR 0225](0225-hidden-paths-show-files-relative-to-the-config.md)).
   A host module or virtual module registered under exactly those code units is still found: the host looks up a
   registered key, and a relative address under a virtual referrer, first. A virtual module whose configured path has
   an unpaired surrogate is registered under that path as written, never under the path without it.
2. **No read is decided.** As for a NUL (ADR 0296, point 3), the import never reaches a capability check: it is
   `Module not found` under a deny scope as without one, and no read is decided or audited.
3. **The sandbox answers the same.** Its file names are UTF-16 and may hold an unpaired surrogate, but the
   resolver refuses the specifier before it asks the sandbox, so such a sandbox file cannot be imported. Before this
   record it could not either: the import reached the file named without the surrogate.

## Consequences

- An import that loaded the file named by the rest of its specifier, or was `PermissionDenied` for that file,
  is now `Module not found`.
- `import.meta.resolve` of such a specifier still answers for the specifier without the surrogate: the URL of that
  file, or the address of the virtual or host module that has that name. It opens nothing.
- Importing a sandbox file whose name has an unpaired surrogate needs a resolver that keeps the name's code units
  as far as the sandbox; it has none today.
