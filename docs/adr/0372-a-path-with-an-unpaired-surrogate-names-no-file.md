# A path with an unpaired surrogate names no file

**Date:** 2026-12-26
**Area:** `modules`, `permissions`, `cli`, `runtime`
**Refines:** [ADR 0360](0360-an-import-with-an-unpaired-surrogate-is-a-missing-module.md), which makes an import
with an unpaired surrogate a missing module; this record decides the same for every other path a script or config
writes, and supersedes its consequence that `import.meta.resolve` answers for the specifier without the surrogate.
**Related:** [ADR 0262](0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md),
[ADR 0292](0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md),
[ADR 0296](0296-a-path-with-an-embedded-nul-opens-nothing.md),
[ADR 0340](0340-a-file-name-is-utf-8-in-every-locale.md),
[Module Resolution](../module-resolution.md), [Permissions](../permissions.md#read-and-ffi-paths),
[#2852](https://github.com/frostney/GocciaScript/issues/2852), [#2964](https://github.com/frostney/GocciaScript/issues/2964)

## Context

A path is UTF-16 text, and text may hold an unpaired surrogate. No file name holds one: a POSIX name is bytes, and a
lone surrogate has no UTF-8 bytes. Each conversion on the way to the host lost it without a word. `UTF8Encode`
dropped it, and an 8-bit string, a `TStringList` or `Format` put U+FFFD in its place, in every locale (ADR 0340 makes
the process's code page UTF-8 everywhere). So a path with one reached a file whose name lacked it:

```js
await import("./mod-\uD800e.js"); // before ADR 0360: loaded ./mod-e.js
import.meta.resolve("./mod-\uD800e.js"); // file:///.../mod-e.js
```

Before ADR 0360 the import resolved and was judged as `./mod-e.js`, so `--deny-read=./mod-e.js` still refused it, but
`--allow-read=./mod-e.js` granted it: a scope that did not match the path the script wrote covered it. ADR 0360 made
that import a missing module; `import.meta.resolve` still named the shorter file. A config's
`"globals": ["./g-\uD800e.json"]` defined nothing and reported nothing, because the entry was looked for under its
converted spelling and not found. A `modules` manifest with one failed naming the shortened path. A `..` after the
segment that held one folded that segment away, so `./x\uD800/../key.txt` named `key.txt`. On Windows a name
does reach the system as UTF-16, so NTFS would open a file whose name holds the lone surrogate itself.

ADR 0262 and ADR 0292 already refuse such a path for `FFI.open`, `extends`, config outputs and sandbox paths,
ADR 0296 refuses an embedded NUL in every host call, and ADR 0360 refuses such an import specifier. The rest of the
paths a script or config writes, and the targets an import map, alias or package gives, had no such rule.

## Decision

1. **No host call opens a path with an unpaired surrogate.** `HostPathIsMalformed` in `FileUtils` is true for an
   embedded NUL or an unpaired surrogate, and every host file call that refused a NUL under ADR 0296 refuses either,
   in the same words: a check answers false, a read raises `Unable to open file "<path>": the path has an embedded
   NUL or an unpaired surrogate`, a write `Unable to create file "<path>": ...`. `ResolveHostRealPath` answers that
   such a path is missing, on Windows too, so a capability judges it by its spelling below an existing ancestor, as
   it judges any name that is not there. `DiscoverProjectRoot` finds no config in a directory with one: the nearest
   config above it counts, and with none the entry has no project, so no file is exempt from the `read` check.
2. **A module request with one is a missing module.** As ADR 0360 decides for a specifier, an alias, `imports`
   entry or package target that gives an unpaired surrogate fails with `Module not found: "<specifier>"` before any
   file is probed. A host or virtual module registered under exactly those code units is still found, as ADR 0360
   has it. The message holds the specifier code unit for code unit. No read is decided or audited, so no scope
   grants or denies it. An import map whose path has one fails with `Import map not found: <path> (the path has an
   embedded NUL or an unpaired surrogate)`.
3. **A scope with one is an invalid value.** A `read`, `ffi` or `import` scope with an unpaired surrogate is refused
   as a scope with a NUL is (ADR 0296, point 4): it names nothing a request could match. An `import` scope's
   `node_modules=<dir>` ceiling is a path, and no provider name holds one either, so an `import` scope with an
   embedded NUL is refused too, as ADR 0296 has it for `read` and `ffi` scopes.
4. **A path is never converted on the way.** The engine's module host passes paths, specifiers and referrers as
   UTF-16 to the resolver, the read policy and the file calls, without a round trip through `UTF8Encode`, so a
   permission is judged on the string that is opened. Nor is such a path folded: `ExpandHostFileName` makes it
   absolute but keeps a `..` after the segment that holds the NUL or surrogate, so a config path, scope or import map
   target spelled `./x\uD800/../key.txt` is refused or not found like any other with one, never read as `key.txt`.
   A relative address in a virtual module and a sandbox path keep that `..` too, so `./x\uD800/../y.js` imported from
   `mem:/a.js` is a missing module, not `mem:/y.js`, and `import.meta.resolve` gives the address it names. Nor does
   a relative import in a virtual module at such an address load the working directory's file of that name. Of a
   module at such a path only its own last name goes, whatever that holds, to give the directory `./y.js` is found
   in; the names above it stay.
5. **A config value an option cannot hold is refused as the config is read.** A repeatable option (`globals`,
   `modules`, `alias`, `global`) keeps its values as 8-bit text, which would put U+FFFD in a surrogate's place. A
   config value for one with an unpaired surrogate fails the run as the config is read: `<config>: "<key>" names
   <value> (the path has an embedded NUL or an unpaired surrogate)` for a path, and `<config>: "<key>" holds an
   unpaired surrogate, which the option cannot keep: <value>` for text. A config's `module` definitions are read
   again from the config as UTF-16 when the modules are registered, so they keep such a value, and a virtual module
   is registered under its path as written (ADR 0360, point 1), a `..` after the segment that holds the surrogate
   kept, so it shadows no file. A single-valued option keeps the value as written,
   and the first point refuses it where it is read.
6. **A file URL writes a lone surrogate as U+FFFD's bytes.** `PercentEncodePath` encodes an unpaired surrogate as
   `%EF%BF%BD`, as the WHATWG URL serializer and Node do, so `import.meta.resolve` of such a specifier gives a URL
   that keeps the character's place instead of one naming the shorter file. This supersedes ADR 0360's consequence
   that it answers for the specifier without the surrogate. It still opens nothing.

## Consequences

- A `host-environment` module and an `imports` target with an unpaired surrogate fail as a missing module does, and
  an import map with `Import map not found`. A config's `globals`, `modules` or `alias` entry with one, and a read,
  ffi or import scope with one, fail the run at start, naming the entry. `--deny-read` and `--allow-read` neither
  deny nor grant such a request, since none reaches a read decision.
- A surrogate pair is one character and is unaffected: a path with an astral character opens as before.
- On Linux and macOS the command line cannot carry an unpaired surrogate: an argument is bytes, and its decoding
  gives U+FFFD for bytes that are not UTF-8. On Windows an argument is UTF-16 and can hold one, but the
  command-line parser keeps positional paths, repeatable values and permission scopes as 8-bit text, so such an
  argument becomes the U+FFFD spelling and names that file. That parser is outside this record; refusing such an
  argument is left to it ([#3657](https://github.com/frostney/GocciaScript/issues/3657)).
- A directory a runner lists (on Windows, where a name can hold a lone surrogate) leaves out a file whose path holds
  one: the listing's check that the name is a regular file refuses it, as every host call does.
- A message names the path as written; how the console prints its surrogate is unchanged ([Errors](../errors.md)).
