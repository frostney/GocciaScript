# Permissions

<!-- doc-length-limit: 1120 -->
<!-- The single reference for grants, config trust, and sandbox mode (ADR 0122). -->
<!-- search: security, allow, deny, block or restrict file and network access -->

*The capability model: what an engine may reach outside its process, how grants and denies combine, and how a denial surfaces.*

## Executive Summary

- **One immutable set per engine** — `TGocciaCapabilities` grants `read`, `net`, `ffi`, and `import`; the engine receives it at construction and never changes it
- **Deny by default, deny wins** — an engine created without a set gets `None`, and a deny always beats an allow regardless of the order they were added in
- **The module graph is exempt** — static imports with literal specifiers of files inside the project or a package `import` grants need no `read` grant; every other host read does
- **Nested contexts only narrow** — ShadowRealm children, sandbox `runScript` children, and test262 realms inherit their parent's set and can never reach more
- **Denials are catchable and auditable** — a denied operation fails with `PermissionDenied` (thrown, or the rejection of the promise a dynamic `import()` or `fetch` returns) naming the capability and the requested scope, never a host path, and emits an audit event
- **One command-line grammar** — `--allow-<cap>[=scope,...]` and `--deny-<cap>[=scope,...]`, a `permissions` block in config files, and `--max-*` limits with units
- **Config grants need trust** — a config's `allow-*` and `unsafe-*` requests apply only once the user trusts them (`--trust`) or accepts them for one run (`-P`); its denies always apply
- **Sandbox mode grants only `net`** — `GocciaRunner`'s sandbox mode sees only a virtual filesystem of copied inputs, and writes back to the host only inputs copied with `--copy-rw`, after a successful run

The design is recorded in [ADR 0122](adr/0122-unified-capability-model.md).
This page is the single reference for the engine mechanism, the
[command line](#command-line) and [config files](#config-files) that fill the
set, the [trust](#config-trust) config grants need,
[sandbox mode](#sandbox-mode), [limits](#limits-and-units), and the
[flags GocciaScript 0.14.0 removed](#removed-flags-and-keys).

## Capabilities

| Capability | Scopes | Covers |
|---|---|---|
| `read` | absolute paths, canonical and recursive | host file reads beyond the module-graph exemption |
| `net` | `host`, `host:port`, `*.domain`, IP, CIDR, `private` | `fetch`, checked on every redirect hop (on WebAssembly in a browser, only the first URL and the final one: [the fetch device](webassembly.md#fetch-through-the-host)) |
| `ffi` | absolute library paths | `FFI.open` and installing the `FFI` global |
| `import` | `node_modules`, `node_modules=<dir>`, `github`, `github:<owner>`, `github:<owner>/<repo>` | bare specifiers resolved against `node_modules`; [provider imports](provider-imports.md) |

An allow or deny with no scope covers every scope of that capability. Limits
such as the fetch response-body ceiling are settings, not capabilities: see
`FetchMaxResponseBytes` in [Embedding](#embedding).

## How a decision is made

A set is a stack of **layers**. The root layer is what the host granted; every
nested context appends a layer. A request is allowed only when:

1. no layer denies it — an unscoped deny, or a deny scope that covers the
   request; and
2. every layer allows it — an unscoped allow, or an allow scope that covers the
   request.

Because a deny is checked before any allow, it wins regardless of the order in
which the two were added, and a deny scope can carve an exception out of a
broader allow. Because every layer must allow, appending a layer can only
remove authority.

`TGocciaCapabilities.Grants(cap)` answers the coarser question "could any
request of this capability be allowed", which is how the runtime decides
whether to install the `FFI` global at all.

### `read` and `ffi` paths

A path scope must be absolute; a relative scope is rejected with `EGocciaCapabilityScopeError`. Scopes and requests
are canonicalized with symbolic links resolved (`CanonicalHostPath`), so a scope spelled through a link covers the
directory it names, and a request cannot reach a denied directory through a link. A path that does not exist yet is
judged by its deepest existing ancestor. Matching stops at a separator: `/a/b` covers `/a/b/c.js` but not `/a/bc`. A
path whose real path is unknown is refused whatever the grants, with every path below it,
names that do not exist yet included: its real path has no text form here (on Linux, a link to a name that is not
UTF-8), or `realpath` fails for a reason other than a missing name (a link loop, a directory the process may not search, a name or a path longer than the host's limit, whether or not anything is there). The denial is audited with the reason `the path's real path has no text form in this process, or the host could not resolve it, so no read scope can judge it`, and for `FFI.open` with `the library's real path has no text form in this process, or the host could not resolve it, so no ffi scope describes it`. A scope of that kind is an invalid value and ends the run at start, a `--deny-read` below a directory the process may not search included ([ADR 0263](adr/0263-a-path-whose-real-path-is-unknown-is-refused-not-judged-by-its-spelling.md)). Windows
gives almost every file that opens a real path, and a path it cannot open counts as one that does not exist yet.

On Windows a real path starts with the volume's drive letter, the folder it is mounted in, or its share. A volume with none
of these is named by its GUID, in an audit event as in a scope: `--allow-read=\\?\Volume{<GUID>}\data`. `mountvol` lists
them. A scope that names such a folder through a junction or a directory link covers the same files
([ADR 0453](adr/0453-a-path-on-a-volume-without-a-drive-letter-is-judged-by-the-volume-s-name.md)).

A path with an embedded NUL that reaches a capability check, as from `FFI.open` or a config `globals` data file, is judged by the text before the NUL, the file a host call reading the name would reach, so a deny scope on that file covers it; a call allowed to go on then refuses the path itself. An import with a NUL is `Module not found` before any check, so it is never `PermissionDenied` and no read is audited. A scope with an embedded NUL, an import scope's `node_modules=<dir>` included ([ADR 0372](adr/0372-a-path-with-an-unpaired-surrogate-names-no-file.md)), is an invalid value and ends the run at start ([ADR 0296](adr/0296-a-path-with-an-embedded-nul-opens-nothing.md)). A path with an unpaired surrogate names no file on any platform: no host call opens it, and a capability judges it as written, as a name that is not there. An import with one is `Module not found` before any check, so neither a `--deny-read` nor an `--allow-read` of the file named without it decides it, and no read is audited. A `read`, `ffi` or `import` scope with one, an import scope's `node_modules=<dir>` included, is an invalid value and ends the run at start ([ADR 0372](adr/0372-a-path-with-an-unpaired-surrogate-names-no-file.md)).

`FFI.open("./lib.so")` is judged, and then loaded, at its canonical path. A
directory on that path could be swapped between the check and the load, so the
load is pinned to what was judged as far as the platform allows. On Linux the
file is opened first, the kernel's path for that descriptor is judged, and the
loader maps the descriptor itself, so the file checked is the file loaded.
On Windows the file is opened first without write or delete sharing, which
keeps it and every directory on its path from being renamed or replaced; the
opened file's path is judged, the library is loaded while that handle is
held, and the path the loader reports for the module is judged once more. On
macOS and other Unix systems no pre-load pin is available: the path is
canonicalized again after the load and must still be the judged one, and a
library that fails that check is unloaded and refused — but a swapped
library's initializers have already run by then, and a swap undone again
within the load window is not detected. A library that changed after the check passed is refused and
audited as `the library changed between the ffi check and the load`. A bare library name such as `libc.so.6`
has no directory part and is searched for by the platform loader, which no
path scope can describe: it is allowed only when every layer allows `ffi`
unscoped and no layer has an `ffi` deny scope.

A grant for a library covers the libraries it needs, on every platform: the `ffi` scopes judge only what a script
opens. On Linux `FFI.open` loads those that the library finds in its own directory (`$ORIGIN`) before it
([ADR 0432](adr/0432-ffi-loads-a-library-s-neighbours-first.md)). On Windows it has the loader look in the library's
own directory in place of the program's, and loads the library the plain way when something is still missing; one in a
[provider package](provider-imports.md#verify-on-load) only loads the plain way
([ADR 0440](adr/0440-windows-searches-a-library-s-own-directory-first.md)).

A path the loader would receive as another name fails to load after the capability decision, and the `TypeError`
says why (`Failed to load library: <path> (<reason>)`): one written with an embedded NUL or an unpaired surrogate,
on every platform. Every other path is sent as the UTF-8 bytes it was judged by, in every locale
([ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md)). On Linux an opened file whose own
path is not UTF-8, which a link swapped between the check and the open can lead to, is denied, audited as `the opened library's own path is not UTF-8, so no ffi scope describes it`. The rule and what it gives up are recorded in [ADR 0262](adr/0262-a-library-or-base-config-is-opened-only-by-the-utf-8-bytes-that-were-judged.md).

### `net` scopes and private ranges

| Scope | Matches |
|---|---|
| `api.example.com` | that host on any port and any supported HTTP method |
| `api.example.com:8443` | that host on that port only |
| `GET+HEAD api.example.com` | `GET` or `HEAD` to that host (method list: `GET`, `HEAD`, `POST`, `PUT`, `PATCH`, `DELETE`, joined with `+`) |
| `POST api.example.com:8443` | `POST` to that host on port 8443 only |
| `*.example.com` | any subdomain of `example.com`, not `example.com` itself |
| `203.0.113.7`, `[2001:db8::1]:8080` | that address literal |
| `10.0.0.0/8`, `2001:db8::/32` | any address literal in the range |
| `private` | every destination that is not globally reachable: private, loopback, link-local and the like |

Any `net` allow or deny scope may begin with an optional uppercase or case-insensitive method prefix (`GET`, `HEAD`, `POST`, `PUT`, `PATCH`, `DELETE`, or a `+`-joined combination such as `GET+HEAD`, followed by a space) to restrict that scope to those HTTP methods; an unprefixed scope covers all supported methods, the ones that change data on the server included, so a read-only grant is written `GET+HEAD`. A deny covers a whole host only without a prefix or with all six methods: `GET+HEAD+POST` lets the other three through ([ADR 0310](adr/0310-fetch-supports-put-patch-and-delete-requests.md)). Using `+` avoids colliding with the comma delimiter used in `--allow-net` and `--deny-net` lists. Duplicate or unknown methods in a prefix are invalid scopes. On redirects, each hop is judged with the method actually sent on that hop: `307` and `308` keep it, `303` changes every method but `HEAD` to `GET`, and `301` and `302` change only `POST` to `GET`. When a host is allowed for another method but not the requested one, `PermissionDenied` names the method and destination (for example `net: POST api.example.com`).

Host scopes are matched against the URL's host before any name lookup, so a
refused request never becomes an observable side effect. One trailing dot is
ignored on both sides, for names and IPv4 literals alike, so
`tracker.example.com.` is the host `tracker.example.com` and `127.0.0.1.` the
address `127.0.0.1`. A scope's host name with a non-ASCII code point (the
`*.` form included) is read in its UTS #46 ToASCII form, the one `new URL()`
and `fetch` give a request's host, so `bücher.example` and
`xn--bcher-kva.example` name the same host in the list and in the request, and
a denial names the scope in that form. A scope ToASCII refuses is invalid, and
so is one whose `*`, `/` or `private` only mapping makes, such as a full-width
`＊` ([ADR 0221](adr/0221-fetch-and-net-scopes-give-a-non-ascii-host-its-ascii-form.md)). An IP or CIDR scope matches only a URL that names an
address; host names are never resolved to match one. A host that ends in a number is an address or nothing, as in
the URL Standard, so `010.0.0.1` and `8.8.8` are invalid scopes, as is an address with a zone identifier. An
IPv4-mapped IPv6 address (`::ffff:169.254.169.254`) is judged as the IPv4 address it names. An IP
or CIDR **deny** also matches the IPv4 host a NAT64 (`64:ff9b::/96`), 6to4
(`2002::/16`) or IPv4-compatible (`::/96`) address stands for: a deny on
`169.254.169.254` covers `64:ff9b::a9fe:a9fe`, `2002:a9fe:a9fe::1` and
`::a9fe:a9fe`. An **allow** does not extend that way — a 6to4 prefix names a relay
site, not the IPv4 host, and NAT64 follows the same rule — so allowing `10.0.0.5`
does not allow `2002:a00:5::1` or `64:ff9b::a00:5`; name those spellings
explicitly to reach them.

Private, loopback, link-local, CGNAT, documentation, benchmarking, and similar ranges, every one
that is not globally reachable, are denied unless they are **named**: either the `private` scope
is allowed, or the destination address is covered by an explicit IP or CIDR allow. An unscoped
allow does not name them, but an explicit range does, however broad: `0.0.0.0/0` covers
loopback, RFC 1918, and the `169.254.169.254` metadata address too. An address scope with a port
names the address for that port only: `127.0.0.1:18765` lifts the private refusal for port
18765, not for port 22, whether the URL names the address or a host name that resolves to it. A
`private` **deny** wins over every allow, explicit addresses and ranges included. The IANA
special-purpose registries for
[IPv4](https://www.iana.org/assignments/iana-ipv4-special-registry/) and
[IPv6](https://www.iana.org/assignments/iana-ipv6-special-registry/) define these ranges.
IPv4-mapped, deprecated IPv4-compatible and well-known NAT64 (`64:ff9b::/96`) addresses are
judged as the IPv4 address they carry. A 6to4 address (`2002::/16`) is never public, whatever
IPv4 address it carries.

Fetch checks the URL's host before lookup and each numeric address before
connecting. A rejected address is skipped, and the fetch fails with
`PermissionDenied` when all candidates are rejected. A redirect repeats the
checks, and a same-origin redirect on an existing connection rechecks that
connection's address ([Fetch: Redirects](built-ins-fetch.md#redirects)).

A WebAssembly build hands each request to its host's fetch device with the run's net rules; what a host checks
there, and what a browser cannot, is in [WebAssembly — Fetch through the host](webassembly.md#fetch-through-the-host).

`private` is a grant of its own: `--allow-net=private` reaches
`http://127.0.0.1:8080` and `http://localhost:8080`, but no public address. A
host name that only `private` allows passes the check on its name and is
judged on the address it resolves to. A deny of `private`, or of an IP or CIDR
covering the address, refuses the destination whatever allows it.

### `import` scopes

`node_modules` allows bare specifiers to resolve by walking up from the
importing file's directory, as Node does; `node_modules=<dir>` bounds that walk
at `<dir>`, and applies only to importers inside it. The ceiling is compared
against expanded paths, as described in
[Module Resolution](module-resolution.md#enabling-node_modules). A bare
specifier the set does not grant keeps the sealed-by-default resolution
message; one it explicitly denies throws `PermissionDenied`.

`github` allows every provider package, `github:<owner>` every repository of
that owner, and `github:<owner>/<repo>` that repository; names compare
case-insensitively, and any other provider is an invalid scope. A deny scope
covers what the same allow scope would, and wins. An import-map entry naming a
package the set does not cover throws `PermissionDenied` (`import: <package>`)
before anything is fetched. [Provider Imports](provider-imports.md) describes
the import map, the lockfile, and the cache.

Packages the import capability grants are part of the module graph (see
below): when a bare specifier resolves through a granted `node_modules` scope,
the package's canonical root — symlinks resolved, so a workspace or pnpm link
counts where it really lives — joins the graph. A provider package joins it
the same way when an import resolves through its entry.

## The module-graph exemption

Code needs to import its own files. Reads of the host filesystem made by a
**static import with a literal specifier** — including `json`, `text`, and
`bytes` imports, and `import()` whose specifier is a string literal — of a file
inside the **project** need no `read` grant. Neither does the file a literal
bare specifier resolved to through the `import` capability, nor a literal import
made by a file of that package (not of the project) that stays inside its canonical
root. A path that merely contains a `node_modules` segment is no grant: a relative or
absolute import of `./node_modules/x/file` is judged like any other path, by
where it canonically lives. Nor is the provider package cache: a path inside any
`.goccia` directory of the project or the package is outside the exemption, and its
files load without a read grant only as a resolved provider package. For the
command-line programs the project is the directory of the nearest `goccia.json`,
`goccia.json5` or `goccia.toml` above the entry file, or the entry file's own.
A Pascal host names it in `TGocciaEngine.ProjectRoot`; until it does, only a
package's files are exempt ([ADR 0348](adr/0348-a-pascal-host-names-the-folder-a-script-s-imports-may-read.md)).

Everything else needs a `read` grant covering the canonical path:

- a static import of a file outside the project;
- a dynamic `import()` whose specifier is computed at run time, even of a file
  inside the project (`ShadowRealm.prototype.importValue` counts as computed);
- a `bytes` or data import outside the project.

A computed `import()` specifier is detected at compile time: the bytecode
compiler emits `OP_COMPUTED_IMPORT_SPECIFIER` before the import opcode. An
`importValue` call is marked when it runs, whatever its specifier.

A **deny** removes the exemption too. A deny scope covering a project file
refuses even its static imports, and an unscoped `read` deny refuses every host
read. Either way the refusal is an audited `PermissionDenied`, like any other
denial.

Only reads through a content provider that reports `ReadsHostFileSystem` are
checked, so in-memory, archive, and sandbox-filesystem providers are unaffected.
Modules a host loads itself (`--globals`, `--modules`, `TGocciaEngine.InjectModuleGlobals`
and the imports they make while the host loads them) are host requests and never
checked. That exemption ends when the host's load returns: a function such a
module exports runs later as guest code, so an `import()` it makes then is a
guest read and is checked, and a guest importing the same file later is checked
like any other guest read, cached or not.

For a relative or absolute specifier — and for the path an alias or import map
rewrites a specifier to — the resolver tries candidates in order: the exact
path, the extension variants, then `<path>/index.<ext>`. Each candidate is
judged, canonically, before the host is asked whether it exists; the same
holds for the files a bare specifier's package target is probed as, where a
literal import's candidates inside that package are part of the graph. A
candidate the set refuses stops resolution with `PermissionDenied` there, so
whether a file the engine may not read exists can never decide between
`PermissionDenied`, "Module not found", or a later candidate loading, and a
`..` in an alias tail cannot probe past the alias target unjudged. Deny scopes
that no candidate reaches do not matter: denying `lib.js.map` or `lib-private`
leaves `import "./lib"` alone, and a deny naming the directory `lib` refuses
`import "./lib"` because `lib` itself is the first candidate.

Because the first candidate is the specifier's own path, a grant must cover it:
a file-level grant such as `read` on `/x/mod.js` admits `import("/x/mod.js")`
but refuses the extensionless computed `import("/x/mod")`, whose first candidate
`/x/mod` it does not cover. Grant the directory, or write the extension.

The path a request finally resolves to is judged again before any cache serves
it. `import.meta.resolve` runs the same judgment, always as for a literal import (so a
computed name can show which project file it finds), and when a candidate is refused
answers with the unprobed URL: for an aliased one, its mapped path. It emits no `read` event.

## PermissionDenied

A denial raises a `PermissionDenied`, an `Error` subclass registered with the
core error constructors; a refused dynamic `import()` or `fetch` rejects its
promise with it rather than throwing. A refused `ShadowRealm.prototype.importValue`
rejects with a `TypeError` of the calling realm instead, since no object may cross
from the other realm; the host-side report still has the suggestion. A
`PermissionDenied` is always the realm's own constructor, the one the
host installed before any script ran: a script that replaces or deletes
`globalThis.PermissionDenied` does not change the error a denial raises, and
none of its code runs during the check.

```javascript
try {
  await import(computedPath);
} catch (error) {
  error instanceof PermissionDenied; // true
  error.message;                     // "read: ./data/report.json"
  error.capability;                  // "read"
  error.scope;                       // "./data/report.json"
}
```

The message is `<capability>: <scope>`, where the scope is what the guest asked
for: the specifier as written, the host (plus a non-default port), or the
library path as passed to `FFI.open`. It never contains an expanded host path
([ADR 0108](adr/0108-specifier-only-module-resolution-errors.md)). The host-side
report — the CLI's `Suggestion:` line, or `TGocciaRunResult.ErrorSuggestion` for an
embedder — names the canonical path (under `--hide-paths` as the file's
settings resolve it, or an engine's `DiagnosticPathRoot`, relative to the root
or as `<external>/<name>`:
[Errors — Hidden paths](errors.md#hidden-paths)) and how to grant it: `--allow-read=<dir>`
or `"allow-read"` in a `permissions` block for a read the capability does not
cover (with a note that a computed `import()` and `importValue` are outside the module graph),
`--allow-ffi[=<dir>]` for a library, `--allow-net=<host>` or `private` for a
host. When a deny refused the request it names the deny instead: the read or
ffi deny covering the path, or the net deny scope that matched the host
(`refused by the net deny example.com`, `127.0.0.0/8`, or `private`), since
no allow can override it.
The suggestion also travels on the error object (never as a guest-visible
property), so a denial that surfaces through a rejected `import()`,
`importValue` or `fetch()` promise still reports it. A denial is located at the
guest request that caused it: the `import` or `export … from` declaration, the
`import()` expression, or the `importValue()`/`fetch()`/`FFI.open()` call — each at the
position the parser records for that expression.

## Audit events

Every decision that consults a capability emits a
[capability audit event](capability-audit.md), allow and deny alike:
`read.file`, `net.fetch`, `net.dispatch`, `ffi.open`, `import.node-modules`,
and `import.provider`. Exempt module-graph loads emit nothing. Each
root engine also emits one `capabilities.effective` event carrying
`TGocciaCapabilities.ToJSON`, whose reason is the set's provenance when the
host supplies one (`cli --allow-net=example.com; config /repo/goccia.json
trusted sha256:…`). The CLI emits one `config.permissions` event per config
that requests a grant, with the [trust](#config-trust) decision; nested contexts that inherit their parent's set —
ShadowRealm children and sandbox `runScript` children — report through the
same sink without repeating it. A fetch's address and redirect decisions are
attributed to the `fetch()` call that started it, even when they are delivered
later or after the request was aborted.

## Nested contexts

A nested context can only narrow its parent's set:

- ShadowRealm child realms are created with their creator's set and project.
- Sandbox `runScript` children inherit the running engine's set.
- test262 `$262.createRealm()` realms and agents inherit the case engine's set.

Worker threads and per-file engines (test runner, `--jobs`) are independent
roots, each built from the command line and its configuration.

## Embedding

```pascal
uses
  Goccia.Capabilities,
  Goccia.Embed;

Engine := TGocciaEngine.Create;
Engine.ProjectRoot := '/srv/app';   { its literal imports read this folder }
Engine.Capabilities := TGocciaCapabilities.None
  .Allow(gcRead, '/srv/app/data')
  .Deny(gcRead, '/srv/app/data/secrets')
  .Allow(gcNet, 'api.example.com');
Engine.FetchMaxResponseBytes := 1024 * 1024;
RunResult := Engine.Run('/srv/app/main.js', Source);
```

| API | Purpose |
|---|---|
| `TGocciaCapabilities.None` / `.Unrestricted` | Grants nothing / everything including `private` (tests, fully trusted hosts) |
| `.Allow(cap, scope)` / `.Deny(cap, scope)` | Return a copy with the scope added to the innermost layer |
| `.Narrow(child)` | Return a copy with the child's layers appended |
| `.Grants`, `.Allows`, `.AllowsPath`, `.AllowsUnscoped`, `.AllowsNetHost`, `.AllowsNetAddress`, `.NodeModulesCeiling`, `.DeniesAll`, `.DeniesPath`, `.DeniesNodeModules`, `.AllowsProviderPackage`, `.ProviderPackageDenyScope` | Queries |
| `.ExplainNetHostDenial` | The host-side reason a net host is refused, for audit |
| `.ToJSON` | The layers, as `capabilities.effective` reports them |
| `TGocciaEngine.Capabilities` | The engine's set, `TGocciaCapabilities.None` until the host sets it; set it before the host is prepared (later, it reaches module reads only). Module reads are judged by its `read` scopes and the module-graph exemption, `fetch` by its `net` scopes (a [`data:` URL](built-ins-fetch.md#data-urls) is answered locally), and the `FFI` global is installed when it grants `ffi` |
| `Engine.ProjectRoot` | The exemption's project directory; in force from when it is set. Empty until then: only a granted package's files are exempt. `DiscoverProjectRoot(FileName)` gives the one the command-line programs use for an entry |
| `Engine.FetchMaxResponseBytes` | Response-body ceiling for `fetch` (0 = default, 8 MiB) |
| `Engine.AuditSink` | Receives each capability decision, during a run or between two ([Capability Audit](capability-audit.md)) |

The `import` capability's `node_modules` scope is answered by the engine's resolver
(`TGocciaEngine.Resolver`), which the CLI tools build with the set; see
[Embedding — Bare Specifiers and node_modules](embedding.md#bare-specifiers-and-node_modules).

Every builder deep-copies the rules, so a value handed to an engine is never
affected by later builder calls on the original.

## Command line

Every binary in [What each binary honors](#what-each-binary-honors) fills
the set from the same grammar:

```text
--allow-<cap>[=<scope>,<scope>...]
--deny-<cap>[=<scope>,<scope>...]
```

`<cap>` is `read`, `net`, `ffi`, or `import`. The flags repeat and
accumulate, and a deny wins regardless of order. A scope attaches only with
`=`: `--allow-read foo.js` is an unscoped grant followed by an input file.
Commas separate scopes, so a path containing a comma can only be named in a
config file. There is no `--allow-all` and no environment-variable form.

| Flag | Without a scope | With scopes |
|---|---|---|
| `--allow-read` | every path | paths, relative to the working directory |
| `--allow-net` | every public host | `host`, `host:port`, `*.domain`, IP, CIDR, `private` |
| `--allow-ffi` | every library (installs the `FFI` global) | library paths, relative to the working directory |
| `--allow-import` | usage error (exit 2): a scope is required | `node_modules`, `node_modules=<dir>`, `github`, `github:<owner>`, `github:<owner>/<repo>` |
| `--deny-read` | every read, including the project's own imports | paths |
| `--deny-net` | every host | as for `--allow-net` |
| `--deny-ffi` | every library | library paths |
| `--deny-import` | usage error (exit 2): a scope is required | as for `--allow-import` |

`--allow-net=` (an empty list) and `--allow-read=a,,b` (an empty item) are
invalid values (exit 1), as is a scope the capability does not accept. Every
binary that takes these flags parses them the same way and in the same order,
including `GocciaScriptLoaderBare` and `GocciaTest262Runner`, which have their
own argument parsers. A grammar error (an empty list such as `--allow-net=` or
an empty item such as `--allow-read=a,,b`) is an invalid value (exit 1), and
`--allow-import` with no scope a usage error (exit 2), even on a binary that
cannot grant the capability. Next, a well-formed `--allow-*` the binary cannot grant is a
usage error (exit 2). Only after that is each scope validated (exit 1), as for
a `--deny-*` flag on any binary:

```text
Error: Invalid scope for --allow-net: "http://x" (use host, host:port, *.domain, an IP, a CIDR range, or private)
```

### Defaults

With no flags an engine reaches nothing beyond the
[module-graph exemption](#the-module-graph-exemption): static imports of files
inside the project work, and everything else is refused with
`PermissionDenied`:

```sh
GocciaRunner app.js                        # imports inside the project only
GocciaRunner app.js --allow-read=../shared # plus reads under ../shared
GocciaRunner app.js --allow-net=api.example.com --allow-net=127.0.0.1
GocciaRunner app.js --allow-import=node_modules
GocciaRunner app.js --deny-read            # not even the project's imports
```

### Config files

A config file declares the permissions its files need in a `permissions`
object. Its keys are the eight flag names; each value is `true` (no scope),
`false` (absent, so a config can cancel what its `extends` base declared), or
an array of scopes:

```json
{
  "extends": "../goccia.json",
  "permissions": {
    "allow-read": ["../../fixtures/modules"],
    "allow-net": ["127.0.0.1", "example.com"],
    "allow-ffi": true,
    "allow-import": ["node_modules=."],
    "deny-net": ["10.0.0.0/8"]
  }
}
```

```toml
[permissions]
allow-ffi = ["../fixtures/ffi"]
```

- Relative path scopes, and the directory of `node_modules=<dir>`, resolve
  against the directory of the file that declares them.
- With `extends`, a child's key replaces its base's key; keys the child does
  not name are inherited.
- One config governs each file: its nearest `goccia.*`, or the root config
  when it has none. The root config is `--config`, or the one discovered by
  walking up from the first input's directory (the working directory for
  stdin and the REPL). Configs compose only through `extends`.
- A discovered config's `permissions` and `unsafe-*` keys govern only files
  inside its own directory tree. In `GocciaRunner a/x.js c/y.js`,
  `a/goccia.json` is the root config, but `c/y.js` (with no config of its
  own) gets no permissions or `unsafe-*` keys from it. Its other settings
  apply to every input as before. An explicit `--config` governs every
  input that has no config of its own. `GocciaTestRunner` given several
  inputs applies no root config at all, only each file's own.
- A file with its own config takes its `permissions` and `unsafe-*` keys from
  that config (and its `extends` chain) alone, even inside the root config's
  tree: a root key the file's config does not set is not inherited.
- An unknown key (`deny-nett`), `"allow-import": true`, or a value that is not
  `true`, `false`, or an array of strings (including `null`, an object, or a
  nested array) is a malformed block and fails the run with status 2. A
  scope the capability does not accept, or an empty scope, is an invalid
  value and fails with status 1, as on the command line.
- `allow-*` and `deny-*` at the top level of a config are errors: they belong
  in `permissions`.
- A file a config names as an input — a module manifest (`"modules"`), a
  globals file or module (`"globals"`), or a host-environment module
  (`"host-environment"`) — is read under the capability set of the script
  the config governs, with the directory of the config that names it as the
  project: inside that directory it is covered as the module graph is,
  elsewhere it needs a read grant. A file named in an `extends` base is judged
  against the base's own directory, not the child's, since the base is the
  config that names it. A JavaScript or TypeScript manifest or globals module
  runs in an engine of its own and only data crosses back. For a globals
  module, data means values JSON carries as they are — null, booleans, finite
  numbers, strings, arrays, and plain objects, at any depth — and any other
  export (a function, symbol, BigInt, `undefined`, `NaN`, a `Map`, a cycle)
  fails the run, naming where it sits (`nested.fn`). A host-environment
  module is a guest module of the script's engine, never host-owned (see
  [Virtual Modules](virtual-modules.md)). The same options on the command line
  stay host requests.
- A config writes host files only inside its own directory: `log`,
  `audit-log`, `coverage-output`, `profile-output`, `source-map`, `output`,
  and the `sandbox` section's `copy-rw` inputs and `diff-file` resolve against
  the declaring file and fail with status 1 if they lead outside it, through a
  symbolic link or otherwise, if they contain an embedded NUL or unpaired
  surrogate. A path is written as its UTF-8 bytes in every locale, so `lé.log`
  or `d€.json` is that file under `C` and ISO-8859-1 too
  ([ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md),
  [ADR 0292](adr/0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md);
  see [Build System](build-system.md#configuration-file-gocciajson)). The check
  holds until the write: the file is opened from the config's directory, held
  to the identity it had when the config was read, one directory at a time
  without following links, so a directory swapped for a link while the script
  runs refuses the write instead of redirecting it (for the sandbox's inputs
  and diff file, see [Write-back](#write-back)). A `GocciaBundler` default
  `.map` derived from a config-set `output` follows the same rule.
- Every config governing a run's inputs is loaded and checked before any file
  runs, so a config error never leaves some files run and others not.

A command-line allow adds to a config's grants, and every deny, from either
source, subtracts. A config's `allow-*` keys, and its top-level
`unsafe-function-constructor` and `unsafe-shadowrealm` keys, take effect only
once the config is trusted; see [Config trust](#config-trust). Its `deny-*`
keys always apply.

### What each binary honors

A binary rejects an `--allow-*` flag for a capability it cannot grant (exit
2) and warns once when a config requests one:

```text
Error: GocciaBundler cannot grant read; it supports no capability flags. Remove --allow-read.
Warning: /repo/goccia.json requests allow-read, which GocciaBundler cannot grant; ignoring it
```

A `--deny-*` flag is always accepted. Limits follow the same rule on the
command line; a limit a binary does not apply is ignored in config, without
being validated.

| Binary | Capabilities | Limits | Config |
|---|---|---|---|
| `GocciaRunner` (host mode), `GocciaTestRunner`, `GocciaBenchmarkRunner` | read, net, ffi, import | all | root and per-file |
| `GocciaRunner` ([sandbox mode](#sandbox-mode)) | net | all, plus `--max-fs-bytes` and `--max-fs-nodes` | root, including its `sandbox` section |
| `GocciaREPL` | read, net, ffi, import | all, per evaluated input | discovered from the working directory |
| `GocciaBundler` | none | none | per-file, for compatibility flags |
| `GocciaScriptLoaderBare` | none | `--timeout`, `--max-memory`, `--max-instructions`, `--max-stack` | none |
| `GocciaTest262Runner` | none | `--timeout`, `--max-memory` | none |

## Config trust

A config file can sit in any repository, so what it asks for is a request,
not a grant. A config's **grants** — its `allow-*` permissions and its
`unsafe-function-constructor` and `unsafe-shadowrealm` keys — take effect only
once the user trusts them. Everything else applies automatically: `compat-*`,
`experimental-*`, limits, import maps, aliases, and every `deny-*` permission.
A block that only denies needs no trust.

```sh
GocciaTestRunner --trust tests/        # review and trust each config under tests/
GocciaTestRunner tests                 # runs with the trusted grants
GocciaTestRunner -P tests              # CI: accept every request for this run only
```

### When trust is checked

Before any file runs, the binary collects the config that governs each input
(its nearest `goccia.*`, else the root config) and checks each one that
requests a grant. Standard input is governed by the working directory's config,
the REPL checks the working directory's config before its prompt, and
`GocciaRunner` also checks a root config with a `sandbox` section. If any is
untrusted the run stops
with status 2 and nothing runs:

```text
Error: 2 config files request permissions that have not been trusted:

  tests/built-ins/FFI/goccia.json (changed since trusted 2026-09-20T10:12:03Z)
    allow-ffi: /home/u/GocciaScript/fixtures/ffi
  + allow-read: /home/u/GocciaScript/fixtures/modules

  tests/built-ins/fetch/goccia.json (never trusted)
    allow-net: 0.0.0.0, 127.0.0.1, example.com

Nothing was run. To trust these requests (stored in /home/u/.config/goccia/trust.json):
  GocciaTestRunner --trust tests/built-ins/FFI/goccia.json --trust tests/built-ins/fetch/goccia.json
To accept them for this run only:
  GocciaTestRunner -P tests
To run with command-line grants only:
  GocciaTestRunner --ignore-config-permissions tests
```

Paths under the working directory are shown relative to it, the suggested
commands repeat the real arguments, and more than three configs are trusted
through their nearest common directory. A changed config shows each line of
its block: unchanged lines indented, added lines with `+`, removed lines with
`-`.

Trust is only checked when the binary honors at least one requested grant. A
request it cannot honor is a warning instead (see
[What each binary honors](#what-each-binary-honors)): `GocciaBundler` runs no
code, so a config with grants only warns there.

### Trusting, listing, and removing

| Option | Effect |
|---|---|
| `--trust <path>` | Shows the requests of each config at or under `<path>` (a config file, or a directory scanned for the effective `goccia.toml`, `goccia.json5`, or `goccia.json` of each folder, skipping `node_modules` and `.git`) with what changed since it was trusted, asks for confirmation, and records them. Repeatable. |
| `--yes` | Confirms `--trust` without a prompt. Without a terminal, `--trust` needs it and otherwise fails with status 2, leaving the store unchanged. |
| `--untrust <path>` | Removes the entries for configs at or under `<path>`. Repeatable. |
| `--list-trusted` | Lists each entry with when it was trusted and its keys, marked `(changed)` when the config's block has changed or `(missing)` when the file is gone. |
| `-P`, `--accept-config-permissions` | Applies every config request for this run without trusting it, and never reads or writes the store. |
| `--ignore-config-permissions` | Applies no config grant for this run; the config's denies still apply. |
| `--trust-store=<path>` | Uses this store file instead of the per-user one. |

`--trust`, `--untrust`, and `--list-trusted` run on their own: combining two
of them, or one with input files, `-P`, or `--ignore-config-permissions`, is a
usage error, as is `-P` with `--ignore-config-permissions`. So is an empty
`--trust` or `--untrust` path (`--untrust=` would otherwise mean the working
directory), `-P` given a value (`-P=1`), and `--trust-store` without `=`: the
store path attaches only as `--trust-store=<path>`, so it never takes an
input file as its value. A `--trust` path that does not exist fails with
status 1. All of these
options are command-line-only; in a config file they fail with status 2. There
is no environment variable for the store: one set ambiently, by a repository's
tooling for example, could point at a store the repository pre-trusted.

With the command line, the precedence is:

- a command-line allow always applies;
- a config's grants apply when the config is trusted or `-P` is given;
- every deny subtracts, from the command line or from the config, trusted or
  not, and even under `--ignore-config-permissions`.

`--unsafe-function-constructor` and `--unsafe-shadowrealm` on the command line
need no trust; in a config they are requests like any allow.

### What a trust covers

Each entry is keyed by the config's canonical directory plus its own file
name, which is not resolved (so a `goccia.json` that is itself a symbolic link
has a trust of its own), and records the SHA-256 of its **normalized block**: the effective permission request after `extends`
resolution, as canonical JSON.

```json
{"permissions":{"allow-ffi":["/abs/fixtures/ffi"],"allow-net":["0.0.0.0","127.0.0.1","example.com"]},"unsafe":{"unsafe-function-constructor":true},"version":1}
```

- Keys are sorted in byte order; each capability's scopes are deduplicated and
  sorted, and a capability with an unscoped entry collapses to `true`. `false`
  and empty keys are omitted, and `unsafe` lists only keys set to `true`.
- Relative paths are made absolute against the file that declares them, with
  no trailing separator, except that a filesystem root keeps its own (`/`, or
  a Windows drive root such as `C:\`). This is lexical: symbolic links are not resolved, so a
  trust stays valid when a path it names (a built library, say) appears later.
- Net destinations are lowercased while any leading method prefix stays uppercase in canonical `GET`, `HEAD`, `POST`, `PUT`, `PATCH`, `DELETE` order (for example `GET+HEAD example.com`); `node_modules` and provider names are lowercased too.
- Denies are part of the block even though they need no trust, so a trusted
  block is exactly the one reviewed.

Because the key is the path as well as the hash, a block copied to another
path is not trusted, and because a base config is part of its child's block, a
change to a base reached through `extends` invalidates every child. Trust
covers what code may do, not what the code is: new code under a trusted block
runs with its permissions.

The block is lexical, so replacing a trusted path with a symbolic link would
keep its hash while pointing the grant somewhere else. Each entry therefore
also records, outside the hash, where every path scope (`read` and `ffi`
paths, allow and deny, and the directory of `node_modules=<dir>`) resolved
when it was trusted: the scope with links resolved, or, when it did not exist,
its deepest existing ancestor resolved plus the rest of the path. A scope that
now resolves
to a different place makes the config changed since trusted, and the report
and `--list-trusted` show it:

```text
  project/goccia.json (changed since trusted 2026-09-20T10:12:03Z)
    allow-read: /home/u/project/data
  ~ target of /home/u/project/data: /home/u/project/data -> /etc
```

So re-pointing any existing part of a scope's path is a change, even for a
scope that never existed: `allow-read: ./cfg/ssh` with no `cfg/` changes when
`cfg` appears as a link to `/etc`. The scope itself appearing in place, as a
build output does, resolves where it was recorded and is not a change, and
neither is a scope that disappears.

### The store

| Platform | Path |
|---|---|
| Linux and BSD | `$XDG_CONFIG_HOME/goccia/trust.json`, or `~/.config/goccia/trust.json` |
| macOS | `~/Library/Application Support/Goccia/trust.json` |
| Windows | `%APPDATA%\Goccia\trust.json` |

```json
{
  "version": 1,
  "trusted": {
    "/abs/tests/built-ins/fetch/goccia.json": {
      "sha256": "9f2c…",
      "block": {"permissions":{"allow-net":["0.0.0.0","127.0.0.1","example.com"]},"version":1},
      "targets": {},
      "trustedAt": "2026-09-25T10:12:03Z",
      "trustedBy": "GocciaTestRunner 0.14.0"
    }
  }
}
```

Keys are compared case-insensitively on macOS and Windows. The stored `block`
is only used to show what changed; grants always come from the current file,
and only when its hash matches. The directory is created private to the user
(`0700`), and the per-user default directory is made private again if it is
not; a `--trust-store` directory is left as it is. The file is written `0600`
from creation, before it replaces the store. A run reads the store once and
never locks it. A writer takes an exclusive operating-system lock on
`trust.json.lock` (`flock` on Linux and macOS, `LockFileEx` on Windows),
retrying for 10 seconds and then failing with an error that names the lock
file. It applies its changes to the store as it is on disk at that moment and
replaces the file in one rename, so concurrent readers and writers always see
a whole store and no writer's change is lost. The system releases the lock
when its writer exits, even by crashing, so a `trust.json.lock` left on disk
never blocks the next writer.

A missing store is empty. A store that is not JSON, that has the wrong shape
(anything but the schema above: a missing or non-integer `version`, a
`trusted` that is not an object, an entry missing a field or with a field of
the wrong type or an unknown key (`targets` is optional; its values are
strings), a `sha256` that is not 64 lower-case hex
digits), or that a newer GocciaScript wrote, is an error with status 1 for
`--trust`, `--untrust`, and `--list-trusted`, which never overwrite it; at run
time its configs are treated as untrusted and the report names the problem:

```text
Error: trust store /home/u/.config/goccia/trust.json is not valid JSON; fix or delete it
Error: trust store /home/u/.config/goccia/trust.json is not a valid trust store (no "trusted"); fix or delete it
Error: trust store /home/u/.config/goccia/trust.json was written by a newer GocciaScript (version 2); upgrade GocciaScript or remove the file
```

A store that cannot be located (`cannot locate the per-user trust store (HOME
is not set); pass --trust-store=<path>`), a `--trust-store` path that is a
directory (refused before anything runs or is asked), a held lock, or a
failed write is also an error with status 1.

## Sandbox mode

`GocciaRunner` has two modes. In **host mode**, the default, source runs
against the host filesystem under the set this page describes. In **sandbox
mode** the entry runs inside an isolated in-memory virtual filesystem, filled
only with what the host copies in, and can import `"fs"` and `"goccia"`
([Sandbox Modules](built-ins.md#sandbox-modules)).
`--sandbox`, any `--copy` or `--copy-rw` input, or a trusted
[`sandbox` config section](#the-sandbox-config-section) turns sandbox mode on.
[Running Code You Don't Trust](sandbox.md) is the guide; the options and diff output are in
[Build System — GocciaRunner sandbox mode](build-system.md#gocciarunner-sandbox-mode).

Sandbox mode is the reference host for code that AI agents generate. An agent
writing for it should emit the recommended default forms first and add a
[compatibility flag](language.md#compatibility-flags) only when the surrounding
project, test or host needs the semantics it enables.

### What sandbox mode honors

The guest reaches files only through the virtual filesystem, so `net` is the
one capability sandbox mode grants. `--allow-net` and `--deny-net` apply as in
host mode. `--allow-read`, `--allow-import`, and `--allow-ffi` are usage errors
(exit 2); `--deny-read`, `--deny-import`, and `--deny-ffi` are accepted and
change nothing. Sandbox mode does not apply the root config's `imports`, and
warns once when it has [provider entries](provider-imports.md#authorization).
A config that requests `read`, `import`, or `ffi` gets a warning instead:

```text
Error: --allow-read cannot be used in sandbox mode (enabled by --copy): the sandbox has no host filesystem; copy inputs with --copy
Warning: /repo/goccia.json requests allow-read, which GocciaRunner sandbox mode cannot grant; ignoring it
```

Nested `runScript` children inherit the running engine's set, as described in
[Nested contexts](#nested-contexts).

### Copy inputs

`--copy <host>[=<sandbox>]` copies a host file or directory into the sandbox
before the run; the script may change the copy, but it is never written back.
`--copy-rw` copies the same way and marks the input for
[write-back](#write-back). Both repeat. The copies are snapshots, not live
mounts: they form the baseline a diff is measured against, and the host path is
never reachable from the guest.

- A host path on the command line is relative to the working directory; one in
  the `sandbox` section is relative to the config file that declares it.
- A host name is read as its UTF-8 bytes in every locale, so the file `é.txt`
  in a copied directory `tree` is `/tree/é.txt` in the sandbox under `C`,
  ISO-8859-1 and ISO-8859-15 as under a UTF-8 locale, and write-back writes an
  edit to the file it came from ([Write-back](#write-back),
  [ADR 0268](adr/0268-copy-in-reads-a-host-name-as-its-utf-8-bytes-in-every-locale.md),
  [ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md)).
  A name below a copied directory whose bytes are not UTF-8 stops the copy,
  each byte outside UTF-8 shown as `\xHH`:
  `Copy path has a name that is not UTF-8 (not supported): <path>` (exit 1).
- A command-line path (the host and sandbox parts of `--copy` and `--copy-rw`,
  `--entry`, `--cwd`, the entry file, an `--alias`) is read as the UTF-8
  of the bytes it was given as, in every locale, as every path option is
  ([ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md)). An argument
  whose bytes are not UTF-8 is refused before the run with
  `[<option>] <value>: the path's bytes are not UTF-8, and a file name is UTF-8 in every locale`
  (exit 2), and a program started in a working directory whose name is not
  UTF-8 ends after `--help` with `the working directory's name is not UTF-8:
  <path>; run from a directory whose name is UTF-8`, each byte outside UTF-8
  shown as `\xHH` (exit 2); in one whose name the system does not give, such
  as one deeper than the 4,096 bytes Linux gives, it ends with `the working
  directory's name cannot be read: <reason>; run from another directory`
  (exit 2). The rule is not only sandbox mode's: it holds for every program
  built on `Goccia.CLI.Application`, for `GocciaScriptLoaderBare` and for the
  `goccia` binary ([Build System](build-system.md#executive-summary)), while
  the development tools, the test262 runner among them, read their arguments
  as ADR 0340 describes. On Windows an argument is UTF-16 text: an input path, a
  repeatable option's value or a scope with an unpaired surrogate is refused
  before the run (exit 1), since no file has such a name
  ([ADR 0372](adr/0372-a-path-with-an-unpaired-surrogate-names-no-file.md)).
- A config path is read as written there.
- The default target is `/<basename>`, for files and directories alike, so
  `--copy src` lands at `/src`. `dir=/x` copies the directory's contents into
  `/x`, and `dir=/` into the root.
- A target is an absolute sandbox path. An empty target (`x=`), a relative one
  (`x=rel`), or one that climbs above the root (`x=/../etc`) is a usage error
  (exit 2); so are two command-line inputs, or two config inputs, that land on
  the same path.
- A file whose target ends in `/`, or names a directory that already exists, is
  copied inside it.
- A host path with no basename (a filesystem root) is an error that asks for
  an explicit `=<sandbox>` target.
- Symbolic links are refused rather than followed, anywhere in a copied tree:
  `Copy path is a symlink (not supported): <path>` (exit 1, see
  [ADR 0071](adr/0071-reject-symlinks-in-sandbox-seed-imports.md)).
- Each copied directory is opened without following a link and held open while it is listed and read, and everything below it is opened from that open directory, never by its path again, so a directory or file another process swaps for a link during the copy is refused or not found, never read through (POSIX directory descriptors with `O_NOFOLLOW`). Windows reaches each name by its directory's path instead: the directory is held without delete sharing, so it cannot be renamed or deleted meanwhile, and a file or directory opened below it is kept only when the system reports it directly in that directory, so a junction put in on the way is refused. The WebAssembly build has no links and reaches everything by path. Links among the ancestors of the input itself are still followed. Each directory level holds one open descriptor (a handle on Windows) until its copy ends, so a tree deeper than the process's open-file limit fails with that reason.
- A directory copy-in cannot open or list, the input itself included, ends the copy before the script runs, as an unreadable file does: `Copy path could not be read: <path> (<reason>)` (exit 1). So does a listing that fails part of the way. An empty directory is copied as an empty directory. The WebAssembly build cannot tell a listing that failed from an empty directory, so there an unlistable directory is copied empty.
- Anything else that is neither a regular file nor a directory, such as a
  FIFO, a socket or a device, is refused without being read, so copy-in never
  waits on it: `Copy path is not a regular file (not supported): <path>`
  (exit 1). Its type is judged before anything is opened; on POSIX the read
  checks the opened file again, so one swapped in after that check is refused
  the same way.

The positional entry file is copied, without write-back, to `/<basename>` — unless it lies
inside a copied input, in which case it runs at that input's sandbox path and is
not copied again: `GocciaRunner src/main.js --copy src` runs `/src/main.js`. An
entry that would land on another input's path is an error that suggests
`--entry` or an explicit target. A positional entry that is a symbolic link is
refused like any other copy. `--entry=<sandbox-path>` runs a path that only
exists in the sandbox, and must be absolute; giving both a positional file and
`--entry` is a usage error.

Sandbox mode sees only the virtual filesystem. A root config's `modules`,
`module`, `globals`, `global`, and `host-environment`, which read host files,
are not applied: each gets one warning, such as
`Warning: <config> sets "modules", which GocciaRunner sandbox mode does not
apply; ignoring it`. The command line's `--module` and `--modules` still
apply: a module or manifest named there is the user's explicit choice, not the
repository's.

### Write-back

Nothing the guest writes reaches the host unless the host asked for it. After a
**successful** run, files changed under a `--copy-rw` input are written back to
the host paths they were copied from, including new files created inside a
`--copy-rw` directory. The rules of
[ADR 0119](adr/0119-host-applied-sandbox-write-back.md) hold:

- a failed run writes nothing; a host that wants what it wrote reads `--diff=json-contents`
  ([GocciaRunner sandbox mode](build-system.md#gocciarunner-sandbox-mode));
- when any input was copied with `--copy-rw`, changes under a `--copy`
  input, or outside every input, are reported as skipped; a run with
  no `--copy-rw` input writes nothing and prints no `write-back:` report;
- a deletion is never applied; nor is a file written under a name its encoding for the host would change: one whose name has an unpaired surrogate is reported as skipped with the reason and the run exits 1, while any other name is written as its UTF-8 bytes in every locale ([ADR 0265](adr/0265-write-back-skips-a-name-the-locale-cannot-spell-instead-of-writing.md), [ADR 0340](adr/0340-a-file-name-is-utf-8-in-every-locale.md));
- a file is written only under its own name. macOS's default volume and Windows fold letter case, macOS also treats a composed `é` and `e` with a combining accent as one name, and Windows also finds a file by its short 8.3 name or with trailing dots or spaces. When the host directory a write goes to already holds the name, or a directory on the way, under another spelling, the file is skipped with `the host directory already has README.md, which its volume does not tell apart from readme.md` (`… already has readme.md under another spelling …` when the held name could not be read, and `the host directory could not be listed to check how it spells …` with the system's reason when the directory could not be asked) and the run exits 1; other files are still written ([ADR 0341](adr/0341-write-back-writes-a-file-only-under-the-spelling-the-host-directory-holds.md)). So a new `readme.md` cannot replace a host `README.md`, and of two new names the volume holds for one, the first in the report's order is written; a rename that only changes case is skipped too. The directory is asked, not the volume, so where names keep their case both files are written; on POSIX one write-back lists each directory once, and again for any name not in that listing exactly as written. The input's own path is the one the user named and is not checked;
- a symbolic link met at write-back, at the file or on its way, is refused
  and the run exits 1 (other files are still written): copy-in already
  refuses links, so one found then was planted during the run; so is a file below a path whose real path is unknown for a reason other than its length (a write goes one name at a time and has no path limit);
- each file is written to an exclusively created temporary beside it and then
  replaces it in one rename, so a failed write leaves the original intact.

Each input's directory is pinned: a command-line input just before it is
copied (its canonical path and which directory it is — device and inode on
POSIX, the 64-bit volume serial number and 128-bit file ID from
`GetFileInformationByHandleEx(FileIdInfo)` on Windows), and a config-named one
when the config is checked, as the config's directory plus the route from it,
and again just before it is copied, as the directory that route leads to.
Pinning before the copy reads anything means an input swapped while it is
being copied is compared against the directory the copy started from, so its
replacement gets nothing written. An input that cannot be pinned then is
still copied, but once the run changes a file under it, nothing is written
back for any input and the run exits 1, with the reason: it is no longer a
directory, a config input's route no longer leads to one without passing a
link, or a config input has turned from a file into a directory (or back)
since the config was checked. A Windows
directory that call cannot identify gets nothing written back — each of its
files is refused with that reason and the run exits 1 — rather than falling
back to the 64-bit file index, which ReFS does not keep unique. Before
anything is written, every read-write input must still be the directory that
was copied; one that was moved, swapped for a symbolic link (an ancestor on a
config input's route included), or replaced by another directory means nothing
is written and the run exits 1. Each write then
walks down from the pinned directory without following a link (on POSIX
through directory descriptors opened with `O_NOFOLLOW`), creating missing
directories, so a link planted at any point after the check cannot carry a
write out. A config's `diff-file` is pinned the same way, from the config's
directory, and a link at its own name is refused. A `--diff-file` on the
command line is the user's own choice and is written as named — `/dev/null`, a
FIFO, or a link the user chose — replacing a regular file atomically; it is
never opened for reading, and a FIFO nobody reads fails at once instead of
waiting. A write
that fails or is refused makes the run exit 1.

The report, one `write-back:` line per path, goes to standard error so the
guest's standard output stays clean.

### The `sandbox` config section

The root config can declare a sandbox run, so a repository can describe its
inputs once:

```json
{
  "sandbox": {
    "copy": ["src", "fixtures=/data"],
    "copy-rw": ["out"],
    "diff": "unified"
  },
  "max-fs-bytes": "32MiB"
}
```

```toml
[sandbox]
copy = ["src", "fixtures=/data"]
copy-rw = ["out"]
```

| Key | Value |
|---|---|
| `copy`, `copy-rw` | Arrays of `<host>[=<sandbox>]` strings, as on the command line, relative to the declaring config file; a single string is an error |
| `entry` | An absolute sandbox path, as `--entry`; a positional entry or `--entry` on the command line wins, with a note on stderr |
| `diff` | `true`, `false`, `"json"`, `"json-contents"`, or `"unified"` |
| `diff-file` | A host path, as `--diff-file`, relative to the declaring config file |

- Any other key is an error that lists these; `files`, the old seed-config
  shape, is an error that names `copy` and `copy-rw`. Inline text and base64
  entries are gone.
- An empty section, `"sandbox": {}`, turns sandbox mode on with no inputs.
- Only the root config's section is read: `--config`, or the one discovered
  from the entry file (from the working directory when `--entry` names the
  entry). A section in any other config, the entry's own config under
  `--config=<other>` included, is ignored with the warning
  `declares a "sandbox" section, which GocciaRunner reads only from the root
  config; ignoring it`, and needs no trust.
- `max-fs-bytes` and `max-fs-nodes` are limits at the top level of the root
  config, not part of the section. Sandbox mode reads and validates them; host
  mode ignores them without validating them.

**Trust.** A config that can copy host files into a run and write results back
asks for authority, so its `sandbox` section is a request like an `allow-*`
key: `GocciaRunner` applies it only once the config is trusted (`--trust`) or
accepted for the run (`-P`), and stops with status 2 otherwise, as described in
[When trust is checked](#when-trust-is-checked). Binaries that do not run
sandbox mode warn that they ignore the section instead of asking for trust.

**Confinement.** The host paths a config can write — its `copy-rw` inputs and
its `diff-file` — must lie inside the declaring config's own directory tree,
judged canonically, so a symbolic link cannot lead out of it; paths with an
embedded NUL or unpaired surrogate (`copy`, `copy-rw`, `diff-file`) are also
refused
([ADR 0292](adr/0292-confined-config-outputs-and-sandbox-paths-refuse-malformed-and.md));
otherwise the run fails with status 1, naming the key and the config. The same
values on the command line may name any path.

**Combining with the command line.** Command-line `--copy` and `--copy-rw`
inputs add to the section's. When a command-line input has the same sandbox
target as a config input, the command-line one replaces it, so `--copy out`
over a config's `"copy-rw": ["out"]` is a dry run that writes nothing back. There is no flag
that turns a config's sandbox off; run with `--config=<other>` to leave it, or
with `--ignore-config-permissions`, which ignores the section along with the
config's other requests.

## Limits and units

Limits are settings, not capabilities. Each takes a unit:

| Option | Value | `0` means |
|---|---|---|
| `--timeout` | a duration: `500ms`, `5s`, `2m`, or plain milliseconds, counted from the moment the file is handed to the engine, so its compile counts too; each step before the entry (a manifest, a globals module) has a window of its own ([Virtual Modules § Limits](virtual-modules.md#limits)) | no timeout |
| `--max-memory` | a size: `64MiB`, `1GiB`, or plain bytes | the default: half the memory available, at most 8 GB (700 MB on a 32-bit build) |
| `--max-instructions` | a count | no limit |
| `--max-stack` | a count | no limit |
| `--max-fetch-bytes` | a size (default `8MiB`) | the default |
| `--max-fs-bytes`, `--max-fs-nodes` (sandbox) | a size (default `16MiB`) / a count (default 4096) | rejected |

fetch also runs at most 16 requests at once in each engine. The cap is
not a setting: later requests wait their turn, in call order, and their
storage counts against `--max-memory` (see
[fetch's runtime limits](built-ins-fetch.md#runtime-behavior-and-limits)).

Limits and flags in config files must have the right shape: a boolean flag
such as `"compat-var"` takes exactly `true` or `false` (not `"true"` or
`null`), and a limit takes a single value, not an array. Errors use the
config spelling, such as `Invalid value for "max-memory" in
/repo/goccia.json: 64MB ("MB" is ambiguous; ...)`, and exit 1.

Sizes accept `KiB`, `MiB`, and `GiB` (binary, case-insensitive, with or
without the `B`). `K`, `KB`, `M`, `MB`, `G`, and `GB` are rejected as
ambiguous, and so are fractions and signs. Duration units (`ms`, `s`, `m`)
are case-insensitive too. Config files take the same
spellings: `"timeout": "5s"`, `"max-memory": "64MiB"`, `"max-stack": 5000`. A
plain number keeps meaning milliseconds or bytes, so existing values still
work.

## Removed flags and keys

GocciaScript 0.14.0 removed the earlier capability flags without aliases.
Each now fails with status 2 and names its replacement:

| Removed | Replacement |
|---|---|
| `--allowed-host`, `"allowed-hosts"` | `--allow-net=<host>[,<host>...]`, `"permissions": { "allow-net": [...] }` |
| `--fetch-deny-private-ranges` | private ranges are denied by default; `--allow-net=private` allows them and `--deny-net=private` refuses them outright |
| `--fetch-max-response-bytes` | `--max-fetch-bytes` (units: `1MiB`) |
| `--unsafe-ffi` | `--allow-ffi[=<library>,...]`, `"permissions": { "allow-ffi": true }` |
| `--allow-node-modules[=<dir>]` | `--allow-import=node_modules[=<dir>]` |
| `--no-host-filesystem` | host reads are denied by default; `--deny-read` also refuses the project's imports |
| `--stack-size` | `--max-stack` |
| `--fs-quota-bytes`, `--fs-node-limit` (sandbox) | `--max-fs-bytes`, `--max-fs-nodes` |
| `--seed <host>[=<sandbox>]` (sandbox) | `--copy <host>[=<sandbox>]`; the default sandbox path is now `/<basename>`, for directories too |
| `--seed-config` (sandbox) | the [`sandbox` section](#the-sandbox-config-section) of `goccia.json`, or `--copy`; inline text and base64 entries are gone |
| `--write-back` (sandbox) | copy the inputs that may be written with `--copy-rw` |
| `--diff-format=<format>` (sandbox) | `--diff=json\|unified` |
| `--diff-output=<path>` (sandbox) | `--diff-file=<path>` |
| `--diff-metadata` (sandbox) | none: JSON diffs always include timestamp metadata |
| `--timeout-ms` (test262) | `--timeout` (units: `20s`) |

The config keys of the same names (`"unsafe-ffi"`, `"allow-node-modules"`,
`"no-host-filesystem"`, `"fetch-deny-private-ranges"`,
`"fetch-max-response-bytes"`, `"stack-size"`, and the old sandbox runner's
`"fs-quota-bytes"` and `"fs-node-limit"`) fail the same way, naming the config
spelling of the replacement:

```text
Error: --unsafe-ffi was removed in GocciaScript 0.14.0; use --allow-ffi[=<library>,...] instead
Error: /repo/goccia.json: "allowed-hosts" was removed in GocciaScript 0.14.0; use "permissions": { "allow-net": [...] } instead
```

Boolean flags no longer take a value: `--compat-asi=false` is an error (exit
2) rather than a silent enable. In a config file a flag must be `true` or
`false` (`deterministic` also takes a seed); any other value is invalid (exit 1).

GocciaScript 0.15.0 removed `--mode` and the `"mode"` config key, again
without an alias, because bytecode became the only execution mode. Drop the
option or key: `--mode` with or without a value, and a `"mode"` key, fail with
status 2, and the message names 0.15.0 instead of 0.14.0. [Build System — Execution
Mode](build-system.md#execution-mode) shows both messages.

## Related documents

- [ADR 0122](adr/0122-unified-capability-model.md) — the decision this page implements
- [Capability Audit Events](capability-audit.md) — the audit event contract
- [Module Resolution](module-resolution.md) — how specifiers become files
- [Fetch](built-ins-fetch.md) and [FFI](built-ins-ffi.md) — the capability-gated built-ins
- [Embedding](embedding.md) — the wider embedding API
