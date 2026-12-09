# The web platform is set up on its first use

**Date:** 2026-12-09
**Area:** `engine`, `runtime`
**Related:** follows [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md) and
[ADR 0267](0267-host-modules-are-set-up-on-their-first-import.md),
[Adding built-in types — Captured intrinsics](../adding-built-in-types.md#captured-intrinsics)

## Context

After ADR 0266 and ADR 0267, the four web platform preludes were the largest part of the host's set-up that most
scripts never use: `url.js` (URL, URLSearchParams), `web.js` (DOMException, TextEncoder, TextDecoder, atob, btoa,
structuredClone), `events.js` (EventTarget, Event, CustomEvent, ErrorEvent, AbortController, AbortSignal,
reportError, queueMicrotask, onerror) and `fetch.js` (Blob, File, Headers, Response, fetch). ADR 0267 left them eager
because, unlike the host modules, they define globals and read each other's: fetch builds on Blob, the encoding
classes, URL and AbortSignal, Blob on TextDecoder, `goccia:jsonl` on TextDecoder, and structuredClone refuses
instances of the prototypes the others make. On darwin-arm64 they took about 560 µs of the host's 1.4 ms set-up per
engine, and each nested `runScript` child pays the same set-up again.

## Decision

- **Six groups, declared with placeholders.** Each prelude keeps a capture prologue in `InstallHostGlobals` and hands
  the rest to `n.lazy.group(build)`, as ADR 0266 does: `url.js` one group (URL, URLSearchParams), `web.js` two
  (DOMException; TextEncoder and TextDecoder), `events.js` one (Event, CustomEvent, ErrorEvent, AbortController,
  AbortSignal), `fetch.js` two (Blob and File; Headers, Response and fetch). Every global a group defines is declared
  with `lazy.property` at its place in the global object's key order, writable and configurable, not enumerable, so
  `Object.keys`, `Reflect.ownKeys` and `for...in` over `globalThis` list what they listed, and a script that deletes,
  defines or assigns one before its first use leaves it as the eager engine would. A build reads only its prologue's
  captures, uses index loops, and writes descriptors with a null prototype, so nothing a script changed or put on
  `Object.prototype` reaches it.
- **Groups reach each other only through `force`.** A value one group needs from another passes as the group itself
  (`shared.urlGroup`, `shared.encodingGroup`) or as a wrapper that always calls `n.lazy.force` (`makeDOMException`,
  `isAbortSignal`). No charged code branches on whether a group is built, so a call counts the same instructions in
  both modes. A build that needs another group forces it inside its own build, which runs inline.
- **Brand checks that every clone makes stay out of the groups.** structuredClone asks of every object it clones
  whether it is a DOMException or a Blob. Both brands are private fields of small classes in the prologues
  (`DOMBrand` in `web.js`, `BlobBrand` in `fetch.js`), stamped on each instance the built constructor makes, as
  `events.js` stamps `EventSlots`. The check reads the stamp, which depends on the value and not on whether the group is
  built, and only a stamped value goes on through `force` (`shared.cloneBlob`). So the first clone of a plain object
  builds no web group.
- **What stays at the install.** EventTarget and the global object as an EventTarget, `reportError`,
  `queueMicrotask` and `onerror` (the host reports uncaught errors through them; their ErrorEvent comes from the
  events group through `force`), `atob`, `btoa` and `structuredClone`. They are small, and every run reaches the
  global object's EventTarget methods.
- **structuredClone's refused prototypes are collected at the install and made into a set on first need.** The install
  still reads the global values, each compiled function's `prototype` and the hidden iterator prototypes the set is made
  of (`shared.collectCloneProtos`, which `host.js` calls on every install), so a script that replaces a global or a
  prelude function's `prototype` later cannot change what is refused. The set's build tests each function's source text,
  the costly part, which no script can change. The set itself is a group forced by the first clone that needs it: an
  object that is none of the kinds structuredClone serializes by its slots (a Map, a Date, an Error, a Blob and the
  others). A deferred global is reached through `n.lazy.whenDefined`, whose callback adds its class's prototype when the
  group's build defines it (URL's, the events', Headers' and the others); a class whose global is an interface-object
  Proxy adds its own prototype from its build (`shared.addCloneProto`: DOMException's, Blob's and File's). A prototype
  added before the set exists waits in a list the set's build takes in.
- **A build and the host's install leave no match in RegExp's legacy statics.** Builds can run regular expressions:
  structuredClone's prototype check, which `n.lazy.whenDefined` runs when a build defines a global, tests a class's
  source text with one, and so does the build of its set. Before this change a deferred build's own match showed in
  `RegExp.$1`, `RegExp.input` and the others after a script's first use of Temporal, and a script started with whatever
  the host's install matched last. `Goccia.LazySetup`'s `Force` now mutes the recording in every realm's record while a
  build runs (`RegExpLegacyMute`, `RegExpLegacyUnmute`; a build of another realm's group runs in that realm), and
  `InstallHost` clears them (`RegExpLegacyReset`). Muting is the same as restoring, since a build runs no script code
  that could read them. Prelude code that runs after the install still records its matches in both modes: the host's
  parse of a JSON5 globals, manifest or config file (YAML and TOML parse natively and record nothing), and calls such as
  `new Headers(...)` and `atob(...)`. That is the rest of issue #2649.
- **Eager mode is unchanged.** With `GOCCIA_LAZY_SETUP=0` (`SetLazySetup(False)`) `InstallHostGlobals` runs every
  build at the end of the install in the order the groups were made. Set-up stays uncharged in both modes: no
  instructions, its time added to the deadline, the memory limit and a host abort held until it ends.

## Consequences

- An engine whose script never names the deferred globals does not build them. Medians of 11 runs of 300 engines each
  in one process, alternating the base commit 0df960ea and this change, µs per engine; the nested child row is the
  p50 of a `runScript({ sandbox: true })` child printing one line, medians of 7 alternating runs:

  | Phase | darwin-arm64 | Linux x86-64 machine | GitHub-hosted ubuntu runner |
  | --- | --- | --- | --- |
  | Engine create | 807 → 805 (−0.2%) | 765 → 754 (−1.4%) | 1561 → 1552 (−0.6%) |
  | Host set-up | 1369 → 912 (−33.4%) | 2763 → 2087 (−24.5%) | 5797 → 4375 (−24.5%) |
  | Hello run | 67 → 63 (−6.0%) | 202 → 183 (−9.4%) | 366 → 327 (−10.7%) |
  | Free | 285 → 226 (−20.7%) | 386 → 299 (−22.5%) | 798 → 633 (−20.7%) |
  | Total | 2526 → 2004 (−20.7%) | 4129 → 3322 (−19.5%) | 8532 → 6886 (−19.3%) |
  | Nested sandbox child p50 | 3976 → 3225 (−18.9%) | 3376 → 2798 (−17.1%) | 6174 → 5010 (−18.9%) |

  GitHub-hosted runners differ in speed from run to run: an earlier run on another runner, before review fixes that
  barely touch start-up, measured totals of 5521 → 4422 µs (−19.9%).

- What still runs at the host's install, on darwin-arm64 (µs per engine): `host.js` 192, `web.js` 78 (atob, btoa,
  structuredClone and the clone-prototype captures), `events.js` 57 (EventTarget and the error reporting),
  `goccia:test`'s captures 55, `timers.js` 48, `fetch.js` 42, `console.js` 41, `modules.js` 26, the host modules'
  capture prologues 82 together, and `url.js` 15: about 635 µs of preludes and about 280 µs of native set-up. A nested
  child pays all of it again.
- What a script sees is unchanged. `lazy-setup-web-first.js`, `lazy-setup-web-fetch-first.js` and
  `lazy-setup-web-indirect.js` (`tests/built-ins/prelude-intrinsics`) make each first use under the tripwire and expect
  no lookup, and the indirect file's first uses of every other group, which come after its first clone, show that the
  clone built none; `tests/built-ins/structuredClone/unsupported.js` and `unsupported-built-first.js` refuse each
  group's objects, made after and before the first clone, and `prototype-replaced-first.js` replaces prelude
  functions' `prototype` before it; `tests/built-ins/RegExp/legacy-statics-first-use.js` holds the legacy statics
  around first uses. A
  `scripts/test-cli-apps.ts` section requires each group's first use to allocate more than with `GOCCIA_LAZY_SETUP=0`
  and heap snapshots to read as the eager engine, so the deferral is real; another makes the first uses in a nested
  `runScript({ sandbox: true })` child and requires the eager engine's output and least instruction limit.
  `scripts/engine/lazy-setup-test.pas` gains six probes (48 in all): listings and attributes before each first use,
  the globals deleted, defined or assigned first, first uses that throw, errors reported first, first uses with
  `Object.prototype` answering every name the web preludes spell, and the legacy statics.
- Instruction counts are equal with deferred set-up on and off. Against the base commit, the wrappers and the brand
  stamps move a few instructions the same way in both modes (least instruction limits of small scripts): a cloned Blob
  47 more, an AbortController abort and a CustomEvent 22 more, an atob error 21 more, a DOMException and a `Response`
  over URLSearchParams 13 more each, a Blob and a File and a `data:` fetch 10 more each, a `reportError` 8 more, a
  structuredClone of an object and a `Response` 5 more each, and a TextEncoder round trip 3 fewer; a hello run, URL
  parsing, `queueMicrotask` and `btoa` are unchanged.
- The smallest `--max-memory` a hello run passes under fell from about 1283 KiB to about 964 KiB on darwin-arm64,
  and with Temporal from about 1649 KiB to about 1339 KiB; with deferred set-up off it is about 1976 KiB (1960 KiB
  before). A first use allocates its group's objects then, with the consequences ADR 0266 lists.
