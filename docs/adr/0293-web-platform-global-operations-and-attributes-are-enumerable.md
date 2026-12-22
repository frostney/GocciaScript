# Web platform global operations and attributes are enumerable

**Date:** 2026-12-22
**Area:** `engine`, `runtime`
**Refines:** [ADR 0269](0269-the-web-platform-is-set-up-on-its-first-use.md)'s statement that every lazily declared
web platform global is "writable and configurable, not enumerable": `fetch` is a Web IDL operation of the global scope
and its placeholder and resolved property are enumerable (`pfWritable or pfEnumerable or pfConfigurable`, `7`); the
deferred interface objects stay not enumerable (`5`). Also refines
[ADR 0282](0282-global-object-fires-promise-rejection-events.md)'s note that `Object.keys(globalThis)` is unchanged by
`onunhandledrejection` and `onrejectionhandled`. ADR 0269's and ADR 0282's other decisions stand.
**Related:** [#2944](https://github.com/frostney/GocciaScript/issues/2944),
[ADR 0260](0260-global-object-is-an-eventtarget-and-reports-exceptions.md),
[ADR 0275](0275-the-event-classes-attributes-are-enumerable-as-web-idl-defines-them.md),
[ADR 0282](0282-global-object-fires-promise-rejection-events.md),
[Adding built-in types](../adding-built-in-types.md)

## Context

Web IDL defines how a `[Global]` interface's members and references are installed on a realm's global object
(`https://webidl.spec.whatwg.org/`, read 2026-12-22):

- **§3.8 Platform objects implementing interfaces:** for an interface declared with `[Global]`, the runtime runs
  "define the regular operations" and "define the regular attributes" directly on the global object.
- **§3.7.7 Operations ("define the operations"):** each regular operation is defined with
  `PropertyDescriptor{[[Value]]: method, [[Writable]]: true, [[Enumerable]]: true, [[Configurable]]: true}`.
- **§3.7.6 Attributes ("define the attributes"):** each regular attribute is defined with
  `PropertyDescriptor{[[Getter]]: getter, [[Setter]]: setter, [[Enumerable]]: true, [[Configurable]]: true}`.
- **§3.8 Platform objects implementing interfaces ("define the global property references"):** interface objects
  (§3.7) and namespace objects (§3.13) are defined on the global object through
  `DefineMethodProperty(target, id, object, false)`, which makes them writable, configurable and **not** enumerable.

The HTML Living Standard (`https://html.spec.whatwg.org/multipage/webappapis.html` §8.2 `WindowOrWorkerGlobalScope`;
§8.1.8.2 `GlobalEventHandlers`, `WindowEventHandlers`; and `https://html.spec.whatwg.org/multipage/workers.html`
`WorkerGlobalScope`, read 2026-12-22), the Fetch Living Standard (`https://fetch.spec.whatwg.org/`, read 2026-12-22),
and High Resolution Time (`https://w3c.github.io/hr-time/`, read 2026-12-22) place the following operations and
attributes on the global scope:

- Operations (`WindowOrWorkerGlobalScope`): `atob`, `btoa`, `structuredClone`, `queueMicrotask`, `reportError`,
  `fetch`, and the timers `setTimeout`, `setInterval`, `clearTimeout`, `clearInterval`.
- Attributes: `performance` (`WindowOrWorkerGlobalScope`); `onerror` (`GlobalEventHandlers`), `onunhandledrejection`
  and `onrejectionhandled` (`WindowEventHandlers`) on `Window`, and all three on `WorkerGlobalScope` on workers.

By contrast, `console` is a Web IDL namespace (`https://console.spec.whatwg.org/`, read 2026-12-22), `URL`,
`URLSearchParams`, `TextEncoder`, `TextDecoder`, `DOMException`, `EventTarget`, `Event`, `CustomEvent`, `ErrorEvent`,
`PromiseRejectionEvent`, `AbortController`, `AbortSignal`, `Blob`, `File`, `Headers`, `Response` and `Performance` are
Web IDL interface objects, and `Object`, `Array`, `parseInt`, `globalThis`, `Infinity` and the rest are ECMA-262 /
ECMA-402 globals. All of those are defined non-enumerable.

Previously, GocciaScript defined every global property non-enumerable (`DefineHidden` / `DefineNative` in Pascal,
`hidden` in the preludes, `enumerable: false` in `handlerAttribute`, and `5` in `lazy.property`), so
`Object.keys(globalThis)` was empty and `for...in` over `globalThis` omitted all web platform global operations and
attributes.

## Decision

Every web platform operation and attribute defined on the global scope is an enumerable own property of `globalThis`
in every host that provides it, both eagerly and through deferred set-up placeholders:

- **Eager prelude operations** (`atob`, `btoa`, `structuredClone` in `web.js`; `reportError`, `queueMicrotask` in
  `events.js`; `setTimeout`, `setInterval`, `clearTimeout`, `clearInterval` in `timers.js`): defined with a shared
  helper `webGlobal(o, k, v)` in `source/engine/prelude/web.js` (exposed as `shared.webGlobal`), which installs
  `{ writable: true, enumerable: true, configurable: true }`.
- **Global event handler attributes** (`onerror`, `onunhandledrejection`, `onrejectionhandled` in `events.js`):
  `handlerAttribute` defines each own accessor with `{ enumerable: true, configurable: true }`.
- **Deferred global operation** (`fetch` in `fetch.js`): declared with `lazy.property(fetchGroup, G, 'fetch', 7)`
  (`pfWritable or pfEnumerable or pfConfigurable`). Both the placeholder before first use and the resolved property
  after `lazy.resolve` carry `enumerable: true`.
- **Core engine web globals** (`performance` in `Goccia.Builtins.pas` and `queueMicrotask` in `Goccia.Promise.pas`):
  defined with `pfDefault` (`pfWritable or pfEnumerable or pfConfigurable`) so hosts that do not run the full CLI
  prelude set (the standalone `goccia` engine, `ShadowRealm`, embedders) expose them with the same attributes, and
  `host.js` preserves `performance`'s descriptor attributes when wrapping it in `Performance`.

Out of scope here: `performance` remains a writable, configurable data property rather than an accessor; ECMAScript
globals, Web IDL interface objects, `console`, and GocciaScript host/test globals (`Goccia`, `PermissionDenied`,
`print`, test runner helpers) remain non-enumerable.

## Consequences

- `Object.keys(globalThis)` now lists the web platform global operations and attributes provided by the active host:
  10 properties in `GocciaRunner` (`performance`, `queueMicrotask`, `atob`, `btoa`, `structuredClone`, `onerror`,
  `onunhandledrejection`, `onrejectionhandled`, `reportError`, `fetch`), 14 in `GocciaTestRunner` (adding the four
  timers), 2 in `GocciaScriptLoaderBare` (`atob`, `btoa`), and 2 in the standalone engine and `ShadowRealm`
  (`performance`, `queueMicrotask`).
- `for...in` over `globalThis` (`--compat-for-in-loop`) enumerates those own properties followed by the inherited
  enumerable operations from `EventTarget.prototype` (`addEventListener`, `removeEventListener`, `dispatchEvent`).
- `Object.keys(globalThis)` and `for...in` over `globalThis` include `fetch` without materializing the deferred
  `fetchGroup`; operations that read property values (`Object.entries(globalThis)`, `{ ...globalThis }`,
  `Object.assign({}, globalThis)`) materialize `fetchGroup` through the placeholder getter as before, with identical
  output and instruction count in deferred and eager set-up modes.
- Scripts that relied on `Object.keys(globalThis)` being empty now see the host's web platform operations and
  attributes, matching browsers, Node and Bun.
