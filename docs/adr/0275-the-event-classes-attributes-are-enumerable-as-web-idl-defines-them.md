# The attributes of the event classes are enumerable, as Web IDL defines them

**Date:** 2026-12-10
**Area:** `runtime`
**Supersedes in part:** [ADR 0104](0104-whatwg-eventtarget-base.md)'s second deviation: "the accessors this runtime
installs on `Event.prototype` — and `onabort` on `AbortSignal` — are non-enumerable, where WebIDL specifies interface
attributes as enumerable" and "Consistency within the runtime is preferred over matching WebIDL enumerability for one
interface"; ADR 0104's other decisions stand.
**Related:** [#2922](https://github.com/frostney/GocciaScript/issues/2922), [#2942](https://github.com/frostney/GocciaScript/pull/2942),
[Fetch Runtime APIs: Event and EventTarget](../built-ins-fetch.md#eventtarget-event-and-customevent),
[Adding built-in types](../adding-built-in-types.md)

## Context

ADR 0104 gave `Event`, `CustomEvent`, `AbortSignal` and `AbortController` accessors that are not enumerable, and
recorded it as "a second deliberate deviation": the accessors on `Event.prototype`, and `onabort` on `AbortSignal`, "are
non-enumerable, where WebIDL specifies interface attributes as enumerable". It followed "the house convention already set
by" the `aborted` and `reason` accessors that `AbortSignal` already had, and gave one reason: "Consistency within the
runtime is preferred over matching WebIDL enumerability for one interface."

`ErrorEvent` (ADR 0260) followed the same convention. The reason was consistency within the runtime, and it no longer
holds: the attributes of every other web interface here are enumerable, as Web IDL defines them. The accessors of `URL`,
`URLSearchParams`, `TextEncoder`, `TextDecoder` and `DOMException` were made enumerable by their preludes, and those of
`Blob`, `File`, `Headers` and `Response` by the fetch prelude, before
[#2942](https://github.com/frostney/GocciaScript/pull/2942); `Performance`'s are enumerable too. That change made every
operation of these interfaces, and the operations of the event classes, enumerable as well, through one statement of
the rule, `webIDL(C, members, statics)` in `source/engine/prelude/web.js`, which the other preludes reach as
`shared.webIDL`. A walk over the sixteen interfaces (`URL`, `URLSearchParams`, `Response`, `Headers`, `Blob`, `File`,
`TextDecoder`, `TextEncoder`, `DOMException`, `Performance`, `EventTarget`, `Event`, `CustomEvent`, `ErrorEvent`,
`AbortSignal`, `AbortController`) then listed 172 members, 150 of them enumerable. It counts every own string-keyed
key of each prototype and of each interface object except the four that Web IDL and ECMAScript define as not
enumerable: `constructor` on a prototype, and `prototype`, `name` and `length` on an interface object. The 22 that
were not enumerable were all accessors of the event classes, so the exception ADR 0104 made for consistency had become
the only inconsistency.

Web IDL §3.7.6 "Attributes" (`https://webidl.spec.whatwg.org/`, read on 2026-12-10, last modified 2026-12-07) defines
"define the attributes": for each attribute it creates a getter, creates a setter (`undefined` when the attribute is read
only), and defines the property with "the PropertyDescriptor{\[\[Getter]]: getter, \[\[Setter]]: setter,
\[\[Enumerable]]: true, \[\[Configurable]]: configurable}", `configurable` being false for an unforgeable attribute and
true otherwise. "Define the regular attributes" puts them on the interface prototype object, except an unforgeable
attribute, which "define the unforgeable regular attributes" puts on each object that implements the interface, with the
same descriptor. Which attributes the event classes have, and which are read only, is in the DOM Standard (§2.2
Interface Event, §2.4 Interface CustomEvent, §3.1 Interface AbortController, §3.2 Interface AbortSignal, read
2026-12-10) and the HTML Standard ("The ErrorEvent interface", read 2026-12-10): `cancelBubble`, `returnValue` and
`onabort` have a setter, the other 19 do not.

The runtime's accessors for them already matched that, except for `enumerable`: a getter, a setter exactly for those three,
and `configurable: true`.

## Decision

The 22 attributes are enumerable, as Web IDL defines them: `type`, `target`, `srcElement`, `currentTarget`,
`eventPhase`, `bubbles`, `cancelable`, `composed`, `defaultPrevented`, `returnValue`, `cancelBubble` and `timeStamp` on
`Event.prototype`, `detail` on `CustomEvent.prototype`, `message`, `filename`, `lineno`, `colno` and `error` on
`ErrorEvent.prototype`, `aborted`, `reason` and `onabort` on `AbortSignal.prototype`, and `signal` on
`AbortController.prototype`. Only `enumerable` changes: each getter, setter and `configurable` stay as they were. The
prelude names them in the same `webIDL` calls that name the operations. `webIDL` changes the flag and nothing else, so
a prototype's keys keep the order in which its class defines its members: the attributes come first on four of the five
prototypes, and `AbortSignal.prototype`'s keys are `aborted`, `reason`, `throwIfAborted`, `onabort`.

`constructor` and the symbol-keyed members (`Symbol.toStringTag`) stay not enumerable, as Web IDL has them.

This replaces ADR 0104's deviation. The owner decided it on 2026-12-10, when he was told that the 22 were all that kept
the runtime from matching Web IDL here and that the recommendation was to make them enumerable with a decision record:
"Let's make them enumarable then".

`isTrusted` is not one of the 22, and becomes enumerable with them. `[LegacyUnforgeable]` makes it an own property of
each event, which "define the unforgeable regular attributes" also defines as enumerable (and not configurable), and Bun
defines it that way. Node defines it on `Event.prototype`, enumerable and not configurable, not on the event. Issue #2922
names it in its scope for that reason. It stays an own, non-configurable accessor with one getter for every event; only
its `enumerable` flag changes.

## Consequences

Measured with a probe on a build of `main` and on a build with this change, with Node 24.18 and Bun 1.4.5 as references:

- The walk over the sixteen interfaces prints 172 of 172 members enumerable. Bun has all 22 enumerable; Node has all but
  `AbortSignal.prototype.reason` and has no global `ErrorEvent`.
- `Object.keys` of `Event.prototype`, `CustomEvent.prototype`, `ErrorEvent.prototype`, `AbortSignal.prototype` and
  `AbortController.prototype` now lists the attributes with the operations and the phase constants, in the order the
  members are defined: `Event.prototype`'s twelve attributes come before its operations and constants, and
  `AbortSignal.prototype`'s keys are `aborted`, `reason`, `throwIfAborted`, `onabort`. `ErrorEvent.prototype`'s list
  was empty.
- `for...in` over an event, a signal or a controller (`--compat-for-in-loop`) now lists the attributes too, in that
  order, with an event's own `isTrusted` first. Bun and Node list them as well; the order of the names differs between
  the three runtimes.
- An instance has no own property from the 22, so `Object.keys`, `{ ...x }`, `Object.assign({}, x)`,
  `JSON.stringify(x)` and `console.log(x)` of a signal and a controller give what they gave before (`[]`, `{}`, `{}`,
  `{}` and `{}`).
- An event's one own property, `isTrusted`, is enumerable now, so `Object.keys(new Event("x"))` is `["isTrusted"]`,
  a spread and `Object.assign` copy `isTrusted`, `JSON.stringify` gives `{"isTrusted":false}` and `console.log` prints
  `{ isTrusted: false }`, where each gave an empty result. Bun gives the same key for all of them; Node, which keeps
  `isTrusted` on the prototype, gives an empty result for the own-key forms.
- `structuredClone(Event.prototype)` and `structuredClone(AbortSignal.prototype)` now throw a `TypeError` instead of a
  `DataCloneError`: the HTML algorithm reads each own enumerable property in order, these prototypes start with an
  attribute now where they started with an operation, and the getter throws "Illegal invocation" on a receiver that
  is not an event or a signal. `structuredClone(EventTarget.prototype)` is still a `DataCloneError`. Node does the same
  for `AbortSignal.prototype`, whose first key there is the attribute `aborted` (a `TypeError`), and throws a
  `DataCloneError` for `Event.prototype`, whose first key there is the operation `initEvent`. Bun throws a
  `DataCloneError` ("The object can not be cloned.") for both, although both start with an attribute there.
  `structuredClone` of `CustomEvent.prototype` and `AbortController.prototype` changes the same way, and of
  `ErrorEvent.prototype`, which had no enumerable member and cloned as `{}`, throws the `TypeError` too. An event, a
  signal or a controller itself is still a `DataCloneError`.
- The test library's `toEqual` compares own enumerable properties, so an event a script creates no longer equals
  `{}`; it equals `{ isTrusted: false }`, and two such events still equal each other. An event the engine dispatches
  (a signal's `abort`, for one) has `isTrusted` `true`, so it no longer equals an event a script creates, where it
  did.
- A conversion to a Web IDL record reads an event's own enumerable keys, so `new Headers(new Event("x"))` holds
  `["istrusted", "false"]` and `new URLSearchParams(new Event("x"))` is `isTrusted=false`, where both were empty.
