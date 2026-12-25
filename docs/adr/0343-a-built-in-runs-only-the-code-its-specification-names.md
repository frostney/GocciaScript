# A built-in reaches a prelude through the prelude's own handle and runs only the code its specification names

**Date:** 2026-12-25
**Area:** `engine`, `web`, `temporal`
**Related:** [#2940](https://github.com/frostney/GocciaScript/issues/2940),
[#3413](https://github.com/frostney/GocciaScript/issues/3413),
[ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md),
[ADR 0297](0297-structured-clone-refuses-a-native-object-by-its-branding-internal-key.md),
[ADR 0331](0331-printing-a-value-runs-none-of-its-code.md),
[Built-ins: Global Constants, Functions, and Error Constructors](../built-ins.md#global-constants-functions-and-error-constructors),
[Temporal.Instant](../built-ins-temporal.md#temporalinstant)

## Context

Two built-ins ran script code their specifications do not name. `structuredClone` built the message of the
`DataCloneError` it throws for a function from the function's `name`, read with `Get` and converted with a template
literal, so a `name` getter, the `get` trap of a `Proxy` that can be called, or the `toString` of an object stored there
ran, and what it threw replaced the `DataCloneError`; a revoked `Proxy` of a function, or a `name` that is a Symbol,
gave a `TypeError`. The HTML Standard's StructuredSerializeInternal refuses a callable value without reading anything
of it. The same clone read an error's `stack` with `Get` too, where the standard serializes "an implementation-defined
string that represents value.[[Stack]]".

`Date.prototype.toTemporalInstant`, a native function, read `Temporal`, `Temporal.Instant` and
`fromEpochMilliseconds` from the global object on every call, so a script that replaced or deleted any of them changed
the result or made the method throw. The Temporal proposal (§14.9.1) makes the instant with CreateTemporalInstant
(§8.5.2), which reads nothing a script can change. Temporal is a JavaScript prelude built on its first use
(ADR 0266), so the method cannot capture its function when the engine starts without building Temporal for every
script.

## Decision

- **A built-in runs only the code its specification names.** What it needs beyond that, such as the text of an error
  message, it learns without calling a getter, a `Proxy` trap or a conversion. `structuredClone` names a refused
  function only by an own `name` that is a data property holding a string, a `Proxy`'s from its innermost target
  (the host's `inspectTarget`, as `console.js` reads a name, ADR 0331), and says `function could not be cloned.`
  otherwise. It copies an error's and a `DOMException`'s stack from its own `stack` data property when that holds a
  string, gives the empty string otherwise, what `Error.prototype`'s `stack` getter gives an error with no own stack,
  and calls no getter a script put there. Where the specification names a read, such as the `Get` of an error's `name` or the getters of
  an object's own enumerable properties, the read stays.
- **A native function reaches a prelude through the handle the prelude returned to the engine, never through the
  global object.** The handle is an object no script reaches; the function it holds uses what the prelude captured.
  The Temporal prelude's handle (`Goccia.Temporal`'s `TemporalInternals`, which Intl already reads) holds
  `instantOfDate`, which runs Temporal's build when nothing has yet and returns CreateTemporalInstant of the date's
  time value; `toTemporalInstant` calls it. A script that never calls it builds no Temporal for it. A native function
  that needs an intrinsic the engine holds for the realm, such as the sandbox `fs` module's `ArrayBuffer.prototype`
  (`RealmArrayBufferProto`), takes it from there.

Not chosen:

- **Capturing `Temporal.Instant.fromEpochMilliseconds` when the engine starts.** It would build Temporal for every
  script, which deferred set-up exists to avoid.
- **Node's reads.** Node 24.18 calls an error's `message` getter, reads `name` twice and converts it, calls the `stack`
  getter, and refuses a detached buffer in the `transfer` list before the value is serialized. The HTML Standard's
  steps decide where the two differ.

## Consequences

- `structuredClone` of a function, a `Proxy` of one included, is a `DataCloneError` whatever its `name` holds, and runs
  no code; the message reads `function could not be cloned.` where it read a name a getter or a trap returned.
- An error whose `stack` is an accessor, or is missing or not a string, clones with the empty string as its stack.
- `toTemporalInstant` returns the realm's own `Temporal.Instant` whatever a script did to `Temporal`, and a deleted
  `Temporal` global stays deleted when the method builds Temporal.
- `tests/built-ins/structuredClone/unsupported.js` counts the code each refused value runs (none) at the top, in an
  object, an array, a `Map` and a `Set`, and in the `transfer` list; `tests/built-ins/Date/prototype/` and
  `tests/built-ins/ShadowRealm/toTemporalInstant.js` hold the Temporal cases.
