# structuredClone recognizes an instance of a prelude class by its private fields

**Date:** 2026-12-09
**Area:** `engine`, `runtime`
**Related:** [Adding built-in types: structuredClone and heap snapshots](../adding-built-in-types.md#step-3-structuredclone-and-heap-snapshots),
[ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md)

## Context

`structuredClone` (`source/engine/prelude/web.js`) has to tell a real instance of a built-in written in a prelude
(`URL`, `Headers`, `Event`, `WeakMap`, the Temporal and Intl classes, the iterator helpers and others) from an
ordinary object. To the engine such an instance is an ordinary object (`okPlain`): its internal slots are private
fields of the prelude's class, so the kind check in `plainCloneable` does not see it.

Until this decision the clone collected, at start-up, the `prototype` of every global constructor whose source reads
as native code, and added `DOMException`, `Blob`, `File`, the iterator and generator prototypes and
`Iterator.prototype`. It refused any object with one of those prototypes on its prototype chain.

The HTML Standard's StructuredSerializeInternal decides by what the value is, not by what it inherits from:

> Otherwise, if value is a platform object, then throw a "DataCloneError" DOMException.
>
> Otherwise, if value has any internal slot other than [[Prototype]], [[Extensible]], or [[PrivateElements]], then
> throw a "DataCloneError" DOMException.
>
> Otherwise: Set serialized to { [[Type]]: "Object", [[Properties]]: a new empty List }. Set deep to true.

So the prototype rule was wrong in both directions ([#2902](https://github.com/frostney/GocciaScript/issues/2902)):

- `structuredClone(Object.create(URL.prototype))` threw, where the standard copies the object as `{}`.
- A real `URL` whose prototype a script had set to `null` or to `Object.prototype` was copied as `{}`, where the
  standard throws.
- A real instance whose prototype no global holds was copied as `{}`: the object `Intl.Segmenter.prototype.segment`
  returns.

Whatever replaces the rule has to hold six things:

1. A script can neither put the mark on an object of its own nor take it off a real instance.
2. An instance of a script class that extends a prelude class (`class U extends URL {}`) is a real instance.
3. A real instance whose prototype a script changed is still a real instance.
4. Constructing an instance costs no measurable time and no memory.
5. A class added to a prelude later is covered without a step its author has to remember.
6. A class that a deferred build defines after start-up (ADR 0266) is covered.

## Decision

**The engine marks every private name that prelude code makes, and an object that holds one is an instance of a
built-in.** `XPrivateKeyAt` in `Goccia.VM` is the one place a private name of a prelude's class is made. It now makes
the key atom with `kfPrivate or kfBuiltinSlot`. `HasBuiltinSlot` in `Goccia.Core` scans an object's keys for that
flag, and `plainCloneable` refuses an object that has one. The clone no longer reads the prototype chain: the
prototype set, its scan at start-up, `shared.collectCloneProtos` and the `isBytecode` native that only the scan used
are removed.

How it holds the six:

1. A private name can be reached only from the source text of its class body, and prelude source is never a script's.
   A private element cannot be deleted, and `Object.freeze`, `Object.seal`, `Object.preventExtensions` and
   `Object.setPrototypeOf` leave it in place. An object gets one only when prelude code adds it, and from then on the
   class's own methods accept the object as an instance too, so the clone and the class agree.
2. The base class's field initializers run on the derived class's instance.
3. The check does not read the prototype.
4. Nothing is stored per instance: the flag is on the key atom, which is made once for each evaluation of a class.
   Constructing 200,000 `URL`, `Headers` and `TextEncoder` objects took the same time as before within the spread of
   the runs, and the heap they held was the same to the byte.
5. A prelude class that keeps its internal slots in private fields, which the checklist in
   [Adding built-in types](../adding-built-in-types.md#checklist) already asks for, is covered with no step.
6. A deferred build compiles prelude code, so its classes' private names are marked the same way.

Two objects kept their state outside private fields, so the mark would have missed them. Both now keep it in a
private field: `performance` (it was in a `WeakSet` in `host.js`) and the `URLSearchParams` iterators (it was in a
`WeakMap` in `url.js`).

The clone pays one pass over the keys of each object it copies, which the copy walks anyway. Cloning a list of 50,000
small objects, a tree of 200,000 nodes and an object with 500,000 keys took the same time as before within the spread
of the runs.

Four other ways were weighed:

- **Keep the prototype set.** It fails 3 and the issue's own cases, and it covers only classes that a global reaches
  or that are listed by hand.
- **A check per class through its own private name**, each class adding its check to a list the clone runs. It fails
  5: a class whose author forgets to add the check clones as a plain object, and no test notices unless one is
  written for that class.
- **A mark the engine sets when a prelude class constructs an object.** Most prelude instances are not made by their
  class's constructor. They are made with `Object.create` and then given their fields by a separate class whose base
  returns the object, so the moment to mark is when prelude code adds a field, which is this decision.
- **A registry of instances**, a `WeakSet` that every constructor adds to. It fails 4 (an insertion per construction)
  and 5 (every constructor has to add).

## Consequences

- An ordinary object that only inherits from a built-in's prototype, at any depth, is cloned as its own enumerable
  properties, and the copy's prototype is `Object.prototype`.
- A real instance still throws a `DataCloneError`, whatever its prototype is now, and so does an instance of a script
  class that extends the built-in. `DOMException`, `Blob` and `File` are still cloned as themselves: their branches
  come before this check.
- The object `Intl.Segmenter.prototype.segment` returns now throws, where it was copied as `{}`.
- An instance of a script class that extends `Iterator` is now cloned as its own properties: the `Iterator`
  constructor makes an ordinary object with no internal slot.
- A new prelude built-in has to keep its internal slots in private fields. One that keeps them in a `WeakMap` or a
  closure is cloned as a plain object, and no general test can find such a class, because the test would have to
  construct every built-in. [Adding built-in types](../adding-built-in-types.md#step-3-structuredclone-and-heap-snapshots)
  says so.
- A script's own private fields are not marked, so an instance of a script class is cloned as before.
