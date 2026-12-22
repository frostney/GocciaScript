# structuredClone refuses a native object by the internal key that brands it

**Date:** 2026-12-22
**Area:** `engine`, `runtime`
**Refines:** [ADR 0270](0270-structured-clone-recognizes-a-prelude-class-instance-by-its-private-fields.md), whose
mark covered only the private names of a prelude that defines built-ins.
**Related:** [Adding built-in types: structuredClone and heap snapshots](../adding-built-in-types.md#step-3-structuredclone-and-heap-snapshots),
[#2918](https://github.com/frostney/GocciaScript/issues/2918)

## Context

A `ShadowRealm`, the FFI's objects (a library handle, a pointer, a type descriptor, an aggregate view, a callback handle
and a varargs marker) and module sources are made by native code as ordinary objects (`okPlain`). Their state, or a mark
of it, is a property under an internal key, a key atom made with `kfInternal` that no source text can name. ADR 0270
marks only the private names a `pkBuiltins` prelude makes, so `plainCloneable` took these objects for ordinary ones and
`structuredClone(new ShadowRealm())` returned `{}` (#2918). The HTML Standard's StructuredSerializeInternal throws for a
value with an internal slot other than [[Prototype]], [[Extensible]] or [[PrivateElements]], and for a platform object
that is not serializable.

Internal keys are not all brands. `%hostSuggestion`, `%errorName` and `%errorMessage` sit on errors, which clone as
errors; `%revocableProxy` and `fieldinit` sit on functions and `asyncGeneratorQueue` on async generator objects, which
are refused by their kind; the `using` helpers sit on the global object; and the FFI's `%ffiPointerLibrary`,
`%ffiBuffer`, `%ffiOffset`, `%ffiRoot` and `%ffiVarArgsValues` sit only beside a brand key.

## Decision

**The key that brands a native object kind is made with `kfInternal or kfBuiltinSlot`**, and `HasBuiltinSlot` finds it
as it finds a prelude's marked private name, so `plainCloneable` refuses the object whatever its prototype is now. The
brand keys are `%shadowRealm`, `%ffiLibrary`, `%ffiPointer`, `%ffiType`, `%ffiAggregate`, `%ffiCallback`,
`%ffiVarArgs` and `%moduleSource`; the host's own module source carries `%moduleSource` too. Every other internal key
keeps `kfInternal` alone.

**A brand key never reaches script code.** The engine reads one only on the object itself (`ShapeLookup`,
`GetOwnSlot`), never with a lookup that walks the prototype chain: a `Proxy` there would receive the key in its `get`
trap, and a script holding it could add the brand to any object or delete it from a real one. The module source's
`Symbol.toStringTag` getter read its mark that way; it now reads the object's own, as the Source Phase Imports
proposal's getter asks (HostGetModuleSourceModuleRecord of the object itself).

Two other ways were weighed:

- **Every internal key refuses the clone.** An error carrying `%hostSuggestion` would then throw, where it clones as an
  error.
- **An object kind of its own for each type.** Every place that treats an `okPlain` object as an ordinary object would
  have to learn the new kinds, for eight types whose only difference here is the clone.

## Consequences

- A `ShadowRealm`, each FFI object and each module source throws a `DataCloneError`, also with its prototype changed
  and as an instance of a script class that extends `ShadowRealm`. An ordinary object that only inherits from one, or
  from its prototype, is copied as a plain object.
- An object that only inherits from a module source is no longer tagged `ModuleSource`.
- Unlike ADR 0270's prelude classes, a native type is not covered without a step: its author makes its brand key with
  the flag, as `docs/adding-built-in-types.md` asks. A native type whose brand key lacks the flag clones as a plain
  object, as these did before.
- Nothing is added per instance or to a hot path: the flag is on the key atom, and the clone already scanned each
  object's keys. The host's module source gains its mark, one hidden key, once per realm when it is first made.
