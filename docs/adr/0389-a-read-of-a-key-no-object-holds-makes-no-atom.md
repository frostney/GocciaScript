# A read of a key no object holds makes no atom

**Date:** 2026-12-27
**Area:** `engine`, `property keys`, `memory limit`
**Refines:** [ADR 0202](0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md), which
charges the atoms against the memory limit
**Related:** [#3634](https://github.com/frostney/GocciaScript/issues/3634),
[Value System](../value-system.md), [Core Patterns](../core-patterns.md)

## Context

Every string key an ordinary object holds is an atom: the one permanent string for its text, kept outside the
collected heap, which shapes and caches compare by pointer. Atoms are never freed, and since ADR 0202 they count
against `--max-memory`. A read converted its key with `ToPropKey`, which made the atom whether or not anything held the
key. So a read that found nothing kept its key for the rest of the run: a loop that read 40 different keys of
1,000,000 characters from an empty object stopped with a `RangeError` at the 15th under 32 MiB, whatever the read
(`[[Get]]`, `in`, `hasOwnProperty`, `Reflect.has`, `delete`), and a long run that looks up keys from its input, such
as a cache's misses or a module registry's, grew the atom table without bound.

## Decision

- **A read looks for its key's atom and makes none.** `ToReadKey` (`Goccia.VM`) converts the key as `ToPropKey` does,
  then finds the atom of its text (`FindAtom`, `Goccia.Core`) instead of making it. It serves `[[Get]]` with a computed
  key, so an optional chain and destructuring with one too, `in`, `[[GetOwnProperty]]` (`hasOwnProperty`,
  `Object.hasOwn`, `propertyIsEnumerable`, `Object.getOwnPropertyDescriptor`, `Reflect.getOwnPropertyDescriptor`),
  `Reflect.get` and `Reflect.has`, `delete` and `Reflect.deleteProperty`, a `super[key]` read, the handle API's
  property tests, and the compiled code's keyed get and `in`.
- **A text with no atom is held nowhere, unless something reads keys by their text.** No ordinary object can hold
  it, so the read answers that the property is missing (`undefined`, `false`, no descriptor, a delete that succeeds)
  when `KeyHeldNowhere` finds that nothing it asks could see the text: the text is no array index, since an element of
  an array, a string, an arguments object or a typed array is held without its key's atom; and no object the read
  asks, the object itself and, through the prototype chain, its prototypes, is a proxy, whose traps get the key, or a
  module namespace, whose deferred kind evaluates on a read of any name. Otherwise the key is made into an atom as
  before. A typed array's other canonical numeric keys, such as `"1.5"`, are missing on it with or without an atom.
- **Nothing remembers a miss.** The next read looks for the atom again, so a key some object gets later is found.
- **`opToPropKey` keeps the string.** Its register holds the key's atom, or the string itself when its text has no
  atom; every instruction that uses the value converts it again, so the format of bytecode does not change.
- **Writes and definitions make the atom,** as the key is then held.

## Consequences

- A read of a key no object holds leaves the heap as it found it: the loop above reads all 40 keys, interpreted and
  compiled, and so does `import.meta.resolve`, whose module registry is read by key.
- Reads whose key has an atom take the same path as before. A text with no atom is looked up in the atom table at
  each read, where the first read used to make the atom and later ones found it in the string: reading the same few
  such keys over and over costs more than on `main`, reading a new one each time costs less.
- The rule rests on every key of an ordinary object being an atom. An object kind that sees keys by their text, as a
  proxy does, has to join `KeyHeldNowhere`.
- An index text, and every key read through a proxy or a module namespace, is still made into an atom by a read, as a
  read with the number itself can be (`IntAtom`, when the object has index keys in its shape). Collecting atoms that
  no object holds would be a larger change and needs its own decision.
