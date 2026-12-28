# The set-up grows each built-in's shape in place

**Date:** 2026-12-28
**Area:** `engine`, `memory`
**Issue:** [#2751](https://github.com/frostney/GocciaScript/issues/2751)
**Related:** refines [ADR 0202](0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md); [ADR 0208](0208-cached-add-transitions-check-extensibility.md), [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md), [ADR 0274](0274-engine-clone-from-a-verified-image.md)

## Context

An object's shape names its keys. Adding a property moves the object to a child
shape, and the shape it leaves stays for its prototype's life, so that the next
object built the same way takes the same path. ADR 0202 charges shapes against
the memory limit.

The engine's set-up builds many objects with many properties, one property at a
time: `Math`, `Date.prototype`, the object of functions the web platform's
prelude shares. No second object follows any of those paths. An engine with the
default settings charged 1,060,895 bytes before its script ran, and 423,610 of
them (40%) were 1,437 shapes that no object had. No test held the charge, so it
could only be noticed by measuring it.

## Decision

**While the engine sets up, an object that has four properties takes a shape of
its own with the next one.** That shape is a dictionary: later adds extend it in
place. When the set-up ends (`ShapesOwnEnd`), each such shape becomes an
ordinary one, or stays a dictionary past 64 properties, as for every object. The
set-up is an engine's intrinsics and host globals, an engine image's capture, a
new realm's intrinsics, and each deferred build. A new realm's host globals make
no object of that size.

**A test states a bound for the charge.** `scripts/engine/start-up-charge-test.pas`
runs in CI on Linux, macOS and Windows, 32-bit Windows included, for engines
built and cloned.

**Considered:**

- *Freeing the unused shapes when the set-up ends.* It makes them all first, and
  must then find every cache and native that may still name one.
- *Leaving these objects dictionaries.* The optimizing tier does not compile a
  read through a dictionary, so method calls on built-ins would get slower.
- *Another number than four.* With two or three, small objects of the same
  layout no longer share a shape, and the charge grows by 9%. With one, making
  an engine image faults. With five, six and eight it grows by 4%, 5% and 8%.

## Measurements

Bytes charged after `PrepareHost` and one major collection. An engine cloned
from an image charges what a built one does, and the 64-bit platforms charge the
same.

| Engine | Before | After | After, 32-bit |
| --- | ---: | ---: | ---: |
| Default settings | 1,060,895 | 732,277 | 605,265 |
| `GocciaRunner`'s settings | 1,053,283 | 724,665 | 598,309 |
| Bare | 756,166 | 492,497 | 397,957 |
| Nothing deferred (`GOCCIA_LAZY_SETUP=0`) | 2,238,818 | 1,445,986 | 1,213,286 |

A new realm (`new ShadowRealm()`) adds 652,548 bytes instead of 1,048,618.

Of the default engine's bytes, before and after:

| Part | Before | After |
| --- | ---: | ---: |
| Shapes no object has, with children | 423,610 | 82,518 |
| Shapes no object has, without | 27,348 | 25,768 |
| Shapes of objects, and prototypes' first shapes | 62,789 | 76,843 |
| Atoms and other permanent cells | 175,724 | 175,724 |
| Cells in old space | 371,424 | 371,424 |

Instructions on Linux x86-64, counted by callgrind:

- A program that makes one engine: 19.16 million before and 18.16 million after
  (−5.2%); with nothing deferred, 38.10 and 35.43 million (−7.0%); one that
  also makes a second realm, 37.43 and 34.93 million (−6.7%).
- 21 scripts that call built-ins, each with the JIT on and off: each takes
  fewer, by about what the start saves. One script's count varies by up to 2%
  between runs, because string hashes have a seed per process; it was run eight
  times on each side and compared by the median.

## Consequences

- The start-up charge is about a third smaller, for each engine of a process and
  each realm.
- The set-up fits under a smaller limit: in the engine's own binary from about
  0.39 MB, not 0.62 MB. A script that such a limit refused before it started may
  now run.
- A cache filled during the set-up through a built-in that still grows notes the
  shape's version, as for any dictionary. The optimizing tier does not use such
  an entry; the interpreter and the baseline tier do.
- A native that keeps a shape it made during the set-up, for objects it makes
  later, may do so up to four properties. Past that the shape belongs to the
  first object.
- A change that adds a built-in every engine sets up may have to raise the
  test's bound, and then says so.
