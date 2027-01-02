# An object whose shape transition has no room under the memory limit gets a dictionary shape

**Date:** 2027-01-02
**Area:** `runtime`, `memory`
**Issues:** [#4161](https://github.com/frostney/GocciaScript/issues/4161)
**Related:** refines [ADR 0449](0449-a-wide-object-s-tables-are-reserved-before-a-property-is-added-and-a-job.md)

## Context

A shape lists the shapes that one more property leads to, its transitions, so that the next object with the same
property finds the same shape. A list and a hash hold them, and both double when they are full.

[ADR 0449](0449-a-wide-object-s-tables-are-reserved-before-a-property-is-added-and-a-job.md) reserves what a property
makes grow for an object of 64 properties or more, and says that below it only a small cell grows. That leaves out the
transitions of the shape it starts from: when many small objects each start with a name of their own, the shape of the
empty object gets a transition for each. The first growth of 64 KiB or more comes at 4,094 transitions. With 32,768 of
them, the list and the hash took the heap 778 KB past a limit of 17 to 19 MB, and with more of them further.

Most places that add a property to a small object cannot report a failure, and ADR 0449 leaves them as they are.

## Decision

**A shape records a further transition only while the larger list and hash fit under the limit. While they do not, the
object gets a dictionary shape**, as an object of 64 properties has: one of its own, which a major collection frees once
the object is gone. The object is otherwise the same, and no script can tell.

A transition is only how the next object finds the shape again, so nothing but speed is lost without it. The next
object that needs one asks again, and once there is room transitions are recorded as before.

The check is asked once a shape has 2,048 transitions. Below that, no growth is as large as what the nursery's bound
lets through.

**The engine never keeps such a shape for a later object.** It keeps the shapes of regular expressions, of matches and
of `arguments` objects, and makes them again at the next use when they came out as dictionaries.

**Considered: an ordinary shape without a transition.** An ordinary shape lives as long as its prototype, so near the
limit every object would have left one behind for as long as the engine runs.

**Considered: refusing the property with a `RangeError`.** It would need the checked way of ADR 0449 in every place that
adds a property, the engine's own set-up too, for a table that the script did not ask for.

**Considered: a major collection as soon as there is no room.** Where the limit is really used up, every object would
start one.

## Consequences

- A script that makes many objects with names of their own stays within the limit, and gets its `RangeError` from the
  next allocation that does not fit.
- What the next major collection would free still counts as used, so objects can get dictionaries before the limit is
  really used up.
- Near the limit such a script is slow: each dictionary is freed only by a major collection, and with a few KB of room
  there is one every few dozen objects. Objects made then keep their dictionaries, which the inline caches serve less
  well.
- Recording a transition costs about 50 instructions more once the shape has 2,048. Following one costs the same as before.
- Code that keeps a shape to give it to a later object has to check that it is no dictionary.
