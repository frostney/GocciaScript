# A host's native stack reserve is capped, and lasts as long as its engine

**Date:** 2026-12-25
**Area:** `engine`, `embedding`
**Related:** [ADR 0182](0182-linux-thread-stack-bounds-come-from-pthread-getattr-np.md),
[ADR 0276](0276-compiled-code-keeps-a-runs-limits.md),
[Call Stack Depth Limit](../embedding.md#call-stack-depth-limit)

## Context

A script may use the native stack of its thread down to a margin of up to 512 KiB before its calls throw a `RangeError`. That
margin is sized for the engine's own built-ins. A script can catch the error and call a native of the host's from there,
with about 600 KiB of a larger stack left. A native that recurses on its own, such as one that walks a nested document, can
need more than that and then ends the process. The host cannot prevent it: `MaxFrames` counts frames, and how much of the
stack a frame takes depends on how the call was made.

## Decision

**A host sets `Engine.NativeStackReserve`, the bytes of the stack that stay free besides the engine's margin.** It raises
the stack guard itself, so everything that stands on the guard moves with it: the refusal of a built-in's call, the floor
for entering the interpreter again, the floor compiled code stops nesting at, and the parser's nesting check.

- **At most half the thread's stack, and always 2 MiB left.** A reserve that took the whole stack would leave no room to
  set the host up, and every script would fail with an error that names nothing the host set. So a reserve is cut to fit
  instead of refused, and a stack of 2 MiB or less keeps none. The property reads back as it was set.
- **It belongs to the engine, not to the thread.** It is in force as soon as it is set, survives a rebuild of the engine,
  and ends with it. An engine made from a template starts without one: the template was made on another thread, whose
  stack says nothing about this one's.
- **The default is 0,** which changes nothing for a host whose natives do not recurse.

## Alternatives

- **A larger margin for everyone.** It would take stack from scripts on hosts without such natives, and no single size
  fits all of them.
- **Each native checks how much stack is left.** That needs a change in every recursive native, and it would refuse work
  the native can do whenever the script did not recurse first.

## Consequences

- A native can still overflow the stack if it needs more than the reserve. Its own depth limit has to fit it.
- A script on such a host recurses less deeply through built-ins and compiled calls.
- Where the thread's stack bounds are unknown, as on WebAssembly, the property has no effect.
