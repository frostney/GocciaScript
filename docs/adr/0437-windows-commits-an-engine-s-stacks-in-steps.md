# Windows commits an engine's stacks in steps, where the engine checks their bounds

**Date:** 2026-12-30
**Area:** `engine`, `library`, `windows`
**Related:** [#4020](https://github.com/frostney/GocciaScript/issues/4020), [#4022](https://github.com/frostney/GocciaScript/issues/4022),
[ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md)

## Context

An engine takes three stacks for the deepest script it allows: 32.5 MiB for the registers, 32 MiB for the temp roots
and 12 MiB for the call frames. Linux and macOS supply a page when it is first touched, so an engine that does little uses
little. Windows counts a page as used once it is committed, touched or not, and the engine committed the three stacks
as it was made. A program with many live engines used far more memory than its scripts did.

Every check of a register or frame bound compares with one variable, `StackLimit` or `FrameLimit`, before the engine
writes.

## Decision

**On Windows the engine reserves the addresses of the three stacks and commits the next step where it checks a bound.**
`GOCCIA_COMMIT_STEPS` turns it on.

- `StackLimit` and `FrameLimit` say how far a stack can be used. The bound for a script stays what it was: `StackBound`
  (`STACK_MAX`) and `FrameLimitBase`. A check that finds a limit reached takes its slow path as before; that path now
  commits the next step (131,072 registers or 4,096 frames), and only at the bound says that the stack is full. Where
  there is room, the check is the same comparison as elsewhere.
- 65,536 registers past the checked ones are always committed (`STACK_SPARE`), as native code and a frame's fill write a
  few without a check of their own. So a new engine has one step of 131,072 registers, and its `StackLimit` is 65,536.
  The last step ends at `STACK_CAP`, with the spare registers inside it.
- `FastLoop` itself compares and never commits (`StackShort`, `FramesShort`). Where there is no room yet it leaves the
  instruction to `Execute`, as at the true bound, or a helper outside the loop goes on to `PushBytecodeFrame`: their
  checks commit. A call that commits inside the loop made the compiler assign the registers of the whole loop anew, and
  calls and generators got slower in some builds.
- `PushRoot` had no check. On Windows it has one now, against a number that lies in front of the stack itself: reading
  another thread variable is a function call there. The temp roots double from 32,768 places, that number's included.
  `PushRoot` keeps one more place free for `PushSpareRoot`, which `FastLoop` uses without a check.
- A deferred built-in's build and a new realm cannot stop halfway: `ReserveSetupStacks` makes room for them before they
  start. They take at most about 400 registers, 5 frames and 20 temp roots, so it rarely commits anything.
- Nothing moves and nothing is given back before the engine ends, so a pointer into a stack stays valid.
- When Windows refuses a step, the engine raises `EOutOfMemory`, as for any other memory it does not get.

Alternatives considered:

- **Commit a page when it is touched**, with an exception handler or guard pages. A library must not take exceptions
  that belong to its program.
- **Smaller stacks on Windows.** Scripts that recurse deeply would fail there and nowhere else.
- **Stacks that move as they grow.** The engine and its compiled code hold pointers into them.

## Consequences

- With 16 live engines, each keeps 17.8 MiB committed on 64-bit Windows instead of 93.2 MiB, and 16.6 instead of
  90.5 MiB on 32 bits. The largest part left is the nursery, 8 MiB, which any script fills.
- Calls, constructions, generators and built-ins take the same time as before, averaged over four placements of the
  code. A single build can differ by several percent either way.
- A 32-bit process still holds 21 engines, because the addresses stay reserved.
- A write past the top of the register stack needs `StackOver` first, or has to stay within `STACK_SPARE`. Without
  either it faults on Windows at the end of a step, where before it could go unnoticed.
- An engine keeps the deepest step it ever took until it is freed.
- The compiled code compares with the full bound (`STACK_MAX`). It exists only on Linux x64; a JIT for Windows has to
  compare with `StackLimit`.
