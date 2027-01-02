# A set-up that ran out of memory runs again at the next use

**Date:** 2026-12-31
**Area:** `engine`, `runtime`, `embedding`
**Related:** [#4026](https://github.com/frostney/GocciaScript/issues/4026),
[ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md),
[ADR 0109](0109-engine-integrity-faults-are-uncatchable.md)

## Context

When the system refuses memory, the run ends as out of memory, past every `catch` and `finally` of the script, and the
engine goes on: the next run can work. Set-up code that runs in the middle of a script broke that promise. A deferred
built-in (ADR 0266) whose build was refused memory stayed marked as running, and its next use ended the process with an
engine fault. Making a realm turned the refusal into a `RangeError` about the call stack.

A build cannot go on where it stopped, since it is script code whose frames are gone. It has put some of its values into
properties by then, has told other preludes about them, and has taken the private names by which one realm's methods
know another realm's objects.

## Decision

**A build that did not finish leaves nothing behind, and the next use runs it from its start.**

- What a build defines waits in the set-up's own list and goes into the properties once the build has returned. That
  last step works entry by entry and can go on where it stopped, so it needs no second build.
- An unfinished build gives back what it took from the engine: its private names, its place in the realm's list of
  intrinsics, and the properties it declared on objects of its own.
- A function whose code could not be compiled or read is left as it was, and its next call tries again.
- A realm that the system has no memory for is dropped whole, which itself asks for none, and the run ends as out of
  memory. A switch between two realms that exist asks for no memory, so a finished realm always reaches the host that
  asked for it.
- A module whose load, link or evaluation the shortage ended counts as not loaded: its next import starts again
  from its file. So does a module that waited for such a module, and the rest of a body with top-level `await` does not
  run. What a script itself waits for in the work that ended stays pending, as any promise nobody settles.
  Telling which modules these are takes memory. When that is refused too, the next entry finishes it before it starts.
  An exception of the host's that ended the work still reaches the host then, once.
- What the engine shares between runs changes only once the memory for it is there: a table that grows is built beside
  the one in use, a hidden class is made known last, and a system library counts as tried only after the attempt.
- A rejection that the host is to be told of stays on the engine's list until its reason has a handle. One that there
  was no memory for is told in the next entry, if the host held its promise before
  ([ADR 0444](0444-a-promise-the-host-holds-is-not-reported-as-unhandled.md)), and none is told twice.

`scripts/engine/setup-no-memory-test.pas` holds this. Its memory manager refuses one allocation of a first use, then
the next one in the following run, and so on through the whole set-up, and checks the engine after each. At some
places it also refuses one of the allocations that follow the first refusal. It does the same while a host is told of
rejections.

Alternatives considered:

- **Leave the group failed for good.** The process would live, but the built-in would be gone for the rest of the
  engine's life after a shortage that may be over.
- **Take the memory for a build beforehand.** How much one needs depends on the machine and on what is already set up,
  and a wrong guess brings the fault back.

## Consequences

- A build may run more than once. What it changes outside its own functions, other than through `lazy.resolve`,
  `lazy.whenDefined` and `lazy.property`, a second run must simply replace.
- During a build, the properties it defines still hold their placeholders. A build therefore reads its own values from
  its variables, as every build already did.
- A script function whose first call finds no memory to compile it ends the run. Before, the script got an error that it
  could catch, a `SyntaxError` among them.
