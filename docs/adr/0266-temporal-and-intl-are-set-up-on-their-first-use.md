# Temporal and Intl are set up on their first use

**Date:** 2026-12-09
**Area:** `engine`, `runtime`
**Related:** [Adding built-in types — Captured intrinsics](../adding-built-in-types.md#captured-intrinsics),
[ADR 0032](0032-per-engine-realm-isolation.md), [ADR 0213](0213-preludes-define-data-properties-in-one-instruction.md)

## Context

An embedder that creates many short-lived engines pays for each engine's set-up on every one. Profiled on Linux
x86_64, the engine-level preludes and `InitIntrinsics` were most of an engine's life for a script that prints one line,
and the Temporal and Intl preludes (`temporal.js`, `intl.js`, about 5,900 lines together) were the largest part of
`InitIntrinsics`: most scripts never use either.

A prelude must keep two properties when it moves out of the engine's set-up:

- **What it captures is the realm's own.** A prelude's built-ins call only intrinsics it captured before any script
  ran ([Captured intrinsics](../adding-built-in-types.md#captured-intrinsics)).
- **What a script sees is unchanged.** The global object's and the prototypes' keys, their order and attributes,
  `typeof`, `in`, `Object.getOwnPropertyNames`, `Reflect.ownKeys`, descriptors, deletes, freezes, global
  declarations, identity, the errors a use throws, instruction counts and determinism are what they were when the
  prelude ran at set-up. The memory figures are the exception, and the Consequences say how they change.

## Decision

- **A prelude in two parts.** `temporal.js` and `intl.js` keep their capture prologue, which still runs with the
  engine's set-up. The rest of each is a group's build function (`lazy.group(build)`, `Goccia.LazySetup`) that runs
  on the first use of anything it defines. A build reads nothing a script can change: everything it calls was
  captured by its prologue, or is a parameter the engine passed.
- **Placeholders hold each declared property's place.** For each property a build defines on an object that exists
  before it runs (`globalThis.Temporal`, `globalThis.Intl`, and the locale methods Intl defines on `Number.prototype`,
  `BigInt.prototype`, `Date.prototype` and `String.prototype`), the prelude declares it (`lazy.property(group, object,
  key, attributes)`): the object gets a placeholder at the place in its key order the property has, with its final
  enumerable attribute; a declared property must be configurable, which every one that is deferred today is. The
  placeholder is an accessor whose cell is marked `LAZY_PLACEHOLDER` and whose getter and setter are one native.
  Listing keys and testing attributes read the placeholder as it is. Every path that reveals or changes the property's
  value runs the build first: a get or set (the placeholder's getter and setter, and the VM's own set paths, so a
  refused set throws or stays silent as before), `[[GetOwnProperty]]` (descriptors, `defineProperty`, freezing and
  sealing) and heap snapshots. A placeholder is configurable, as every declared property is, so `delete` or a global
  `function` declaration replaces it as it would the property, without a build; a `var` declaration leaves it, as it
  would leave the property, and one with an initializer sets it, which runs the build. A build writes each declared
  property only into a slot that still holds its placeholder (`lazy.resolve`, `lazy.resolveAccessor`): one the script
  deleted or replaced first stays as the script left it.
- **A build runs as the set-up ran it.** `RunSetup` (`Goccia.VM`) runs a build where the first use is, with
  nothing charged and no limit checked: instructions are not counted, the deadline waits and the run gets the time
  back, the memory limit, the frame bound and a host's abort request are held, and coverage, the profiler's opcode
  and allocation counts and compiled code do not see it. A build that forces another (Intl's forces Temporal's) runs
  it inside its own, which keeps all of that held until the outer build ends. A run a limit or the host has already
  ended ends at the first use as at its next back edge, and the build does not start; a memory refusal waiting for
  the next back edge or call is not an end, so the build runs and the refusal is thrown there, not at the first use.
- **The stacks keep a reserve past a script's deepest call.** The frame and register stacks are allocated
  `SETUP_FRAMES` (1,024) frames and `SETUP_SLOTS` (65,536) registers longer than a script may use (`FRAME_MAX`,
  `STACK_MAX`, unchanged), and a build alone may use the rest: a first use from a script's deepest call runs as at
  the engine's start, and a script's deepest call is where it was. The register bound the VM checks is a per-thread
  `StackLimit`, `STACK_MAX` outside a build. The native stack has no such reserve, so a build borrows from the margin
  kept below the native stack guard (`NativeStackLend`, as a realm's set-up does): its re-entries into the
  interpreter are refused only where a built-in's call is, so a first use made just above the guard still builds.
  The placeholder's accessor is a call where the property's own read or write is none, so `CallValue` lets it past
  the guard (`LazyAccessor`).
- **Builds depend on each other through groups, not globals.** Intl's build forces Temporal's group, and reads
  neither `globalThis.Temporal` nor the namespace, whose properties a script may have changed by then: Temporal's
  group tells Intl when it is built (`whenBuilt`), and Intl saves each class's prototype then, to declare its
  `toLocaleString` placeholders on. A host prelude
  that reads or adds to a deferred built-in at its own install (`web.js`'s structured-clone prototype scan,
  `host.js`'s `Temporal.PlainMonthDay.compare`) registers with `lazy.whenDefined(object, key, f)` and is called
  inside the build.
- **Intrinsics keep their places across realms.** A group holds one place in the realm's list of prelude
  intrinsics, and the intrinsics its build registers go in the group's own list, so a realm's intrinsic maps to the
  same one in another realm (`MapIntrinsic`, `GetPrototypeFromConstructor` across realms) whichever ran its build
  first.
- **A deferred build that fails is an engine fault.** A build run at a first use that throws, queues a job, uses its
  own placeholder, forms a cycle with another build or leaves a declared new property undefined is a defect in the
  engine's preludes, not a script's error: it raises `EAssertionFailed`. A build run at an install (the switch below,
  a realm made later) runs inside that install, and one that throws fails the install, as the eager set-up did.
- **Realms made later and the switch.** A realm `CreateRealm` makes after the engine's set-up (`ShadowRealm`,
  `$262.createRealm`) runs its builds at the end of each install, charged as before but for memory (Consequences).
  `GOCCIA_LAZY_SETUP=0`, or `SetLazySetup(False)` in Pascal, does the same for the first realm: the engine as it was
  in what a script sees and in instruction counts, which the tests compare against, though not in memory.

## Consequences

- An engine that never uses Temporal or Intl does not build them. Creating an engine fell from about 1.2 ms to
  0.6 ms on darwin-arm64 and from about 1.3 ms to 0.7 ms on Linux x86-64 (medians of runs of 100 engines in one
  process).
- What a script sees is unchanged in every compatibility profile and in bare mode. `scripts/engine/lazy-setup-test.pas`
  runs 42 first uses (four of them the host modules' of ADR 0267), each in a fresh engine with and without deferred
  set-up, and requires the same output, outcome and instruction count, then the same output with no limit, where
  compiled code may run (its CI step runs it again with `GOCCIA_JIT_HOT=8`). It holds both engines to a listing of the
  keys and attributes the engine printed before deferred set-up existed (`lazy-setup-listing.txt`), and checks a build
  slowed past the deadline, a host's abort requested inside a build, a run the host ended before its first use, and a
  memory refusal waiting at the first use, and makes first uses from just above the native stack guard at the depths
  around where the eager engine's `RangeError` starts, each from starting points 64 bytes apart.
  `scripts/engine/test262-host/lazy-setup-realms.js` asks a realm that has not built Temporal and Intl for their
  prototypes from another realm. The `prelude-intrinsics` tests `lazy-setup-temporal-first.js` and
  `lazy-setup-intl-first.js` watch a first use with every intrinsic wired, the methods' own `length` and `name` and the
  setters included, and expect no lookup; a `test-cli-apps.ts` section requires each watch to allocate a build's worth
  with deferred set-up, and next to nothing with `GOCCIA_LAZY_SETUP=0` or heap snapshots, which run the builds first. A
  `GocciaRunner` sandbox test makes the first use in a nested child, isolated and not, under the parent's deadline, and
  requires the smallest instruction limit the run finishes under to be the same with and without deferred set-up.
- What changes in accounting:
  - **Instructions:** none. A build is not charged, as the engine's set-up was not, so a run counts the same
    instructions with deferred set-up as without, and a run given exactly that many still finishes.
  - **Time:** the deadline moves out by the build's time, as set-up time never counted against a run. A profile's
    times include it in the function that made the first use, as they include a collection's pause.
  - **Memory:** the built-ins' heap is allocated at their first use instead of when the engine is made, so
    `TGocciaMemoryStats.AllocatedBytes`, `LiveBytes` and `PeakLiveBytes` and `Goccia.gc`'s figures, which a script
    can read, are lower until then, and collections may come at other points. A collection a build causes inside a
    run counts in the run's `Collections`. The memory limit is held while a build runs, so a build always finishes;
    when the heap is then past the limit, the run's next allocation check refuses as it would at any allocation. A
    run that never uses Temporal or Intl is refused at a limit about 420 KB lower than before. The placeholders leave
    memory behind: a placeholder declared on a property a prototype already has (the locale methods on
    `Number.prototype`, `BigInt.prototype`, `Date.prototype`, `String.prototype` and Temporal's prototypes) turns it
    into an accessor and the build turns it back, and the first change gives the prototype a new chain of shapes
    from that key on, which the realm keeps (the change back finds the old chain again). So once both are built a run
    needs a higher limit than before, and so do the engine set up eagerly and each realm made later, which declare
    and build at once ([Embedding — Memory Limit](../embedding.md#memory-limit) has the figures). Removing that
    would need `Goccia.Core` to retire a branch of the shape tree no object uses; it retires shapes only when their
    prototype dies.
- A prelude that becomes deferred later follows the same rules: a capture prologue run with the set-up, a build
  that reads only its captures, and a placeholder declared for each property it defines on an object a script can
  reach first.
