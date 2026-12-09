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
- **No script can tell.** The global object's and the prototypes' keys, their order and attributes, `typeof`, `in`,
  `Object.getOwnPropertyNames`, `Reflect.ownKeys`, descriptors, deletes, freezes, global declarations, identity, the
  errors a use throws, instruction counts and determinism are what they were when the prelude ran at set-up.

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
  `function` or `var` declaration replaces it as it would the property, without a build. A build writes each declared
  property only into a slot that still holds its placeholder (`lazy.resolve`, `lazy.resolveAccessor`): one the script
  deleted or replaced first stays as the script left it.
- **A build runs as the set-up ran it.** `RunSetup` (`Goccia.VM`) runs a build where the first use is, with
  nothing charged and no limit checked: instructions are not counted, the deadline waits and the run gets the time
  back, the memory limit, the frame bound and a host's abort request are held, and coverage, the profiler and
  compiled code do not see it. A run a limit or the host has already ended ends at the first use as at its next
  back edge, and the build does not start.
- **The stacks keep a reserve past a script's deepest call.** The frame and register stacks are allocated
  `SETUP_FRAMES` (1,024) frames and `SETUP_SLOTS` (65,536) registers longer than a script may use (`FRAME_MAX`,
  `STACK_MAX`, unchanged), and a build alone may use the rest: a first use from a script's deepest call runs as at
  the engine's start, and a script's deepest call is where it was. The register bound the VM checks is a per-thread
  `StackLimit`, `STACK_MAX` outside a build.
- **Builds depend on each other through groups, not globals.** Intl's build forces Temporal's group and reads the
  namespace that group built, not `globalThis.Temporal`; Temporal's group tells Intl when it is built
  (`whenBuilt`), so that Intl can declare its `toLocaleString` placeholders on Temporal's prototypes. A host prelude
  that reads or adds to a deferred built-in at its own install (`web.js`'s structured-clone prototype scan,
  `host.js`'s `Temporal.PlainMonthDay.compare`) registers with `lazy.whenDefined(object, key, f)` and is called
  inside the build.
- **Intrinsics keep their places across realms.** A group holds one place in the realm's list of prelude
  intrinsics, and the intrinsics its build registers go in the group's own list, so a realm's intrinsic maps to the
  same one in another realm (`MapIntrinsic`, `GetPrototypeFromConstructor` across realms) whichever ran its build
  first.
- **A build that fails is an engine fault.** A build that throws, queues a job, uses its own placeholder, forms a
  cycle with another build or leaves a declared new property undefined is a defect in the engine's preludes, not a
  script's error: it raises `EAssertionFailed`.
- **Realms made later and the switch.** A realm `CreateRealm` makes after the engine's set-up (`ShadowRealm`,
  `$262.createRealm`) runs its builds at the end of each install, charged as before. `GOCCIA_LAZY_SETUP=0`, or
  `SetLazySetup(False)` in Pascal, does the same for the first realm: the engine as it was, which the tests compare
  against.

## Consequences

- An engine that never uses Temporal or Intl does not build them. On darwin-arm64, creating an engine fell from
  about 1.41 ms to 0.66 ms (median of runs of 100 engines in one process).
- What a script sees is unchanged in every compatibility profile and in bare mode.
  `scripts/engine/lazy-setup-test.pas` runs 35 first uses, each in a fresh engine with and without deferred set-up,
  and requires the same output, outcome and instruction count; the `prelude-intrinsics` tests
  `lazy-setup-temporal-first.js` and `lazy-setup-intl-first.js` watch a first use with every intrinsic wired and
  expect no lookup; a `GocciaRunner` sandbox test makes the first use in a nested child, isolated and not, under the
  parent's deadline and instruction limit.
- What changes in accounting:
  - **Instructions:** none. A build is not charged, as the engine's set-up was not, so a run counts the same
    instructions with deferred set-up as without, and a run given exactly that many still finishes.
  - **Time:** the deadline moves out by the build's time, as set-up time never counted against a run.
  - **Memory:** the built-ins' heap is allocated at their first use instead of when the engine is made, so
    `TGocciaMemoryStats.AllocatedBytes`, `LiveBytes` and `PeakLiveBytes` and `Goccia.gc`'s figures are lower until then,
    and collections may come at other points. A collection a build causes inside a run counts in the run's
    `Collections`. The memory limit is held while a build runs, so a build always finishes; when the heap is then
    past the limit, the run's next allocation check refuses as it would at any allocation. A script near its memory
    limit that never uses Temporal or Intl has their size more room than before.
- A prelude that becomes deferred later follows the same rules: a capture prologue run with the set-up, a build
  that reads only its captures, and a placeholder declared for each property it defines on an object a script can
  reach first.
