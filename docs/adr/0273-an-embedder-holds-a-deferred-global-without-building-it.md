# An embedder holds a deferred global without building it

**Date:** 2026-12-10
**Area:** `engine`, `embedding`
**Related:** [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md),
[ADR 0269](0269-the-web-platform-is-set-up-on-its-first-use.md),
[Embedding — Holding a built-in before a script runs](../raw-values.md#holding-a-built-in-before-a-script-runs)

## Context

A host whose natives build values of the realm's own classes takes those classes before any script runs, so that a
script that replaces a global cannot change what the host makes. A host that makes `Blob`s and throws
`DOMException`s reads both from the global object after `PrepareHost`, as it reads `Uint8Array`.

Since ADR 0269 `Blob` and `DOMException` are placeholders until their first use, and a read is a first use: it runs
their groups' builds (`Blob` and `File`, which forces `TextDecoder`'s group, and `DOMException`'s) in every engine,
whether its script makes a `Blob` or not. Measured on a Linux x86-64 machine in one process, 200 engines a batch,
medians of 15 alternating batches (the machine under other load, 16 to 20 on 24 cores): an engine that runs a hello
script took 4302 µs, and 4708 µs when the host read `Blob` and `DOMException` first, about 0.4 ms more. A host that
runs each nested `runScript` child in an engine of its own pays it again for each child.

Reading the global later, at the native's first need, is not a way out: by then a script may have replaced it.
`lazy.whenDefined` hands a prelude the value a build defines, but only to a JavaScript function registered inside
the install, and nothing outside a prelude can force a group without reading one of its globals.

## Decision

- **A hold, taken before any script runs.** `LazyHold(O, K, H)` (`Goccia.LazySetup`) gives the embedder a hold `H` on
  `O`'s property `K`. When `K` is `O`'s own deferred placeholder, the hold keeps the placeholder's place and builds
  nothing; otherwise it reads the property now, as a read would. `LazyHeld(H, V)` gives the held value: the value the
  build defined, running the build first when it has not run, or the value read at the hold.
- **The value the build defined, whatever the script did.** A build writes a deferred property with `lazy.resolve`
  into the entry its placeholder belongs to, and the entry passes that value on to its hold as it passes it to
  `whenDefined`'s functions. A script that assigned, deleted or redefined the global before its first use leaves the
  global as it made it, and the hold still gets the realm's own value. A build that leaves the property gives the
  hold the value it had before its declaration.
- **Uncharged, as every build.** A build `LazyHeld` runs is set-up: through `RunSetup`, with no instructions counted,
  its time added to the deadline, and the memory limit and a host abort held until it ends. `LazyHeld` returns False
  with the exception pending only when the build could not start, as a placeholder's own read does.
- **Engine-owned and rooted.** The holds live in the engine's deferred set-up tables beside its entries and groups,
  rooted by the engine. The embedder keeps a `TLazyHold`, not a value, so it needs no root of its own until it reads
  the value. A hold carries its place in the engine's holds and the engine's number, which the engine takes from a
  process-wide 64-bit counter when its tables are made. The counter starts at 1 and never comes round, so no other
  engine in the process has the number, on this thread or another, and no engine has 0, the number of
  `Default(TLazyHold)`. The next engine on the thread starts with none, and `LazyHeld` refuses a hold its engine did not give
  with `EArgumentOutOfRangeException`. A deferred property held twice is one hold. A deferred accessor property has
  no value to hold and is refused with `EArgumentException`; none of the deferred globals is one. So is an `O` that
  is not an object, whose property the embedder has no reason to hold.
- **Eager mode reads.** With `SetLazySetup(False)` the install has run every build, so every hold reads the property
  as it is at the hold.

## Consequences

- A hold on an own deferred property runs no build. The first use of anything its group defines runs it: the host's
  `LazyHeld`, or the script's own use, such as reading, assigning or defining the global while its placeholder is in
  place, using `File` (`Blob`'s group), `Headers` (whose group's build builds `Blob`'s) or an `atob` that throws a
  `DOMException` (`DOMException`'s). A hold on any other property reads it as a script would, which builds an
  inherited deferred property. A host that holds `Blob` and `DOMException` at its set-up and reads them at the first
  native that needs them builds neither group for a script that uses nothing either group defines, directly or
  through another global such as `File`, `Headers` or `atob`, and never reaches that native. In the measurement
  above, an engine that held both took 4336 µs, within the noise of the 4302 µs without either (batch minima
  3828 µs and 4013 µs).
- What a script sees is unchanged: a hold changes no property, no listing and no instruction count, and a build the
  hold runs is the build a script's first use runs. `scripts/engine/lazy-hold-test.pas` holds `Blob`,
  `DOMException`, `Uint8Array` and a missing name, checks that the holds and a script that never uses them leave the
  placeholders in place, lets a script replace, delete or redefine each global, and requires the held values to be
  the realm's own (a `Blob` of the held constructor clones as a `Blob`, a `DOMException` has its code), with deferred
  set-up, under `GCStress`, and set up eagerly, where the held values are the globals read before the script. A
  native that takes a waiting hold in the middle of a counted run counts the instructions it counts with the hold
  taken before the run, and the next engine refuses an earlier engine's hold also when it has a hold of its own at
  the same place.
- The deferred set-up tables keep one more array per engine, of two values per hold, made with the entry and group
  tables.
