# An engine is cloned from a verified image of a set-up engine

**Date:** 2026-12-10
**Area:** `engine`, `embedding`
**Related:** [ADR 0032](0032-per-engine-realm-isolation.md), [ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md), [ADR 0273](0273-an-embedder-holds-a-deferred-global-without-building-it.md), [Embedding: Engine Templates](../embedding.md#engine-templates), [Core patterns: Thread State](../core-patterns.md#thread-state)

**Refined by [ADR 0387](0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md):** what a host sets before the engine exists is marked `pre-engine`: an image still does
not hold it, but it moves with its engine. `thread-owned` is now only what is the same for every engine of the thread.

**Refined by [ADR 0450](0450-an-engine-image-is-refused-only-for-a-global-that-points-into-every.md):** on Linux a changed global refuses the image only when it points into the arena of
each of the three builds.

**Superseded in part by [ADR 0399](0399-every-thread-compiles-its-own-code.md):** every thread compiles. A capture thread
stays in the interpreter, so an image still holds no compiled code.

## Context

A host that gives every script a fresh engine pays for the engine's set-up on each one: the heap, atoms, shapes,
intrinsics and global object (`EngineInit`), then the host's preludes (`PrepareHost`). Deferred set-up
([ADR 0266](0266-temporal-and-intl-are-set-up-on-their-first-use.md) and its successors) took what a script does not
use out of that cost, but the rest is still the larger part of a short run. In a debug build on macOS arm64 a bare
engine took 1.2 ms to make and an engine with its host installed 2.0 to 2.9 ms. Sandbox runs, each nested `runScript`
child, and each test file make one.

Engines cannot share values: each owns its thread's heap and intrinsics, and a value never crosses threads
([ADR 0032](0032-per-engine-realm-isolation.md)). Copying a set-up engine's memory into a new one keeps that rule, but
only if every pointer the copy holds is found and moved. The engine's state has no type map: cells, Pascal records,
dynamic arrays, strings and the threadvars that point at them hold addresses that no walk of the heap's objects
finds.

## Decision

An engine is cloned from an image of a set-up engine (`Goccia.Clone`). The image is verified when it is made, by
building the same engine three times and comparing the builds, not by describing the engine's layout.

- **Capture.** A warm-up build runs first, outside any arena, so the process's own caches made on first use are
  filled. Then three builds run, each on a thread of its own, and every block such a build allocates comes from its
  own arena: a region at a fixed address (2^44 plus the slot times 2^35, mapped with `MAP_NORESERVE`), where a
  memory-manager wrapper puts the capturing thread's allocations. The arenas and the threads' registered threadvars
  are compared word by word. A word that is equal in all three is data. One that differs by the distance between the
  arenas is an arena pointer, and one that differs by the distance between the threadvar blocks is a threadvar
  pointer; both are recorded. Any other difference refuses the image. An equal word that points outside the arenas
  (static data, a cache the warm-up build filled) is kept as it is and every clone shares what it points at, so a build
  copies each value it hands the engine from outside, as the templates' build does: the capture cannot tell a
  borrowed string from a process-wide cache.
- **Refusals.** Besides a word that is none of those three, the image is refused when the builds used their arenas
  differently (bytes, live blocks, the nursery's bounds), freed a block they had not allocated, or left a block alive
  after their teardown. It is refused when a threadvar outside the registry points into an arena, and on Linux when a
  build changed one of the program's globals to point into its arena (the writable segments are compared before and
  after the builds). A refused image says why (`Reason`), and every engine asked of it is built instead.
- **Thread state.** Every threadvar is registered in a generated `<Unit>.ThreadState.inc`, which
  `scripts/generate-thread-state.ts` writes and CI checks (`--check`). A threadvar the thread sets for itself, not
  its engine, is marked `{ thread-owned: why }` and is never copied: the sandbox, the module loader's file source,
  the embedder's native memory charge and the CLI's run state. The threadvars that depend on the thread an engine runs
  on are set when a clone attaches (`EngineAttachClone`), not copied: the temp roots, the VM's stacks and frames, the
  native stack limit, the JIT's block flag and re-entry floors, the time origin, and the engine's number for deferred
  set-up holds ([ADR 0273](0273-an-embedder-holds-a-deferred-global-without-building-it.md)), so a hold of one engine
  is never taken for another's.
- **Clone.** `TEngineImage.Clone` takes a free arena, copies the image's nonzero runs into it, adds the distance to
  every recorded pointer, writes the threadvars and attaches. On a thread that had an engine before, built or cloned,
  the thread's cleanups run and the registered threadvars are cleared first. An arena goes back when its last block is freed.
- **Templates.** `TGocciaEngineTemplate` (`Goccia.Embed`) is an image of an engine with its host installed, for the
  settings the install reads (`TGocciaHostSettings`: profile, config, timers, test mode, bare, deterministic, and
  whether a sandbox runs). `NewEngine` returns a clone; its `PrepareHost` applies what each engine has of its own: a
  fresh `Math.random` seed or the deterministic stream, the fetch policy, the inspection depth, the stack path root
  and FFI. A fixed setting changed after `NewEngine` makes `PrepareHost` build the engine instead, without a deterministic
  template's clocks and time zone.
  `TGocciaSandboxHost.OnEngineTemplate` gives a sandbox run, and each nested run, an engine from a template.
- **Platforms.** Images are made on 64-bit Unix (Linux and macOS). On Windows, 32-bit targets and WebAssembly an
  image is never available and `NewEngine` builds. The scan of the program's globals is Linux-only.
- **The JIT.** It compiles only on the thread that holds it (`JitTakeThread`). Capture threads never hold it, so an
  image holds no compiled code, and a clone on the JIT's thread compiles as a built engine does.
- **Test mode.** With `GOCCIA_CLONE=1` every engine `TGocciaEngine.Create` makes is a clone of one image of a bare
  engine, so a whole suite runs on clones.

## Consequences

- A fresh engine costs a copy of about 0.7 MB and some relocations. In the same debug build on macOS arm64 a bare
  engine took 0.19 ms as a clone against 1.2 ms built, and an engine with its host installed 0.28 ms from a template
  against 2.0 to 2.9 ms built. In a Linux arm64 virtual machine the figures were 1.0 against 4.0 ms and 1.1 against
  6.0 ms.
- Making an image takes about half a second (three builds and a warm-up). A template is made once and gives engines
  for the life of the process.
- A new threadvar must be registered or marked thread-owned, or CI fails. A threadvar the build sets to a value that
  differs from engine to engine (a number from a process counter, an address outside the engine) refuses the image
  until it is set at attach instead. That failure is safe: the engines are built.
- A cache a clone's thread makes during its run can live in the clone's arena until the thread's cleanups run (when
  the thread ends or makes its next clone), so a thread holds at most one arena beyond its engine's. At most 256
  arenas exist at a time; past that, `NewEngine` builds.
- The JavaScript suite runs on clones in CI (`engine.yml`), on every worker and with the JIT, and
  `scripts/engine/engine-image-test.pas` and `scripts/engine/sandbox-host-template-test.pas` hold clones to built
  engines' output, under GCStress, with the JIT, on reused threads and across nested sandbox runs.
- The memory-manager wrappers forward to the manager taken when `Goccia.Clone` initializes, before any thread can
  call them, because they read it with no barrier. A program that installs its own manager after start-up gets no
  image (`scripts/engine/engine-image-manager-test.pas`); one installed in an earlier unit's initialization, such as
  `cmem` or `heaptrc`, is wrapped.

**Refined by [ADR 0328](0328-a-clones-arena-is-kept-for-the-next-clone.md):** on Linux, up to eight emptied arenas are
kept for the next clones of their images.
