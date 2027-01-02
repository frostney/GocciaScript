# Garbage Collector

*The engine's generational collector: a moving nursery and a mark-and-sweep old generation, one heap per engine thread.*

## Executive Summary

- **Two generations** — New cells are bump-allocated in a nursery; a minor collection copies the live ones into old space, promoting each on its first survival. Old space is mark-and-sweep over size-class pages and is never moved (`Goccia.Core`: `AllocCell`, `CollectMinor`, `CollectMajor`)
- **The nursery moves cells** — Any allocation can run a minor collection, so a `TValue` or cell pointer a native holds in a Pascal local is stale after it. Natives root what they keep with `PushRoot` and read it back from the root (`RootAt`) or from the value stack; see [Contributor Rules](#contributor-rules)
- **A write barrier and a remembered set** — Storing a young pointer into an old cell remembers the old cell, so a minor collection scans the remembered cells instead of old space
- **Weak references and finalization** — WeakMap and WeakSet are ephemeron tables outside the heap; WeakRef and FinalizationRegistry targets sit in fields the collector does not trace and are cleared or updated after marking (`Goccia.Weak`)
- **The memory limit refuses at the next safe point** — A full collection that leaves the heap over `--max-memory` throws a catchable `RangeError` at the next back edge or call; eight refusals in a row that free nothing end the run ([ADR 0185](adr/0185-g2-refuses-memory-at-the-next-safe-point.md)). The atoms, symbols and shapes the engine keeps outside the heap count against the limit too, and an allocation whose size the script chose, such as an `ArrayBuffer`'s bytes, an array's elements or a built string, is refused with a `RangeError` before it is made ([ADR 0202](adr/0202-the-memory-limit-counts-keys-and-shapes-and-refuses-sized-allocations-first.md))
- **Stress tooling** — `--gc-stress` collects at every nursery allocation, `--gc-verify` checks roots, the barrier and the heap around every collection, `GOCCIA_NURSERY_KB` shrinks the nursery, and `scripts/engine/gcstress.sh` runs the benchmark bundles, the regression scripts and `tests/` that way ([GC Stress and Verification](#gc-stress-and-verification))

## Heap Layout

Every heap thing is a **cell** with an 8-byte header (`TCellHeader`): its size in bytes (a multiple of 8), its kind
(string, object, value array, upvalue, accessor, symbol, BigInt, bytes and so on), its flags and 16 bits of
kind-specific data. A `TValue` is NaN-boxed: numbers, `undefined`, `null`, the booleans and the array hole are
immediates, and only a value tagged as a pointer refers to a cell ([Engine design — Values](engine/design.md#values)).

| Region | What lives there | How it is collected |
|---|---|---|
| Nursery | Cells up to 1/16 of the nursery's size, bump-allocated (`NurseryTop` up to `NurseryLimit`) | Copied out by every minor collection, then reused from its start |
| Old space, small | Cells of up to 16,384 bytes, rounded up to one of 22 size classes, in 256 KiB pages per class | Marked and swept by a major collection; a freed cell goes on its class's free list |
| Old space, large | Cells over 16,384 bytes, each its own block | Marked and swept; a dead one is freed at once |
| Permanent | Atoms (interned property keys), key atoms (symbol keys, private names, engine slots), symbols and a few engine-owned cells (`cfPermanent`) | Never collected; freed with the heap. Charged against the [memory ceiling](#memory-ceiling) |
| Outside the heap | Shapes, function templates and bytecode, the atom table, WeakMap and WeakSet tables, SharedArrayBuffer blocks, compiled RegExp patterns | Owned by their units; shapes and the patterns no RegExp uses are freed by a major collection ([below](#prototypes-and-shapes), [Memory Ceiling](#memory-ceiling)), and both are charged against the ceiling while they live |

The default nursery is 8 MiB (`EngineNurseryBytes`, used by `EngineInit` and so by `TGocciaEngine`). A larger one
promotes fewer cells that die soon after and runs fewer instructions, but costs time on code that allocates a lot: 32 MiB
ran JetStream's hash-map about 9% faster and AWFY's Storage and CD 10 to 30% slower, and 16 MiB was slower than 8 MiB on
both. A cell larger than 1/16 of the nursery is allocated directly in old space (`AllocOld`): a large temporary such as
a long concatenation result would otherwise fill the nursery. A value array or object born old starts remembered,
because the stores that fill it are made without a write barrier, as into a young cell.

Old cells never move. Atoms and other permanent cells never move or die while the engine lives. Only young cells move,
and only during a minor collection.

## Collections

`Goccia.Core` has two collection routines. A minor collection can run alone; a major one always runs right after a minor
one, so it finds the nursery empty.

- **Minor** (`CollectMinor`) — Visits the roots, the temporary roots, every shape's prototype and the remembered cells,
  evacuating each young cell it reaches into old space (`Evacuate` turns the young cell into a forwarding record
  that points at its old copy), then scans the evacuated cells through an explicit gray stack until it drains (a Cheney-style copy, without
  recursion). The VM then relinks its open upvalues, the weak hooks run, and the nursery starts over.
- **Major** (`CollectMajor`) — Marks from the same roots through the gray stack, runs the ephemeron and weak hooks,
  retires the shapes whose prototype died, and sweeps old space (`SweepPages`): unmarked small cells go to their
  class's free list and unmarked large cells are freed. Pages stay allocated for the engine's lifetime.

Collections run only on the engine's own thread, at these points (and where engine code asks for a collection
itself, as the heap snapshot code runs a minor one before it walks the built-ins):

| Trigger | Collection |
|---|---|
| A nursery allocation that does not fit | Minor |
| After that minor collection, old space has grown since the last major one by more than 64 MiB or by its size after that collection, whichever is larger (`GOCCIA_MAJOR_FLOOR_MB` and `GOCCIA_MAJOR_GROWTH_PCT` override the two) | Major as well |
| After that minor collection, old space and the external bytes are over the memory limit (`OverCeiling`) | Major as well |
| After that minor collection, the shapes made since the last major collection outnumber those it left, and at least 65,536 (`ShapesDueMajor`) | Major as well |
| A cell allocated directly in old space that trips the growth or limit test (the limit test counts what the nursery's used part can take in old space, a little over twice its bytes) | Minor, then major when the test still holds after it, before the cell is allocated |
| An explicit reservation that does not fit (`HeapReserve`) | Minor and major, then the test again; the minor one alone when it makes room for bytes that only the nursery's rounding kept out |
| `Goccia.gc()` | Minor and major |
| The end of `InitIntrinsics` (an engine's or a new realm's) and of a host's set-up (`TGocciaEngine.InstallHost`, `CreateHostRealm`) | Minor |

The roots (`ScanRoots` in `Goccia.VM`) are the value stack up to its top, each frame's closure and `new.target`, the open
upvalues, the global lexical bindings of every realm, each realm's intrinsics, every slot registered with `AddRoot`
or `AddRootRange`, the global object, the pending exception, the current and constructing `new.target`, and whatever
the host's `HostRootScanner` visits: the values an embedder [holds through handles](embedding.md#values)
(`Goccia.Handles`), of which a minor collection visits only those taken since the last one. `Goccia.Core` adds the temporary roots natives push (`TempRoots`) and, in a minor
collection, the remembered cells and every shape's prototype.

The value stack past its top is not a root, but it is not empty either. A return sets the top to the end of the caller's
registers, which can be below the end of a frame further out (a small function called from a large one). The interpreter
runs a frame with the top at the end of that frame's registers, which can be below its caller's registers above the call
(the JIT's direct call to compiled code keeps the caller's end). A native call lowers the top to its last argument. The
registers left past the top are dead, since they lie above every live frame's call window. A later return, an unwind to
a handler or an optimized region's `ORaiseTop` raises the top over them again without writing them. So before it scans,
`ScanRoots` sets to `undefined` every pointer past the top, up to the end of the registers of the frame that reaches
furthest (its template's `MaxRegs`, or `CoverRegs` for the registers an optimized region of it covers). Those are the
values this collection would otherwise leave pointing at moved or freed cells (`ClearDeadPastStackTop`). A raise past
every frame's end, such as a compiled field initializer's frame placed past its constructor's registers, writes the
slots it exposes instead ([ADR 0209](adr/0209-a-collection-clears-the-dead-pointers-past-the-stack-top.md)).

Below the top, a frame's register is a root only while an instruction of the frame may still read it. Before it scans,
`ScanRoots` sets to `undefined` every pointer register of each bytecode frame that its template's liveness does not name
for the frame's PC (`GCClearDead` in `Goccia.GCLive.inc`). The liveness is computed from the template's bytecode the
first time a collection meets one of its frames, and kept with the template: for each PC, what the instruction before it
reads and writes while it runs, and what is read from the PC on, the `try` handlers that cover it included. A register
the instruction writes only as its last step (`WLast` in `GCInsRegs`) does not count as written: it holds the value
being replaced, which is dropped unless the instruction or a handler reads it ([ADR
0419](adr/0419-a-collection-drops-a-register-s-old-value-while-its-instruction-runs.md)). A frame's `this`, its
parameters, the registers of its `arguments` object, rest parameter, home object, `new.target` and async promise, those
a closure captures and those a global lexical or module binding lives in always count as read. While an instruction
calls, the registers from its A register on belong to the call, past the callee's last register too: a native the callee
calls puts its own call's arguments there once the callee has lowered the top to its end. A template whose liveness
would be too large to compute in a collection (past 16 MiB of rows, `try` blocks times code length past
`GCLIVE_MAX_COVER`, or a fixpoint past `GCLIVE_MAX_WORK` row words) keeps every register. Every tier stores the frame's
PC before anything that can collect: the interpreter at each dispatch, FastLoop and the baseline JIT before each helper
that allocates, a generator's suspension before it saves the frame. The frame of a function into which the optimizing
tier inlined a callee keeps every register while that callee runs. The walk goes from the top of the stack down to the
first frame an earlier collection cleared, that one included, so a deep stack is walked once and not at every
collection: the frames below have not run since, as the one above has not been popped. A cleared frame carries a mark in
`TFrame.Argc` (`FRAME_CLEARED`), which the push of another frame in its place overwrites. `GOCCIA_GC_LIVENESS=0` turns
the clearing off ([ADR 0394](adr/0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md)).

`new` of a native or bound constructor runs as a native call does: its `this` slot is set to `undefined` and the top is
lowered to its last argument while it runs. Once `super()`'s parent has constructed `this`, the registers past the
call's are set to `undefined` before the field initializers run, as they still belong to the running instruction. When
a Script's frame returns or throws, the top goes back to the bottom of the stack, so its registers are not roots while
the host runs its jobs or the next Script.

The compiler still empties what an expression evaluated only for its effects leaves: an expression statement, a `for`
head's init or update, a comma's left operand. Each temporary it wrote a value of its own making to, its result and what
the VM writes beside an instruction's register included, is set to `undefined` when it ends; one only a load of a
binding declared outside the expression or of a constant wrote is left, as the binding holds the same value
(`ExprDiscard` in `Goccia.Compiler`, [ADR
0385](adr/0385-a-discarded-expression-leaves-no-value-it-made-in-a-register.md)). The clears matter to the optimizing
tier, which removes the allocation of an object no register keeps. Still kept: a register's old value while an
instruction whose write is not its last step runs (such as a `for await` head), the parameters and the other registers
that always count as read, a suspended generator's or async function's registers, the registers of a callee the
optimizing tier inlined and its caller's while it runs, a caller's registers past its callee's while the top stays above
them, and the script's completion value where eval code or the host keeps it.

`GCMinorCount` and `GCMajorCount` count collections; `GCEpochNow` changes at every collection of either kind, so a
native that reads the same epoch before and after a call knows that nothing moved or was freed meanwhile.

A collection that the system refuses memory still goes to its end, and what it cannot do it leaves for a later one. A
live young cell without a page to move to stays in the nursery, whose next cells then go behind it, and the minor
collection raises `EOutOfMemory` once the heap is whole again. A list without room to grow (the gray stack, the
remembered set, the weak collections' keys) is replaced by a look at every cell. So a hook that runs in a collection
must not raise `EOutOfMemory`, and one that keeps a list of young cells keeps it while `GCYoungKept` is set
([ADR 0439](adr/0439-a-collection-that-the-system-refuses-memory-leaves-young-cells-where.md)).

### Write Barrier

An old cell that points into the nursery must be in the remembered set, or a minor collection misses the pointer and
the young cell dies or moves under it. `WriteBarrier(Container, V)` remembers `Container` when it is old, not yet
remembered, and `V` points into the nursery. `SetSlot`, `ValueArrayStore`, `AddProperty` and the VM's own stores call
it; a native that writes a field directly (an object's `Aux1` or `Aux2`, an upvalue's value, a value array's data)
calls it after the store. A minor collection scans and then empties the remembered set; a major one empties it too,
since the nursery is empty afterwards.

### Prototypes and Shapes

Shapes live outside the heap and name their prototype. A minor collection keeps every shape's prototype alive and
moves the young ones. A major collection marks a prototype only through the objects whose shapes name it, then
retires the shapes whose prototype nothing reached (`RetireDeadShapes`): their prototype becomes a value nothing
equals, `GCShapeSweepHook` clears the inline caches, constructor caches and compiled code caches that name them, and
their records are freed, except those that machine code compares with. Because shape records are not heap bytes,
old-space growth alone would not start a major collection however many dead prototypes' shapes pile up; the shape
count trigger above covers that. [Engine design — Heap and GC](engine/design.md#heap-and-gc) has the full rules.

A dictionary shape ([which objects have one](value-system.md#shapes-and-property-storage)) belongs to one object and is
retired the same way once no live object has it: a major collection notes the dictionaries the objects it marks have
(`TShape.LiveMajor`), and retires the others, those of dead objects and those an object left when its attributes changed
or a property was deleted. The dictionary made last is kept (`FreshDict`): its object takes it after an allocation that
can collect. Every shape, and every in-place add to a dictionary, takes a version no earlier shape had
(`TShape.Version`), so a cache that keeps a shape's address and version never matches a later shape at a freed shape's
address.

### Weak References and Finalization

`Goccia.Weak` implements WeakRef, FinalizationRegistry, WeakMap and WeakSet (ES2026 §9.9, §24.3, §24.4, §26.1, §26.2)
through hooks `Goccia.Core` calls after each collection's marking or evacuation, before old space is swept:

- **WeakMap and WeakSet** keep their entries in an ephemeron table outside the heap, owned by an internal box. After
  marking drains, `GCEphemeronHook` visits the value of every entry whose key is alive in a live table, and flags the
  keys not reached yet (`cfEphKey`); marking notes a flagged cell when it reaches it, and the next call visits what
  waited on it, so a chain of keys is followed in linear time. A minor collection looks only at the entries set with a
  young key or value since the last one.
- **WeakRef and FinalizationRegistry** hold their target in a box field the collector does not trace.
  `GCWeakRefHook` clears a target that died, updates one that moved out of the nursery, and drops table entries whose
  key died. A FinalizationRegistry cell whose target died marks the cleanup pending, and the event loop runs the
  registries' cleanup one job at a time (`RunWeakCleanup`), each followed by the microtasks it queued.
- **Kept objects** — A target `new WeakRef(target)` or `deref()` returned stays alive until the current job ends
  (ES2026 §9.11 AddToKeptObjects); the microtask loop and the host event loop empty the list before each job
  (ES2026 §9.10 ClearKeptObjects).

`GCSurvives` is what a hook asks: whether a cell lives on, updating the pointer when the cell moved. A hook must not
allocate.

## Contributor Rules

These hold for every native, built-in and host routine in `source/engine` and for embedders that touch `TValue`s.

- **A value in a Pascal local is stale after any allocation.** An allocation can run a minor collection, which moves
  every young cell it reaches and leaves the old address pointing at a forwarding record. That includes everything
  that can allocate: `NewString`, `StrFromUnicode`, `NewObject`, `NewPlainObject`, `NewArray`, `AddProperty` (it can
  grow the overflow slots), `ArrayPush`, and every call into JavaScript. Root a value before the allocation with
  `PushRoot`, read it back with `RootAt(TempTop - K)` after, and `PopRoots(N)` on every exit path. `PopRoots` stops the
  process (`RunError(204)`) on more pops than pushes.
- **Re-derive interior pointers too.** A `PObj`, `PStr` or `PValueArray` taken from a value is as stale as the value.
  Take it again from the rooted value after each allocation, as `Goccia.HeapSnapshot`'s reader does with
  `ObjOf(TableAt(I))` before every store.
- **A native's arguments are roots; its local copies are not.** The VM calls a native as
  `function(Args: PValue; Argc: Integer; var Res: TValue): Boolean` with `Args` pointing at value stack slots
  (`Args[0]` the receiver, `Args[1]` to `Args[Argc]` the arguments), which a collection updates. Read `Args[I]` again
  after an allocation instead of keeping it in a local. `Res` is the caller's variable, not a root in general: set it
  after the native's last allocation.
- **Use the store helpers, or call the barrier.** `SetSlot`, `ValueArrayStore` and `AddProperty` apply the write
  barrier. A direct store into a cell field needs `WriteBarrier` afterwards; without it a minor collection frees or
  moves a young value an old cell still holds.
- **State a unit keeps across runs is registered once per engine.** A threadvar or global `TValue` that must outlive
  one native call is registered with `AddRoot` (or `AddRootRange` for consecutive slots), guarded by
  `FirstInEngine`, so that a thread's next engine registers it again (`Goccia.Weak` and `Goccia.HeapSnapshot` do this).
- **Set-up ends with its intrinsics old.** `InitIntrinsics` (an engine's, and each new realm's) and a host's
  set-up (`TGocciaEngine.InstallHost` and `CreateHostRealm`: its globals and preludes) each end with a minor collection, so the cells they
  made, which threadvars such as `MapIterNextFn` point to, are in old space, which never moves, when a script runs
  (`scripts/engine/intrinsics-tenured-test.pas`). This is a safeguard, not leave to skip a root: the first rule
  still holds for every value. What a host makes after its set-up is young when the script starts, for example the
  testing and benchmark APIs, injected globals, virtual and native modules, and everything the test262 host builds
  (it calls `EngineInit`, not `InstallHost`).
- **Anything held outside the heap by address is updated in a hook.** A table or record that keeps a cell pointer the
  collector does not trace (a weak target, an ephemeron key) must check it with `GCSurvives` in a collection hook,
  or the pointer dangles after the cell moves or dies. Hooks run inside the collection and must not allocate.
- **Store the frame's PC before anything that can collect.** A collection clears the registers a frame will not
  read again, judged from the frame's PC ([Collections](#collections)), so a helper that allocates from FastLoop or
  compiled code is called with the PC past its instruction stored in the frame, or a register it still reads can be
  cleared. A new opcode is described in `GCInsRegs` (`Goccia.GCLive.inc`), with every register it reads (`R`) and
  writes (`W`, or `WLast` once every tier writes it after the last point where a collection can run),
  and in `GCJumps` and `GCFallsThrough` where it branches or does not go on; one `GCInsRegs` does not describe counts
  as reading every register. Compiled code that reads a register where its instruction does not (the optimizing
  tier's element receiver) asks `GCKeepsReg` whether a collection keeps it there.
- **Write `Argc` whole when you push a frame, and read it through `FRAME_ARGC`.** Its `FRAME_CLEARED` bit tells a
  collection that the frames below have not run since an earlier one cleared them. A push that left the bit would leave
  a dropped value in the caller's registers. Heap verification checks it: it walks every frame and stops when one
  below a marked frame still has a register to clear.
- **Stress covers compiled code too.** Under `--gc-stress` the baseline JIT builds array literals through its helper
  and the optimizing tier does not allocate objects inline, so those allocations go through `AllocCell` and its
  collection as well.
- **Keep the stress run green.** A change near allocation, rooting or the barrier runs `scripts/engine/gcstress.sh`
  ([below](#gc-stress-and-verification)); a missed root usually shows there long before the default nursery shows it.
  Green is exit status 0.

## Memory Ceiling

`HeapCeiling` (per engine thread, in `Goccia.Core`) bounds the heap. It is set from `--max-memory=<bytes>`, the
`max-memory` key of `goccia.json`, or `TGocciaEngine.MaxMemory`; without one it is `DefaultHeapCeiling` (`Goccia.HostAPI`):
half of `GetAvailableMemoryBytes` (`Goccia.MemoryDetection`: the smallest memory limit of the process's own Linux cgroup and of each cgroup above it,
such as a `systemd-run` scope or a container, when one is set, else physical memory), at most 8 GB on a 64-bit build or 700 MB on a 32-bit one. Where neither can be read, the default is that cap. The process reads it once, at the first engine that needs it, and every later engine and run takes that value.

What counts against the ceiling is old space (`GCOldBytes`) plus the external bytes charged to it. The shared
counter covers SharedArrayBuffer blocks and a sandbox search's native working memory. Each engine also tracks
its own `THeapExternalCharge` reservations, including retained RegExp programs and matcher storage and the text
buffers of `Array.prototype.join`, `JSON.stringify` and `String.prototype.replace` while they build, and what the
host keeps because of the script until the engine ends (`HeapKeepForHost`), such as printed lines. And it charges
its own structures for keys and layouts (`HeapNativeCharge`): atoms, key atoms and symbols, which live as long as the
engine (`HeapPermanentBytes`), and each shape's record and the key, flag and hash arrays it owns (`ShapeRecharge`),
given back when the shape is freed. The built-ins' share of these and of old space sets the smallest ceiling a
short script runs under: on darwin-arm64 about 0.95 MiB for one that uses neither Temporal, Intl nor the web
platform's deferred globals, which are set up on their first use
([ADR 0266](adr/0266-temporal-and-intl-are-set-up-on-their-first-use.md),
[ADR 0269](adr/0269-the-web-platform-is-set-up-on-its-first-use.md)), about 1.3 MiB once it uses Temporal, and about
1.93 MiB with that deferred set-up off (`GOCCIA_LAZY_SETUP=0`).

The engines of nested sandbox runs share one limit (`THeapShare`): the ceiling of each is what the others leave free.
Before one of them is refused memory, `HeapMakeRoom` collects those that wait for it
([ADR 0400](adr/0400-the-time-and-instructions-of-nested-sandbox-runs-are-their-caller-s.md)). An engine that waits counts for
what its nursery's cells can take in old space (`HeapHeldBytes`, by `PromotedAtMost` below), since that collection, or
the next one once it goes on, moves them there. One that waits where it cannot be collected, such as in a console or
audit callback of the host's, therefore keeps up to another 1.125 times its nursery's used part from the others.

Under a ceiling the nursery holds no more than what fits in the room the ceiling leaves free once its cells are in old
space, except near the floor below. A cell takes its size class there, less than twice what it took in the nursery
(1,032 bytes take 2,048). The cell whose allocation finds the nursery full, at most a sixteenth of the nursery's bound,
is made after that collection and comes on top. So `NurseryFitCeiling` sets the nursery's bound to 8/17 of the room, a
little under half, between old space plus external bytes and the ceiling, at least 64 KiB (`NURSERY_MIN_ROOM`) and at
most the nursery's size, after each minor collection and where a host sets the limit. Old space and the charged bytes
also grow without a minor collection: a cell allocated directly in old space, a charge for native storage
(`THeapExternalCharge`, a SharedArrayBuffer's block, a sandbox search's memory) and a structure charge. After each, on
the thread that made it, `NurseryFitDown` lowers the bound to 8/17 of the room left, with the same floor, never below
the cells the nursery holds; `HeapInit` fits it too, for a limit set before the heap. A cell allocated directly in old
space runs the minor collection first when old space, twice the nursery's used part and an eighth more
(`PromotedAtMost`), the charged bytes and the cell together would pass the ceiling, and the major collection after it
when they still would (an allocation that may not collect, `NewObjectNoGC`, only fits the bound, so the next allocation
that does not fit collects). So the minor collection, and the major collection that tests the limit after it, run
before the heap can pass the ceiling. Within 136 KiB of the ceiling the bound stays at 64 KiB, or at the whole nursery
when that is smaller (`GOCCIA_NURSERY_KB` below 64): there the nursery's cells can take the heap past the ceiling, by
less than 64 KiB while they are in the nursery and less than 128 KiB once the minor collection has moved them, before
the major one tests the limit. A bound fitted closer would collect at nearly every allocation and start most cells in
old space. A structure charge that takes the heap past the ceiling sets the nursery's bound to its top, so the next
allocation runs those collections. A cell that only the cut bound makes look large is measured again after them, so a
small cell never starts in old space. Once charges take the heap past the ceiling again by a sixteenth of it more than
the last major collection left, they ask again. A refusal can leave the heap a few bytes within the
ceiling. After a refused reservation's collection, and again after the one that measures [what the script
holds](#the-row-of-refusals), charges ask 64 KiB past what it left (`HeapSpareCharges`), so that a new shape in the
script's catch block is not refused as well. Atoms and symbols are never freed, so once they alone pass the ceiling the charge marks the refusal at once,
without a collection.

### Refusal at the next safe point

The engine's allocator cannot fail: every native and VM operation that allocates assumes it succeeds. The limit therefore
refuses at the next safe point, not at the allocation
([ADR 0185](adr/0185-g2-refuses-memory-at-the-next-safe-point.md)):

1. A major collection that leaves old space and the external bytes over the ceiling calls `GCLimitHook`, which is the
   VM's `MemoryLimitHit`. So does a cell allocated directly in old space when the collection before it could not make
   room. The hook marks a refusal pending, sets the thread's `Interrupt` and drops the frame bound to 0, and the JIT is
   blocked until the limits are disarmed.
2. The next back edge or call sees the interrupt and throws a catchable
   `RangeError: Allocation failed: GC heap size exceeds the configured memory limit`, with the suggestion to call
   `Goccia.gc()` or raise `--max-memory` (`DeliverMemoryRefusal`). Compiled loops poll the same `Interrupt` at every
   back edge. A refusal met at a call with at least 1,024 frames on the stack is the call stack's:
   `RangeError: Maximum call stack size exceeded`, with the stack-memory suggestion. A refusal pending when an
   async function is called is thrown to the caller. One that comes from what the call itself allocates before the body
   starts, such as its promise, rejects that promise, so a loop that drops the promises can end after eight refusals
   (step 4) without its `catch` having seen one. A refusal met where a job
   resumes an async function or an async generator at an `await`, before its frame is back on the stack, is thrown
   into it at that `await` (`AsyncStep`, `AsyncGenResume`), so its own `try`/`catch` sees it as it sees one met inside
   it.
3. A deadline already passed wins: the timeout aborts the run instead.
4. Eight refusals in a row (`MEM_STRIKES_MAX`) end the run past every handler with `Live heap of N bytes exceeds the
   memory limit of M bytes` (`AbortKind` 3; GocciaRunner's JSON report names it `MemoryLimitError`), as [counted
   below](#the-row-of-refusals).

The error therefore lands at a loop head or a call rather than at the allocating expression, and an allocation-heavy
native finishes before the refusal. A promise job whose handler is a built-in meets neither, so the job itself looks
for a refusal, a spent time limit or a stop before it calls the handler
([#3747](https://github.com/frostney/GocciaScript/issues/3747)): the error rejects the promise that the handler's
result would have settled, and a callback that `queueMicrotask` queued throws it. A job that settles a promise with
another promise, and one that loads an import, look too, and reject that promise. Making the refusal's own error does
not refuse again, and `LimitsDisarm` drops a refusal the run never reached a safe point for.

### The row of refusals

A script that catches every refusal and keeps what it holds must still end, whichever built-in refuses it and whether
or not it calls `Goccia.gc()`. So the row is counted by what the *script* holds
([ADR 0423](adr/0423-the-memory-limit-counts-a-refusal-by-what-the-script-still-holds.md)), which the refused request's
own collection cannot tell: a running built-in's buffer and half-built result are still live in it.

- `CountMemoryRefusal` notes the refusal and how many bytes too few that collection left.
- Where the error reaches a frame of the script's, `Execute`'s `LThrow` runs one more full collection
  (`SettleMemoryRefusal`). The built-ins the error came through are gone by then, while the frame still has what the
  script was building. An error that leaves one script function through a built-in into another is measured again
  there, at most `MEM_SETTLES_MAX` times and where it is caught.
- The engine's own JavaScript, such as `console.log`, is a built-in like the others: `MemoryRefusalLeaves` ends its frames
  first, and clears the registers of the call that threw.
- A refusal that reaches no frame of the script's, such as a `fetch`'s that rejects its promise, is measured before the
  next job starts (`MemoryRefusalBetweenJobs`), so before a callback hears of it.
- That collection marks every cell the script holds (`HeapHeldMark`), and the sweeps after it add up the marked cells
  that die. The marks count to three refusals (`HELD_LONG`). A refusal's own error (`ofRefusal`) is left out at the first
  three.
- The next refusal, or a collection before it, starts a new row when the script has let go of enough (`MemoryLetGo`):
  - Of what it had held for three refusals or longer, at least what the last request lacked, however little that is. A
    cache's old entry counts here.
  - With younger memory and shared buffers, at least that much too, and at least 1 KiB (`MEM_ROUND_BYTES`). The function
    and the arguments that each round makes for its call, and drops, are less.
  - A script that holds more than before, and more than the limit, has let go of nothing: a list that grows drops its old
    elements each time.
  - A refusal at a safe point counts as lacking a single byte (`MEM_LACK_UNKNOWN`). How far that collection was over the
    limit depends on how much had been allocated since the one before it, and says nothing of how little would have done.
- A refusal also starts a new row when the script holds less, by however little, than at every refusal of the row before
  it. So does one where it holds less than at each of the last three (`MemHeldLast`) and dropped something it had held for
  three: an error that it keeps from the row's first refusals on would hide a queue that gives up one entry at a time.
- Every other refusal is one more, and the eighth ends the run.
- A row belongs to one run of one engine: `LimitsDisarm` drops it, and it moves with its engine's state.

**The memory limit is not the end of every loop.** A script can run on when it makes 1 KiB or more in each round and drops
it, such as a list it builds, a log of its last few messages, or the promises of several async functions. At a safe point
it also runs on when it drops anything it had held at three refusals, such as the array and iterator of a loop that tries
each call three times. What it holds does not tell it from a cache that evicts and refills. Its memory stays within the
limit; the time and instruction limits end it.

### Gated growth points

The engine has no growth gate. Array elements and overflow property slots are ordinary heap cells, counted and collected
like any other. Their growth stops doubling near the limit: when twice the capacity would not fit, an array's elements
and an object's overflow slots grow to what they need and a sixteenth more (`GrowValueCap`). The old elements and the
new ones are live together while they are copied, so a list that a script decides the length of grows in one of two
ways:

- **Reserved.** Where the operation can throw, the growth is reserved before it is made and before anything changes
  (below), so a refusal is a `RangeError` that leaves the list as it was. An array a script grows, by an index, a push,
  a splice, an unshift, a spread, a longer length or `Object.defineProperty`, grows this way, and so does the array a
  native collects its results in.
- **In segments.** Where the owner cannot fail (settling a promise, `await`, `then`, `AddToKeptObjects`), the list is
  a chain of segments (`Goccia.ValueChain`): a value array of 4 values, then each twice the one before, up to 507. A
  segment is never copied, and is small enough to start in the nursery, so one more value adds at most a cell the
  nursery's bound holds, and the [refusal above](#refusal-at-the-next-safe-point) stops the script. The reactions of a
  pending promise from the second on, the rejections with no handler, the about-to-be-notified list and the rejection
  tasks, the errors queued callbacks threw, an async generator's waiting requests, a job's `WeakRef` targets and the
  imports that wait for a module's source are such chains
  ([#3715](https://github.com/frostney/GocciaScript/issues/3715),
  [#3712](https://github.com/frostney/GocciaScript/issues/3712)). The job queue has segments of its own
  ([Synchronous Microtask Queue](architecture.md#synchronous-microtask-queue),
  [#3669](https://github.com/frostney/GocciaScript/issues/3669)): it never copies its jobs, and settling a promise
  allocates nothing in proportion to its reactions.

[ADR 0403](adr/0403-a-list-whose-owner-cannot-fail-grows-in-segments.md) has the choice between the two.

An object's property slots are reserved as well, with its shape's names, flags and hash, each of which doubles
([#3748](https://github.com/frostney/GocciaScript/issues/3748)). `ReserveProperty` (`Goccia.VM`)
looks at an object of 64 properties or more (`WIDE_SHAPE_KEYS`), before an assignment, `Object.defineProperty`, a
computed key, a class's public or private field or a global binding adds one, and for each property of an object that a
spread, `JSON.parse` or another native builds from what the script gave it (`DefineOwnChecked`). Below 64, what grows
is a small cell, and adding a property costs one comparison more. The engine's own set-up adds its properties with
`DefineOwn`, which reserves nothing. An `arguments` object that becomes an ordinary one reserves its slots, its shape and
the text of each index at once: a name stays for as long as the engine does, so a refusal after they are made could not
give that memory back.

Another prototype, other attributes of a property and the end of extensibility give such an object a new shape record,
so that inline caches miss. The record takes the old one's arrays (`ShapeFork`), which are never made twice. A
function's `prototype`, which goes before the properties that were added first, is made when the function is about to
pass 64 properties, or at the next growth after that.

Nothing can refuse a name its place in the table of all names, so that table doubles only once the larger one fits
under the limit beside the old one (`AtomGrowsNow`). Until then it fills up further, and the names themselves use up the
rest of the limit first.

In the same way nothing can refuse a property its shape. Objects that each start with another name make the transitions
of the shape they start with grow. While a larger table does not fit, that shape records no further transition
(`EdgeFits`), and an object that would need one gets a dictionary: a shape of its own, which a major collection frees
once the object is gone. Once there is room, the next such object records its transition again
([ADR 0454](adr/0454-an-object-whose-shape-transition-has-no-room-gets-a-dictionary-shape.md)).

What the next major collection would free still counts as used, so a script that leaves much garbage can get such
dictionaries before the limit is really used up. With a few KB of room left, every one of these objects charges a
dictionary that only a major collection frees, so there is one every few dozen objects, and the script is slow. The
objects made in that state keep their dictionaries: the inline caches remember a read of one for that object alone, and
a store to an ordinary property never.

A concatenation's string buffer is reserved first
(below), and when twice the result does not fit, before any collection or after the one that reserving the result runs,
it is the result and half the room left beside it (`ConcatBufferCap`). Each regrowth copies the string while the old
buffer is still alive, so no buffer past half the room can grow again: a run of appends near the limit regrows a few
times and is then refused, rather than copying the string, and collecting, at every append.

What the engine has instead are **explicit reservations**: before an allocation whose size the script chose and that the
engine can refuse cleanly, a native calls `HeapReserve(Bytes)`, or `ReserveHeap(Bytes)` (`Goccia.VM`), which throws the
refusal itself. It succeeds when the bytes fit under the ceiling; otherwise it collects and tests again: a minor
collection when only the rounding of the nursery's cells keeps the bytes out, and a full one when they do not fit
after it or would not fit beside the heap as it stands.
A reservation that still does not fit is a catchable `RangeError` at once, with the same suggestion as a refusal at a
safe point (`ThrowMemoryLimit`). When its collection ended within the limit, the reservation is recorded
(`ReserveRefusedBytes`), and once its refusal reaches the script, through `ThrowMemoryLimit` or a fetch's rejected body
(`NoteReserveRefusal`), it counts toward [the eight](#the-row-of-refusals) as one at a safe point does. The last in that
row ends the run, past every handler, with `An allocation of N bytes does not fit under the memory limit of M bytes`. A
native that retries a smaller request and fits (a builder's halved growth) clears the record, so nothing
counts. A request larger than the limit itself never counts, so a script that keeps asking for one runs on; one a little
smaller that the engine's own baseline already leaves no room for does count
([ADR 0210](adr/0210-a-refused-reservation-counts-toward-the-memory-limits-end.md)). The callers are `ArrayBuffer` and typed array construction (the bytes, or a resizable
buffer's maximum), `SharedArrayBuffer` blocks (`Goccia.Atomics`), a `Response`'s body, URL, status text and headers
(`Goccia.Fetch`), the sandbox's file reads and search memory (`Goccia.Sandbox`), an array's elements allocated at once
(`ArrayCreate`, `new Array(n)`), a call's argument list of more than 496 values, in the array a rest parameter, an
arguments object, `bind`, `Reflect.apply` or a Proxy trap gets, and the two arrays a typed array's `sort` goes through
(`ReserveElements` in `Goccia.VM`), the growth of an array a script grows, to the capacity `GrowValueCap` gives:
`push`, an element stored or defined at its end, `unshift`, `splice` and a longer `length`, and a spread into an array
literal, whose growth for one array is made once, for all its elements
(`EnsureElementsCapChecked` and `ArrayPushChecked` in `Goccia.VM`,
[#3655](https://github.com/frostney/GocciaScript/issues/3655)), a copy's result before it reads its source (`toSpliced`, `toReversed`, `toSorted`, `with`,
`Array.from` of an array-like: past `ArrayDenseMax` every index of the result costs `SPARSE_INDEX_BYTES`), the
strings `String.prototype.repeat`, `padStart` and `padEnd` build in the heap and `join`, `JSON.stringify` and
`replace` copy from their buffers, a substring of 32 or more code units copied out of a string built by
concatenation (`SubString`, which `slice`, `substring`, `substr`, the trims, `split`, a RegExp match's results and
the legacy `RegExp.lastMatch` family reach; `SubStringValue` throws its refusal, and a `match` with the `g` flag
throws it itself once `lastIndex` is set), the new buffer a concatenation of more than 512 code units grows into
(`ConcatStrings`, which `+`, `concat` and template literals reach; `ConcatStringsValue` throws its refusal; a
shorter result's buffer has the least capacity, 1,024 code units, and is made at once, as a short string is; the
room beyond the result, after it for appends and before it for a run of prepends, is part of what is reserved, and
is at most the result's length when the result is longer than 512 code units), an array that a native loop grows by as much as the
script's input decides, with no safe point between its steps (`ArrayPushReserved` and `EnsureElementsCapReserved`:
the boundaries `Intl.Segmenter`'s `segment` lists, `Array.prototype.concat`'s result when it appends an array's
elements at once, the values list of `Promise.all`, `Promise.allSettled` and `Promise.any`, the `errors` list
`AggregateError` builds from an iterable, the keys `Object.keys`, `Reflect.ownKeys`, `for...in` and their relatives
list, the parts of `split`, the matches of a `match` with the `g` flag, the parts of `Intl`'s `formatToParts`, the values `sort` and a typed array's `from`
and `filter` collect, and an array `JSON.parse` reads with the records its reviver needs; each of these loops but
`concat`'s and those of `JSON.parse`, `match` and a `split` by a RegExp, which look once in 1,024 steps, and
`Promise.race`'s, also polls the limits at each step; `ArrayPushChecked` and `ThrowMemoryLimit` throw the refusal), a `Map`'s or `Set`'s entries
and index as `set` and `add` grow them (`MapAppend`; the constructors' loop over an iterable polls at each step too),
and a
string a native builds outside the heap and then copies in, such as the results of the case conversions,
`toWellFormed`, `normalize`, the URI functions, a RegExp replacement, `Error.prototype.toString` and
`Object.prototype.toString`, the host functions' results, and the copy of a specifier that an import or
`import.meta.resolve` hands to the host-module lookup (`StrFromUnicodeChecked` in `Goccia.VM`, which throws its
refusal), and an engine error's message of more than 4,096 code units, such as one that quotes a
property key the script made, with the stack that repeats it (`ThrowError`, which throws the limit's `RangeError`
in its place). A string cell small enough to start in the nursery (no larger than a sixteenth of the
nursery's bound) is not reserved: the string reservations (`HeapReserveString`, `HeapReserveCell`) succeed for it at
once and leave it to the nursery's bound, which keeps the nursery within the room the limit leaves except within
136 KiB of it ([Memory Ceiling](#memory-ceiling)). A reservation counts the nursery's used part twice and an eighth
more, as what it can take in old space. `HeapReserve` collects, so the caller's values must be rooted, as for any allocation.

For storage outside the collector, `THeapExternalCharge.TryGrow` reserves and records bytes against the owning
engine. Release the charge when freeing the storage. This includes failed construction and replacement of a buffer.
RegExp uses preflight checks for compiler and optimizer workspace and keeps charges for the resulting program and
matcher while the compiled pattern is cached. A pattern stays cached while a RegExp uses it: a major collection
marks the pattern of each RegExp it finds alive, as it marks a dictionary shape, and then frees the patterns it left
unmarked, with their charges. A refusal runs a major collection before it gives up. Native code that uses a pattern
no RegExp holds, such as a string pattern's `search`, pins it for as long as it may collect. Matcher growth uses the
non-collecting check while it reads the subject through a raw pointer. A refusal stops the match, and the caller
collects for the bytes it asked for, with the subject and the RegExp rooted, then matches again.

**What the ceiling does not bound.** It bounds the collected heap and the charged bytes, not resident memory.
Function templates, bytecode, the WeakMap and WeakSet tables, the list of live `WeakRef`s (8 bytes each), the parser's
AST, the native allocator's free blocks and
the heap's free space are outside it, and old-space pages are kept until the engine ends, so a heap that shrinks after
a collection keeps its pages for reuse. In ADR 0202's measurements a refused run peaked at 1.3 to 1.6 times the
ceiling above the process's own baseline (near 20 MB for GocciaRunner). A host that needs a hard ceiling on the process imposes one outside it, with
an operating-system limit.

### What `bytesAllocated` tracks

`Goccia.gc.bytesAllocated` (`HeapUsedBytes`) is old space plus the nursery's used part: the size-class bytes of every
old cell, whole large cells, and every byte bump-allocated in the nursery since the last minor collection, garbage
included until a collection frees it. It does not include charged external memory, which counts against the ceiling all
the same, nor anything [outside the heap](#heap-layout).

`TGocciaEngine.Memory` reports the same figures to a host (`TGocciaMemoryStats`): `LiveBytes` (`HeapUsedBytes`),
`PeakLiveBytes` (the most the heap held at a collection or a direct old-space allocation, `HeapPeakBytes`),
`AllocatedBytes` (every byte allocated since the engine was made, `HeapAllocatedBytes`), `LimitBytes` and
`Collections`. A CLI's JSON report shows them under `memory.gc` ([Engine README](engine/README.md)).

### Teardown

`EngineDone` (`Goccia.Engine`) frees the thread's engine: `VMDone` releases the VM's stacks and roots, then `HeapDone`
frees every page, large cell, the nursery, the atoms, the key atoms and every shape, without running anything per
cell. Function templates and lazy sources go after it. Nothing from the engine may be used afterwards, and the
next `EngineInit` builds a new heap (`FirstInEngine` tells once-per-engine set-up to run again).

### Threading model

Every piece of engine state, the heap included, is a threadvar, so values never cross threads
([Engine README](engine/README.md)). A thread can have several engines, each with a heap, roots and limit of its own:
those of an engine that is not current are saved with it, and a collection only ever sees the current engine's
([ADR 0387](adr/0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md)). Each engine has its own `HeapCeiling`:
GocciaTestRunner's workers each set the limit for the file they run, and an agent thread (`Goccia.Agent`) takes its
starter's. The limit is per engine, so N workers may hold up to N times it.

`HeapExternalBytes` is the exception: it is one process-wide counter, updated with interlocked adds, because a
SharedArrayBuffer block is shared between threads and released when its last holder lets go. Every thread's limit
test counts every thread's external bytes.

## JavaScript API

| Property | Type | Description |
|---|---|---|
| `Goccia.gc()` | `function` | A full collection, the nursery first; returns `undefined` |
| `Goccia.gc.bytesAllocated` | `number` | Old space plus the nursery's used part, garbage included (read-only getter) |
| `Goccia.gc.maxBytes` | `number` | The ceiling in force (read-only getter) |
| `Goccia.gc.suggestedMaxBytes` | `number` | The default ceiling, `DefaultHeapCeiling`, from the memory available when the process first asked for it (read-only getter) |

The functions come from `Goccia.HostAPI`'s natives and the getters from the host prelude (`source/engine/prelude/host.js`).
The ceiling changes only from the host: `--max-memory`, `goccia.json` or `TGocciaEngine.MaxMemory`.
`Goccia.build.gcStress` is `true` while one of the run-time switches below, `--gc-stress`, `--gc-verify` or
`GOCCIA_GC_VERIFY`, is on ([ADR 0241](adr/0241-goccia-build-gcstress-follows-the-run-time-switches.md));
the engine has no stress build.

## GC Stress and Verification

A rooting bug shows only when a collection lands between the allocation and the stale read, which an 8 MiB nursery
makes rare. The engine's binaries make it certain at run time instead of in a separate build, except for an object
a normal run still has young when the window opens, which `GCStressAt` covers (below). The command-line flags belong to the
`goccia` host (`source/engine/goccia.dpr`, built by `lwpt build engine` into `build/engine/goccia`); GocciaRunner and the
other applications do not take them. `GOCCIA_NURSERY_KB` and `GOCCIA_GC_VERIFY` reach every host (below).

| Setting | Effect |
|---|---|
| `--gc-stress` | Every nursery allocation runs a minor collection, and every eighth minor collection a major one too (`GCStress`) |
| `GCStressAt` (`Goccia.Core`, set with `GCStress`) | N > 0: a single minor collection, at the Nth nursery allocation from then on, after which `GCStress` goes off; no major collection is forced meanwhile. `--gc-stress` collects at every allocation and so tenures each object at the allocation after its own: an object a normal run still has young when code copies it into a local, with an allocation between its making and that copy, is already old under `--gc-stress`, and the collection inside the window does not move it. A sweep over N puts the one collection at each point of a run while everything made before it is still young (`scripts/engine/new-field-init-collection-test.pas`). For one engine thread at a time; N counts only the nursery allocations through `AllocCell` that did not collect anyway, so code the JIT or the optimizing tier compiled before `GCStress` was set, which allocates inline, is not counted |
| `--gc-verify` | Before each minor collection, checks that every old cell pointing into the nursery is remembered and walks the nursery's cells; then, before the collection follows a nursery pointer, that it leads to the start of one of them: each root, each remembered cell's fields and each field of every cell the collection copies; of every old cell, when the collection before was refused memory and left cells in the nursery. A pointer to a cell a collection moved leads past the nursery's used part, or into the middle of a cell once the nursery has refilled; the write barrier, in the interpreter and in compiled code, also tests the nursery pointer it stores against the used part's end, the one test that catches such a pointer stored right after a collection, while the nursery is empty. Every test looks at the nursery's whole memory (`NurseryEnd`), also where a heap near its memory limit has lowered the bound that allocations keep to (`NurseryLimit`). After each collection, checks that no live cell points into the nursery or at a freed cell, and fills the emptied nursery with `$DB` (`GCVerify`). Not tested: the entries that weak collections, weak references and finalization registries visit. Not found: a pointer that by chance leads to the start of a new cell, and one whose run ends before the next collection when the barrier did not test its store: it went into a young cell, into an old cell already remembered, or into a root, or was copied into a cell together with other values. A failure prints the cell and field, or the root, to stderr, then the `Engine fault:` diagnostic, and exits with status 70 (`scripts/engine/gc-verify-stale-test.sh`; `scripts/engine/heap-verify-test.pas` plants a fault in each kind of field that the check of the whole heap reads) |
| `GOCCIA_GC_LIVENESS=0` | A collection no longer clears the registers a frame does not read again, so every register of a live frame is a root again (`GCLiveOn`, read once per process at the first collection). A measurement aid: it shows what the clearing costs and which values only it frees ([ADR 0394](adr/0394-a-collection-keeps-only-the-registers-a-frame-still-reads.md)) |
| `GOCCIA_NURSERY_KB=<n>` | A nursery of n KiB, so minor collections come every few kilobytes; `GOCCIA_NURSERY_MB` sets it in MiB. `Goccia.Engine` reads it once at start-up into `EngineNurseryBytes`, so every host's engines take it: `goccia` and `goccia --test`, GocciaRunner, GocciaTestRunner and the other applications, and the test262 host (`Goccia.Test262`). It wins over `GOCCIA_NURSERY_MB`. A value that is not a positive whole number, or is more than the build's `SizeInt` holds, leaves the default without a warning, so a stress run with a mistyped value runs unstressed: its JSON report's `memory.gc.collections` shows it |
| `GOCCIA_GC_VERIFY=<any value>` | `--gc-verify` for every host. `Goccia.Engine` reads it once at start-up into `GCVerify`, so GocciaTestRunner and the other applications, which take no `--gc-verify`, verify the heap as `goccia --gc-verify` does, and so does the test262 host. The empty string leaves verification off |
| `GOCCIA_HOST=1` | Installs the hidden `GocciaHost` object, whose `gc()` collects at once, for the regression scripts |

`scripts/engine/gcstress.sh [KB]` runs the full stress pass and writes `build/engine/gcstress.txt`, printing the count of
`OK` lines and every `BAD`, `FAIL`, `TIMEOUT` or `LEFT OUT` line (it needs `lwpt build engine testrunner`, and
`./fixtures/ffi/build.sh` for the FFI test files):

1. Every Web Tooling digest bundle (`GOCCIA_WT_DIR`) and JetStream bundle (`GOCCIA_JS_DIR`) with `--gc-verify` under a nursery
   of KB KiB (default 256), plus the AWFY bundles (`GOCCIA_AWFY_DIR`, optional) without `--gc-verify`, whose heap walks
   would take hours. A Web Tooling bundle passes when its `DIGEST` line matches `scripts/engine/digests.txt`. A bundle
   that exits with anything but 0 is `BAD`, and one that runs past 3600 seconds is `TIMEOUT`.
2. Each script in `scripts/engine/regress` with `--gc-verify` under 16, 64 and 128 KiB nurseries, with `GOCCIA_HOST=1`; a first
   line `// goccia-flags: ...` adds flags (`--gc-stress` among them). Each prints `ok` last and exits 0, or is `BAD`; a run
   past 1800 seconds is `TIMEOUT`.
3. `scripts/engine/gcstress-tests.py`, which runs every test file under `tests/` through GocciaTestRunner twice, under
   its `goccia.json` as the suite's CI runs it: as is, and with a 16 KiB nursery and `GOCCIA_GC_VERIFY=1`. A file whose
   plain run passed and whose stressed run differs or crashes is `BAD`; the passed and skipped tests are compared
   together, since `GOCCIA_GC_VERIFY` makes `Goccia.build.gcStress` true and a file may skip a large case under it. A
   file whose plain run did not pass is `FAIL`: two runs that fail alike agree, so it was not checked
   ([ADR 0300](adr/0300-the-test-file-sweeps-run-gocciatestrunner-and-fail-a-file-that-fails-plainly.md)). A stressed run
   past 600 seconds is `TIMEOUT`: no finding (verifying the heap at every collection is slow), but not checked either.

Its exit status says how the pass ended:

| Exit status | Meaning |
|---|---|
| 0 | Every part ran, and everything passed; the AWFY bundles count only when `GOCCIA_AWFY_DIR` is set |
| 1 | At least one `BAD` or `FAIL` line, whatever else is missing |
| 2 | No `BAD` or `FAIL` line, but the pass is incomplete: a `TIMEOUT` line, a `LEFT OUT` line, a report that could not be written, or a run that could not start, such as one without a built engine |

`LEFT OUT` names a part that did not run, or not to its end, and the reason: `GOCCIA_WT_DIR` or `GOCCIA_JS_DIR` is not
set or holds no bundles, `GOCCIA_WT_DIR` lacks one that `digests.txt` lists, `GOCCIA_AWFY_DIR` is set and holds none, a
bundle or script gave no result, or `gcstress-tests.py` ended without one. The other parts still run. To check only test files, run `gcstress-tests.py` by itself, which exits 1 for a
`BAD` or `FAIL` file and 0 otherwise, also when a file is `TIMEOUT`. A `TIMEOUT` file is checked when it passes on its
own without the 600 seconds, as below with `--timeout=0`.

To reproduce one finding:

```bash
lwpt build engine testrunner
GOCCIA_HOST=1 GOCCIA_NURSERY_KB=16 ./build/engine/goccia --gc-verify scripts/engine/regress/closure-alloc.js
GOCCIA_NURSERY_KB=16 GOCCIA_GC_VERIFY=1 ./build/GocciaTestRunner -P tests/built-ins/Goccia/gc/deep-object-chains.js
```

The gate that runs this, and when to run it, is described in [Engine README — Gate](engine/README.md#gate).

## Related Documents

- [Engine design](engine/design.md) — values, cells, the heap and shapes
- [Engine README](engine/README.md) — limits, reports and the gate
- [ADR 0185](adr/0185-g2-refuses-memory-at-the-next-safe-point.md) — the memory limit's refusal at the next safe point
- [ADR 0210](adr/0210-a-refused-reservation-counts-toward-the-memory-limits-end.md) — a refused reservation counts toward the limit's end
- [ADR 0423](adr/0423-the-memory-limit-counts-a-refusal-by-what-the-script-still-holds.md) — the row of refusals is counted by what the script holds
- [ADR 0389](adr/0389-a-read-of-a-key-no-object-holds-makes-no-atom.md) — a read of a key no object holds makes no atom
- [Heap Snapshots](heap-snapshots.md) — writing what a value reaches and restoring it in a fresh engine
- [Embedding](embedding.md) — `TGocciaEngine` and its limits
