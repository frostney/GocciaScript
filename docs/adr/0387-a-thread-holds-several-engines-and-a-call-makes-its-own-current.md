# A thread holds several engines, and a call makes its own current

**Date:** 2026-12-27
**Area:** `engine`, `embedding`
**Refines:** [ADR 0274](0274-engine-clone-from-a-verified-image.md), whose `thread-owned` threadvars are now sorted into
the thread's and those a host sets before its engine exists; [ADR 0362](0362-a-host-holds-an-engine-s-values-through-counted-handles.md),
whose handles now find their engine on a thread of several; [ADR 0193](0193-fetch-requests-past-the-worker-cap-wait-their-turn.md),
whose cap of 16 running requests is now an engine's instead of its thread's. Their other decisions stand.
**Related:** [Several engines on one thread](../several-engines.md),
[Thread state](../core-patterns.md#thread-state),
[ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md),
[#3513](https://github.com/frostney/GocciaScript/issues/3513), [#823](https://github.com/frostney/GocciaScript/issues/823)

## Context

An engine's state is its thread's threadvars (`Goccia.ThreadState`), so a thread had one engine at a time. A second
`TGocciaEngine.Create` on it overwrote the first without an error. A program that embeds the engine as a library
(#823) cannot always give each engine a thread: its own thread may be the only one that may touch its data, and a
plug-in of a program that already embeds the engine does not know what else runs on its thread. A script of one engine
that calls a host function which uses another engine is ordinary there.

Moving the state out of the threadvars into a record that every routine takes was not considered again: threadvars at
a fixed offset from the thread's base are what the interpreter and compiled code are built on, and they cost about what
globals do.

## Decision

A thread has any number of engines, and one of them is current: the threadvars are its own. `Goccia.EngineSwitch` saves
the threadvars of the engine that is left in a block of memory and loads those of the one that is used.

- **A call changes the engine, not the host.** Every method of `TGocciaEngine` and every routine of `Engine.Values`
  makes its engine current. When it took the thread from an engine that is itself inside a call, it gives the thread
  back as it ends, however it ends. When it did not, its engine stays current: a host that stays with one engine for a
  while changes once. A callback from native code finds its engine in the same way. What is built on these, the shared
  library and the C interface, needs nothing of its own.
- **The only engine of a thread pays one comparison for each call.** Its state is never copied, and the memory for it
  is first taken when a second engine is made.
- **Each threadvar is sorted by a mark where it is declared.** Without one it is the engine's and moves. `pre-engine` is
  for what a host may set before the engine exists: a file source, a sandbox. It moves too, but an engine image
  (ADR 0274) does not hold it. `thread-owned` is the thread's: the native stack's bounds, a profiler that the host
  installed, and tables of what holds for every engine, such as the compiler's of Pascal classes. All three kinds are
  registered by name, so what is in none of them is a mistake that a test finds.
- **A stop follows its engine.** The timer thread and an abort handle store into two threadvars of the engine they
  stop. As the engine leaves the thread they are pointed at the saved copies, and back as it returns, and a stop that
  came in between is carried over. A deadline is the clock's: it passes while another engine runs, and ends its own
  engine as soon as that one goes on. It never ends the other one.
- **The native stack is the thread's.** An engine that is used inside another's call starts from how deep that one is,
  so calls back and forth end in a `RangeError` as recursion in one engine does.
- **What cannot work is refused by an error**: to free an engine that is inside a call, to run an entry of one from
  further inside, to make an engine current inside another one's call, and to turn a handle into a raw `TValue`, or
  one into a handle, for an engine that is not current. Calling a function of an engine further up the stack through
  its `Values` works, as it does from a function of its own. An engine stays on the thread that made it.
- **No process-wide cache may name an engine's memory.** The compiled `instanceof`'s was one: it now belongs to the
  engine.

`EngineInit`, which the engine's own programs use, still makes a thread's only engine, and refuses a thread that has
one.

## Alternatives

- **Leave the change to the host** (`MakeCurrent` before each use). One forgotten call mixes two heaps. `MakeCurrent`
  exists for code that uses the engine's own routines, and `Engine.Values` checks for it.
- **Give the thread back after every use**, also between two calls from outside. Two changes for every use of an engine
  other than the first, for a state that nobody reads.
- **Skip what is clean.** Of the 14.6 KB that a change moves, 8.7 KB are zero for an engine that has run little. Finding
  that out means reading every byte, which is most of what a copy does. Two other things made a change about five times
  faster: the compiler's tables of Pascal classes, 60 KB that no engine differs in, stay with the thread, and a unit's
  threadvars that lie side by side are copied as one range.
- **A thread for each engine**, with calls handed over. It costs a wake-up for each call, and a script's host
  functions would run on a thread that is not the host's.

## Consequences

- A thread's only engine costs what it did. These are medians of 12 runs in turn with the engine before this change, of a
  production build on a Linux x86-64 virtual machine, where single runs differ by up to a third:

  | | Before | After |
  | --- | --- | --- |
  | `NewString` and `Release` | 296 ns | 281 ns |
  | `GetProperty` and `Release` | 701 ns | 710 ns |
  | `Call` of `(n) => n` and `Release` | 697 ns | 686 ns |
  | `Run` of `1` | 12.6 µs | 12.6 µs |
  | `Create` and `Free` | 0.86 ms | 0.83 ms |

- A change of engine moves 14.6 KB in 26 parts and takes 0.6 µs there. A call that takes 0.8 µs in the current engine
  takes 1.4 µs when two engines are called in turn.
- A host that changes the engine at every call pays for it: grouping the calls of one engine, or making them in one host
  function or script, avoids it.
- Each further engine on a thread keeps about 15 KB for its threadvars beside its heap. It reserves address space for a
  register stack and frames of its own, as the first one does: about 47 MB, of which only the pages it uses take memory.
  Limits, collections and what is given back at the end are each engine's own. Only the blocks of `SharedArrayBuffer`s
  and a sandbox search's working memory count for the process, as before, and so against every engine's memory limit.
- Each engine runs at most 16 fetch requests at once. With one cap for the thread, an engine could wait without end
  for requests of another that its host does not run.
- An engine that is not freed before its thread ends is leaked: nothing else knows the saved copy.
- `scripts/engine/several-engines-test.pas` walks at random through making, calling, collecting and freeing engines at
  every depth and compares each with a model. `scripts/engine/thread-state-test.py` compares the registrations with the
  thread-local symbols of a linked program, so a threadvar that is not registered fails CI.
