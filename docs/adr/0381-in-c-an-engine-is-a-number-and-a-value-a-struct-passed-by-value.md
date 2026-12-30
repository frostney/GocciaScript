# In C an engine is a number and a value a struct passed by value

**Date:** 2026-12-27
**Area:** `library`, `embedding`
**Related:** [The C Interface's Definition](../contributing/library-interface.md),
[ADR 0362](0362-a-host-holds-an-engine-s-values-through-counted-handles.md),
[ADR 0380](0380-the-c-interface-is-generated-from-one-definition-and-has-its-own-number.md),
[#864](https://github.com/frostney/GocciaScript/issues/864), [#3513](https://github.com/frostney/GocciaScript/issues/3513)

## Context

A C program keeps an engine and values of scripts, and languages with a garbage collector let go of them late and on any
thread. The interface has to answer a use after the end, a second release and another thread's use with a status, because
no exception can and a crash says nothing.

A handle of the engine is 16 bytes: the engine's number, a slot and the slot's turn
([ADR 0362](0362-a-host-holds-an-engine-s-values-through-counted-handles.md)).

## Decision

**A `goccia_value` is that handle: a struct of two 64-bit integers, passed by value.** A caller copies it as a number,
and nothing is allocated for it. How a struct travels differs between the systems' calling conventions, so this was
tried before it was chosen: 1,000,000 calls each way between the pinned Free Pascal and gcc, clang, Rust, Nim and C# on
Linux x64, and C, Rust and C# on ARM Linux, macOS and Windows, with Microsoft's compiler too. Nothing differed.

**No function returns a struct, and a callback gets values by pointer.** A returned struct did differ: Free Pascal 3.3.1
leaves the address of the result out of the register that the calling convention gives it, and a program made with
Microsoft's compiler crashes there. A callback is written in the host's language, where a struct by value is the harder
half.

**A `goccia_engine` is the engine's number, not its address.** The library looks it up. An engine that was freed is
`GOCCIA_ENGINE_ENDED` for ever and on every thread, where an address could be another engine by then. The number is
unique in the process, so a finalizer or a wake from another thread can come at any time. The last engine a thread used
is found by one comparison.

**`goccia_ref` and `goccia_unref` take the value alone**, since it names its engine. A finalizer needs to keep nothing
else.

**A scope is one number too**, mixed with its engine's, so another engine's scope is not taken for an open one.

**`goccia_stop` takes a ticket.** An abort handle belongs to one entry
([ADR 0198](0198-an-abort-handle-belongs-to-the-next-run.md)). `goccia_make_stoppable` gives a number for the next run,
turn or `goccia_call`, and a stop with it does nothing once that has ended. So a thread that decides late cannot stop the
wrong one, as a stop that names only the engine could. A property read before that call, whose getter can loop, is
stopped by the same ticket and does not use it up, because it is often made to get the call's arguments. For this
`goccia_call` ends its handle, which a use of `Values` in Pascal does not.

**Everything an engine runs, it runs on the thread that called it.** This holds for the host's callbacks and for the runs
that a sandboxed script starts itself, each of which has an engine of its own
([#3517](https://github.com/frostney/GocciaScript/issues/3517)). A host whose objects belong to one thread can use them in
every callback.

**Any thread may call `goccia_unref`, `goccia_wake` and `goccia_stop`.** They touch no thread variable and none of the
engine's memory, so a thread that only lets go of values leaves nothing behind. Errors, text and bytes that a host is
given come from the system's allocator for the same reason.

## Alternatives

- **A value as one 64-bit number** suits every language, but has to hold an engine, a slot and a turn. Each would be
  small enough to run out in a server that makes many engines.
- **A pointer to the struct everywhere** (Wasmtime): the caller has to keep a place for every value, and a pointer to a
  local of a function that returned is the mistake to be kept out.
- **A pointer to a counted object for each value** (JavaScriptCore, Node-API): an allocation for each, and a stale one is
  freed memory.
- **Values on a stack, named by index** (Lua): short to call from C, but every binding has to count, and a value
  outlives a call only through a second mechanism.
- **An address for the engine**, kept for ever or counted: the first grows with every engine, and the second makes every
  host count engines.

## Consequences

- A language whose foreign functions cannot take a struct by value needs a few lines of C between, or passes two integers
  where its platform's convention does the same.
- An engine lookup takes a lock only when a thread changes engines or is not the engine's.
