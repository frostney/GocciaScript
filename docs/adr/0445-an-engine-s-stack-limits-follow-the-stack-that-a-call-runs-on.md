# An engine's stack limits follow the stack that a call runs on

**Date:** 2026-12-31
**Area:** `vm`, `embedding`, `platform`
**Refines:** [ADR 0182](0182-linux-thread-stack-bounds-come-from-pthread-getattr-np.md): what the bounds are when the
running frame is in no stack of the thread's.
[ADR 0387](0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md): the native stack's bounds are the
engine's now and move with it.
**Related:** [#4077](https://github.com/frostney/GocciaScript/issues/4077)

## Context

What ends a recursion before the native stack does are addresses: the guard, the parser's and the pattern compiler's
limit, the interpreter's floor and the compiled code's. An engine found the bounds of its thread's stack once, when it
was made, and derived them from it.

A program can call from another stack: a coroutine's or a fiber's. There the addresses are wrong. On a stack below the
thread's, every check said that the stack was full. On one above it, none ever did, and recursion ran into the
coroutine's guard page. Raising an exception, Free Pascal walks over the frames above up to the top of the thread's
stack, so on a stack below it read past the end.

## Decision

- **Each use of an engine compares its position with the bounds that the engine's limits are for.** On the thread's own
  stack that is two comparisons (on Windows it also asks the system for the running fiber's bounds, a few instructions).
  Outside them, the use finds the stack it runs on, sets every limit for it, and puts the old ones back as it ends.
- **The bounds of the thread's own stack stay with the engine, and another stack's end with the use.** A coroutine's
  memory can be given back after the call, and a smaller stack can have the same addresses in the next.
- **Another stack ends at a page that nobody may access, and the host provides it.** On Linux and macOS the system lists
  memory, not stacks. A stack is the mapping around the running frame, and has to stand on such a page. Without one, the
  memory below can be anything of the program's, so the call is refused with a text that says what to do. The unused rest
  of a heap of glibc's malloc is no such page, and neither is anything below memory that macOS marks as malloc's.
- **The engine refuses where it can tell, and cannot always tell.** Of two mappings next to each other that differ in
  nothing, the system makes one. A stack without a page of its own, directly above other memory with one, then looks like
  one larger stack, and a deep recursion writes over that memory. A thread's stack below differs from memory that
  `mmap` gives without `MAP_STACK` on macOS and on Linux 6.7 and later, and not on an older Linux.
- **Freeing an engine is never refused**, nor is a clean-up of the host's, and a callback of an FFI function's cannot
  raise. They take it that 128 KiB are left, the smallest stack that is supported.
- **The library turns Free Pascal's walk over the frames off** (`RaiseMaxFrameCount`). Nothing in it reads the result.
- **The calls of a thread end in the reverse order of their beginning**, on whichever stacks. The engine's own state is
  a stack, so a callback that returns before a later call has ended ends the process as an engine fault does.
- **On Windows the bottom of a stack is where the system reports an overflow**, not where the reservation begins. Free
  Pascal's runtime library has it keep 32 KiB (16 KiB on x86) for the code that handles the exception, and the guard page
  stands on those. The engine's margins start there, and no pass over a syntax tree keeps less than an exception takes.

## Consequences

- A host uses an engine from coroutines without telling the library anything.
- A call from another stack looks at the memory map first. On Linux 6.11 and later, which answers for one address
  (`PROCMAP_QUERY`), that took 1.5 microseconds on two x64 machines. An older kernel writes the whole of
  `/proc/self/maps` as text up to the stack. In a small program that took 5 microseconds on one of them and 24 on the
  other, a virtual machine; with 1,000 more mappings, 60 and about 200.
- A call that a host's callback makes on the stack of the call around it finds the limits already there, and does not
  look.
- Where `/proc` is missing on Linux, only a thread's own stack works. The main thread's is then found from the program's
  file name, which the kernel puts at its top.
- A stack from `malloc`, or one whose guard is installed with `MADV_GUARD_INSTALL`, which the memory map does not show,
  is refused.
- A stack inside another one, such as a local array, counts as that one, and the engine cannot tell.
- A Pascal program that raises exceptions on a stack of its own making has to turn the walk off itself.
