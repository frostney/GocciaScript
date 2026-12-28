# A host may load bytecode whose function bodies are read on their first call

**Date:** 2026-12-28
**Area:** `bytecode`, `embedding`
**Related:** refines [ADR 0153](0153-precompiled-modules-use-the-module-linker.md)

## Context

ADR 0153 decided that the bytecode codec verifies a buffer before it returns a
module, and that a returned module keeps no pointers into the buffer.
`LoadArtifact` therefore makes the templates of every function in the file, with
their code, constants and tables, before the first of them runs.

A host can link a large library into its program as bytecode and load it into
each of several realms, for example one for every document it shows. Each load
makes the whole library again, while most of its functions are never called
there. The engine already leaves functions of a source text for their first
call, and those of its own prelude snapshots too, but a host's bytecode had no
such way.

## Decision

**`LoadArtifact` takes an option, `aloLazyBodies`, that leaves each function
for its first call.** The load reads and checks what a closure is made from: the
function's name, flags, registers and captures. The first call reads the rest,
its code, constants, tables and the heads of the functions in it, and verifies
it as a whole load does. Without the option nothing changes: ADR 0153's rules
hold for every load that does not ask for this one, and files, companions and
registered modules are never loaded with it.

**The bytes are the host's to keep.** With the option the templates point into
the buffer, so it must stay in place, unchanged, until the engine is freed. The
load does not copy it: the option is there to hold less memory, and its use is
bytecode that is part of the program.

**A body is still untrusted input.** Nothing of a body runs before it is
verified. A body the reader or the verifier refuses is a `SyntaxError` at every
call of its function, always the same one, and leaves nothing of itself behind.
The run's limits stop the reading and the verifying of a body, as they stop the
compile of a function at its first call; that refusal is the run's, and a later
call reads the body again. A load itself takes no look at the limits, with the
option or without it.
A whole load would have refused the file; with the option, the functions around
the damaged one run.

**The format says how long each body is.** Version 212 writes a function as a
head, the length of the rest, and the rest, so that a load can step over it.
Every load checks that a body it reads is as long as the file says. A class constructor
and the initializers of the class's fields are read with the function that makes
the class, because the class is made from them.

## Considered options

- Share one set of templates between realms. Rejected because a template holds
  what its realm's code learned, such as inline caches and compiled code.
- Copy the buffer. Rejected because the copy would be held for as long as the
  engine, for every load.
- Verify the bodies at the load and read them again at the call. Rejected
  because the verifier works on templates: a load would do all the work it is
  meant to leave out.

## Consequences

- Existing artifacts must be rebuilt.
- With the option, a damaged file is found when the damaged function is called,
  not when the file is loaded.
- A host that frees or changes the bytes while the engine lives breaks the
  engine. The option is off by default and described where hosts load bytecode
  ([Bytecode loading § Embedding](../bytecode-loading.md#embedding)).
