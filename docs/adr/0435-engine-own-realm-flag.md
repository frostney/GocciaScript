# An engine's own flag tells its calls that it has several realms

**Date:** 2026-12-30
**Area:** `jit`, `vm`, `engine`
**Related:** [ADR 0399](0399-every-thread-compiles-its-own-code.md),
[ADR 0387](0387-a-thread-holds-several-engines-and-a-call-makes-its-own-current.md), [The JIT](../bytecode-vm.md),
[#2507](https://github.com/frostney/GocciaScript/pull/2507), [#4001](https://github.com/frostney/GocciaScript/issues/4001)

## Context

Compiled code does not switch realms, so an engine with a second realm leaves its calls to the interpreter. What told
them so was `MultiRealmAny`, a variable of the whole process that the first `ShadowRealm` of any thread set for good. An
engine also had `MultiRealm`, a threadvar that says the same of itself. The process's variable was there because it was
taken to be cheaper to read in `FastLoop`.

One call reads the flag several times. A second thread could set it in between, and since every thread compiles
(ADR 0399) that thread is an ordinary one. An uncurried call (`Function.prototype.call.bind(f)`) then went wrong: it had
moved its registers down a place under the one answer, and under the other it was handed back to the interpreter, which
ran the instruction again on the moved registers. A script saw `f` called without its `this`. The engine's own scripts
make such calls too, so a script without one could fail as well.

The same hand-back had a second cause, without another thread. How deep the native stack is was asked once before the
shift and once after, in two functions with frames of different size. Between the two depths the answers differ.

## Decision

**Whether calls stay in compiled code is decided by the engine's own `MultiRealm`.** `MultiRealmAny` is gone. Only the
engine's own thread writes `MultiRealm`, when it creates a realm, so it cannot change while a call is set up. No engine
hands another one a function to call directly, so another engine's realms do not matter to it.

**Compiled code never hands back a call whose registers have shifted.** Everything that can refuse it is asked before the shift.
`XJitCall` calls a native function at any depth: the call adds no compiled frame, and a function the native calls back
is checked against the stack on its own way in (`CallValue`).

Reading the process's variable once per call and passing the answer on was the alternative. It would have left every
thread of a process without compiled calls once one of them had a `ShadowRealm`.

## Consequences

- A `ShadowRealm` slows the calls of the engine that makes it, until that engine ends. Other threads, and the thread's
  next engine, keep their compiled calls and `FastLoop`'s.
- On Linux x86-64 reading the threadvar costs nothing: call-heavy programs run 0.1 to 0.8% fewer instructions, compiled
  and interpreted. On systems where a threadvar is reached through a lookup or a call, `FastLoop` pays for one more at a
  call and at a return. That was not measured.
- A new check in `XJitCall` that can refuse a call has to come before the shift.
- `FastLoop` still asks for the frame bound again after its own shift for `f.call`. Only the limit timer's thread can
  change the answer in between, and the interpreter then finds the same bound and ends the run, on any registers.
