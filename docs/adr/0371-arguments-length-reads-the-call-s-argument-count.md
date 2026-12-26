# arguments.length reads the call's argument count when nothing else needs the arguments object

**Date:** 2026-12-26
**Area:** `compiler`, `bytecode runtime`
**Related:** [ADR 0062](0062-explicit-arguments-object-compatibility.md),
[#3629](https://github.com/frostney/GocciaScript/issues/3629),
[#3628](https://github.com/frostney/GocciaScript/issues/3628),
[Bytecode VM § Compatibility Scope Helpers](../bytecode-vm.md#compatibility-scope-helpers)

## Context

Web IDL checks an operation's argument count before it converts any argument, so `encodeInto(source)` is a
`TypeError` without its source being converted, and the same holds for `Headers`' methods, `Response.json` and
`Response.redirect`. A prelude can only see the count through `arguments.length`. A function that reads `arguments`
gets an arguments object on every call (`ArgsReg`, built at entry), and for a short `encodeInto` that object was about
a fifth of the call's time, so `encodeInto` left the check out (#3629).

The frame already holds the count: every frame push sets `Argc`, the number of arguments the call passed. Only a
resumed generator or async function frame does not, as its continuation keeps its registers, not its count.

## Decision

**`arguments.length` compiles to `opArgCount` when nothing else needs the object.** In a strict function that is
not an arrow, a generator or an async function, a non-computed, non-optional `.length` read whose object
compiles to exactly the move from `ArgsReg` drops that move and emits `opArgCount A`, which sets `R[A]` to the
frame's `Argc` as an integer. The interpreter, FastLoop and the x86-64 JIT each implement it in one case; the
optimizing tier inlines no function that contains it, as its inline list does not name it.

**A non-strict function keeps the object.** Its arguments are also read from outside it: `f.arguments`, from a
function `f` calls (`Goccia.ObjModel` `LegacyCallerRead`), builds a stand-in from the parameters alone when the
frame has no arguments object, so it would lose the arguments past them. A strict function's `arguments` cannot be
read that way, and every prelude is strict.

**A later use turns the sites back.** The compiler is single pass, so a use of `arguments` after the `.length` read
(passing it on, indexing it, writing `arguments.length`, a nested arrow or a direct eval that can see it) sets
`ArgsUsed` only later. When the function ends with `ArgsUsed` set, each recorded site becomes `opGetLength A, ArgsReg`
with its own inline cache before the function's code is compacted. A function whose only use is the `.length` read
leaves `ArgsUsed` clear, builds no arguments object, and keeps the fast call path that `ArgsReg` would have cost it.

**The bytecode format version stays.** The new opcode changes the engine fingerprint, which already refuses a `.gbc`
file from another instruction set.

## Considered options

- **Leave the count check out of the preludes.** The choice #3629 recorded: it leaves Web IDL's order wrong for every
  operation with required arguments.
- **Rest parameters (`...args`) instead of `arguments`.** A rest array is built on every call, as the arguments
  object is, and changes the function's `length`.
- **A native helper that returns the caller's count.** A call per check, and the prelude would depend on a host
  function for what the frame already holds.
- **Allow generators and async functions.** Their resumed frames have no count; storing one would grow every
  suspended frame for a read no prelude makes there.

## Consequences

- `encodeInto`, `Headers`' methods, `Response.json`, `Response.redirect`, `fetch`, `AbortSignal.timeout` and
  `AbortSignal.any` check their argument count first without building an arguments object; measured on `encodeInto`,
  the call is as fast as without the check.
- Strict script code that reads only `arguments.length` (under `--compat-arguments-object`) builds no arguments
  object.
- `tests/language/arguments/length/` covers the cases that must keep the object or the count right: non-strict and
  strict functions, `f.arguments` read from a callee, an `arguments[0]` read, spread calls,
  `call`/`apply`/`bind`/`Reflect.apply`, construction, generators and async functions across a suspension, default
  parameters, a parameter or variable named `arguments`, writes and deletes, `with`, a direct eval call site and deep
  tail calls. `tests/language/arguments-explicit/length/` runs the cases strict code allows with every function
  strict, so each reaches the fast path or its turn-back to the object, except the generator and async cases, which
  keep the object.
