# Strict types check a function's return type on the value its caller gets

**Date:** 2026-12-22
**Area:** `compiler`, `runtime`
**Related:** [#1276](https://github.com/frostney/GocciaScript/issues/1276),
[ADR 0038](0038-opt-in-strict-types-enforcement.md),
[ADR 0187](0187-g2-reuses-a-frame-for-a-tail-call-only-past-a-depth-floor.md),
[Type Annotations](../type-annotations.md#proposal-and-runtime-model)

## Context

`--strict-types` ([ADR 0038](0038-opt-in-strict-types-enforcement.md)) checked variables, parameters and catch
parameters. A return annotation was parsed and dropped, so `const f = (): number => "x"` returned the string.

## Decision

With strict types on, the compiler emits `opCheckType` before a function's `opRet` when its return annotation maps to a
checked type, by the rules an annotated binding follows. Arrow functions, `function` declarations and expressions,
methods and getters are covered.

- **The value checked is the one the caller gets.** The check comes after the `finally` blocks, iterator closes and
  disposals that a `return` runs. TypeScript checks each `return` statement; at run time only the value that leaves
  counts, and a `finally` can replace it.
- **`undefined` is a returned value.** A bare `return;` and running off the end are checked as `undefined`. The failure
  is located at the statement, or at the body's closing brace.
- **A type predicate is not enforced.** `x is string` describes an argument; the function returns a boolean, or
  nothing after `asserts`.
- **Async functions, generators and class constructors are not checked.** The annotation of the first two is the type of
  the promise or iterator the call gives, which the engine makes itself. A class constructor has none.
- **A `function` is checked the same way when `new` calls it,** although `new` gives its caller the new object when the
  body returns a primitive: `function Made(): object {}` throws for `new Made()`. TypeScript lets `new` call only a
  function whose return type is `void`, and `void` is not enforced.
- **A call in a checked function's `return` is not a tail call.** The caller's frame has to stay for the check.

There is no new opcode: `opCheckType` already checks a register against a type code, so compiled bytecode keeps its
format.

## Consequences

Code that ran under `--strict-types` with a wrong return annotation now throws a `TypeError`. Without the flag nothing
changes.

Recursion through a checked function's `return` is bounded by the call stack: `(n: number): number => loop(n - 1)` runs
out at a depth that the same function without the return annotation passes. The alternative, passing the pending check
to the callee, would need a check list per frame for a case that is opt-in twice.
