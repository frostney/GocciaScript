# The arrow probe reads a default with the scan for expressions among type syntax

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), whose record of a
group's closing bracket, and what is trusted of it, stand. This replaces its list of the skips that use the record and
its rule for a parameter default.
**Related:** [#2833](https://github.com/frostney/GocciaScript/issues/2833),
[Type annotations](../type-annotations.md)

## Context

To tell whether a `(` opens an arrow function's parameters, the probe reads each parameter's default up to the comma or
the `)` that ends it. `SkipExpressionWithLexicalGoal` did that with three bracket counts and knew nothing of type
arguments, so it took the comma in `(cache = new Map<string, number>()) => cache` for the end of the parameter. The
source was then no arrow function, and a `SyntaxError`. A type after `as` or `satisfies`, a call's type arguments and a
nested arrow's return type failed the same way.

The parser already had a scan that finds the end of an expression that holds type syntax: `SkipTypeExpression`.

## Decision

- **A default is read by `SkipTypeExpression`,** through `SkipArrowDefaultExpression`. `SkipExpressionWithLexicalGoal`
  is gone. Whether a `<` opens type arguments or compares is decided in one place, so `(q = a < b, z = c > d) => q`
  keeps its two parameters.
- **It steps over every group the probe has recorded.** `SkipTypeExpression` tests for its stop tokens and changes its
  type state only outside every bracket it has open. The brackets of a recorded group pair up inside it, so going on
  at the closing bracket changes no result. ADR 0264's exception for a count below zero has nothing left to cover: a
  closing bracket without an opening one ends the scan, and with it the default. The table of return-typed arrows that
  the scan builds ahead of a conditional steps over recorded groups in the same way.
- **A default the scan cannot read is still a default where only a parameter can stand.** An unclosed type argument
  list ends the scan without an answer. After `(q: T` or `(q? =`, which begin no expression, the probe answers that
  these are parameters, and the parser reports the default's own error at its place. Otherwise the group is read as an
  expression.
- **That table reads a return type as TypeScript does.** For `c ? (u) : …` it says whether the `:` opens a return type.
  A `?` belongs to the type only after an `extends`. In `(u) : () => b`, the `=>` belongs to the function type `() => b`,
  so `(u)` is no parameter list. The first tokens of the group before the `=>` decide that, as in TypeScript.
- **How it is measured.** `arrowProbeTokens` counts the scan's steps and the table's. `verifyArrowProbeBound` in
  `scripts/test-cli-profiling.ts` also nests a constructor call with two type arguments and a conditional with a
  return-typed arrow in a default.

## Consequences

- Type arguments, assertions and return types read the same in an arrow function's default as in a method's, which is
  parsed without a probe.
- Nested defaults still cost probe tokens in proportion to their size.
- The scan of an arrow's body between a conditional's `?` and `:` (`SkipAssignmentExpressionForProbe`) is unchanged. It
  counts brackets, so `a ? (x): T => f<string, number>(x) : b` is still a `SyntaxError`. Reading it with
  `SkipTypeExpression` was tried and left out: a chain of such conditionals then took time in step with the square of
  its length, and some programs that parse today were refused.
