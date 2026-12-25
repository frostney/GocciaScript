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
nested arrow's return type failed the same way, and so did type arguments in the body of a return-typed arrow in a
conditional's consequent, which `SkipAssignmentExpressionForProbe` skipped by its own counts.

The parser already had a scan that finds the end of an expression that holds type syntax: `SkipTypeExpression`.

## Decision

- **A default and a consequent's arrow body are read by `SkipTypeExpression`.** `SkipArrowDefaultExpression` calls it
  for a default, and `SkipAssignmentExpressionForProbe` for an arrow's body. `SkipExpressionWithLexicalGoal` is gone.
  Whether a `<` opens type arguments or compares is decided in one place, so `(q = a < b, z = c > d) => q` keeps its
  two parameters.
- **It steps over every group the probe has recorded.** `SkipTypeExpression` tests for its stop tokens and changes its
  type state only outside every bracket it has open. The brackets of a recorded group pair up inside it, so going on
  at the closing bracket changes no result. ADR 0264's exception for a count below zero has nothing left to cover: a
  closing bracket without an opening one ends the scan. The table of return-typed arrows that the scan builds ahead of
  a conditional steps over recorded groups in the same way.
- **A default the scan cannot read is still a default where only a parameter can stand.** An unclosed type argument
  list ends the scan without an answer. After `(q: T` or `(q? =`, which begin no expression, the probe answers that
  these are parameters, and the parser reports the default's own error at its place. Otherwise the group is read as an
  expression.
- **How it is measured.** `arrowProbeTokens` counts the scan's steps and the table's. `verifyArrowProbeBound` in
  `scripts/test-cli-profiling.ts` also nests a constructor call with two type arguments and a conditional with a
  return-typed arrow in a default.

## Consequences

- Type arguments, assertions and return types read the same in an arrow function's default as in a method's, which is
  parsed without a probe.
- Nested defaults still cost probe tokens in proportion to their size.
- Return-typed arrows nested directly in each other's bodies, `x ? (a): T => x ? (a): T => … : z : z`, have no bracket
  to step over. Each level reads the rest, as before this change, and reading type syntax exactly makes each token cost
  more: 100 levels parse in about 3 ms where they took 1 ms, 800 levels in about 140 ms where they took 30 ms.
