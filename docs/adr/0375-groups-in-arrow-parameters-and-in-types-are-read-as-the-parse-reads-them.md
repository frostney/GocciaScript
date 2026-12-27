# Groups in arrow parameters and in types are read as the parse reads them

**Date:** 2026-12-26
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0333](0333-the-arrow-probe-reads-a-default-with-the-scan-for-expressions-among-type-syntax.md), whose
scan stepped over what brackets and templates in a default hold token by token;
[ADR 0361](0361-the-arrow-probe-keeps-where-each-body-scan-ends.md), whose scan now reads them;
[ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), whose skip over a destructuring
pattern it replaces; and
[ADR 0368](0368-a-destructured-parameter-s-key-in-a-type-argument-list-is-stepped-over.md), whose limit on a division
in brackets in a key it lifts
**Related:** [#3643](https://github.com/frostney/GocciaScript/issues/3643),
[Type annotations](../type-annotations.md), [Profiling](../profiling.md)

## Context

To decide whether a `(` opens an arrow function's parameters, the parser scans over the parameters' patterns and
defaults. `SkipTypeExpression`, which steps over a default and over an expression in a type, read type arguments and
asserted types at its top level only. Inside brackets and templates, and in a whole destructuring pattern, the token
before a `/` alone decided whether it divides. After the `>` of `new Box<number>` that is a regular expression, so
`((p = (new Box<number> / 2)) => p)()` was a `SyntaxError` although `((p = new Box<number> / 2) => p)()` ran.

`SkipAssignmentExpressionForProbe`, the scan over a return-typed arrow's body, reads type syntax at every depth of
brackets since ADR 0361. It does not read what the top level of a default needs: which `:` in a conditional a return
type belongs to (`BuildConditionalReturnTypeTable`), and the parser's checks of an expression in a type.

## Decision

- **The two scans share the work by depth.** `SkipTypeExpression` keeps the top level. Each bracket and each template
  with substitutions it meets is read whole by `SkipAssignmentExpressionForProbe` (`SkipGroupForProbe`), and so is
  each destructuring pattern in `IsArrowFunction`. `SkipDestructuringPattern` is gone.
- **Brackets still pair by kind.** The scan counts brackets without their kinds. A group it did not record is
  therefore paired by kind afterwards (`BracketsPairUp`). When that fails, `SkipTypeExpression` steps over the tokens,
  which are lexed by then, and reports the bracket as before. An asserted type whose collector stopped inside a bracket
  is no type to the scan. Code that is erased would otherwise hide such a bracket: nothing parses the superclass in
  `declare class A extends f((x as Q[)) {}`.
- **A group is read once by each scan.** What was read is stepped over, also when it did not pair up
  (`ScannedGroupClose`), so unclosed brackets nested in each other stay linear.
- **What a `<` opens is remembered across scans.** The scan asks the parser's own record when no token after the `<` is
  lexed yet, as `SkipTypeExpression` does, and its own otherwise. Comparisons nested in keys therefore stay at the
  square of their depth (ADR 0368); with a record for each scan alone they cost the cube.
- **A probe that refused type syntax says nothing about the next group.** `FProbeRefused` is set aside while a group
  is read.

Reading the top level with the same scan too was not chosen, since the scan would have to take over the table and the
checks above, which nothing in the defect needs.

## Consequences

- A `/` after type arguments or an asserted type divides in brackets and templates in a parameter's default, in a
  destructuring pattern, and in a computed key in an annotation, an assertion or a type argument list.
- The tokens in a template's substitutions in a default count as arrow probe tokens. Those in a type annotation do
  not, as before.
- A nest of defaults with a `/` or a template at its centre costs the square of its depth, as a nest around `x / 2` did
  before: a probe drops the tokens it read when one of them depends on the lexical goal (ADR 0264). The nesting limit
  bounds it. `verifyArrowProbeBound` in `scripts/test-cli-profiling.ts` holds such nests to the square.
- A regular expression that a scan reads as a division stays one
  ([#2700](https://github.com/frostney/GocciaScript/issues/2700)).
- A declaration that is erased whole, such as a type alias, an interface or an ambient class's members, is skipped by
  other code and still takes a `/` after type arguments for the start of a regular expression
  ([#3664](https://github.com/frostney/GocciaScript/issues/3664)).
