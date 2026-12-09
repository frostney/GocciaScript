# The arrow probe steps over a nested group it has already read

**Date:** 2026-12-09
**Area:** `parser`, `lexer`
**Related:** [ADR 0079](0079-keep-speculatively-scanned-tokens.md), [Profiling](../profiling.md),
[#2872](https://github.com/frostney/GocciaScript/issues/2872),
[#2882](https://github.com/frostney/GocciaScript/issues/2882),
[#2884](https://github.com/frostney/GocciaScript/issues/2884),
[#2885](https://github.com/frostney/GocciaScript/issues/2885)

## Context

At each `(` the parser asks `IsArrowFunction` whether the group opens an arrow function's parameters. To answer, the
probe reads the whole group: a default through `SkipExpressionWithLexicalGoal`, a destructuring pattern through
`SkipDestructuringPattern`, and, in a conditional's consequent with a return type, the rest of the consequent through
`SkipAssignmentExpressionForProbe`. Each skip passed every token of the group one by one.

ADR 0079 stopped the probe from lexing a group twice, but left the parser re-reading the kept tokens once per
enclosing probe and named parser-level memoization of probe results as out of scope. With defaults or patterns nested
`d` deep, the probe at each level reads everything inside it, so parsing cost grew as depth times size:
`(a = (a = … 1) => 1) => 1` nested 100,000 deep took 5.3 s to be refused at the nesting limit, and a valid program
with 1,000 nested defaults around a 200 KB array literal took 2 s to parse.

## Decision

A probe scan records a group it has read in the token list, and a later scan steps from the group's opening bracket
to its closing bracket instead of reading the tokens between.

- **What is recorded.** Each token record carries `FGroupPartner`, the index plus one of the bracket at the group's
  other end, written at both ends by `TGocciaTokenList.RecordGroup`. On a 64-bit target it fills the record's
  padding, so a token stays 24 bytes; on a 32-bit target a token grows from 16 to 20 bytes. The scan state's
  `PopScanBracket` records a group when it closes with its own kind of bracket, every bracket opened inside it closed
  inside it, and no template with substitutions lies inside it: `SkipTemplateLiteral` enters and leaves nesting
  levels of its own, so the groups around such a template are left unrecorded. A watermark (`FScanRecordableFrom`)
  marks the open groups that can no longer be recorded; a template head and a closer of another kind raise it, and
  each pop lowers it.
- **What is trusted.** `GroupClose` returns the recorded closer only when that closer still points back at the
  opener and lies inside the list. Tokens leave the list only from its end (`RestoreCheckpoint`, `SkipTo`) or all at
  once (`Restart`), and a freed slot is zeroed, so a recorded pair is either intact or no longer answered. The
  records go with the token list, which the lexer frees.
- **Where it is used.** The three skips step over a recorded group only where none of their stop tests can hold
  inside it. `SkipAssignmentExpressionForProbe` makes every stop test at depth zero, and `SkipDestructuringPattern`
  runs while one of its two counts is above zero. A group whose brackets pair up keeps that depth, and that count,
  at least what it was at the opening bracket, so both step over every recorded group.
  `SkipExpressionWithLexicalGoal` stops at a comma or a closing parenthesis when its three counts are all zero. A
  closing bracket that pairs with none can put a count below zero, the next opening bracket of its kind brings it
  back to zero, and the skip then stops at a comma inside the group. So it steps over a group only when no count
  was below zero before the opening bracket, and reads the group token by token otherwise. Stepping over changes
  none of the counts, the scan's bracket stack below the group or the tokens, so the probe's verdict at every `(` is
  what it was.
- **How it is measured.** The compile profile counts `arrowProbeTokens`, the steps the probe and its three skips
  take. A group stepped over costs its closing bracket. A template's substitutions and a type annotation are passed
  by routines other callers share (`SkipTemplateLiteral`, `CollectTypeAnnotation`), and the tokens inside them are
  not counted. `verifyArrowProbeBound` in `scripts/test-cli-profiling.ts` compiles each nested shape at 150 and 300
  levels and fails when the count grows more than 2.5 times, so the check fails on growth and not on the machine's
  speed.

## Consequences

- Nested arrow defaults, patterns and parenthesized groups parse in time proportional to the source, with the
  exceptions below: the 100,000-deep case above is refused in under 0.1 s, and the valid program with 1,000 nested
  defaults parses in under 0.1 s. The error and its position are unchanged.
- A refusal at the nesting limit of a nest whose brackets pair up still costs one pass over the source and no longer
  grows with the depth: the probe reads the group to give the verdict it gave before, and only then does the parser
  descend and meet the limit.
- A bracket that pairs with none (a `[` closed by a `)`, a stray `]`) leaves every group still open around it
  unrecorded, so a nest around one is still read once per level until the parser meets the nesting limit. Such a
  file is always a syntax error. 100,000 nested defaults around `[1)` (1.1 MB) are refused in 3.1 s, where they took
  2.8 to 2.9 s before this change (#2885).
- A group that holds a `/` or a template with substitutions is still dropped and lexed again as ADR 0079 describes,
  and so is one behind a `>=`, `>>=` or `>>>=` that TypeScript type syntax split; the records go with the dropped
  tokens. Nesting those is still read once per level (#2882).
- The probe's type scan is not covered. After a `:` behind a parenthesized group or a parameter name the probe reads
  what follows as a type through `CollectTypeAnnotation`, which neither records nor steps over groups, so
  conditionals nested in their alternates are still read once per level (#2884).
- The other probes (`IsMatchExpressionAhead`, `LooksLikeTraditionalForHeader`, the TypeScript type-argument probe)
  neither record nor step over groups; their nested cost is unchanged.
