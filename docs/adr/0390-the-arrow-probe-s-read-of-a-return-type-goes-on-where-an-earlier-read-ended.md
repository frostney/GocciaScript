# The arrow probe's read of a return type goes on where an earlier read ended

**Date:** 2026-12-27
**Area:** `parser`, `types as comments`
**Related:** [ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), which left the
probe's type scan uncovered and this settles for the return type (#2884), and not for groups dropped with a `/` or a
template (#2882) or a bracket that pairs with none (#2885);
[ADR 0375](0375-groups-in-arrow-parameters-and-in-types-are-read-as-the-parse-reads-them.md), whose nests around a `/`
still cost the square of their depth;
[ADR 0361](0361-the-arrow-probe-keeps-where-each-body-scan-ends.md), whose records of where a scan ends this follows;
[#2884](https://github.com/frostney/GocciaScript/issues/2884),
[#3074](https://github.com/frostney/GocciaScript/issues/3074),
[Type annotations](../type-annotations.md)

## Context

In a conditional's consequent, `(a) : b` reads two ways: a parenthesized consequent and the conditional's `:`, or an
arrow with return type `b`. To decide, the probe at the `(` reads what follows the `:` as a return type, through
`CollectTypeAnnotation`, and `ReturnTypedArrowClosesConsequents` then counts the `?` and `:` in what it read. Type
syntax has no `?` or `:` of its own outside a conditional type, so a read after `c ? (a) :` goes on to the end of the
statement. In a chain of conditionals, `c ? (a) : c ? (a) : ... x`, each probe read the rest of the chain again, so
the chain parsed in time that grew with the square of its length (#2884), with or without parentheses around each
alternate. After `c ? (a) : d < e;`, the `<` opens type arguments that nothing closes, a `;` inside them ends
nothing, and the read went on to the end of the block or file, for every such statement (#3074).

## Decision

- **A read keeps what it found after each bracket it opened and each `?` outside one.** At such a point the read
  records, keyed by the point's token index, where it ended: back at the bracket's own level before a token that can
  close it, or at the end of the read. It also records the `?` and `:` it counted outside brackets, whether it read
  an `=`, and how deep it went. A later read that reaches the same point with the same state takes the record and
  goes on from where it ended. Each token is then read by a bounded number of reads.
- **A record is kept only where nothing in its tokens depends on more than the point.** Not kept: a stretch with a
  `/`, a template, a default or a computed key, a `<<`, a `>` split off a `>=`, a nested probe, a look at a `<` open
  below its own bracket, or a look back past where either read's type starts. Both reads must have started at least
  16 tokens before the point, more than any look back the type scanner makes from inside the stretch. The state
  compared at the point is the bracket kind, `typeof`, `import(`, automatic semicolon insertion and generic function
  type heads. A record holds only while the token list keeps every token it read: `TGocciaTokenList` logs each
  truncation, and `KeptSince` answers how many tokens survived since a stamp.
- **`ReturnTypedArrowClosesConsequents` takes the read's counts** instead of counting the tokens again.
- **Only the return-type read keeps records.** A read inside a read keeps nothing, and every other caller of
  `CollectTypeAnnotation` is unchanged.

## Consequences

- A chain of conditionals with parenthesized consequents, with or without parentheses around each alternate, and
  mixed with return-typed arrows, parses in time proportional to its length. So does a file of statements like
  `r = c ? (a) : d < e;`.
- Every probe's verdict is unchanged. Over generated `.js`, `.ts`, `.jsx` and `.tsx` programs, with and without
  automatic semicolon insertion, whole and broken, both builds gave the same verdict at each probe, the same result
  and the same `goccia:ast` tree, and a build that read each type again without the records found no read that ended
  elsewhere or counted otherwise.
- The records are freed with the parser. There is one per point a read passed, so they grow with the source.
- `typescript.js` 5.9.3 and `react-dom` 19.2.3's client build parse in the same time: under callgrind, a run that parses
  each twice took about 0.04% more instructions than on `main` (50.20 against 50.18 billion, and 4.866 against 4.864
  billion).
- A return type that does go on across lines, `(a): Map<` and `string, number> => a`, stays one.
- Groups that a probe drops because they hold a `/` or a template, and a bracket that pairs with none, are still read
  once per level (#2882, #2885).
