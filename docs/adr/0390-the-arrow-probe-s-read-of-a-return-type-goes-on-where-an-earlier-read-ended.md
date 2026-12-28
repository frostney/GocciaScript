# The arrow probe's read of a return type goes on where an earlier read ended

**Date:** 2026-12-27
**Area:** `parser`, `types as comments`
**Related:** [ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), which left the
probe's type scan uncovered; this settles it for the return type (#2884) and not for the groups 0264 left dropped, with
a `/`, a template or a `>` split off a `>=`, `>>=` or `>>>=` (#2882), or for a bracket that pairs with none (#2885);
[ADR 0375](0375-groups-in-arrow-parameters-and-in-types-are-read-as-the-parse-reads-them.md), whose nests around a `/`
or a template still cost the square of their depth;
[ADR 0361](0361-the-arrow-probe-keeps-where-each-body-scan-ends.md), whose records of where a scan ends this follows;
[#2884](https://github.com/frostney/GocciaScript/issues/2884),
[#3074](https://github.com/frostney/GocciaScript/issues/3074),
[#3728](https://github.com/frostney/GocciaScript/issues/3728),
[Type annotations](../type-annotations.md)

## Context

In a conditional's consequent, `(a) : b` reads two ways: a parenthesized consequent and the conditional's `:`, or an
arrow with return type `b`. To decide, the probe at the `(` reads what follows the `:` as a return type, through
`CollectTypeAnnotation`, and `ReturnTypedArrowClosesConsequents` then counts the `?` and `:` in what it read. Outside
brackets, type syntax has no `?` or `:` but a conditional type's, so a read after `c ? (a) :` goes on to the end of the
statement. In a chain of conditionals, `c ? (a) : c ? (a) : ... x`, each probe read the rest of the chain again, so
the chain parsed in time that grew with the square of its length (#2884), with or without parentheses around each
alternate. After `c ? (a) : d < e;`, the `<` opens type arguments that nothing closes, a `;` inside them ends
nothing, and the read went on to the end of the block or file, for every such statement (#3074).

Ending the read earlier changes answers. A type that holds an `=` is not held to the type grammar, so in
`a ? (u) : b ? c = d : e => f : g` the probe takes the arrow reading because its read reaches the `=>`, and the
program is refused at the `?` after `b`. A read that ended at that `?` would find no `=>` there.

## Decision

- **A read keeps what it found after each bracket it opened and each `?` outside one.** A `?` counts only where no
  conditional type is open or waiting for its `?`. At such a point the read records, keyed by the point's token
  index, where it ended: back at the bracket's own level before a token that can close it, or at the end of the read.
  It also records the `?` and `:` it counted outside brackets, whether it read an `=`, and how deep it went. A later
  read that reaches the same point in the same state takes the record and goes on from where it ended.
- **A record is kept only where nothing in its tokens depends on more than the point.** Not kept: a stretch with a
  `/` or a template, whose tokens depend on the lexical goal; a `>` split off a longer token; a nested level; a look
  at a `<` open below its own bracket; a look back past where either read's type starts; a look at a generic function
  type's head that stopped at the limit on nested heads, which a later look may pass once the heads inside it are
  known. A default or a computed key is stepped over by a scan of its own tokens, and a `<<` looks back only over the
  name before it, so either may be in a record.
- **Both reads start more than 16 tokens before the point.** That is further than the type scanner looks back from
  inside a stretch, except for two looks that can reach back to where the type starts: `IsReturnTypeStart` and
  `ClosesLeadingTypeParameters`. Each of those reports how far it looked (`NoteTypeLookback`), and a record is taken
  only by a read whose type starts before that.
- **A record is kept only where its counts are known at its own level.** One that holds a record that was not kept
  for that reason is not kept either, and a read inside a bracket takes a record only where the record's tokens do
  not close that bracket.
- **The state compared at the point:** whether the point follows a bracket, whose kind the token there fixes, or a
  `?`; `typeof`; for a `?`, an `import(` before it; automatic semicolon insertion; and the depth of generic function
  type heads. Where a record ends back at its bracket, the read takes on the state it had there.
- **A record holds only while the token list keeps every token it read.** `TGocciaTokenList` logs each truncation,
  and `KeptSince` answers how many tokens survived since a stamp. A rewind is one truncation however many tokens it
  removes (`Truncate`).
- **`ReturnTypedArrowClosesConsequents` takes the read's counts** instead of counting the tokens again.
- **Only the return-type read keeps records.** A read inside a read keeps nothing, and every other caller of
  `CollectTypeAnnotation` is unchanged.

## Consequences

- A chain of conditionals with parenthesized consequents, with or without parentheses around each alternate, and
  mixed with return-typed arrows, parses in time proportional to its length, with or without automatic semicolon
  insertion. So does a file of statements like `r = c ? (a) : d < e;`, with blocks, defaults, computed keys and shifts
  after them.
- A `/` or a template in what such a read goes over still makes every probe read it again: a probe that read one
  drops the tokens it read, and with them the records. A chain ending in `x / 2`, or the statements above followed by
  `r = d / 2;`, still costs the square of its size. So does a `>=`, `>>=` or `>>>=` whose `>` closes a `<` the read
  opened, as in `r = d >= e;` after those statements, since the read splits it and a probe gives the split back. That
  is #2882's cause, a probe dropping tokens it read, and is left to it.
- A few other shapes still have every probe read the same tokens again, as on `main`, and are left to #3728: each level
  in an assignment inside a bracket of the one around it, `c ? (a) : (r = c ? (a) : (r = ...`, since the read steps
  over a default whole and keeps no point inside it; an `extends` outside brackets before the `?`, which makes the `?`
  a conditional type's; and statements before a token the lexer refuses, up to which every read goes.
- Every probe's verdict is unchanged. Over generated `.js`, `.ts`, `.jsx` and `.tsx` programs, with and without
  automatic semicolon insertion, whole and broken, both builds gave the same verdict at each probe, the same result
  and the same `goccia:ast` tree, and a build that read each type again without the records found no read that ended
  elsewhere or counted otherwise.
- The records are freed with the parser. There is at most one per token, so they grow with the source.
- `typescript.js` 5.9.3 and `react-dom` 19.2.3's client build parse in the same time: under callgrind, a run that parses
  each twice took 0.2% fewer and 0.09% more instructions than on `main` (50.07 against 50.18 billion, and 4.869
  against 4.864 billion).
- A read whose records never hold costs more than on `main`. Where 300 statements like `r = c ? (a) : d < e;` are
  followed by 300 lines like `q = (a: number): Array<number>=> [a];`, each of which splits a `>=`, the reads keep and
  look up records that no later read can take, and the run takes 11% more instructions (4.46 against 4.01 billion).
- A return type that does go on across lines, `(a): Map<` and `string, number> => a`, stays one.
