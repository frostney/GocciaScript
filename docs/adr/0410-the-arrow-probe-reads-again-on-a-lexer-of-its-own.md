# The arrow probe reads what an earlier probe gave back on a lexer of its own

**Date:** 2026-12-28
**Area:** `parser`, `lexer`, `types as comments`
**Related:** [ADR 0079](0079-keep-speculatively-scanned-tokens.md), whose rule on which tokens a probe leaves to the
parse stands;
[ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), whose groups with a `/`, a template
or a split `>` (#2882) and with a bracket that pairs with none (#2885) this settles;
[ADR 0375](0375-groups-in-arrow-parameters-and-in-types-are-read-as-the-parse-reads-them.md), whose nests around a `/`
or a template no longer cost the square of their depth;
[ADR 0390](0390-the-arrow-probe-s-read-of-a-return-type-goes-on-where-an-earlier-read-ended.md), whose stretches are
now also kept over a `/`, a template, a split `>` and a conditional type, and whose three shapes left to #3728 this
settles; [ADR 0361](0361-the-arrow-probe-keeps-where-each-body-scan-ends.md) and
[ADR 0333](0333-the-arrow-probe-reads-a-default-with-the-scan-for-expressions-among-type-syntax.md), whose scans record
the groups; [ADR 0388](0388-a-head-search-steps-over-what-an-earlier-one-passed.md), whose head searches are unchanged;
[ADR 0402](0402-a-type-reads-the-expression-in-a-key-or-a-default.md), whose records of keys, asserted types and groups
that do not pair both lexers use;
[#2882](https://github.com/frostney/GocciaScript/issues/2882),
[#2885](https://github.com/frostney/GocciaScript/issues/2885),
[#3728](https://github.com/frostney/GocciaScript/issues/3728),
[#3826](https://github.com/frostney/GocciaScript/issues/3826),
[Type annotations](../type-annotations.md)

## Context

At each `(` a probe reads ahead to decide whether the group opens an arrow function's parameters. It records in the
token list what it found: where each group closes, and where each read of a return type ended. The probe at the next
`(` inside goes on from those records.

The parse may read some tokens otherwise than the probe did: a `/`, what follows a template's substitution, and a
`>=`, `>>=` or `>>>=` whose `>` closed a type argument list. A probe that read one of the first two gives back every
token it read, and one that split a `>` gives back all from there on, so that the parse scans them under its own goals
(ADR 0079). The records went with the tokens. So in a nest of groups each probe read all the groups inside its own
again: 150 defaults around `x / 2` cost 91,051 probe tokens and 300 cost 362,101 (#2882).

Three more causes had the same effect without a token given back. A group was recorded only when its brackets pair by
their kinds, so one bracket that pairs with none left every group around it unrecorded (#2885). A return type's read
kept nothing from inside a default, and nothing after a `?` once an `extends` stood before it. And a read that ended at
a token that does not scan kept nothing (#3728).

## Decision

- **A probe inside source that an earlier probe gave back runs on a second lexer.** `IsArrowFunction` swaps
  `TGocciaLookAheadLexer` and its token list in for the probe and out again after it. Only the probe's answer reaches
  the parse, which scans the same source under its own goals, so a token the parse uses is never one that was lexed
  under a goal the parse did not choose. A probe that read fewer than 256 characters does not start this: reading so
  few again costs no more than the second lexer.
- **After such a probe the parse's own token list holds what the probe would have left there.** Some of the parser's
  tests look at a later token only when it is already lexed, so the list is cut or read on to that place. This keeps
  ADR 0079's rule, and the error in broken code the one it was.
- **That lexer parks tokens where another would delete them.** Going back moves the end of its list. The next scan is
  given a parked token again if the goal it asks under reads that token the same, and else scans from there. It answers
  each call as a `TGocciaLexer` over the same source would.
- **An operator such as `>=` stays one operator to every reader until one steps past it.** The probe reads some of the
  same operators as the end of a parameter's type and the `=` of its default. So once a scan has stepped past one, the
  list holds it as two tokens, the first marked, and the tokens after it stay for the next probe. A reader that looks at
  a marked `>` sees the whole operator; one that reads a type may take the `>` alone, and the mark goes. In `a >=> b`
  the second token is a `=>`, read as a `>`. An operator whose second part would read as another token, as in `a >== b`,
  is not split, and a computed key that holds a marked one is read on the parse's own lexer instead.
- **A group is recorded with how it was read.** Next to where it closes, the record says which kind of group the scan
  took the bracket to open, whether the scan had met what the parse refuses before the group and by its end, whether a
  bracket in it pairs with none, whether it holds a template, and how many levels of nesting the scan went down in it.
  The second lexer also keeps which operators in the group the scan read whole and which `>` a type in it read: another
  probe may read the same operator otherwise later, and the mark on the token says only how it was read last.
  A scan steps over a group whose brackets do not pair, or that holds a template, only when it is in the state the
  first one was in and stays within the nesting limit. Groups that no bracket closes are recorded the same way, with
  where their scan ended.
- **A template is read in two ways, and each keeps to its own record.** The probe's scan reads a substitution as an
  expression; the skip that error recovery and types share counts its braces. The skip takes the scan's record only when
  the template holds no `/`, which the two can read differently.
- **A return type's read keeps a stretch wherever it ends,** also after a conditional type's `?`, with the state of the
  open conditionals, and up to a token that does not scan. What `ReturnTypedArrowClosesConsequents` asks of a type (do
  its `?` and `:` pair up, does it hold an `=`) is answered from counts kept per token (`TGocciaTypeTokenCounts`), so a
  stretch no longer carries counts.
- **Source on which a probe's answer depends on tokens an earlier one dropped is read as before.** That happens where a
  class, function or type parameter head fails beyond its keyword, and where the two readings of a template end at
  different places. All such source is a syntax error, and the error has to stay the one it was. From the first such
  place on no probe uses the second lexer, and only the groups that any scan may step over are recorded
  (`LeaveLookAhead`).
- **A probe that meets a token that does not scan inside a template starts again on the second lexer,** since each
  template around the token is read twice there, by the scan and by the skip. What the abandoned run noted by source
  offset (`TGocciaProbeMemo`) is taken back first, so the second run finds what a probe that runs once finds. The same
  holds for a probe that goes back from the second lexer to the parse's own.
- **The nesting limit's error ends the probe, and a level it refuses is not counted as open.** The parse reads the same
  source at least as deep, so the program is refused with that error either way. A scan used to catch it and read on,
  with the refused level still counted. The count then passed the end of the table it indexes, and the parser hung, met
  an access violation or named the wrong place (#3826). With the count put right alone, each level around such a
  template would read the rest twice, in time that doubles with each level. A type argument list still catches it,
  since `a < b` can be a comparison instead.

Keeping the tokens for the parse and changing their goal in place was not chosen. The parse would have to know for each
kept token whether the probe's goal was its own, and a regular expression read as a division, or the reverse, changes
every token after it.

## Consequences

- Nests around a division, a regular expression, a template or a split `>`, nests around a bracket that pairs with none,
  inside a template too, and the three shapes of #3728 parse in time proportional to their size. 300 defaults around
  `x / 2` cost 7,183 probe tokens. `scripts/test-cli-parser.ts` compares one parse of each of 25 shapes with eight of an
  eighth of its size, and `verifyArrowProbeBound` counts the probe tokens of nests with a division.
- A nest whose heads fail still costs the square of its depth, up to the nesting limit, as it did: `class A<T {` in
  5,000 defaults takes about as long as before.
- The second lexer's tokens and records grow with the source and are freed with the parser. A file in which no probe
  gives back 256 characters or more never creates it.
- A template in the key of an asserted type, nested, around brackets that do not pair or a comment left open still costs
  the square of its depth, up to the nesting limit, as it did: the two readings of such a template end at different
  places.
- Every probe's verdict and every error are unchanged but for the errors of source that nests past the limit in a
  template or a type, or that leaves a string open in nested templates. A string left open in 40 templates inside 40
  defaults was reported as nesting past the limit, and templates nested past the limit in defaults were reported at a
  place before the limit was reached. Both are now reported as what they are, where they are.
- Over generated `.js`, `.ts`, `.jsx` and `.tsx` programs, whole and broken, the verdict at every probe, the tree and
  the error were compared with those of `main`, at the nesting limit and at a limit of 40, where nests that meet the
  limit are short enough to compare many of them. No program was accepted by one and refused by the other.
  How many tokens the parse held after each probe was compared too. Of 35 million probes one left another number, in
  source that is refused at a type parameter list nothing closes.
