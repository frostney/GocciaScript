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
[ADR 0402](0402-a-type-reads-the-expression-in-a-key-or-a-default.md), whose records of keys and asserted types both
lexers use, and whose records of groups that do not pair now serve only the parse's own list once no probe may use the
second lexer (`LeaveLookAhead`);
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
again: 150 levels of `(p = (x / 2)) => p` in each other's defaults cost 91,051 probe tokens and 300 cost
362,101 (#2882).

Three more causes had the same effect without a token given back. A group was recorded only when its brackets pair by
their kinds, so one bracket that pairs with none left every group around it unrecorded (#2885). A return type's read
kept nothing from inside a default, and nothing after a `?` once an `extends` stood before it. And a read that ended at
a token that does not scan kept nothing (#3728).

## Decision

- **A probe inside source that an earlier probe gave back runs on a second lexer.** `IsArrowFunction` swaps
  `TGocciaLookAheadLexer` and its token list in for the probe and out again after it. None of its tokens reaches the
  parse, which scans the same source under its own goals, so a token the parse uses is never one that was lexed under a
  goal the parse did not choose. What it leaves is its answer, the notes that probes keep by source offset, and how far
  it read. A probe that read fewer than 256 characters does not start this, unless it has to start again (below):
  reading so few again costs no more than the second lexer.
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
  is not split. The type grammar goes over tokens by index, so it is given a copy of the type's tokens in which each
  marked operator is whole. Where one probe read an operator whole and another by a type, and nothing tells which of the
  two the running probe did, it starts again on the parse's own lexer.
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
  the template holds no `/`, which the two can read differently. Whether a template's substitutions read as types is
  kept by the template's source offset.
- **A return type's read keeps a stretch wherever it ends,** also after a conditional type's `?`, with the state of the
  open conditionals, and up to a token that does not scan. What `ReturnTypedArrowClosesConsequents` asks of a type (do
  its `?` and `:` pair up, does it hold an `=`) is answered from counts kept per token (`TGocciaTypeTokenCounts`), so a
  stretch no longer carries counts. Whether a key such as `[a in b]` is an expression depends on the brackets around it
  (#3721), so a stretch that a look at them goes below is not kept. The depth such a key stands at in its type counts
  for the nesting limit only where something in the key asks for the limit.
- **Source on which a probe's answer depends on tokens an earlier one dropped is read as before.** That happens where a
  class, function or type parameter head fails beyond its keyword, where a `!` and a `/` follow such a keyword, where
  the two readings of a template end at different places, and where the skip of a template meets a `/` that another scan
  read under the other goal. The error has to stay the one it was. From the first such place on no probe uses the second
  lexer, and only the groups that any scan may step over are recorded (`LeaveLookAhead`). In the heads this is a syntax
  error but for a member named like the keyword, as in `{ class<T>(x) {} }`, which is valid. A member does not count as
  a failed head where the token after it shows that it is one: a `(`, `,`, `;` or `}`, or the start of another member on
  the next line. After a signature whose type ends in anything but a name, a `)` or a `]`, such as `void`, `null`, `{}`
  or `A<B>`, a member named `class` or `function` on the next line does not show that, and counts as a failed head.
- **A probe that meets a token that does not scan inside a template starts again on the second lexer,** since each
  template around the token is read twice there, by the scan and by the skip. What the abandoned run noted by source
  offset (`TGocciaProbeMemo`) is taken back first, so the second run finds what a probe that runs once finds. The same
  holds for a probe that goes back from the second lexer to the parse's own.
- **The nesting limit's error ends the probe, and a level it refuses is not counted as open.** A scan used to catch it
  and read on, with the refused level still counted. The count then passed the end of the table it indexes, and the
  parser hung, met an access violation or named the wrong place (#3826). With the count put right alone, each level
  around such a template would read the rest twice, in time that doubles with each level. The parse mostly reads the
  same source as deep and refuses the program anyway. In a few nests, such as computed keys in a class's `extends` type
  arguments inside templates, only the probe passes the limit; production builds refused those before too. A type
  argument list still catches the error, since `a < b` can be a comparison instead.

Keeping the tokens for the parse and changing their goal in place was not chosen. The parse would have to know for each
kept token whether the probe's goal was its own, and a regular expression read as a division, or the reverse, changes
every token after it.

## Consequences

- Nests around a division, a regular expression, a template or a split `>`, nests around a bracket that pairs with none,
  inside a template too, and the three shapes of #3728 parse in time proportional to their size, but for the
  combinations below. The 300 defaults above cost 7,183 probe tokens. `scripts/test-cli-parser.ts` compares one parse of
  each of 33 shapes with eight of an eighth of its size, and `verifyArrowProbeBound` counts the probe tokens of nests
  with a division.
- Two combinations still cost the square of their depth ([#3840](https://github.com/frostney/GocciaScript/issues/3840)).
  In one, the parse itself splits the `>=` of a parameter's type, as in `(a: A<T>= 1) =>`, and the nest also holds other
  defaults or conditionals: the parse's list is read on again after each probe. It takes less time than before, 56 ms
  against 95 ms for 250 levels of `(a: A<T>= (b = 1) => 1) => 1`. In the other, a regular expression stands inside
  parenthesized objects or arrays in the alternates of nested conditionals, `c ? (a) : ({ k: /r/g })`: the type reader
  takes its first `/` for a division, and the two readings share no token after it. That one takes about a quarter
  longer than before, 27 ms against 21 ms at 200 levels. The same happens the other way round where a template in such
  an alternate divides right after a type's `>`, ``c ? (a) : `${x as A<T> / 2}` ``: the template's skip takes that `/`
  for the start of a regular expression. 200 levels of it take 22 ms; `main` refused 100 (#3826). The nests after a
  member that counts as a failed head (above) cost what they did.
- A conditional's return types are found with a table that reads ahead and gives its tokens back, on either lexer
  ([#3773](https://github.com/frostney/GocciaScript/issues/3773)). Around a `/` or a template, a nest in which each level
  builds one still takes time that doubles with each level. Two valid ones are known: a return-typed arrow whose type
  nests computed keys, and a class in an alternate with a signature of a method named `function` before the member that
  holds the next level.
- Parameter defaults of `async` arrows, and of async and generator functions, still cost the square of their depth, in
  the walk that looks for classes in them and not in the probe
  ([#3818](https://github.com/frostney/GocciaScript/issues/3818)).
- A nest whose heads fail still costs the square of its depth, up to the nesting limit, as it did: `class A<T {` in
  5,000 defaults takes about as long as before.
- The second lexer's tokens and records grow with the source and are freed with the parser. A valid file in which no
  probe that gives tokens back has read 256 characters or more creates it only where a probe starts again (above).
- A template in the key of an asserted type, nested, around brackets that do not pair, a token that does not scan or, in
  some of these nests, the end of the file still costs the square of its depth, up to the nesting limit: the two
  readings of such a template end at different places. Around a token that does not scan, any of those named below, it
  takes longer than before, about 0.4 s at 1,000 levels: an access violation or the wrong nesting error used to end the
  read within a few milliseconds.
- Two kinds of refused source are reported otherwise. A token that does not scan inside nested templates below the
  limit, such as a string, a comment or a regular expression left open, `1a` or `\q`, is now named; 40 templates inside
  40 defaults around one were reported as nesting past the limit. Templates and types that do nest past the limit in
  defaults get the nesting error where the limit is reached, and not at an earlier place, an access violation or no
  answer at all.
- Generated `.js`, `.ts`, `.jsx` and `.tsx` programs, whole and broken, were parsed 2.9 million times by this parser,
  with every probe that may run on the second lexer on it, and by the one of `main` with only the count of levels put
  right. In all that stay below the nesting limit the verdict at each of 27 million probes, the tree and the error were
  the same. In 36 of those parses a probe left the parse a different number of tokens. In each one that was looked at, a
  type reads part of an operator such as `>>` or `>=` and that reading is then given up; nearly all of them are refused.
  At a limit of 40, where nests that meet the limit are short enough to compare many of them, other answers differed
  only where this parser reports the nesting limit. Against `main` itself, no generated program was accepted by one
  parser and refused by the other.
