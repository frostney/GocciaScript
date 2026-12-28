# A head search steps over what an earlier one read to its stop

**Date:** 2026-12-28
**Area:** `parser`
**Refines:** [ADR 0388](0388-a-head-search-steps-over-what-an-earlier-one-passed.md). Its decision that a search
steps over the groups and template literals an earlier search passed whole stands. This ADR also lets a search step
over what an earlier search read from a bracket it still had open to the closing bracket where it stopped, so that a
nest each of whose levels lacks one of its closing brackets, the shape ADR 0388 leaves out, costs about as much as one
search of the outermost head.
**Related:** [#3735](https://github.com/frostney/GocciaScript/issues/3735),
[ADR 0401](0401-a-scan-ahead-reads-a-slash-as-the-parse-does.md),
[Language — Traditional `for(init; test; update)` Loop](../language.md#traditional-forinit-test-update-loop)

## Context

When the parse of a `for` head fails, the handler of every head around it searches its own head for a `;` at its own
depth (`ForHeadHasOwnSemicolon`), the innermost head first. A search stops at the first closing bracket with none of
its kind open. In a nest whose levels each lack one closing bracket, that is a bracket of the search's own level, and
there it still has brackets open: a closing bracket is paired with the last opening one, whatever their kinds. ADR 0388
keeps only the last group open there. The groups around it end past the stop, so the next search read them again,
token by token, and part of every level was read once for each head around it. With 2,000 elements a level, one parse
of 200 levels took 2.9 to 3.5 times as long as one of 100.

Three designs were compared:

- **Keep what the search read up to its stop.** At its stop a search knows, for the first bracket it still has open,
  all that the next search would learn by reading from there to the stop: the change to its counts, the least each
  count reaches, the brackets still open above it, and the reader's state inside it. The next search, which passes the
  same bracket with more of each kind open, can take that and go on from the stop.
- **Keep the groups around the stop as groups.** Each would need the bracket that ends it, which lies past the stop
  and which only a later search reaches. The next search would still read them once each to find it, which is the
  cost.
- **One pass that answers for every head.** The outermost search passes every head inside it, so it could note each
  answer. But the parse runs the innermost search first and does not know the heads around a failing one until the
  error passes through them. Each head's search also has its own depth, its own `of` and `;` tests at that depth and
  its own way to stop at an unmatched bracket, so the one pass would carry the state of every search at once.

## Decision

- **A search keeps what it read to its stop, as a span.** The span is kept by the source offset of the first bracket
  the search still has open. It holds where the stop is, what a group of ADR 0388 holds, the brackets still open above
  that first one, and the reader's state inside it. A search that reads to the end of the source keeps groups that
  reach the end, as before, and no span. A span that a later search steps over is dropped: that search keeps what it
  reads around it, so the span holds nothing the next one needs.
- **A later search steps over a span under the rule for a group.** The bracket opens the same kind of group in the
  same context (ADR 0401), the same `/` tokens are lexed in it, and no test that ends the search can hold before the
  stop. A group kept from the same bracket goes first. The search takes the span's brackets and state at its own
  depths. The state of the depths below needs no comparison: the reader keeps one state per bracket depth, and inside
  a bracket it reads what is around it only through the context.
- **An answer that needs a token stepped over is read again.** Where a type is still open at the stop, the reader goes
  on in it without the tokens before the stop. A type ends or goes on by its last tokens, and a closing bracket is one
  of them, so only four questions about a type can look back past the stop: whether a `):` is a signature's, before an
  `is`; whether a `>` closes a generic function type's parameters, before a line break and a `(`; whether a name takes
  an `extends` on the next line; and whether the group before a `=>` in a return type held a function type's
  parameters (ADR 0401). The last also needs the tokens of a group stepped over whole. A search that asks one of them
  there keeps nothing more and runs once more, stepping over nothing an earlier search kept, neither groups nor
  template literals.
- **Whether a group can be parameters is kept with it.** After the `:` of a conditional the reader asks whether the
  group before it can be an arrow function's parameters (ADR 0401). The first tokens of the group tell, so the search
  that reads them keeps the answer with the group, and with each bracket still open in a span, and a later one needs
  no second run for it. Where the group starts with a pattern that is still open at the stop, `({ a: [`, the answer
  waits for the token after the pattern, which the later search reads.
- **The B.3.5 search steps over no span.** It does not stop at an unmatched bracket inside another, so each bracket an
  earlier one passed is a whole group to it, or one that reaches the end. At its own depth it ends at a `)`, but reads
  on past a `]` or a `}`, as before: to end it there too would save reading the text after the nest's levels again,
  but changes which error a source with brackets of mixed kinds gets.
- **The error is the one a search that steps over nothing gives.** The message, line and column of each error, and
  whether warning recovery skips a loop, stay what they were, but where stepping over a group misled a search before:
  the reader then took a group whose tokens it had not read for an empty one. So
  `for (let a = () => { for (let b ! x [ c ? async (x): [ a / b, ) => => await /}/, 1 ] ] } ; ; ) {}` is now reported
  at its first `=`.

## Consequences

- An error deep in a nest of heads each of whose levels lacks its `]`, its `)` or its last `}`, or ends at a lone `}`,
  is reported in time that grows with the source, with each loop option and under warning recovery. So is one in a
  nest of `var x = init in obj` heads without their `]`, in a nest that mixes these levels with each other or with
  closed ones, and in one whose levels each leave a type open. `scripts/test-cli-parser.ts` compares one parse of a
  nest with eight of one an eighth as deep for these shapes, and checks the error and its place.
- **The bound.** The searches of a nest of D heads read each token once between them, plus, for each span stepped
  over, a constant number of tokens and a copy of the brackets left open in it. Those are at most all the brackets the
  source leaves open, so the copies are at most D times that number of small records. The parse's nesting limit bounds
  D by a constant, 1,024 or less by platform, but not the brackets after the error, which no production enters. So a
  nest that is mostly brackets left open still takes time that grows with the square of its depth, about as long as
  before this change: with 200 of them a level, 0.09 s for 100 levels and 0.28 s for 200. The bound rests on the
  nesting limit and on the reader keeping its state per depth.
- **Memory.** Since a span is dropped when it is stepped over, a nest has one at a time, and the spans hold memory in
  proportion to the brackets the source leaves open. A nest of 200 levels that each leave 200 brackets open, 109 KB of
  source, takes about 40 MB in all; with every span kept it took 606 MB.
- In a nest of `var x = init in obj` heads whose levels each lack a bracket, the B.3.5 search still reads what follows
  the level's loop once for each head around it, up to the first `,` or `;`. That is a few closing brackets, unless a
  level holds a long statement without either.
- A nest is still read again by each search where each level asks one of the four questions about a type of tokens
  stepped over. The first three take a malformed type in every level, the last an arrow function whose return type
  ends in a group that an inner search read.
- The bound is that of the searches. Where each level holds the next one in parentheses, `[([ … ])]` or the default of
  an arrow function's parameter say, and leaves a bracket open, the scan that tells an arrow function from a group
  reads what is inside them at each level, before any search, as before this change. So does it in a nest without a
  `for`.
- The two binary searches of the lexed `/` tokens (`SlashRun`) stay one pair for each bracket that has a group or a
  span, as in ADR 0388. Their number falls with the brackets the searches read, and this change adds no structure for
  them.
- A bracket a span puts back has no token of its own. It is neither recorded in the token list nor kept as a group
  when it closes.
