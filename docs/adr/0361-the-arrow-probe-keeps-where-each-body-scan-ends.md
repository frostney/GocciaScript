# The arrow probe keeps where each scan of a return-typed arrow's body ends

**Date:** 2026-12-26
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0351](0351-type-arguments-are-read-wherever-typescript-reads-them.md), whose scan over a
return-typed arrow's body reads type syntax as the parse does; this makes that scan read every form a body holds and
read each token once. And [ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), which
keeps a group a scan read; this keeps where a scan ended.
**Related:** [#3549](https://github.com/frostney/GocciaScript/issues/3549),
[#3565](https://github.com/frostney/GocciaScript/issues/3565), [#3553](https://github.com/frostney/GocciaScript/issues/3553),
[Type annotations](../type-annotations.md#arrow-return-types-in-conditionals), [Profiling](../profiling.md)

## Context

In a conditional's consequent, `(x): T => body` is a return-typed arrow only when the conditional's `:` follows its
body, one `:` for each consequent it sits in. `ReturnTypedArrowClosesConsequents` answers that by scanning the body
with `SkipAssignmentExpressionForProbe`, which counts brackets, `?` and `:` instead of parsing. Three defects came
from that scan:

- It stopped early in bodies it did not read as the parse does: a `/` after an asserted type or a `new` expression's
  type arguments (`x as Array<number> / 2`, #3549), a class expression's type parameters or generic superclass
  (`class<A, B> {}`, `class extends B<C, D> {}`, #3565), and a function expression whose `{` follows its return type
  on the next line. The arrow was then refused, or read as a parenthesized consequent.
- Each enclosing consequent scanned the bodies nested in it again, so a nest of `n` such conditionals cost `n²`
  tokens (#3553).
- The scan lexed the body ahead of the parse, so the parse met each `<` with tokens after it already lexed, and its
  record of what each `<` opens (`TryReadTypeArgumentList`, kept only at the lexer's frontier) did not apply. A line
  of `n` comparisons in a body cost `n²` type-argument probe tokens (#3553).

Two designs were compared.

- **Decide from the parse.** Parse the consequent as an arrow, keep it if the `:` follows, else rewind and parse it
  as a parenthesized expression, as TypeScript does. No parse in this parser rewinds today: parsing an expression
  records private names and their references, warnings, direct-`eval` use, labels, module-detection flags, nesting
  frames, deferred error positions and arena nodes, and every one would need undoing. A nest of attempts that fail
  inside each other is exponential unless each parsed subtree is memoized, and the memo would have to hold across the
  differing consequent depth each attempt runs at.
- **Teach the scan.** Have the scan read each form the parse reads, and keep where each scan ends so that no scan
  reads tokens another has read. The scan stays a token walk with no side effects, which the probe already is.

## Decision

The scan reads each form a body holds, and keeps where every scan it would start ends.

- **What the scan reads.** At every depth of brackets it steps over type syntax as the parse reads it: type
  arguments after an operand, a generic arrow's type parameters, an asserted type after `as` or `satisfies`, a
  function expression's head up to its body's `{` on any line, and a class expression's type parameters, superclass
  with its type arguments, and `implements` list up to its body. A function head's parameters, what a superclass holds
  in parentheses or square brackets, and the body of a class or function expression that is a superclass are each
  scanned as one group by the same scan, so the ends of the scans inside them are kept too, and so is each substitution
  of a template. A template whose substitution that scan cannot read to its `}` is walked as before, and the tokens
  of that walk are counted as arrow probe tokens. A function or class head is read by calls into the scan, so each
  is a level of the parse's nesting while it is read, as each substitution is: past the limit, or with the native
  stack nearly spent, the probe reads no more heads (`FProbeRefused`), and the parse, which reads the same heads at
  least as deep, raises the nesting error.
- **What fails is read once.** A function or class head that cannot be read up to a body, and type parameters that
  no `(` follows, keep the tokens they lexed, with the groups their scans recorded. When the tokens a head read pair
  their brackets, the scan goes on from the token where the head stopped; otherwise it steps over them one by one,
  passing each recorded group whole. Either way the head is kept in `FHeadFailures`, by the offset of its first token,
  with where the scan went on, so no scan reads it again. The tokens it read in its type parameters and return type,
  which a head that is read keeps as a type annotation's, are counted as arrow probe tokens. A head, a group or a substitution that reads to the end of
  the file leaves the scan there. Type parameters the collector cannot read, in a head or where an operand starts, and
  a return type it leaves inside a bracket, are ones the parse refuses as well: the probe then reads no more heads
  (`FProbeRefused`), since no answer it gives makes the source valid. Inside brackets, an asserted type that the collector refuses
  is read token by token, as the scan read it before. The candidate's return type must be accepted
  by the type grammar (`TypeGrammarAccepts`), as the parse requires once it commits to the arrow: in
  `c ? ({ a: 1 }) : async () => 1` the "type" `async ()` is the alternate's arrow, not a type.
- **What is kept.** A scan registers each `=>` and `:` it passes, and its own start, with the depth and the count of
  open `?` there. When a token ends what a scan from one of them would read (`,`, `;`, a closer, a `:` with no `?` of
  its own, a line break where automatic semicolon insertion would end it, the end of the file), that scan's end is
  kept in `FProbeEnds`, by the source offset of the token it starts after: the offset of the token it stops at and
  whether that token is a `:`. A scan from that token would read the same tokens the same way to the same end, since
  every test that ends a scan is made at the depth it started at and each depth counts its own `?`. No end is kept
  for a scan whose range holds a `/`, a regular expression, a `/=` or a template lexed before the scan began, which a
  scan of its own could lex apart.
- **How it is used.** `ReturnTypedArrowClosesConsequents` follows the kept ends from the token after the `=>`, each
  `:` leading to the next scan, and counts the `:` in a row (`KnownColonRun`, which stores the count on each entry of
  a run known to its end). Enough `:` takes the arrow; a run known to end short refuses it; otherwise it scans and
  reads on over the alternates after the `:` it needs, so that the probes nested in the body find their answer kept.
- **Tokens go back.** After the scan the lexer is restored to before the body, so the parse lexes the body again
  under its own goals and meets each `<` at the frontier, where its record of what the `<` opens applies.

## Consequences

- The forms in #3549 and #3565 are return-typed arrows in a consequent, as outside one and as in TypeScript.
- Both counters stay in proportion to the source for #3553's shapes and for nests that mix comparisons, nested
  conditionals, class expressions, superclasses in parentheses, class and function expressions as superclasses,
  function parameter defaults, templates, regular expressions, generic calls and JSX: a line of 1,000 comparisons
  in one body costs 4,000 type-argument probe tokens where it cost 1,003,000, and a nest of 150 consequents 1,796
  arrow probe tokens where it cost 101,326. `verifyArrowProbeBound` measures each shape at two sizes.
- The parse lexes a return-typed arrow's body twice, once in the scan and once after it, as it already lexed tokens a
  goal-sensitive scan dropped (ADR 0264). Parse time of ordinary files is unchanged.
- An entry is keyed by source offset and lives as long as the parser; offsets are unique within one source, and the
  maps are freed with the parser.
- A head that cannot be read costs its tokens once, however such heads nest and mix. A nest of 14 overload signatures
  in parameter defaults, a valid program, costs 230 arrow probe tokens where it cost 311,283, a count that doubled with
  each level. Nests the parse refuses, of function and class heads with no body and of type parameters, are compiled
  by the `Function` constructor, which hands the SyntaxError to the program so that the run writes its profile, and
  `verifyArrowProbeBound` measures them at two sizes as well. A nest of 200 function heads with no body in each other's
  type parameters costs 6,015 arrow probe tokens; a scan that steps over each failed head's tokens, as it did
  before, costs 608,215 counted the same way.
- A probe that met type parameters the parse refuses can give another answer than it would without them. The parse
  refuses the source either way, though its message can name another place.
- A nest of 100,000 function heads or superclasses in a return-typed arrow's body is refused where the same body in
  an arrow with no return type, which is not probed, is refused. Without the level, the probe's own calls exhaust the
  native stack first and crash the process.
