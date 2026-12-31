# A scan settles whether a return type starts at a `:` only where a `/` depends on it

**Date:** 2026-12-29
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0412](0412-the-scan-of-an-expression-in-a-type-only-finds-where-it-ends.md), whose consequences name
the valid expressions in a type that stayed refused;
[ADR 0401](0401-a-scan-ahead-reads-a-slash-as-the-parse-does.md), whose reader guesses at a `:` after a `)`; and
[ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md), whose list reader takes no default
**Related:** [#3823](https://github.com/frostney/GocciaScript/issues/3823),
[#3856](https://github.com/frostney/GocciaScript/issues/3856),
[#3956](https://github.com/frostney/GocciaScript/issues/3956),
[Type annotations](../type-annotations.md#code-after-a-complete-type)

## Context

An expression in a computed key or a default of a type is erased and never runs. The scans that find its end lex a `/`
as a division or as the start of a regular expression, and for that they have to know two things: whether `await` and
`yield` are operators there, and whether a type argument list ends as in code that runs or as TypeScript ends it in
types. Both depend on whether the expression stands in a type.

A scan knew that at the bracket of the key itself, but not inside further brackets, in a declaration erased whole or in
an asserted type in a default that runs, so `{ [(a<b> / c)]: 1 }` was refused.

In one place no scan can know it at the bracket. After `c ? (x) :` a return type or the conditional's other branch may
follow, and TypeScript decides by what comes after the arrow function's body: a return type needs a `:` there for each
conditional whose consequent the arrow function is in. So `c ? (x): { [await / 2]: 1 } => 1 : 2` divides, and
`c ? (x) : { [await /2/g]: 1 }` holds a regular expression. ADR 0401's reader guesses the branch.

## Decision

- **A scan carries whether what it reads is erased** (`IsErased`) into every bracket, template and function inside a type
  or a declaration erased whole. A type argument list there ends by TypeScript's own rule, at every depth. An asserted
  type inside code that runs begins it as well.
- **The guess after `c ? (x) :` stays, and is settled only where a `/` depends on it:** at a `/` after `await` or `yield`,
  and at a list that fails in code that runs and would hold in a type. There the
  parser reads on from the `:` over the type and the arrow function's body and counts the `:` that follow
  (`SplitReturnTypeEnd`), as `ReturnTypedArrowClosesConsequents` does for the parse. Where no return type starts at the
  `:`, it also asks whether the bracket stands in a call's type arguments.
  The look ends as well at what no expression holds: a bracket that closes one of another kind, a `:` after a literal in
  brackets where no `?` waits for one, or a `=>` after what is no return type. In a list of type arguments that is being
  tried, that ends the list alone, whose `<` then compares.
- **The arrow functions around the `:` are settled with it.** `await` is an operator or a name there by the function it
  is in, and a `:` before it says both whether that function is async (`c ? async (x) : y => …`) and whether its body
  has ended. So the scan keeps the arrow functions around each place, those that a `:` ended by a guess among them
  (`TScanReader`), and at each later `?` which of them had ended, and settles them from the outside in, whichever way
  the guess read the word. Where both words are names in every one of them, nothing is asked. A `:` after a call's
  arguments or an operator's operand, `c ? f(x) : …`, starts no return type and is not guessed about.
- **What was read to settle it is kept.** The answer depends on how many conditionals are open, and is kept with
  the numbers it holds for: a return type starts for each number up to the `:` that follow the body, and for none above.
  It depends as well on how the branches after the body read `await` and `yield`, so a `:` has one answer for each
  reading of the branches its answer rests on (`FindSplitRead`).
  The tokens up to the end of the body stay for the scan that asked, and the `:` that follow the bodies of a nest are
  counted from what the inner ones found (#3553). The parse takes the settled answer instead of counting again.
- **What a scan keeps, it keeps for the way it read.** The same tokens end elsewhere where `await` or `yield` is an
  operator and where the code is erased. What the scans keep by a source offset (where a scan ends, a head or an asserted
  type that failed, a group that is a function type's parameters) has both in its key (`ReadingKey`).
- **Further readings of a `:` have a limit.** A nest can read each `:` in as many ways as it has levels, and each reading
  goes to the end of the nest. The scans may spend 131,072 tokens and 8 for each code unit before the `:` on readings
  after the first. Past that the last answer holds for all, as one answer did for all before.
- **How many conditionals are open is counted without the guesses before it.** Each `:` names the one before it in the
  expression, and what those started is settled first (`SplitConsequents`).
- **The scan's tokens are put back as they were** where a read that starts before the scan's cursor split a `>` off a `>=`
  or `>>` that the scan had taken. The lexer keeps a token only when it drops it (`KeepTokens`), so a read that splits none
  copies none. The undo of a split cannot do this by itself: it does not know the scan's cursor, and a read that starts at
  the cursor, as nearly all do, wants its tokens dropped. A list that such a read tried at a `<` is not read again by the
  scan of each group around it (`SharesArgumentStarts`).
- **What a scan read stays where no other reading lexes it apart.** Only a `/` and the parts of a template lex in more
  than one way. A look that finds no return type leaves its tokens when each of them lexes alike whoever reads it: a
  template without a `/` does, and so does the `/` after a number or a `]` (`TokensLexAlike`). A look that finds a return
  type leaves the tokens of the type, and of the body where it read that. A list that failed is known to every later scan
  when neither a `/` nor a template came after its `<`, and a list in erased code that was read whole stays, with a `/` in
  it too, for the next scan of the same tokens. [Why the scans end](#why-the-scans-end) says what bounds the rest.
- **A default in a function type is stepped over in a type argument list that is erased.** The type grammar reads the
  list with the rest of the type. A list in code that runs still takes no default (ADR 0345).
- **The name after `asserts` takes no type arguments,** in code that runs and in types: `1 as (x: any) => asserts x < 2`
  compares.

Settling every such `:` when the scan meets it was the alternative. Most of them hold nothing that depends on the answer,
and each would cost a read of the type and the body.

## Why the scans end

A nest is read once from each place where a scan can start over or go back, and where a read inside it does the same, the
number of reads doubles with each level unless something is kept. These are the places. Every key starts with a source
offset, so *n* tokens give at most a fixed number of times *n* entries.

| Where the scan goes back | What is kept | Key | Read again |
|---|---|---|---|
| The `:` guessed about, for a look over the type, the body and the `:` after it | The answer, with the numbers of open conditionals it holds for (`TGocciaSplitRead`) | The `:`, whether it is erased, how `await` and `yield` read there, and how the branches read that the answer rests on | Once for each of the 8 readings. Other branches: 131,072 tokens and 8 for each code unit before the `:`, in all |
| The brackets in such a `:`, asked again at each `/` and each list in them | That none of them is in a type (`HoldsNoType`, `HoldsNoErased`), and how the word at that place reads (`BracketPlace`) | The bracket, while it is open; `BracketPlace` for the depth of functions right in it | Once for each bracket |
| A `<` that a list was tried at | What the list can belong to | The `<`, where no `/` or template came after it; else the `<` until a token after it is dropped | Once for erased and once for other code, then 131,072 tokens and 8 for each code unit before the `<`, in all. Past that a `<` that opened no list opens none |
| A list in erased code that was read whole | Its end and its follower (`TGocciaReadArgumentList`) | The `<`, while the tokens up to its end are the same | When a read around it dropped its tokens |
| The table of the conditionals in an expression in a type | Nothing: the scan goes over the same tokens next | | The brackets and the lists in it are stepped over |
| `(`, `[` and `{`: arrow parameters, bodies of functions and classes, literals | Where the bracket closes, or that nothing closes it | The bracket, while its closer is there; one that nothing closes, by what it was read as | When a read around it dropped its closer |
| The scan after a `=>` or a `:` | Where it ends, and how many `:` follow | The `=>` or `:`, whether it is erased, how `await` and `yield` read there | Never |
| A template that a look read whole | Where it ends (`TGocciaReadTemplate`) | The template, whether it is erased, and how `await` and `yield` read there, no deeper than it was read and while its tokens are the same | When a read around it dropped its tokens |
| A computed key in a type that a look read | Whether it holds one whole expression, or nests too deep to be read even on its own (`FLookKeyVerdicts`) | The `[`, while the tokens up to its `]` are the same | When a read dropped one of these tokens |
| A template | The error that ended it (`FFailedTemplates`), the last one that a guess decided (`FGuessTemplate`), and the nesting limit (`FLimitTemplate`) | The template, the kind of function, the guesses around it, whether it is erased; for the last one that a guess decided also the scan that no other is around; for the limit the depth and, where another read lexed them, the tokens | When a read around it dropped it |

So a token is read again only after a read dropped it, and two kinds of reads are in the last column. Those with a number
there drop tokens at most once each time, and that number, not the depth, bounds them. The others are repeated only by
such a read around them, and they step over the brackets and lists in them, so all of them together go over the nest once
or twice for it. Each read of the first kind then costs at most the length of the source, and there are at most a fixed
number of them for each token: time grows with the square of a nest's length at worst, not with a power of its depth.

It does so where a `/` in the middle keeps the tokens from staying. Seconds for 50, 100 and 200 levels, with
the tree before the guesses beside it:

| Each level, and the middle | This tree | Before |
|---|---|---|
| `` c ? (a) : ([`${ … }`]) ``, `a / 2` | 0.02, 0.07, 0.24 | 0.01, 0.06, 0.21 |
| `c ? (a) : (new C<(p = …)>)`, `f<T> / 2` | 0.04, 0.14, 0.54 | 0.05, 0.16, 0.65 |
| `f<(p = c ? (a) : …)>(1)`, `f<T> / 2` | 0.07, 0.25, 0.82 | 0.04, 0.15, 0.55 |
| `c ? async (a) : x => f<{ [ … ]: 1 }> / 2` | 0.05, 0.19, 0.68 | 0.01, 0.03, 0.08 |
| `c ? (a): { [ … ]: 1 } => 1 : 1` around `new C<(p = …)>`, `f<a / 2` | 0.05, 0.20, 0.75 | 0.00, 0.01, 0.01 |
| `c ? async (a) : x => [ …, await / 2]`, `1` | 0.01, 0.02, 0.09 | 0.00, 0.00, 0.00 |

Without such a `/` they grow with the depth: `f<(p = c ? (a) : … 1 …) => T>(1)` and the same with `new`, `[f<a / 2, …]`,
`[f<b>(1), …]` and `a < b ? (c) : ([…])`. So does `` c ? (x): { a: 1 } => `${ … }` : 0 ``, whose template the look at each
level had read.

A look asks in the same way before a bracket in an arrow function's body (`SettleBeforeGroup`). In
`c ? (a): T => c ? (a): { [ … ]: 1 } => 1 : 1 : 1` it is the `=>` after the innermost `}` that asks first. The look for the
outermost arrow function then read every bracket down to there before it asked for the next one, and so did each after
it: 5.7 times the tokens at 160 levels as at 20, for each level. Asked before the bracket, the innermost look is done
first and each around it steps over what that read. The pairs of brackets that it found in the type are kept too
(`TGocciaTokenList.NotePairedGroup`), as each look pairs up the brackets of its type before it reads it.

The depth of a scan grows with the nest's as well. A look counts its levels on from the place that asks for it. If
each look asked for the next one only at the `/`, at the bottom of a nest of templates, the depth would be the square
of the nest's: 823 for 40 levels of `` `${c ? async (a) : x => … await / 2 …}` ``. Looks would then end at the nesting
limit, and a look that ends there finds no return type, which refused valid programs from 45 to 80 levels on. So a
look that is 8 levels into a nest settles every guess around a template before it goes into it
(`SettleBeforeTemplate`): each look then starts one template further in than the one that asks for it. That asks
nothing new where a `/` follows, and one look under the same keys where none does.

Near the parser's nesting limit of 1,024 levels a list that is too deep to read counts as no list, also for a scan that
starts further in, where it would not be too deep. Such a program is refused, as it is past the limit.

## Consequences

- Each form #3823 lists is a type in an annotation, an asserted type, a type alias and an interface.
- No form needs a parse of the whole expression. In nests of 64 and 128 such return types, each in the body of the one
  before, the instructions double with the depth. Code without such a `/` costs what it did, within 0.1 % on five test files.
- The `:` that follow the bodies of a nest are counted once for each way the branches after them read. In
  `c ? (x): T => c ? (x): T => …` in an async function that is once for each level, also without a `/`: 13 % more
  instructions at 64 levels, 26 % at 128, and 16 ms where it was 7 ms at the 500 that the nesting limit allows. Elsewhere
  such a nest costs 3 % more.
- The nest of keys above takes 1.7 to 1.8 times the instructions it took before, at 50 levels as at 400.
- In `c ? (): T => async () => …` each look copies the list of the arrow functions around it that read otherwise, which is
  the square of the depth: 3 and 10 ms at 160 and 320 levels, where it was 1 and 2 ms. No token is read again for it.
- A chain of `a ? (b) : x => a ? (b) : x => …` before such a `/` takes time that grows with the square of its length, as
  it does on the tree before without the `/`: 5, 18 and 67 ms for 100, 200 and 400 links.
- So does a nest in which the `:` of each level says how the ones around it read: `a ? b ? async (x) : y => …` with a
  `: await / 2` for each level takes 10, 43 and 189 ms at 60, 120 and 240 levels, and was 0.6, 1.1 and 2.2 ms when the scan
  only guessed. Without the limit on readings it was the cube. The parser's nesting limit bounds the depth, and with it
  the time and the memory, at most about 165 MB for a nest at the limit.
- Between two readings that both hold, the arrow function wins as it does without the `/`:
  `c ? b ? async (x) : y => c ? (x): T => a : f(await / 2) : /:/` is read as the same program with `f(b)` is, not as
  TypeScript reads it, which refuses that one. Where one of the two readings is an error behind the `/`, that can refuse a
  program TypeScript takes; two generated ones that parsed before are in
  [#3794](https://github.com/frostney/GocciaScript/issues/3794), which has the cause.
  It can refuse valid JavaScript that TypeScript refuses too: in `[c ? async () : y => await / 1, /:/]` the arrow
  function's reading ends at the `:` in the last regular expression. That was so before; one generated program of this
  kind that parsed is in [#4041](https://github.com/frostney/GocciaScript/issues/4041).
- In an async function in a type, `await /` in the parameters of an arrow function that is not async starts a regular
  expression, as ES2026 §15.3 has it, also after a label (`lab: (p = await / 2) => T = 1 / 2`), where it was taken for a
  division before. TypeScript's parser divides there.
- In a JavaScript file `f<T> /[)]/` is an error in a type, where the `/` after a list divides, and a comparison in code
  that runs.
- Some refused programs take longer to be refused. Past the nesting limit the scans from many levels each read up to it.
  The time then levels off with the length, but higher than on the tree before: of 4,800 random nests of 400 levels the
  slowest, 1,600 brackets deep, took 58 s where it was 6 s, and all of them together 1.3 times as long.
- After a list in an erased expression both `/` of `[(a<b> /+/g)]` are divisions, so it is refused in further brackets
  too, as it is by TypeScript.
- A `}` that ends no substitution of a template ends every read, unless a `/` before it reads otherwise elsewhere
  (`TokensLexAlike`). Then it fails only the scan that met it: in `` c ? (a) : ({ [`${(await /}/)}`]: 1 }) `` in an async
  function a scan first reads a type, in which the `/` divides. Such a `}` in a program that is refused is then met again
  at each level: a nest of `` (a = c ? (a) : { [`${[ … ]}`]: 1 }) => 1 `` around `await /}/` where `await` is a name takes 24,
  98 and 380 ms for 60, 120 and 240 levels, where it took 1 ms.
- So is the end of a template that a bracket in it leaves open: `` c ? (a): T => `${( … )}` : 0 `` around a `}` takes 6, 22
  and 70 ms for the same depths, where it took 1 to 2 ms. Both are refused, and take 1 s at most below the nesting limit.
- The slowest valid nest found, `` `${c ? async (a) : x => f<{ [[yield / 2, …]]: a / 2 }>(1)}` ``, takes 0.9 s at the
  deepest level the nesting limit allows, 816 brackets, where it took 6 ms. So does
  `` c ? (a) : ({ [`${c ? async (a) : x => f<{ [ … ]: 1 }> /x/}`]: 1 }) `` at its deepest, 145 pairs, where it took 0.3 s.
  Past the limit 400 pairs take 12 s to be refused, where they took 2 s
  ([#4057](https://github.com/frostney/GocciaScript/issues/4057)). The slowest refused one that stays below the
  limit, `c ? (a) : (f<(p = c ? async (a) : x => c ? (a) : (f<(p = … await / 2 …`, takes 1.4 s, where it took 0.4 s.
- The answer is not asked for past the parser's nesting limit, which refuses the program itself.
