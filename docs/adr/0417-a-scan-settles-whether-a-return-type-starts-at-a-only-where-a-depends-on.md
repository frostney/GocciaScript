# A scan settles whether a return type starts at a `:` only where a `/` depends on it

**Date:** 2026-12-29
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0412](0412-the-scan-of-an-expression-in-a-type-only-finds-where-it-ends.md), whose consequences name
the valid expressions in a type that stayed refused;
[ADR 0401](0401-a-scan-ahead-reads-a-slash-as-the-parse-does.md), whose reader guesses at a `:` after a `)`; and
[ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md), whose list reader takes no default
**Related:** [#3823](https://github.com/frostney/GocciaScript/issues/3823),
[#3856](https://github.com/frostney/GocciaScript/issues/3856),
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
- **The guess after `c ? (x) :` stays, and is settled only where a `/` depends on it:** at a `/` after `await` or `yield`
  that the scan takes for an operator, and at a list that fails in code that runs and would hold in a type. There the
  parser reads on from the `:` over the type and the arrow function's body and counts the `:` that follow
  (`SplitReturnTypeEnd`), as `ReturnTypedArrowClosesConsequents` does for the parse. Where no return type starts at the
  `:`, it also asks whether the bracket stands in a call's type arguments.
- **What was read to settle it is kept.** The answer depends on how many conditionals are open, and is kept with
  the numbers it holds for: a return type starts for each number up to the `:` that follow the body, and for none above.
  The tokens up to the end of the body stay for the scan that asked, and the `:` that follow the bodies of a nest are
  counted from what the inner ones found (#3553). The parse takes the settled answer instead of counting again.
- **How many conditionals are open is counted without the guesses before it.** Each `:` names the one before it in the
  expression, and what those started is settled first (`SplitConsequents`).
- **The scan's tokens are put back as they were** where a read that starts before the scan's cursor split a `>` off a `>=`
  or `>>` that the scan had taken. The lexer keeps a token only when it drops it (`KeepTokens`), so a read that splits none
  copies none. The undo of a split cannot do this by itself: it does not know the scan's cursor, and a read that starts at
  the cursor, as nearly all do, wants its tokens dropped. A list that such a read tried at a `<` is not read again by the
  scan of each group around it (`SharesArgumentStarts`).
- **A default in a function type is stepped over in a type argument list that is erased.** The type grammar reads the
  list with the rest of the type. A list in code that runs still takes no default (ADR 0345).
- **The name after `asserts` takes no type arguments,** in code that runs and in types: `1 as (x: any) => asserts x < 2`
  compares.

Settling every such `:` when the scan meets it was the alternative. Most of them hold nothing that depends on the answer,
and each would cost a read of the type and the body.

## Consequences

- Each form #3823 lists is a type in an annotation, an asserted type, a type alias and an interface.
- No form needs a parse of the whole expression. In nests of 64 and 128 such return types, each in the body, the return
  type or the other branch of the one before, the instructions double with the depth: 16.5 and 33.3 million for bodies,
  most of which were refused before. The nests that were taken before cost 15 to 48 % more, 23 and 27 million for 128
  chained ones. Code without such a `/` costs what it did, within 0.3 % on three files.
- A chain of `a ? (b) : x => a ? (b) : x => …` before such a `/` takes time that grows with the square of its length, as
  it does on the tree before without the `/`: 13, 43 and 127 ms for 100, 200 and 400 links.
- Some refused programs take longer to be refused, 400 nested return types without their `:` 13 to 24 ms.
- After a list in an erased expression both `/` of `[(a<b> /+/g)]` are divisions, so it is refused in further brackets
  too, as it is by TypeScript.
- The answer is not asked for past the parser's nesting limit, which refuses the program itself.
