# The scan of an expression in a type only finds where it ends

**Date:** 2026-12-28
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0402](0402-a-type-reads-the-expression-in-a-key-or-a-default.md), whose type grammar reads the
expression in a computed key or a default after a token-level check that refused some whole expressions, and whose
consequences name nests that took more than linear time; and
[ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md), whose token-level check reads a type before the
grammar does
**Related:** [#3763](https://github.com/frostney/GocciaScript/issues/3763),
[#3773](https://github.com/frostney/GocciaScript/issues/3773),
[Type annotations](../type-annotations.md#code-after-a-complete-type)

## Context

A computed key (`{ [k]: T }`) and a parameter's default (`(x = d) => T`) hold an expression inside a type. Two readers
read it. A scan at the token level (`SkipTypeExpression`) finds where the expression ends, so that the lexer and the
type's own scan can go on, and it reported mistakes on the way, such as `[a b]`. Since ADR 0402 the type grammar then
reads the same expression as TypeScript's parser does.

The scan knew less than the grammar, so it refused expressions that TypeScript's parser takes: a decorated class, a class
with an `implements` clause or that extends a function expression, `await` as an arrow function's parameter, a type
argument list that opens with `<<`, a default in a function type in such a list, an arrow function in a conditional that
returns a function type, some divisions after a type argument list, and an index signature with a modifier or a typed rest
parameter (#3763). A call's type argument list that held such a key was no list, so the call ran as two comparisons.

ADR 0402 also left nests that took time growing with the square of their depth and, for a nest of return-typed arrow
functions in conditionals, templates and asserted types, exponentially: 40 levels took 0.12 s and 48 took 0.75 s (#3773).

## Decision

- **The scan only finds where the expression ends** and how its tokens are lexed. It raises nothing but a lexer error and
  a bracket that does not match. Whether the tokens are one expression is the type grammar's to say, in every place.
- **The type grammar reads a type before the token-level check does.** It keeps where each default ends, and the check
  steps over a key by its brackets and over a default by that end. When both refuse the type, the error that stands first
  is reported, as ADR 0344 decides.
- **A type argument list in the expression ends as TypeScript's parser ends it**
  (`canFollowTypeArgumentsInExpression`), in JavaScript files too, so a `/` after the list divides. The same scan finds the
  end of an arrow function's parameter default, which runs: there `a < b > /c/d` stays a comparison with a regular
  expression, and a list is what the parse takes for one.
- **The grammar checks the brackets of what it does not read.** The token-level check no longer reads the expressions of a
  declaration erased whole, so the grammar itself refuses a bracket that does not match in a function's or a class's body,
  `type A = { [() => { )]: 1 }`, and in a type nested past its depth limit. An interface's end is found by its brackets
  first, so the same key there is `Unclosed "{" in type syntax`.
- **A look ahead keeps what it lexed of a group.** The look that pairs a conditional's `?` and `:` dropped every token
  when a template or a `/` was among them, so each level of a nest was lexed and read twice. It now drops the tokens from
  the first one outside a finished group that another reading could lex otherwise.
- **A bracket that nothing closes ends the scans of every group around it at once.** Each level found out for itself that
  the group inside it does not pair, by going over the rest of the source. The innermost one now ends the outermost scan,
  which steps over the tokens once and reports the bracket. It does so only where every token in between lexes alike
  whoever reads it, since one reading's division can be another's regular expression that holds the bracket.
- **What a scan found out about a group that does not pair is kept by where the group starts,** the lexer error that ended
  it included. A later scan takes that answer when no token lexed after the opening bracket could read otherwise.
- **The type arguments of a class's superclass are read once,** and the token after them says whether they are a call's
  or the clause's own.

Keeping the check in the scan and teaching it each missing form was the alternative. It is what the scan did before, and
it means two readers of TypeScript's expressions that have to agree.

## Consequences

- Each of the forms above is a type in an annotation, an asserted type, a type alias, an interface and a class member, and
  a call's list whose key holds one is a list. A default of a parameter in the list itself stays refused (ADR 0345).
- Some errors have another message or stand at another token, since the grammar reports them: `{ [:]: 1 }` is
  `Expected expression` where it was `Unexpected ":" in expression`.
- An expression nested past the grammar's depth limit is checked for its brackets and a `;` alone. The token-level check
  read it before; ADR 0344 leaves a type that deep unread.
- Inside further brackets, and in a declaration erased whole, the scan still lexes a `/` after a type argument list as
  code that runs does, so one division there, `[(a<b> / c)]`, is an unterminated regular expression. Two divisions are
  read, `[(a<b> / c / d)]`, but the text between them is not.
- 186 nests were timed at 16, 64 and 256 levels: 37 cycles of asserted types, return-typed and generic arrow functions,
  templates, classes, calls' lists, defaults and divisions, each valid, unfinished, not closed, with a stray `)` and with a
  string that is not closed, and one of lists that never close. Each takes 0.2 to 4.1 ms at 256 levels, 3 to 29 times as
  long as at 16. Before, two of the cycles ran past 10 s at 128 levels, valid ones included, and the ones that grew with
  the square of the depth took up to 93 ms at 256.
- A nest that ends in a bracket that does not pair or in a string that is not closed still takes time growing with the
  square of its depth when it also divides after a `}`, a `>`, a `!`, a `++` or a `--`, where a `/` could start a regular
  expression instead: at most 63 ms at 256 levels. With a template and a conditional in the cycle it was exponential.
- These times hold for a nest within the parser's nesting limit of 1,024 templates and classes. Past it, no scan can read
  a level's group, and the time grows faster, as it did before: 480 classes in 480 templates, 1,440 levels to that count,
  take 51 ms.
