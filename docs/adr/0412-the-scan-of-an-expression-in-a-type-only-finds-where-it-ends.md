# The scan of an expression in a type only finds where it ends

**Date:** 2026-12-28
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0402](0402-a-type-reads-the-expression-in-a-key-or-a-default.md), whose type grammar reads the
expression in a computed key or a default after a token-level check that refused some whole expressions, and whose
consequences name nests that took more than linear time;
[ADR 0344](0344-a-committed-type-is-read-by-the-type-grammar.md), whose token-level check reads a type before the
grammar does; [ADR 0356](0356-a-skipped-type-declaration-is-read-by-the-type-grammar.md), where that check read the
expressions of a declaration erased whole first; and
[ADR 0401](0401-a-scan-ahead-reads-a-slash-as-the-parse-does.md), whose reader took `await` and `yield` in a type for the
function around the type, and which left a return type with a `=` to be judged up to that `=`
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
  (`canFollowTypeArgumentsInExpression`), so a `/` after the list divides. A JavaScript file is read the same way. That is
  this engine's own choice: TypeScript's parser reports no fault for `[a<b> /+/g]` in one, and here it is refused in both,
  so that an annotation reads alike in both kinds of file. The same scan finds the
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
  whoever reads it, since one reading's division can be another's regular expression that holds the bracket. A lexer error,
  such as a string that is not closed, ends them in the same way.
- **What a scan found out about a group that does not pair is kept by where the group starts,** the lexer error that ended
  it included. A later scan takes that answer when no token lexed after the opening bracket could read otherwise.
- **The type arguments in a class's `extends` and `implements` clauses are read once,** and the token after them says
  whether they are a call's or the clause's own.
- **Types are read outside the function around them.** ADR 0401's reader reads `await` and `yield` by the kind of
  function around a bracket. TypeScript drops that kind when it reads a type, and so does the type grammar, so a scan
  starts a type, or a declaration erased whole, outside every function: `let x: { [f(yield / 2)]: 1 }` divides in a
  generator. A function inside the type sets its own kind. An interface's own member names go with its body, where
  TypeScript reads them in the function around the interface; they are names here, in the parse and in every scan.
- **The nesting limit ends the scans of every group around it at once** too. A level that reaches the limit is not read
  again from each level around it; the caller of the outermost scan steps over the tokens.
- **What is kept of a group that does not pair is kept with how it was read:** the kind of its opening bracket and of the
  function around it (`ScannedGroupContext`), as ADR 0401 keeps what a head search passed.
- **A return type with a default is read whole.** ADR 0401 had the grammar decide where it failed before the first `=` of
  what may be a return type, `c ? (x = 2): T`. The grammar reads the default itself now, so it is asked about the whole.
- **A `<<` that opens a generic function type is never read again as a shift.** The `=>` that made it a list leaves no other
  reading, so the list's own tokens are kept.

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
- Two kinds of valid expression with a type argument list are still refused, as before this decision. A default in a
  function type in a list that a `,` or a single division follows is read as if the list were a call's:
  `(p = f<(x = 1) => T, U>(1), q = 3) => void` and `[f<(x = 1) => T> / b]`. In a parameter's default that runs, an asserted
  type's key takes no single division after a list: `(x = a as { [a<b> / 2]: 1 }) => x`.
- 466 nests were timed at 16, 64 and 256 levels: 94 cycles of asserted types, return-typed and generic arrow functions,
  templates, classes, calls' lists, defaults, objects and divisions, each valid, unfinished, not closed, with a stray `)`
  and with a string that is not closed, as far as the cycle allows it. Each valid nest takes at most 2.5 ms at 256 levels
  and grows no faster than its length. Before, several cycles ran past 10 s at 128 levels, valid ones included.
- Some broken nests still take time growing with the square of their depth, about 65 ms at 256 levels at most: those
  that divide after the `}` of a function's or a class's body or after a `>`, where a `/` could start a regular
  expression instead, and classes with `implements` lists around an unfinished expression.
- A nest past the parser's nesting limit of 1,024 templates and classes is stepped over in time that grows with its
  length: 1,000 classes in 1,000 templates take 4 ms, where it was 360 ms before. Type syntax before a `/` in the levels
  that are stepped over is read by the scan's token rules alone.
- Three forms are read in a function's context although a type holds them, since ADR 0401's reader cannot know it at the
  bracket: a function type's parameters in a call's type arguments, `async () => f<(p = await / 2) => T>(1)`; in a
  default, a type or a call's type arguments after `a ? (b) :`, such as `(p = a ? (b): { [await / 2]: 1 } => 1 : 2) => p`;
  and in a type the arrow function after `a ? async (x) :`, as in `{ [a ? async (x) : b => await / 2]: 1 }`, which is
  taken for an async one with a return type. There `await` and `yield` are the operators, so the `/` starts a regular
  expression and the program is refused.
- A lexer error inside nested templates left its levels counted. From 46 levels on, a string that is not closed was reported
  as too deep a nest, and 80 levels of templates and asserted keys around one crashed the parser. The levels are now given
  back, so the error is the lexer's at any depth.
