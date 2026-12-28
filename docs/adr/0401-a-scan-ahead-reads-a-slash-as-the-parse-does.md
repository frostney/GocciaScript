# Every scan ahead reads a slash by one rule

**Date:** 2026-12-28
**Area:** `parser`, `types as comments`
**Refines:** [ADR 0375](0375-groups-in-arrow-parameters-and-in-types-are-read-as-the-parse-reads-them.md), whose reading
of type arguments and asserted types in the scans stands. This ADR replaces the rule each scan used to choose how a `/`
reads with the one rule the parse follows, and keeps the places [ADR 0332](0332-a-token-asked-for-by-name-is-read-as-an-operator-first.md)
lists, where the parse asks for a token by name. It also refines
[ADR 0388](0388-a-head-search-steps-over-what-an-earlier-one-passed.md): a head search steps over a group an earlier
one kept only where it reads `await` and `yield` in the group as that one did.
**Related:** [#2700](https://github.com/frostney/GocciaScript/issues/2700),
[#2747](https://github.com/frostney/GocciaScript/issues/2747),
[#2783](https://github.com/frostney/GocciaScript/issues/2783),
[#3608](https://github.com/frostney/GocciaScript/issues/3608),
[Language — Regular expressions](../language.md#regular-expressions)

## Context

The parser reads ahead of itself in several places before it knows what it is reading: the parameters of an arrow
function and their defaults, a conditional's branches, a template substitution inside either, a type's expressions, a
`for` head that cannot be read, and the declarations that are erased whole. Each such scan steps over tokens and has to
choose, for each `/`, whether it starts a regular expression or divides, since the lexer scans a token once.

Most scans chose by the token before the `/`: a regular expression where an operand was expected, a division
everywhere else. That reads a division after the `)` of an `if`, `while`, `for` or `with` head, after the `}` of a
block or of a declared function, class or interface, and after `await`, `yield` and the `of` of a `for...of` head used
as operators. The parse reads a regular expression there. A regular expression that holds a `}`, `)` or `]`, a `,` or a
quote then moved the end the scan was looking for, and a valid program was refused (#2700, #2747, #2783). One scan, the
step over a function body in an ambient class's `extends` clause, already read by a fuller rule: it followed function
and class heads to their bodies, told an expression from a declaration, and read `await` and `yield` with the kind of
function around them.

Three designs were compared:

- **Ask the parse.** The parse could read an arrow's parameters as a parenthesized expression first and reinterpret
  them, as the specification's cover grammar does. That removes the arrow scan only; the scans of conditionals,
  templates, `for` heads and erased declarations stay, and the parse's trees, scopes and early errors would all have to
  be built twice or rebuilt.
- **Ask the record of what the parse read.** The token list records groups a scan passed (ADR 0375), and a head search
  keeps what an earlier search passed (ADR 0388). Both record what was already read. A scan ahead reads tokens the parse
  has not reached, so there is no record of how the parse reads them yet.
- **One reader in the scan state.** Lift the fuller rule out of the one scan that had it into the state every scan
  advances, so that each scan asks the same question of the same reader. This reads each token once per scan, as
  before, with a constant amount of work more per token.

## Decision

- **One reader, one rule.** Every scan advances the same scan state (`AdvanceScanLexicalState`) and takes the goal for
  the next token from it (`ScanGoal`). A `/` divides only where an operand has just ended, as
  [Language — Regular expressions](../language.md#regular-expressions) lists, and starts a regular expression
  everywhere else, the places of ADR 0332 included. A closing bracket of another kind than its opening one, which the
  parse refuses there, ends an operand as a closing bracket does.
- **The reader follows heads to their bodies.** It follows a `function` head (its `*`, name, type parameters,
  parameters and return type), a class head (its name, type parameters and heritage) and an interface to the `{` of the
  body, and tells an expression from a declaration by the token before the head. The `}` of a declaration's body ends
  no operand; the `}` of an expression's does.
- **The reader follows the kind of function.** A scan starts with the parse's own (`FInAsyncFunction`,
  `FInGeneratorFunction`, `FFunctionDepth`) and keeps its own copy, which the bracket stack puts back at each closing
  bracket. A function body takes its head's kind; an arrow function's body, block or concise, is async only after
  `async`, as `ArrowFunction` sets it, and so is every bracket in a concise body; a method's body, a block right in an object literal or a class body, is async
  after `async` and a generator after `*`. So `await` and `yield` are operators, after which a `/` starts a regular
  expression and a `{` opens an object literal, exactly where the parse takes them for operators. A scan never changes
  the parse's own state, so an error that ends a scan leaves nothing to restore. A scan nested in another, over a
  template substitution or a group, starts with the outer scan's kind and the head it follows.
- **A head search steps over a group only in the context it was read in.** ADR 0388 lets a head search step over a
  group an earlier search passed, because what a search finds in a group depends only on the group's kind and its
  tokens. With this reader it also depends on the kind of function around the group, which the two searches come to
  differently: the inner one from the parse, the outer one by following the heads it reads. Each group and template a
  search keeps also keeps that context (`ScanGroupContext`): whether `await` is an operator in it, the kind of function
  and arrow function around it, whether it is a class body, and its depth of functions against the ones the reading of
  `await` compares. A later search steps over it only in the same context, and reads it again otherwise.
- **An object literal after an operator.** A `{` after an operator, `as`, `satisfies`, `extends` or `new` opens an
  object literal, except where it opens a body; after `>`, `>>`, `>>>` or `void` only when no return type is open,
  whose last token may be one of these.
- **A type operator at a line end in a return type (#3608).** In the scan for an arrow's body, a line break after
  `keyof`, `unique`, `readonly`, `infer`, `asserts` or `is` that follows a `):` ends nothing when a return type read
  from that `:` reaches a `=>`, as the parse reads it. Where it does not, the word is a name, as `keyof` is in
  JavaScript, and the line break may end the expression.
- **An assertion on a `for` head's target** is read token by token, so that the reader finds the `of` after its type.

## Consequences

- The forms in #2700, #2747, #2783 and #3608 parse and run as Node and TypeScript 5.9.3 read them. 56,000 generated
  programs that put a regular expression after each kind of statement end, and a division after each kind of operand,
  inside each kind of scan, run as Node runs them, or as TypeScript emits them for the `.ts` ones; on `main` 14,486 of
  them were a `SyntaxError`.
- The list of exceptions in [Language — Regular expressions](../language.md#regular-expressions), where a scan read a
  division and the parse a regular expression, is gone.
- `asserts` at the end of a line begins no assertion in TypeScript, so a nested return type ending a line with it is
  still refused, as TypeScript refuses it.
- The reader does a constant amount of work per token, and keeps the declarations it follows by bracket depth, which
  the scans' bracket stack bounds.
