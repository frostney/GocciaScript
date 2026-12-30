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
[#3786](https://github.com/frostney/GocciaScript/issues/3786),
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

Four designs were compared:

- **Ask the parse.** The parse could read an arrow's parameters as a parenthesized expression first and reinterpret
  them, as the specification's cover grammar does. That removes the arrow scan only; the scans of conditionals,
  templates, `for` heads and erased declarations stay, and the parse's trees, scopes and early errors would all have to
  be built twice or rebuilt.
- **Parse on trial.** Parse the arrow function, and go back when that fails. The parse creates scopes, trees and names,
  and raises early errors, which a failed trial would have to undo; and a trial inside a trial reads its source again,
  so the time grows as a power of two with the nesting of defaults.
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
- **The reader follows heads to their bodies.** It follows a `function` or method head (its `*`, name, type parameters,
  parameters and return type), a class head (its name, type parameters and heritage), an interface's (its name, type
  parameters and `extends` list) and a `match` head to the `{` of the body, and tells an expression from a declaration
  by whether an operand is still to come where the head, its `async` or its first decorator starts. The `}` of a
  declaration's body ends no operand; the `}` of an expression's does.
- **What it follows is kept per bracket depth.** Each depth has its own head, its own declaration (the binding, its type
  and its initializer), its own count of open conditionals and its own body. So a bracket inside a head, such as a
  parameter's default, changes nothing for the head around it; a comma inside type arguments, or a `{` inside a return
  type, ends nothing; and a `:` after a `)` starts a return type only where no conditional is waiting for its `:`. A
  line break that ends a statement ends its declaration as a `;` does. The class heads and the arrow functions with a
  concise body that are still open are two stacks beside the depths.
- **`as` and `satisfies` are names where no assertion can start.** The reader takes one as an assertion
  (`ScanStartsAssertion`) only after a complete operand on its line, and not as a binding's or a member's name or as
  the parameter of an `async` arrow function (`async as => 1`), and the scan that steps over asserted types asks it.
- **A type ends an operand where the parse ends the type.** The reader follows the type of an `as` or `satisfies`, of a
  declaration and of a return type to its last token, so a `/` after `as const`, `as void` or `): (A | B) => x` reads as
  after any other operand, and a `>=`, `>>=` or `>>>=` closes type arguments as the parse splits it.
- **A `:` after a group in a conditional or a `case` is read both ways until one is certain.**
  `c ? (x): Map<A, B> => x : 0` and `c ? (x) : a < b, y` differ only at a `=>`. Where the reader would end the
  expression, at a `,` after a `<` or at a line break after a word that may be a type operator, it keeps what that ends,
  and puts it back when a `=>` shows that it read a return type. A token that no type holds outside its brackets, such
  as `&&`, an `async` arrow function or a `?` without an `extends` before it, shows that it read an expression, and so
  does a group that cannot be parameters, such as `(1)`. A return type that is a function type ending in a name, as in
  `c ? (x): (y) => T => z : 0`, shows only at the next `:`. The reader notes the possible `:` with the arrow function whose
  body it then reads, so these nest in one another, and the first `:` that no `?` in that body waits for ends it, as
  TypeScript reads it.
- **The reader follows the kind of function.** A scan starts with the parse's own (`FInAsyncFunction`,
  `FInGeneratorFunction`, `FFunctionDepth`) and keeps its own copy, which the bracket stack puts back at each closing
  bracket. A function or method body takes its head's kind, async after `async` and a generator after `*`. An arrow
  function's body, block or concise, is async only after `async`, as `ArrowFunction` sets it, and so is every bracket in
  a concise body. A concise body ends at the `:` of a conditional that began before its arrow, at a comma outside type
  arguments, at the end of its statement, or at the bracket that closes its group. In a class field's initializer, up
  to the end of the field, `await` is a name whatever async function, static block or module is around the class, as
  `ParseClassFieldInitializer` reads it. So `await` and `yield` are operators, after which a `/` starts a regular
  expression and a `{` opens an object literal, where the parse takes them for operators. A scan never changes the
  parse's own state, so an error that ends a scan leaves nothing to restore. A scan nested in another, over a template
  substitution or a group, starts with the outer scan's kind and the head it follows.
- **A scan that starts inside an expression starts with what is around it.** Scans run in a row where one ends at a `:`
  and the next reads on: over the branches after an arrow function in a conditional, and in a template substitution.
  They share one reader state, since that `:` may begin a return type, whose arrow function the next scan then reads
  (`c ? (x): T => async (): U => await /re/ : 0`). Such a row starts with the conditionals the parse is in and the kind
  of function each stands in, which the parse keeps for each open conditional (`FConsequentFunctions`).
- **A head search steps over a group only in the context it was read in.** ADR 0388 lets a head search step over a
  group an earlier search passed, because what a search finds in a group depends only on the group's kind and its
  tokens. With this reader it also depends on the kind of function around the group, which the two searches come to
  differently: the inner one from the parse, the outer one by following the heads it reads. Each group and template a
  search keeps also keeps that context (`ScanGroupContext`): whether `await` is an operator in it, the kind of function
  and arrow function around it, whether it is a class body or in a class field's initializer, and its depth of functions
  against the ones the reading of `await` compares. A later search steps over it only in the same context, and reads it
  again otherwise.
- **An object literal after an operator.** A `{` after an operator, `as`, `satisfies`, `extends` or `new` opens an
  object literal, except where it opens a body; after `>`, `>>`, `>>>` or `void` only when no return type is open,
  whose last token may be one of these.
- **A type operator at a line end in a return type (#3608).** In the scan for an arrow's body, a line break after
  `keyof`, `unique`, `readonly`, `infer` or `is` that follows a `):` ends nothing when a return type read from that `:`
  reaches a `=>`, as the parse reads it. Where it does not, the word is a name, as `keyof` is in JavaScript, and the
  line break may end the expression. The return type is read once for each such `:`, not once for each line, and
  only up to a token no return type goes past (`=`, `,` or `;` outside its brackets).
- **What cannot be a type is no return type, a `=` in it or not (#3786).** In `c ? (d) : c ? (x = 2): T => x : 1` the
  arrow scan reads `c ? (x = 2): T` after the first `:`. A type with a `=` used to be left to the parse, since the type
  grammar cannot read a default there. The grammar now decides where it fails before the first `=`.
- **An assertion on a `for` head's target** is read token by token, so that the reader finds the `of` after its type.

## Consequences

- The forms in #2700, #2747, #2783, #3608 and #3786 parse and run as Node and TypeScript 5.9.3 read them. 84,000
  generated programs that put a regular expression after each kind of statement end, and a division after each kind of
  operand, inside each kind of scan, and that nest heads, arrow functions and type syntax in one another, run as Node
  runs them, or as TypeScript emits them for the `.ts` ones; on `main` 28,756 of them were a `SyntaxError`.
- **The grammar is now read twice.** The reader is a second, smaller reading of where a statement, a head and an operand
  end, kept by hand beside the parse. A change to the grammar that adds a head, a body in braces, an operator word or a
  way to end a statement has to be made in both, with a test inside an arrow function's parameter default, where only
  the reader's answer finds the parameters' end.
- The list of exceptions in [Language — Regular expressions](../language.md#regular-expressions), where a scan read a
  division and the parse a regular expression, is gone.
- `asserts` at the end of a line begins no assertion in TypeScript, so a nested return type ending a line with it is
  still refused, as TypeScript refuses it.
- The reader is not proven to match the parse on every program. The checks behind this change know one form a scan
  still reads otherwise, in a JavaScript file only: `c ? (n): T => c ? (n): Map<A, B> => n : 1 : 2`
  ([#3873](https://github.com/frostney/GocciaScript/issues/3873)), which was refused before as well.
- The reader does a constant amount of work per token, but for two reads: a return type once per `:` before it (#3608),
  and the group before a `=>` that may be a function type's, once. Those reads step over each group already read inside
  what they read, so function types nested through their parameters' defaults cost one read each. What such a group is
  read as is kept, so that scans that pass it again do not read it again where its brackets do not pair up. What it keeps is
  bounded by the scans' bracket stack, the class heads and the arrow functions whose concise bodies are open.
