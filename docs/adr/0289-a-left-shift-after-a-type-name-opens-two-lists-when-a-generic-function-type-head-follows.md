# A left shift after a type name opens two lists when a generic function type's head follows

**Date:** 2026-12-21
**Area:** `parser`, `lexer`
**Refines:** [ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md), which described a
group record as a pairing of brackets, and [ADR 0079](0079-keep-speculatively-scanned-tokens.md), which left keeping a
probe's answer out of scope
**Related:** [#2683](https://github.com/frostney/GocciaScript/issues/2683),
[#3073](https://github.com/frostney/GocciaScript/issues/3073),
[Type Annotations: A Generic Function Type as the First Type Argument](../type-annotations.md#a-generic-function-type-as-the-first-type-argument)

## Context

A type argument list whose first argument is a generic function type starts with two `<`:
`Array<<T>(x: T) => T>`. The lexer takes the longest operator, so it reads the two as one `<<` token. The collector for
the type of an `as` or `satisfies` assertion counted that token as the two lists it opens. Every other collector, and
the check that runs over the tokens an annotation collected (`ValidateTypeSyntaxTokens`), took it for the shift
operator, which is no type syntax: `let fns: Array<<T>(x: T) => T> = [];` was a `SyntaxError`
([#2683](https://github.com/frostney/GocciaScript/issues/2683)). Around such a parameter or return type an arrow
function was no longer recognised either.

The type scanners also run in probes over source that turns out to be an expression, where `<<` shifts:
`c ? (a) : d << e > (f)`. Reading every `<<` in a type as two lists would change what such source means.

## Decision

A `<<` in a type opens two lists, the type arguments of the type name before it and the type parameters of a generic
function type, when two things hold:

- **A type name takes type arguments from it.** The token before the `<<`, on the same line, is a word that a
  declaration can bind and that is no predefined type, the last name of a qualified name, or the `)` of an import type
  (`LeftShiftFollowsTypeName`). It is not the name of a `typeof` query, which takes its type arguments from a `<`
  alone, and not a position where an object type expects a member's name.
- **The head of a generic function type follows.** The type parameters, the `>` that closes them, a parenthesised
  parameter list and `=>`.

`ReadsGenericFunctionTypeHead` reads the head ahead without raising. A bracket that does not match or a token that
cannot be scanned is a no; the look then puts everything back (`RewindTo`, and the lexer's checkpoint where it
scanned a token that depends on the lexical goal), and the reading that follows reports whatever is wrong. On a yes it
records the answer on the tokens: `RecordGroup(ShiftIndex, ListCloseIndex)` pairs the `<<` with the `>` that closes the
function type's type parameters. The passes over tokens a scanner already took read the record, `ValidateTypeSyntaxTokens`
and `IsFunctionTypeParameterList` through `IsGenericFunctionTypeLeftShift` and the type range reader behind
`goccia:ast` through `OpensTwoLists`, so they count the `<<` as the scanner did. A backtrack that scans the tokens again
drops the record with them. A head read once is not read again.

- **The limit.** Heads read one inside the other, in the parameters, constraints and defaults of a head, nest to 32
  (`MAX_GENERIC_FUNCTION_TYPE_HEAD_NESTING`); a return type is not read by the look and does not count. Without a
  limit a run of `<<`, none of which opens a head, is read again from each. A look refused at the limit says no and
  remembers the `<<` that started the outermost look, so the error reported at it names the limit: `"<<" nests at most
  32 deep at the start of a type argument list`. The look stops before it can know whether any of those `<<` begins a
  complete head, so the message does not say that one does.
- **Where it holds.** In annotations, in type parameter lists, in the type arguments nested in those of an `extends` or
  `implements` clause, in a function signature skipped under `--warning-unsupported-features`, and in the substitutions
  of a template literal type (read in place by `ReadsTemplateTypeSubstitutions`; one that holds a `/` is skipped whole
  as before). Only a scanner outside a look for a head reads a template that way. The look itself skips a template in
  the head whole and leaves its substitutions to the scanner that asked: a look that read them too would read the
  templates inside a head without `=>` twice, once in the look and once after it, and a nest of such templates would
  double the work at each level. A declaration the parser erases without reading a type, such as a type alias or an
  interface, records nothing; the type range reader decides there from the tokens, by the same head, once for each
  `<<` and with one scan of each bracketed group, so that its time grows with the size of the type.
- **Where it does not.** The name of a class or an interface and the names in its `extends` and `implements` lists take
  their type arguments from a `<` alone. The type arguments of a call or of `new` do not read the form: there the
  `<<` is still the shift operator.

Not chosen:

- **Having the type collectors split `<<` into two `<` tokens**, as `SplitGreaterInTypeSyntax` splits a `>=` for
  a `>`. A code review of the change named it. It was not evaluated for this decision. Whatever splits the token has to
  leave a `<<` that shifts alone, because the same scanners run over expressions.

## Consequences

- A `<<` can carry a group record without being a bracket of a group. `TGocciaTokenList.RecordGroup` and
  [ADR 0264](0264-the-arrow-probe-steps-over-a-nested-group-it-has-already-read.md) describe a record as a pairing of
  brackets that a later scan may step across. On a `<<` it is a stored answer, the `>` it names closes one of the two
  lists, and nothing steps from a `<<` to it: `SkipToRecordedGroupClose` steps only from `(`, `[` and `{`. A reader
  of `GroupClose` must not take every record for a bracket pair.
- [ADR 0079](0079-keep-speculatively-scanned-tokens.md) called memoising the result of a probe out of scope. This
  stores one: a yes is kept on the tokens, so no pass reads the same head twice. A no is not kept, which is why the
  nesting is bounded.
- Templates nested in heads are not bounded by that limit of 32, only by the parser's limit on nesting. The look for
  each head skips the templates inside it, so a nest of templates, each in the head of the one around it, costs work
  that grows with its depth times its size: 1,000 levels in a source of 2.7 MB took 4.4 s where the same types
  written with `< <` took 0.14 s. A run's `--timeout` covers that time.
- A `<<` where no head follows keeps the message `"<<" is not valid type syntax`, except where the look stopped at the
  limit of 32 nested heads. A type that is erased whole (a type alias, an interface, a `declare` declaration) is not
  checked, as before, so `type F = Array<<T>>;` runs.
- A generic arrow function whose type parameters hold a `<<` after a type name is not read as an arrow when the `>`
  that follows is itself followed by the arrow's parameter list and `=>`, as in `<F = A << B>(x: F) => x`: the look
  reads those as the head of the `<<`, which leaves the arrow's own list open. The source reports `Expected
  expression` at the arrow's `<`, where it reported the `<<` before this change.
- Differences from TypeScript 5.9.3. It reads a `<<` after a name in the `extends` or `implements` list of a class
  or an interface when a `,` or a line break follows the list; here it is a `SyntaxError`, and a `<` followed by a
  space writes the same type ([#3073](https://github.com/frostney/GocciaScript/issues/3073)). After the name of
  the class or the interface itself it rejects a `<<`, as GocciaScript does. It accepts `id<<T>(x: T) => T>(v)`
  and `new K<<T>(x: T) => T>()`; here the `<<` shifts and the line is a `SyntaxError`.
