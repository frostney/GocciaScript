# A class member's modifiers are read where TypeScript's parser reads them

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Related:** [#2768](https://github.com/frostney/GocciaScript/issues/2768),
[#2732](https://github.com/frostney/GocciaScript/issues/2732), [#2727](https://github.com/frostney/GocciaScript/issues/2727),
[#2770](https://github.com/frostney/GocciaScript/issues/2770), [#2728](https://github.com/frostney/GocciaScript/issues/2728),
[Type annotations — Class Members](../type-annotations.md#class-members), relates to
[ADR 0294](0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md) and
[ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md)

## Context

A class member's head was read by a test for each word: `static` before and after TypeScript's modifiers, but only
once after them, `async`, `get` and `set` each with a list of the tokens that make the word a name, and `declare` not
at all. So `private static readonly x = 1`, `declare x: number` and a field's `x!: number` were `SyntaxError`s, a
line break after `public` ended the modifier only under ASI, and `get` alone on a line before a decorator was a
`SyntaxError` under ASI. TypeScript's parser has one rule for all of these, and its checker refuses some of what the
parser takes, while its output is still defined for most of it.

## Decision

- **A word that can be a modifier is one where the rest of a member can follow it,** as in TypeScript 5.9.3
  (`parseModifiers`, `nextTokenCanFollowModifier`). It is the member's own name before a token that can only follow a
  name (`(`, `<`, `=`, `;`, `:`, `?`, `!`, `}`). `async`, `accessor` and TypeScript's erased modifiers are the name
  before a line break too; without ASI that line break is then a missing `;`, so no source reads one way here and
  another in TypeScript. `static`, `get` and `set` reach across a line break, except before a decorator under ASI.
- **TypeScript's erased modifiers and `static` come in any order,** repeated too; a second `static` is a name.
  TypeScript's checker reports an order other than its own and a repeat (TS1028, TS1029, TS1030), but its output does
  not depend on either, and the engine took most of them already. `accessor`, `async`, `*`, `get` and `set` stay next
  to the name, where JavaScript has them: TypeScript's output for `async static m() {}` does not run. In a TypeScript
  file `static` after `accessor`, which TypeScript reads as a modifier across a line break too, and `get` or `set`
  after it are refused (TS1029, TS1275), where a JavaScript file reads the word as the field's name.
- **In a class member, a checker error is taken when TypeScript's output for it is the source without the types,**
  and refused when that output would drop code the source has or a name it relies on: a `declare` field's initializer
  (TS1039, and a `declare readonly` field's literal one too, which TypeScript's checker allows but its output drops),
  decorators (TS1206) or computed name, and `declare` on a private name or an `accessor` field (TS18019, TS1243). A
  `declare` field's computed name is judged by its form, not by its type as TS1166 is: a literal, a template with no
  substitution, a negated literal or a dotted name is taken, the dotted one because the engine does not evaluate a
  `declare` field's name either, so a getter it names runs in neither. The rule is for class members only: an
  ambient class's head ([ADR 0294](0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md)) refuses
  what TypeScript's checker refuses, and a type argument list
  ([ADR 0345](0345-a-type-argument-list-is-decided-by-reading-it-as-types.md)) does not read a form the checker always
  reports. It has these exceptions:
  - `declare` on a method or an accessor with a body (TS1031, TS1183) is refused, though TypeScript's output keeps the
    member without the `declare`: `declare` says the member has no run-time presence and its body says it has one.
  - `declare` on a method signature with no body (TS1031) is refused, though TypeScript's output drops the signature
    as it drops an overload: the engine takes `declare` on a field only, so that one test decides what it may start.
  - A field's `!` without a type, with an initializer, or on a static, abstract or `declare` field (TS1264, TS1263,
    TS1255) is refused, though the output is the field without the `!`, or no field for an abstract or `declare` one:
    a field's `!` follows a variable's rules, below.
  - `async` before one of TypeScript's modifiers (TS1029) is refused, though the output drops the modifier: `async`
    stays next to the name, where JavaScript has it.
  - An abstract field with an initializer (TS1267) keeps it, though TypeScript's output drops the field: the engine
    documents that an abstract member with a body or an initializer keeps it, and this record leaves that reading.
- **A `declare` field defines nothing,** on an instance or on the class, as TypeScript emits nothing for it.
- **A field's `!` follows the rules a variable's does,** all of TypeScript's (`checkGrammarProperty`): it needs a type,
  takes no initializer, and is not on a static, abstract or `declare` field. TypeScript's checker refuses each of
  these, and the `let` form already enforces its share of them.

## Consequences

- A TypeScript modifier on a line of its own without ASI (`public` and then `x = 1` on the next line), which defined
  `x`, is now a `SyntaxError` for the missing `;`: TypeScript reads it as two fields.
- What TypeScript's checker refuses and the engine takes, such as `readonly static x = 1`, runs as TypeScript's output
  runs; a type checker is still the place to report it.
- A new modifier in TypeScript is added to `IsErasedModifierStart` in `Goccia.Parser.pas` and to this rule.
