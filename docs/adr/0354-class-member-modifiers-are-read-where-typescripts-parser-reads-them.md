# A class member's modifiers are read where TypeScript's parser reads them

**Date:** 2026-12-25
**Area:** `parser`, `types as comments`
**Related:** [#2768](https://github.com/frostney/GocciaScript/issues/2768),
[#2732](https://github.com/frostney/GocciaScript/issues/2732), [#2727](https://github.com/frostney/GocciaScript/issues/2727),
[#2770](https://github.com/frostney/GocciaScript/issues/2770), [#2728](https://github.com/frostney/GocciaScript/issues/2728),
[Type annotations — Class Members](../type-annotations.md#class-members)

## Context

A class member's head was read by a test for each word: `static` before and after TypeScript's modifiers, but only
once after them, `async`, `get` and `set` each with a list of the tokens that make the word a name, and `declare` not
at all. So `private static readonly x = 1`, `declare x: number` and a field's `x!: number` were `SyntaxError`s, a
line break after `public` ended the modifier only under ASI, and `get` alone on a line before a decorator took the
decorated member's name. TypeScript's parser has one rule for all of these, and its checker refuses some of what the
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
- **A checker error is taken when TypeScript's output for it is the source without the types,** and refused when that
  output would drop code the source has or a name it relies on: a `declare` field's initializer (TS1039), decorators
  (TS1206) or computed name that is not a literal or a dotted name (TS1166), and `declare` on a private name, a
  method, an accessor or an `accessor` field (TS18019, TS1031, TS1243).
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
