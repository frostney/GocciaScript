# export default interface is read and erased as export interface is

**Date:** 2026-12-21
**Area:** `parser`, `types as comments`, `modules`, `goccia:ast`
**Related:** [#3072](https://github.com/frostney/GocciaScript/issues/3072),
[#3089](https://github.com/frostney/GocciaScript/issues/3089),
[ADR 0140](0140-an-entry-with-module-syntax-runs-as-a-module.md),
[ADR 0161](0161-goccia-ast-reports-type-level-declarations-by-kind.md),
[ADR 0291](0291-an-interface-declaration-is-read-part-by-part.md),
[Type annotations](../type-annotations.md), [goccia:ast](../built-ins-ast.md)

## Context

`export default interface Shape { sides: number }` is valid TypeScript. It declares a type, and TypeScript 5.9.3
emits nothing for it. GocciaScript refused it with
`Strict mode code must not use reserved word 'interface' as an identifier`: after `export default` the parser read
an expression, and `interface` is a reserved word in a module (ES2026 §12.7.2), which is no identifier (§13.1.1).
`export interface Shape {}` in the same place was erased. ADR 0161 recorded the gap: "`export default interface`
are still syntax errors and have no kind" (#3072).

## Decision

**After `export default`, `interface` and a name begin the declaration that `export interface` begins.** The parser
asks the question it asks after `export`, and on a yes reads the declaration through the same routine and leaves the
same empty statement, tagged as an exported interface (ADR 0161).

**The module gets no default export from it.** An interface is a type, so nothing is bound: importing the default
from a module that has only this one is the link error for a missing export, and the module's namespace has no
`default` key. A class, a function or `export { value as default }` may be the default beside it, before or after:
`export default class Named {}` and `export default interface Named {}` in one module export the class, as
TypeScript's output does. TypeScript's checker refuses an expression beside it, such as `export default 1;` (TS2528);
GocciaScript exports the value, as it checks no types.

**The name may stand on a later line, with or without `--compat-asi`.** A plain `interface` before a line break is
an identifier under ASI, because non-strict code may use the word as a name. After `export default` that reading does
not exist: only a module has a default export, a module is strict mode code (ES2026 §11.2.2), and there the word is
reserved. TypeScript reads a declaration there too.

**From its name on, it is read as after `export interface`.** An identifier is the name whatever follows it, and
`as`, `from`, `let` or `static` only before a `<`, `extends` or the body's `{`. The routine the two forms share then
refuses a head that does not reach its body at the token where it stops (ADR 0291): `export default interface D;` is
`Expected "{" before interface body` at its `;`, as `export interface D;` is. TypeScript's parser reads an interface
after `export default interface` whatever follows, and after an identifier name reports the same heads. It also
takes `as`, `from`, `let` or `static` as the name before anything else, so `export default interface as;` is its
`'{' expected` at the `;`, where GocciaScript refuses it at `interface`, as it refuses `export interface as;`. With
no name the statement is the `SyntaxError` it was, at `interface`, and nothing after it is erased.

**`goccia:ast` reports it as `ExportInterfaceDeclaration`**, with `typeOnly: true`, the whole text from `export`
to the body's `}` and the children an exported interface has. There is no kind of its own for the default form: the
node's text says which one it is.

### Rejected

- **A kind of its own, such as `ExportDefaultInterfaceDeclaration`.** The two forms erase to the same thing and
  bind nothing; a consumer that handles one handles the other, and the text tells them apart.
- **Reporting it as an `ExportDefaultDeclaration`.** That kind says the module has a default export, and this
  statement gives it none.
- **Keeping the ASI rule of a plain `interface`.** It protects a reading, `interface` as a variable, that cannot
  occur after `export default`.

## Consequences

- ADR 0161's sentence that `export default interface` is a syntax error with no kind no longer holds. Its other
  statements about interfaces do.
- A `.js` or `.mjs` file takes the form wherever it takes `export interface`, and so does script code, where
  GocciaScript accepts an `export` declaration at the top level (ADR 0140): it is erased there as `export interface`
  is, while `export default 1;` stays `Cannot use import or export outside a module`.
- What an interface must hold after its name, its body above all, is asked by the routine the two forms share, so
  the default form gets every check `export interface` gets and no others (ADR 0291).
- `interface D {}` followed by `export default D;` still fails at run time with `D is not defined`. TypeScript
  erases that statement; an export of a name that is only a type is a different question from this declaration.
