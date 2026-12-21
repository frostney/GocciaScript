# A type-only export is read as the value export it looks like, then erased

**Date:** 2026-12-21
**Area:** `parser`, `types as comments`, `modules`
**Related:** [#3066](https://github.com/frostney/GocciaScript/issues/3066),
[#3070](https://github.com/frostney/GocciaScript/issues/3070),
[ADR 0161](0161-goccia-ast-reports-type-level-declarations-by-kind.md),
[ADR 0168](0168-goccia-ast-reports-the-children-of-type-only-module-statements.md),
[ADR 0224](0224-a-nested-type-only-import-or-export-is-a-syntaxerror.md),
[Type annotations](../type-annotations.md)

## Context

A type-only export (`export type { A }`, `export type { A } from "m"`, `export type * from "m"` and
`export type * as ns from "m"`) binds and loads nothing. The parser erased one by skipping its tokens: after
`export type` and a `{` or a `*` it moved to the next `;` and left an empty statement that records what was erased
(ADR 0161) and, read back from the skipped tokens, where its specifiers and module path are (ADR 0168).

The skip does not know where the statement ends. It stops at the next `;`, at a `}` that closes the enclosing block,
at the end of the file, or under `--compat-asi` at a line break. Two things followed (#3066):

- Under `--compat-asi`, a list or a `*` on the line after `export type` was read as code. `{ A }` became a block
  statement that looked `A` up, a `ReferenceError` when `A` is only a type, and `* from "m"` was a `SyntaxError`.
  TypeScript 5.9.3 reads each as one type-only export.
- Whatever stood between the statement and the next `;` was erased with it. `export type { A } f();` did not call `f`,
  and without `--compat-asi` a statement on the line after `export type { A }` did not run. TypeScript reports
  `';' expected` for the first, and a value export in the same place is a `SyntaxError` in GocciaScript.

A skip that ended in the right place would have to know a specifier list, a wildcard, a `from` clause, import
attributes and the rules for the end of a statement: the grammar the value export already has.

## Decision

**An `export type` list or wildcard is read by the statements that read a value export.** `export type` before a `{`
or a `*` goes on into the same code as `export` before one: the list, the wildcard and its `as` name, the `from`
clause, the import attributes and the end of the statement (ES2026 §16.2.3). So it goes on across a line break
wherever a value export does, and outside the three places below, what a value export refuses, a type-only export
refuses with the same message at the same token: `export type { A } f();` is
`Expected ";" after export declaration`, as `export { a } f();` is.

**What comes of it is what the skip left.** The statement is still the empty statement of ADR 0161, tagged as an
export or a re-export, with the ranges of ADR 0168 read back from its tokens. The compiler receives the same node and
`goccia:ast` reports the same tree. It exports no name, looks none up and loads no module.

**In three places a value export's rules do not apply, because nothing is bound or loaded:**

- **The names are types.** Each is read as a name written with the `type` modifier is, so the checks on a binding do
  not run: a name may be exported twice, a string may be a local name without a module to come from, and a name with
  no declaration is not looked up.
- **An attribute is read for its shape.** A key that is a name or a string (ES2026 §16.2.2 AttributeKey) is not held
  to the keys the loader reads, so `with { "resolution-mode": "import" }`, which TypeScript writes there, is accepted.
  Nor is it held to being written once: `with { type: "json", type: "json" }` is accepted, where a value export is
  `Duplicate import attribute "type"`. That rule (ES2026 §16.2.2.1) is about the attributes a module request carries,
  and a type-only export requests no module. TypeScript 5.9.3 decides it the same way: its parser accepts a repeated
  key in any export, and its checker reports one only as it reports every type-only export whose attributes are not
  one `resolution-mode` key. A value that is not a string, or a key of another shape, is refused as in a value export.
- **`assert` before braces on the line of the module path is read as `with` is.** TypeScript 5.9.3 still accepts
  `assert { "resolution-mode": "import" }` after a type-only export, and the skip erased it. A value export has no
  `assert` clause, and on the next line `assert` is an identifier, as in TypeScript.

`export type T = ...` is an alias and keeps its own rules. `import type` is still skipped, and still erases what
stands between it and the next `;` ([#3070](https://github.com/frostney/GocciaScript/issues/3070)).

### Rejected

- **A skip that knows where the statement ends.** It would be a second copy of the export grammar, and each
  difference between the two a defect of this kind.
- **A real export or re-export declaration with an erased flag.** ADR 0168 rejected it: the compiler would have to
  learn to skip the node, and a type-only re-export would take part in module linking.
- **Taking the erased statement's ranges from what the value reading records.** `import type` is still skipped and
  read back from its tokens; one way of recording both keeps their trees alike.
- **Refusing what TypeScript's checker refuses.** An inner `type` modifier, attributes other than one
  `resolution-mode` key (a key written twice among them), a name with no declaration, a name exported twice and a
  string as a local name before `as` are reported by TypeScript's checker, not its parser. For a string that is a
  specifier's only name, `export type { "a b" }`, TypeScript reports nothing. GocciaScript checks no types and
  erased each of them before.
- **Reading `import type` the same way in the same change.** It has the same defect, but its forms differ from a
  value import's where `type` may be the default binding, so it is a change of its own
  ([#3070](https://github.com/frostney/GocciaScript/issues/3070)).

## Consequences

- Source whose code after a type-only export was erased with it now fails to compile, and so does a malformed
  type-only export the skip passed over, such as `export type { 1 };`, `export type *;` or
  `export type { A } from;`. TypeScript rejects each of these.
- Without `--compat-asi` a type-only export needs its `;` when another statement follows it, as a value export does:
  a statement on the line after `export type { A }` is `Expected ";" after export declaration`. Before, that
  statement was erased and did not run.
- Under `--compat-asi` the list or the wildcard may start on the line after `export type`, and a list may have its
  `from` clause on the next line. The import attributes may start on the line after the module path, as a value
  export's may; TypeScript reads a `with` statement there.
- ADR 0161's "the skipped tokens are still skipped" and ADR 0168's "the skip itself is unchanged" no longer describe
  an `export type` list or wildcard, and neither does ADR 0161's "the only extra work is reading the token after
  `export type` before the skip, and afterwards checking the tokens already consumed for a `from` after the specifier
  list": nothing is skipped there and no token is read twice. The three still describe `import type`, type aliases and
  interfaces. The node the compiler receives, the kinds, `typeOnly` and the children `goccia:ast` reports are
  unchanged.
