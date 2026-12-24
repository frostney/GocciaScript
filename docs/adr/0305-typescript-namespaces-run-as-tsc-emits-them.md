# TypeScript namespaces run as tsc emits them

**Date:** 2026-12-22
**Area:** `parser`, `compiler`, `types as comments`, `goccia:ast`
**Related:** [#1551](https://github.com/frostney/GocciaScript/issues/1551),
[ADR 0294](0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md),
[ADR 0271](0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md),
[ADR 0303](0303-enum-members-without-an-initializer-count-up.md),
[Type Annotations: Namespaces](../type-annotations.md#namespaces)

## Context

GocciaScript runs TypeScript by erasing its types. A `namespace` is not a type: TypeScript compiles it to code, so it
could not be erased, and the language reference listed namespaces among the forms that are "deliberately
unsupported". `namespace N {}` was a `SyntaxError`, so a `.ts` file with one could neither run nor be read through
`goccia:ast`'s `parse()` ([#1551](https://github.com/frostney/GocciaScript/issues/1551)). Only `declare namespace` and
`declare module`, which have no run-time effect, were read and erased
([ADR 0294](0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md)).

Asked whether `parse()` should accept `namespace N {}` and `enum E { A, B }` (parse only and still refuse at run time,
support everywhere, or keep refusing), the owner answered on 22 Dec 2026: "Let's support it". The enum half is
[ADR 0303](0303-enum-members-without-an-initializer-count-up.md).

TypeScript 7.1.2 (`tsc --target es2022`) compiles a namespace to a function called at once with the namespace's
object:

```js
var N;
(function (N) {
    N.x = 1;          // export const x = 1;
    const hidden = 2; // not exported: stays local
    function f() { return N.x; }
    N.f = f;
    let B;
    (function (B) { B.y = N.x; })(B = N.B || (N.B = {})); // export namespace B { ... }
})(N || (N = {}));
```

A reference in the body to a name the namespace exports becomes a property access (`N.x`), so it reads and writes the
object live. A dotted name (`namespace A.B {}`) is a namespace nested in another. A second `namespace N` adds to the
same object, and so does a namespace after a function, class or enum of its name. A namespace that holds only types,
interfaces and namespaces of types emits nothing.

## Decision

**A namespace runs as the code tsc emits for it, with the JIT on and off.** The compiler builds that shape from the
syntax tree, with no source rewrite: a namespace is a new object, or the object of the declaration it merges with; its
body runs as a function called at once with `this` undefined; an exported declaration in the body sets the object's
property when it runs; and in the body, and in every function in it, a name the namespace exports and the body declares
no binding of reads and writes that property. A namespace exported from an enclosing one is that one's property,
created when missing, and the body's own binding of its name. A dotted name nests one namespace per part. A namespace
of types alone compiles to nothing.

**The binding is lexical, as `let`'s is.** A namespace declares its name in the block it is in, so it needs no
`--compat-var`, and reading it before the declaration is a `ReferenceError`. Merging keeps that binding: a namespace
merges with a namespace, a function or a class of its name declared before it in the same statement list (as tsc
requires: a namespace before the class or function it merges with is TS2434). A `let`, `const` or `var` of its name,
or a class or function after it, is `Identifier 'N' has already been declared`; `export default function N` and
`export default class N` merge as a function or class does. Every namespace of a name exports what
all of them export, so a name exported by one block reads the property in another, and an exported nested namespace
declared in two blocks of a merged parent is one object, as in TypeScript.

**An enum does not merge, pending the owner's decision.** The brief for #1551 asks a namespace to merge with an
earlier enum of its name, as tsc does, and also keeps the enum object's proposal-enum shape, which is frozen when its
declaration ends ([ADR 0271](0271-an-enum-declaration-defines-its-members-on-the-enum-itself.md)). The two cannot both
hold, and the owner has not chosen between them, so this change keeps the enum frozen: a namespace that would emit
code after an enum of its name is a `SyntaxError` before any code runs
(`Namespace 'E' cannot add to the enum of its name: an enum is frozen when its declaration ends`), and a namespace of
types alone merges with one, as it emits nothing. The same holds across the blocks of one namespace: a later block's
exported enum or exported namespace of the name of an enum an earlier block exports is
`Enum 'E' is already exported by another block of this namespace, ...` or the namespace message above, where tsc
merges them. Letting such a declaration add to the enum would be a new decision.

**What tsc refuses in a body is refused before any code runs.** `this` (TS2331), `arguments`, `new.target` and
`return` at the body's level are a `SyntaxError` at the token, as are an export list, `export default`, a re-export,
`export =` and an `import` in a body: a body exports declarations only. A function in the body has its own `this` and
`return`, as anywhere. Through its bare name in the namespace's bodies, an exported `const` is read-only but in its
own declaration's binding: assigning it, even from its declaration's initializer or from another block of the
namespace, throws `TypeError: Assignment to constant variable`, where tsc reports TS2588 and emits the property write.
The property itself stays writable from outside, as in tsc's output. An exported `declare let`, `declare const` or
`declare var` exports its names with no value, so the body reads and writes those properties too.

**A namespace is read wherever a declaration is.** That is a statement list at any depth, including blocks and
function bodies (tsc reports TS1235 outside a module, a script or a namespace), and `export namespace` at a module's
top level and in a namespace body. As the body of an `if`, an `else` or a loop, a namespace that runs is
`Lexical declaration cannot appear in a single-statement context`, as a class or an enum there is.
`declare namespace` and `declare module` are erased as before.

**`goccia:ast` reports a namespace as `NamespaceDeclaration`, or `ExportNamespaceDeclaration` with `export`**, over
its whole text, with its body's statements as children. Both carry `typeOnly`, true when the namespace holds types
alone. `parse()` reads `this`, `arguments` and `new.target` in a body; the compiler refuses them.

## Consequences

- TypeScript namespaces run as tsc's output does. The test files under `tests/language/namespaces/`, compiled by tsc
  7.1.2 (`--target es2022`) and run in Node, give the same results, apart from the exported `const` assignment above.
  Those files read namespaces early only inside functions and blocks, where tsc 7.1.2 itself emits `let N;`.
- Deliberate differences from tsc's output, where TypeScript reports an error or GocciaScript's profile has no `var`:
  at a script's or module's top level, where tsc emits `var N;`, the namespace is a lexical binding, so a script's
  is not a property of `globalThis` and reading it before its declaration is a `ReferenceError`, not a `TypeError` on
  `undefined`; a namespace is accepted in a nested statement list; and the errors above stop the file before it runs.
- One difference is not of that kind: tsc lets a namespace add to an earlier enum of its name, and GocciaScript refuses
  it while the owner's decision is pending (above).
- Smaller differences: a direct `eval` in a namespace body sees the body's own bindings, not the exported names as
  properties, and a sloppy `eval("var x")` there shadows an exported `x` for later bare reads; `export import X = Y`
  in a body is the export-form `SyntaxError` (import aliases are not supported anywhere); a `declare namespace` in a
  body counts as code, so the namespace around it runs and binds its name, as tsc's does only when the ambient
  namespace holds values; and a namespace is read in `.js` and `.mjs` files too, where tsc reports TS8006.
- In non-strict code a block function named like a namespace, or like a name its body exports, gets no var binding
  (B.3.2), so it replaces neither the namespace's binding nor its object's property, as in tsc's output run in Node.
- An exported `declare class`, `declare function` or `declare enum` leaves its name unqualified in the body, as tsc's
  emit does; only an exported `declare` variable reads its property.
- The compiler gains a namespace kind of its static `with` entries (kind 5); no opcode and no `.gbc` format change.
- The language reference's "deliberately unsupported" list no longer names namespaces; parameter properties,
  angle-bracket assertions and definite assignment on class fields stay there.
