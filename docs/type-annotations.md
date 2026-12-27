# Type Annotations

*GocciaScript's TypeScript-compatible type syntax: the TC39 Type Annotations proposal, the `--strict-types` runtime extension, and the parsing rules that govern them.*

## Executive Summary

- **Types as comments by default** — Supported annotations follow the [TC39 Type Annotations](https://tc39.es/proposal-type-annotations/) proposal's types-as-comments model and have no runtime effect
- **Optional enforcement** — `--strict-types` checks supported annotations at runtime; it is a runtime contract, not a static structural checker such as `tsc`
- **Extension decides `<`** — A leading `<` is read as JSX or as a type parameter list by file extension, modeled on TypeScript with GocciaScript-specific extension rules (JSX is also recognized in `.js` and `.mjs`, and never in `.ts` or `.mts`)
- **Namespaces run as tsc emits them** — `namespace N { ... }` is not a type: it runs as the code TypeScript compiles it to, with a lexical binding ([Namespaces](#namespaces))
- **Class members and `!` as TypeScript reads them** — Modifiers in any order, `declare` fields and a field's `!` are read where TypeScript's parser reads them ([Class Members](#class-members)); definite assignment and non-null assertions sit on the same line as their operand, so ASI code keeps its usual meaning
- **Bounded surface** — Parameter properties and angle-bracket assertions are deliberately unsupported

The annotation surface is part of GocciaScript's language profile; see
[Language](language.md) for the ECMAScript baseline it sits on and
[Language Tables](language-tables.md) for the proposal-status matrix.

## Proposal and Runtime Model

GocciaScript implements the [TC39 Type Annotations](https://tc39.es/proposal-type-annotations/) proposal. Supported annotations follow its types-as-comments model and have no runtime effect by default. Each annotation's text is kept on its AST node in a normalized form (tokens joined by spaces, a template literal type as one escaped token) that `--strict-types` reads; the original spelling is in the source ranges `goccia:ast` reports.

**GocciaScript runtime extension** — pass `--strict-types` (or set `"strict-types": true` in `goccia.json`) to enforce supported annotations at runtime. Annotated variables, function parameters, and literal-inferred types are checked on initial value and on every assignment, `++` and `--` included, and an annotated return type on every value the function returns; incompatible values throw `TypeError`. A binding has one type, from its annotation or else from its initializer's form (below), and every store into a local binding is checked against it wherever the store appears in the source: `x = "hello"; var x = 1;` in a function throws, since `x` is a `number`, and so does entering a function whose body declares both `var f: string` and `function f() {}`, since hoisting stores the function into `f`. A parameter with a default is checked once the default applies, so a passed argument and the default value are both checked, and so is every later store; an optional parameter (`x?: T`) is not checked, since its type admits `undefined`. A `catch (e: T)` annotation is checked on the caught value as the clause binds it, and on every later store into `e` (TypeScript accepts only `any` and `unknown` there, which are not enforced). A catch parameter without an enforced annotation of its own (none, or a form such as `unknown` or `Error`) takes the type of the first `var` of its name in the clause that has one, annotated or inferred, as that `var`'s initializer stores into the parameter (Annex B.3.4), the same way a parameter takes a same-named `var`'s type; that type then applies to the catch parameter only, not to the function's `var` of the same name. A write through a mapped `arguments` index is checked when that index aliases a strictly typed parameter. An annotation is enforced only where every value its type admits passes the check, read from the type's outermost form: `number`, `string` and `boolean` check the primitive, and `object`, array and tuple types (`T[]`, `readonly T[]`, `[A, B]`) and function and constructor types reject a primitive. Every other form stays unenforced: unions (`string | number`, a leading `|` included), intersections, `any`, `unknown`, indexed access (`N["kind"]`), conditional and mapped types, `keyof`, literal and template literal types, object type literals, and every name, `Array<T>`, `Map<K, V>`, `Promise<T>`, `Function` and `Object` included, since a type alias, interface or import can rebind a name. The checks take the primitive wrappers' interfaces (`Number`, `String`, `Boolean`, `Symbol`, `BigInt`) as the standard library declares them: a program that augments one to extend an array or function type can have a primitive refused by an array or function type check. A declaration without an initializer is not checked: an annotated `let` or `var` holds `undefined` until it is assigned, and operators on it give their usual result (`let n: number;` then `n + 1` is `NaN`). A `var` also holds `undefined` before its declaration runs, initializer or not, so a `var` read where its declaration was skipped gives the same result. A rest parameter's array is not checked against its annotation on entry, so `(...xs: number) => xs + 1` concatenates, while an assignment to it, `xs += 1` included, is checked.

A function's return type is checked on the value its caller gets: after the `finally` blocks, iterator closes and disposals a `return` runs, so a `finally` that returns another value has that value checked instead. That covers arrow functions with either body, `function` declarations and expressions, methods and getters. A bare `return;` and running off the end return `undefined`, so `(): number => {}` throws when it is called, while `void`, `undefined` and a union with either are not enforced. A type predicate (`x is string`, `asserts x is string`) says something about an argument, not the returned value, and is not enforced. An `async` function's or a generator's annotation is the type of the promise or iterator the call gives, not of the value its body returns, and is not checked. A `function` called with `new` is checked on what its body returns too, so annotate one that is a constructor `void`, the only return type TypeScript lets `new` call. A call in a checked function's `return` is not a [proper tail call](bytecode-vm.md#proper-tail-calls), since the check comes after it ([ADR 0304](adr/0304-strict-types-check-return-types-on-the-value-the-caller-gets.md)).

This optional runtime contract is not a replacement for a static structural checker such as `tsc`.

A Script's top-level bindings keep their types at run time, so code compiled apart from the Script is checked too. A typed top-level `var` (annotated, or with a type its initializer implies) tags its property on the global object: its initializer, `x = …`, `globalThis.x = …`, `globalThis["x"] = …`, `Reflect.set`, `Object.assign`, `Object.defineProperty` with a value, and stores from closures, `Function` bodies and later Scripts (the REPL's next input, an embedder's next Script) are all checked. A function declaration that would store a function into a typed `var` throws when its Script starts, unless the type is `object`. A later `var` of the same name keeps the first type, and its initializer is checked against its own annotation as well; deleting the property, when it is configurable, drops the type. A typed `var` declared over an existing accessor checks the value before the setter runs, whichever object the assignment goes through. A typed top-level `let` keeps its type on its global binding, so a store into it from another Script or a `Function` body is checked as well. Direct `eval` is the exception. No `TGocciaEngine` host installs it (only the host that runs the specification's own test files has it), and eval code is compiled without its caller's binding types, so its stores into bindings the caller reaches are not checked, a Script's top-level `let` that a closure captured included ([ADR 0204](adr/0204-strict-types-keep-a-scripts-top-level-types-on-its-global-bindings.md)).

An unannotated `let` or `var` takes an inferred type from the syntactic form of its initializer alone, and only from these forms:

| Initializer | Inferred type |
|---|---|
| Number, string, or boolean literal | `number`, `string`, or `boolean` |
| Template literal, with or without substitutions | `string` |
| Object literal, array literal, `new` expression, arrow function, or function expression | `object` (any non-primitive value) |

Every other initializer leaves the binding untyped, whatever the engine could work out about its value: an identifier, a call, an operator expression (including a negated number such as `-1`), a BigInt literal, `null`, or `undefined`. The bytecode compiler may still infer a Number for such a binding to choose typed instructions, but only when it proves that every value the binding can hold is a Number. An assignment of any other value defeats the proof, so `total = "text"` above stays allowed, and the inference is never enforced ([Compiler Type Inference](bytecode-vm.md#compiler-type-inference)).

```javascript
const base = 16;
let count = 1;        // inferred number: count = "text" throws TypeError
let total = base + 1; // untyped: total = "text" is allowed
```

## Supported Syntax

```javascript
// Variable type annotations
let x: number = 42;
const name: string = "hello";
let value: string | number = "test";

// Parameter type annotations (simple, optional, rest, destructuring)
const add = (a: number, b: number): number => a + b;
const greet = (name?: string) => name === undefined ? "hi" : "hi " + name;
const sum = (...nums: number[]) => nums.reduce((a, b) => a + b, 0);
const first = ({ name, age }: { name: string, age: number }) => name;

// Return type annotations, including unions and intersections of object types
const double = (x: number): number => x * 2;
class Registry {
  lookup(flag: boolean): string | { code: number } { return flag ? "ok" : { code: 7 }; }
  build(): { name: string } & { size: number } { return { name: "box", size: 2 }; }
}

// Template literal types, also in call and constructor type arguments
const id: `id-${number}` = "id-42";
const also = "id-42" as `id-${number}`;
const user = load<`user-${string}`>(key);
const handlers = listen<{ [K in keyof Events as `on${Capitalize<K>}`]?: Events[K] }>(target);

// Definite assignment assertions (require an annotation, forbid an initializer),
// on a variable and on an instance field (see Class Members)
let pending!: number;
pending = 5;
class Session { token!: string; }

// Non-null assertions (postfix !, erased — the chain continues unchanged)
const nonNull = { v: "x" };
nonNull.v!.length;
const firstY = [{ y: 1 }][0]!.y;

// Generic arrow function expressions, async ones included
const identity = <T,>(v: T): T => v;
const withDefault = <T = string,>(v: T): T => v;
const load = async <T,>(read: () => Promise<T>): Promise<T> => read();

// A `this` parameter types `this`; it is not a parameter at run time, so
// `Counter.prototype.total.length` is 1. Overload signatures (erased) are a
// function or method header with no body, ended by `;` or, under ASI, a line
// break; the implementation keeps its own parameters, so
// `Counter.prototype.pick.length` is 1. Both also
// work on `function` declarations under `--compat-function`.
class Counter {
  base = 2;
  total(this: Counter, extra: number) { return this.base + extra; }
  pick(text: string): string;
  pick(count: number): number;
  pick(value: string | number) { return value; }
}

// Type and interface declarations (erased). An alias needs an `=`
// after its name or its type parameters, and a type after the `=`: `type Point;`,
// `type Point = ;` and `type Point { x: number };` are each a SyntaxError at
// the token where the `=` or the type belongs, after `export` or `declare` as
// well. The type itself is not checked.
type Point = { x: number, y: number };
interface Animal { name: string; speak(): string; }

// import type / export type (erased entirely). `import type`, `export type`,
// `export interface` and `export declare` belong at the top level of a file, as
// a value import or export does. Inside a block or a function body each is a
// SyntaxError at its `import` or `export`, as in TypeScript (ADR 0224). A
// nested `type` or `interface` without `export` is skipped.
import type { Foo } from './types.js';
export type { Bar };

// A type-only export is read as the value export it looks like and then
// erased: it exports no name, looks none up and loads no module. A fault in
// its form is refused as in a value export: `export type { Bar } start();` is
// `Expected ";" after export declaration`, as `export { bar } start();` is.
// What it accepts where a value export does not is listed after this block.
export type { Shape as Outline } from './shapes.js';
export type * from './shapes.js';
export type * as Shapes from './shapes.js';

// `type` is a legal default binding, so these are ordinary value imports that
// bind `type`. After `import type`, a binding, `{` or `*` makes the import
// type-only; `from` before a module string, or `,`, makes `type` the binding.
import type from './x.js';
import type, { y } from './x.js';
import type, * as ns from './x.js';

// Mixed type/value named bindings keep runtime imports/exports for value bindings
import { parseSourceFile, type SourceFile } from "./parser.js";
export { value, type ValueShape };

// After the `type` modifier any module export name may follow, reserved words
// and strings included, and the specifier is erased. `type as` reads as in
// TypeScript: `{ type as }` and `{ type as as x }` are type-only (the name
// `as`), while `{ type as x }` and `{ type as as }` import or export the name `type`.
// In an import, without `as` the name is also the binding, so
// `import { type default }` is a SyntaxError, as `import { default }` is.
import { type default as DefaultShape, type "kebab-name" as Kebab } from "./types.js";
export { type if } from "./keywords.js";

// export interface declarations are skipped entirely
export interface Serializable {
  toJSON(): string;
}

// So is `export default interface`: it declares a type and exports no value,
// so the module gets no default export from it.
export default interface Printable {
  print(): void;
}

// Ambient declarations (skipped entirely): `declare` before a variable,
// function, class, enum, module, `global` or namespace on the same line.
// They bind nothing at run time; `declare` alone is still an identifier.
declare const process: { env: Record<string, string | undefined> };
declare module "virtual:assets" { const url: string; export default url; }
declare global { interface Window { app: unknown } }
export declare function helper(name: string): void;
// A `declare` class field defines nothing either (see Class Members below).
class Model { declare id: string; }

// Runtime-erased as, satisfies, and generic constructor syntax
const asserted = 42 as number;
const colors = ["red", "green"] as const satisfies Array<string>;
const names = new Map<string, string>();

// Class annotations: field types, generics, implements, access modifiers.
// An `implements` clause takes one or more comma-separated interface names
// (simple or qualified, with optional type arguments) followed by `{`. Strict-
// mode reserved words, `await` where TypeScript treats it as reserved (the
// body or parameter list of an async function, method or arrow function, a
// class static block, or a module's top level; not a function, method or
// arrow function that is not async, its parameter list included, nor a field
// initializer; a setter's parameter default is still judged by the code
// around the setter), empty lists, a trailing comma at the end of the clause
// or of its own type argument list, a semicolon whose innermost bracket is
// not an object type's `{ ... }`, and anything else outside brackets before
// `{` (such as a statement or a following `extends`) are `SyntaxError`s;
// expressions inside brackets in type arguments (such as `I<(n = 5)>`) are
// still erased as in other type annotations.
// An anonymous class, whether a class expression or `export default class`,
// may carry an `implements` clause too:
// `const C = class implements Container {}` and
// `export default class implements Container {}`. `class implements {}`
// still treats `implements` as the class name and is a SyntaxError.
// No expression starts right after the name or the type parameters of a class,
// a class member, a function, an interface, an enum or a type alias, nor after
// the type arguments of a class's `extends` or `implements` clause. So a `/` or
// `/=` there is the SyntaxError any other token there is, at the `/`
// (`class Box / 2 {}` and `class Box<T> / 2 {}` are `Expected "{" before class
// body`), not the start of a regular expression (ADR 0329). The same holds in
// the head of a `declare function` and of a function that
// `--warning-unsupported-features` skips, and wherever the parser asks for one
// particular token, such as after `if` or a property's name (ADR 0332).
class Box<T> implements Container {
  public value: T;
  private label?: string;
  readonly id: number = 1;
  private static readonly KIND = "box";  // modifiers in any order
  declare tag: string;                   // a declare field defines nothing
  constructor(value: T) { this.value = value; }
  get(): T { return this.value; }
}

// Abstract classes: `abstract` before `class` (on the same line) is erased,
// so `new Shape()` is not refused at run time; that check is TypeScript's.
// An abstract member without a body or initializer (method, field, accessor)
// is erased whole, like an interface member; one with a body or an
// initializer keeps it.
export abstract class Shape {
  abstract area(): number;
  abstract name: string;
  abstract get label(): string;
  describe(): string { return "area " + this.area(); }
}

// Catch parameter type annotation
try { throw new Error("oops"); } catch (e: Error) { }
```

A type-level statement erased this way still has a kind of its own in [`goccia:ast`](built-ins-ast.md#the-statement-view), so a tool reading the source can tell it from an empty statement.

An interface declaration is its name, type parameters if it has them, an `extends` list if it has one, and its `{ … }` body. After the name or the type parameters comes `extends` or the `{`. An entry of the list is a name or a qualified name, whose parts after a `.` may be reserved words (`extends shapes.class`), with or without type arguments, and after an entry comes a `,` or the `{`. An entry's first name is no reserved word, as for a `declare` declaration's name: `debugger` is `Unexpected reserved word "debugger"`, and a keyword written with a Unicode escape (`extends \u0063lass`) is `Keyword must not contain escaped characters`; a word reserved only in strict code, such as `let` or `static`, is a name there. The interface's own name is checked the same way ([ADR 0298](adr/0298-a-declaration-head-checks-its-name-and-ends-its-type-arguments.md)). Any other token in one of those places is a `SyntaxError` at that token, with or without ASI, so nothing after an unfinished declaration is erased: `interface Shape` with no body, `interface Shape;`, `interface Shape = {}` and `interface Shape extends Base` before a statement on the next line are errors, as in TypeScript. A line break ends none of it: the type parameters, `extends`, an entry and the body may each start on a later line. So after `extends` or a `,` a next line that starts with a name is read as an entry: `interface Shape extends Base,` and then `run();` reports the `(`. TypeScript's parser reads an entry as an expression and leaves it to its checker to refuse one that is no name. Here such an entry is refused with the rest: `extends Base["key"]`, `extends (Base)`, `extends null`, `extends this`, an empty list (`extends {}`), a `,` before the body, a second `extends` and an `implements` clause are each a `SyntaxError`. Its type parameter list and an entry's type arguments are read by the type grammar ([Declarations Erased Whole](#declarations-erased-whole)), so `extends Base<>` is a `SyntaxError`, as TypeScript's checker reports it (TS1099); an interface's own empty list, `interface Shape<> {}`, which TypeScript reports nowhere, is taken. An interface in the block of a `declare namespace`, `declare module` or `declare global` is skipped with that block and is not read this way ([ADR 0291](adr/0291-an-interface-declaration-is-read-part-by-part.md)).

A type-only export (`export type { A }`, `export type { A } from "m"`, `export type * from "m"` and `export type * as ns from "m"`) is read by the rules of the value export it looks like before it is erased. A list or a wildcard that is not one, a `from` without a module path and a missing `;` are each the `SyntaxError` they are in a value export, with the same message at the same token. What sets it apart is what it leaves:

- **Its names are types** — They are not exported and not looked up, and a binding's rules do not apply to them: a name may be exported twice, and a string may be a local name without a module to come from.
- **It loads no module** — The import attributes after its module path are read for their shape alone, so a key the loader does not read is not refused, and neither is a key written twice: `with { "resolution-mode": "import" }`, which TypeScript writes there, is erased, and so is `with { type: "json", type: "json" }`, which is `Duplicate import attribute "type"` in a value export. A value that is not a string, or a key that is neither a name nor a string, is refused as in a value export.
- **`assert` is read where TypeScript still reads it** — On the line of the module path, `assert` before braces is read as `with` is. A value export has no `assert` clause, and on the next line `assert` is an identifier.

TypeScript's checker, not its parser, reports a name with no declaration, a name exported twice, a string as a local name before `as` (`export type { "a b" as C }`), an inner `type` modifier (`export type { type A }`) and attributes other than one `resolution-mode` key, a key written twice among them; GocciaScript erases each of them. For a string that is a specifier's only name (`export type { "a b" }`), TypeScript reports nothing.

## Angle Brackets and JSX

A leading `<` is ambiguous: it can open a JSX element or a type parameter list. GocciaScript resolves this by file extension — modeled on TypeScript's `.ts`/`.mts` versus `.tsx` rule, with GocciaScript-specific extensions: JSX is also recognized (with a warning) in `.js` and `.mjs` sources.

- **`.ts`, `.mts`** — JSX is never recognised, so `<` is always type syntax. Generic function type annotations parse here, as does every generic arrow form — including the bare `<T>` the JSX extensions cannot take. A generic arrow can be `async`: `async <T>(v: T) => v` here, and `async <T,>(v: T) => v` in the JSX extensions below.

  ```typescript
  const identity: <T>(x: T) => T = (x) => x;
  const wrap = <T>(v: T): T[] => [v];
  const idOf = <T extends { id: number }>(v: T): number => v.id;
  ```

  A `<` after a callee opens call or constructor type arguments only where TypeScript reads it that way: the list holds nothing but types, apart from the computed key of a destructured parameter, and it closes before `(` or a template, or where a value's type arguments close (below). So `a < b > (c)` is a generic call here, and so is `a < -1 > (c)`, since `-1` is a literal type. A list that holds an expression anywhere else, at its top level or in any brackets, keeps the comparison: `a < b + 1 > (c)`, `a < (b - 1) > (c)`, `a < [f()] > (c)`, `a < { x: b + 1 } > (c)`, `a < new Foo() > (c)`, `a < b as T > (c)`, `a < void 0 > (c)`, ``a < `x${b + 1}` > (c)``.

  The same holds after `new`, in JavaScript files too: `new Foo < (b - 1) > (c)` compares and `new Box<-1>()` passes a type argument. A list that reads as an expression and as types, such as `new Foo < (b) > (c)`, is type arguments there; to compare in such a case, write `(new Foo < (b)) > (c)`. A template literal type that has substitutions is read as a type only in TypeScript files.

  Some type forms are not read in a list. It is then read as an expression, and most of them are a `SyntaxError` there. They are the forms that TypeScript's parser reads and its checker then reports, such as a parameter with a default (`(a = 1) => void`) or a member name computed by a call. The computed key of a destructured parameter is an expression, such as `({ [a + b]: [c] }: T) => void` ([ADR 0368](adr/0368-a-destructured-parameter-s-key-in-a-type-argument-list-is-stepped-over.md)). An object type inside such a key separates its members with `;` or `,`, wherever it stands in a type there.

  A `new` expression can do without its argument list, so its type arguments also close before the end of the expression: `const box = new Box<number>;`. In TypeScript files they close wherever TypeScript lets them: before a line break, before a binary operator, `new Box<number> / 2` and `new Box<number> as Box<string>`, and before a token that cannot start an expression, `new Box<number> ? a : b`. As in TypeScript, `<`, `+`, `-` or a token that starts with `>` keeps the comparison, also on the next line, and so does an operand on the same line: `new Foo < b > -1`. Unlike in TypeScript, so does `.` or `?.` anywhere, and `[` on the next line.

  A value can take type arguments without a call, as in TypeScript's instantiation expressions: `const makeBox = create<string>;` runs as `const makeBox = create;`. The list closes where a `new` expression's does in TypeScript files: before a line break, before a binary operator, `tag<string> || 1` and `tag<string> as Tag`, and before a token that cannot start an expression, `tag<string>;`, `tag<string> ? a : b`, `[tag<string>]`, `` `${tag<string>}` ``. `<`, `+`, `-`, a token that starts with `>` and an operand on the same line keep the comparison: `tag < string > -1`, `1 < 2 > 3`. Unlike after `new`, so does a `/` on the same line, which starts a regular expression there: `a < b > /x/.test(s)` compares, where TypeScript reads a division and refuses the rest. As in TypeScript, a `[` on the next line indexes the value, and `?.` takes the list when a call or an index follows it, `tag<string>?.(x)`. A `.`, and a `?.` before a name, keep the comparison, where TypeScript reports that an instantiation expression cannot be followed by a property access. Such an expression is no assignment target: `tag<string> = f`, `++tag<string>` and `[tag<string>] = xs` are a `SyntaxError`. In JavaScript files each of these stays a comparison. A list at the end of a line ends the expression when the next line starts with an operand (a `(`, a template, a `[`, a `/` or another binary operator there goes on with it): under `--compat-asi`, `const t = tag<string>` and then `console.log(t)` are two statements, as in TypeScript, not one comparison, and without it they are a `SyntaxError`. A `.tsx` file keeps every comparison that runs: there the list closes only before a token that no operand starts with, so `tag<string>;` and `tag<string> || 1` drop the list, while `tag < string > x` and `tag < string >` with an operand on the next line compare ([ADR 0351](adr/0351-type-arguments-are-read-wherever-typescript-reads-them.md)).

  In TypeScript files a template after a `new` expression's type arguments tags the callee before `new` applies to it, across a line break too, as without type arguments (``new tag<T>`text` ``); in JavaScript files ``new tag < T > `text` `` stays a comparison. A list after a template follows the same rules as one after a name, in JavaScript files too: ``new tag`text` < b > (c)`` passes `b` as a type argument.

- **`.js`, `.jsx`, `.tsx`, `.mjs`** — JSX is recognised, so a bare `<T>` is read as a JSX element. Where an assignment expression can start, a type parameter list opens a generic arrow by TypeScript's rule for `.tsx`: a name, after an optional `const`, followed by a trailing comma, a default, another parameter, or `extends` and a constraint:

  ```javascript
  const identity = <T,>(v: T): T => v;
  const withDefault = <T = string,>(v: T): T => v;
  const pair = <A, B>(a: A, b: B) => [a, b];
  const pick = <K extends keyof Props>(key: K) => key;
  const literal = <const T,>(v: T) => v;
  ```

  `extends` followed by `=`, `>` or `/` is an attribute instead, so `<T extends />`, `<T extends="a" />` and `<T extends>…</T>` stay elements, as they do in TypeScript, and so does a tag that is a reserved word, such as `<var extends x />`. Unlike Babel, which tries an element first, `<Foo extends bar />` therefore opens a type parameter list in every extension above where an assignment expression can start: give `extends` a value or write it after another attribute. After a binary or unary operator, as in `ok && <Foo extends bar />`, TypeScript and GocciaScript read an element.

  Use a `.ts` or `.mts` source when an expression needs the bare `<T>` form, a generic arrow written `<T>(v: T) => v`, or `</* c */T>`, which reads as an element in these extensions too. In a type every extension above reads a `<` as type syntax, as TypeScript's `.tsx` does, since a type holds no element: the type after `as` or `satisfies`, an object literal's included, a type annotation, a type alias's type, an interface's body, the type parameter list of a declaration, of a method and of a generic arrow, and the type arguments in a class's or an interface's `extends` or `implements` (`class C extends Map<string, <T>(x: T) => T> {}`). In a `.tsx` file so are the type arguments of a call or a tagged template that TypeScript reads as such (`h<string, <T>(x: T) => T>(1)`); a generic function type straight after their `<` opens the list there as in a `.ts` file (`h<<T>(x: T) => T>(1)`, [below](#a-generic-function-type-as-the-first-type-argument)). A value's type arguments without a call (`const g = h<string, <T>(x: T) => T>;`) and those of a call after `?.` (`h?.<string, <T>(x: T) => T>(1)`) still read such a type as an element in a `.tsx` file, as before. So `let f: <T>(t: T) => T`, `(h: <T>(t: T) => T): <T>(t: T) => T => h` and `type R = () => { m` with `<T>(t: T): T }` on the next line hold no element. The JSX transformer takes a `:` for an annotation's where no conditional's `?` waits for it and it ends no `case`, `default` or label: in parentheses or square brackets (a parameter's, a tuple element's, an index signature's), after a `)` (a return type), right in a class's body (a member's), and after a name or a pattern that a `let`, `const`, `var` or `using` declares, also after the declaration's commas (`let q = 1, f: <T>(t: T) => T`). After a `)`, a `:` that a return type and a `=>` follow is an arrow function's return type, even in a conditional's first branch (`a ? (b): T => b : <e>(x)</e>`), but not after a call's `)`: `a ? f(b) : y => y` is a conditional, as in TypeScript. TypeScript reads the return type only when the conditional's own `:` follows the arrow; where none does, as in `a ? (b) : y => y`, the `?` left waiting pairs with no later `:` once a `,` at its level, a `;`, a `default:` or a label at the start of the next line follows (`const r = a ? (b) : y => y, g: <T>() => T` holds no element). A function expression's return type in that branch takes no `?` either (`a ? function (b): T {} : <e>(x)</e>`). Any other `:` is an object literal property's, and an element may follow it. A `.tsx` file has three more: after a `delete` (see below), after a `new`, as in a constructor type (`new <T extends object>(x: T) => T`), where TypeScript refuses an element too, and in the type arguments of a `new` expression. Such a list ends where it does in a `.ts` file, so in `new Box<number>/5` the `/` divides, unless the callee is a class expression without parentheses around it ([ADR 0307](adr/0307-the-jsx-transformer-asks-the-parser-where-a-new-expression-s-type.md)). Where an expression can start, a comment after `<` opens an element (`</* c */div />`) and whitespace alone does not, unlike TypeScript, so a spaced `< T>(x: T) => T` stays type syntax; on the line after an expression's end, where the `<` may be a comparison, neither opens one. Among an element's children, a `<` after whitespace still opens a child (`< span />`), and `</` always begins a closing tag.

  In a `.tsx` file, a method can be named `delete` and have type parameters: after that word, a whole type parameter list with a `(` after it is the method's, `delete<T>(key: T)`. Unlike in TypeScript, that includes the opening tag of an element whose text starts with a `(`, when the tag reads as such a list. The element then needs parentheses around it: `delete (<b>(text)</b>).x`. With an `extends` that has no value, as in `<b extends c>(text)</b>`, give it a value or write it after another attribute, as above. A method named after another keyword that an operand or a statement follows, such as `return<T>()`, `typeof<T>()` or `else<T>()`, has type parameters in a class's body or an object type, as any other method has, a generator method too (`*return<T>(k: T) {}`). A method in an object literal takes type parameters as a class's method does, in every extension and in each of the forms in [Class Members](#class-members).

  A declaration's type parameter list can start on the line after its name, in every extension above, as TypeScript reads it: a `<` there opens the type parameters of a class (`class Box` and then `<T> {}`, also after `declare`, `abstract`, `export default class` or a class expression's name or `class` keyword), of an interface or a type alias whose name is on the line of its keyword, of a function after its name, `function` or `function*`, and of a method, a method signature in an interface or a type literal, after the method's name or the `?` of an optional method (`m?<T>(t: T): T`, on one line too). An element on the line after a complete declaration is still an element (`class C {}` and then `<b />`), and so is one after a property named `type` or `class` (`o.type` and then `<b />`), or after a `}` in the block of a `case`, a `default` or a label, or in the body of a function, and after a conditional's `?` (`c ? <b /> : null`), also after a lookup in a member's value, where no member's name stands (`{ icon: set[k] ? <b /> : null }`). A statement may start after the `}` that ends a block or the body of a function, class, interface, namespace, module or enum declaration, so an element or a regular expression there is one on the same line too (`if (v) {} <b />`, `try {} catch {} /<q>/.test(s)`), as in TypeScript. That includes an `async` function under `--compat-function`, a decorated class, a dotted namespace name and a module named by a string; the body of a function or class expression, and an object literal, end no statement, so a `<` after them compares. An object type in a class's or an interface's head (`extends B<{ a: 1 }>`, `<A = {}>`) leaves the body to come.

  An element's tag can carry type arguments, as in TypeScript's `.tsx`. They are erased, in every extension above, so the element is the same call it is without them. A tag name followed by `<` always opens type arguments, because no type parameter list is written that way. As in TypeScript, a `<` on the line after an expression continues that expression, so `a` followed by `<b<c>d` on the next line is a comparison. The JSX transformer does not parse statements, so it reads every line break after a name, literal, `)`, `]` or a `}` that ends an expression, such as an object literal's or a function expression's, that way: there a typed element that starts a statement is written in parentheses or after a `;`. `else`, `do`, the `)` that closes an `if`, `while`, `for`, `with`, `switch` or `catch` header, and the `}` that ends a block or a declaration are the exceptions, since a statement follows them. An element also starts after `export default`, when both words are on one line. A closing tag takes none.

  ```javascript
  const choice = <Select<Option> items={options} />;
  const list = <List<number>>{items}</List>;
  ```

## A Type Argument List Before `=`

In type syntax a `>` closes a type argument list whatever follows it, as in TypeScript, so an annotation needs no space before its initializer, its default or the arrow:

```typescript
const counts: Record<string, number>={};
const byName: Map<string, Array<number>>=new Map();
const wrap = (a: number): Array<number>=>[a];
type Pair<T>=[T, T];
```

In an expression `>=`, `>>=` and `>>>=` stay single operators: `a<b>=c` compares `a < b` with `c`. A `>>=` or `>>>=` with more `>` than there are open lists, as in `const xs: Array<number>>=[]`, is a `SyntaxError`. In the type parameter list or heritage type argument list of a class, interface, type alias, method, or function, a `>>`, `>>>`, `>>=` or `>>>=` with more `>` than open lists closes those lists and leaves the excess token (`>`, `>>`, `>=` or `>>=`) for the declaration head to report.

## A Generic Function Type as the First Type Argument

A type argument list whose first argument is a generic function type starts with two `<`, which the lexer reads as one `<<`. After a type name or an import type on the same line, that `<<` opens both lists, the type arguments and the function type's type parameters, as in TypeScript:

```typescript
let fns: Array<<T>(x: T) => T> = [];
const first = (fns: Array<<T>(x: T) => T>): number => fns.length;
const byName: Map<string, Array<<T>(x: T) => T>> = new Map(); // `>>` closes two lists
class Box<F extends Array<<T>(x: T) => T>> {}
```

That holds in an annotation, in a type parameter's constraint or default, in the substitution of a template literal type (``let label: `${Array<<T>(x: T) => T>}` ``), and in the type arguments nested in those of an `extends` or `implements` clause (`class A implements I<Array<<T>(x: T) => T>>`). The `<<` opens the two lists only where the head of a generic function type follows it: the type parameters, their `>`, a parenthesized parameter list and `=>`. One such function type may hold another in its parameters, constraints and defaults, to 32 deep. The count starts again inside the substitution of a template literal type, which the look steps over ([ADR 0289](adr/0289-a-left-shift-after-a-type-name-opens-two-lists-when-a-generic-function-type-head-follows.md)). A 33rd is not read. Where the type is checked, in an annotation, in the type parameters of a generic arrow function and of a type alias, and in the type arguments of an `implements` clause, that is a `SyntaxError` whose message names the limit: `"<<" nests at most 32 deep at the start of a type argument list`. In the other places the look gives up at the 33rd and the `<<` is left as the shift it is, so each place reports what it reports for a `<<` it does not read: `Expected ")" after expression` or `Expected expression` in an arrow function's own parameter or return type, since the source is then not read as an arrow function; `Expected "{" before class body` in a class's type parameters and in the type arguments of its `extends` clause; `Expected "{" before method body` in a method's type parameters; `Expected "{" before function body` in the type parameters of a function declaration or expression; `Expected "{" before interface body` in an interface's type parameters; `Expected "," or "{" after extended interface` in the type arguments of an interface's `extends` clause; `Expected "," or "{" after implemented interface` in those of an ambient class's `implements` list. A function declaration skipped under `--warning-unsupported-features` is read as `--compat-function` reads it, and reports what that option reports. A type alias's type after its `=`, an interface's members, a `declare` declaration other than an ambient class's head and the type of an `as` or `satisfies` assertion report nothing for a `<<` they do not read, so 33 heads nested there run.

Where a type is checked, any other `<<` in it is a `SyntaxError`, `"<<" is not valid type syntax`: after a predefined type, a type operator such as `keyof`, a reserved word such as `class`, a literal, a closing bracket or the name of a `typeof` query, on the line after the type name, and where no such head follows, as in `Array<<T>>`. The check is made for the annotation of a variable, a parameter, a return type or a field, for the type parameters of a generic arrow function and of a type alias and for the type arguments of an `implements` clause; an arrow function's own types only where the source is read as an arrow function (the next paragraph). A type that is erased whole, a type alias's type, an interface, a `declare` declaration and the type parameters of a class and an interface, is read by the type grammar too ([Declarations Erased Whole](#declarations-erased-whole)), so a `<<` there that opens no generic function type is a `SyntaxError` as well, at the token the grammar cannot take: `type F = Array<<T>>;` is `Unexpected ">>" after the type "T"`, and in a type parameter list, `class K<X = A << B> {}`, the `<<` is `"<<" is not valid type syntax`.

An arrow function's parameter types, its return type and its type parameters are checked once the source is read as an arrow function, and a `<<` that is not read can prevent that: it can leave the `>` after it without a partner. The source is then read as an expression and reports that expression's error, not the `<<`: `const f = (a: Array<<T>>) => a;` reports `Expected ")" after expression`, and `const f = (): Array<<T>> => [];` and `const f = <F extends Array<<T>>>(x: F) => x;` report `Expected expression`. Where every bracket still has its partner the `<<` is reported, as in `const f = (a: A << B) => a;`. In the type parameters of a generic arrow function a `<<` after a type name is also read as the start of a head when the `>` that follows it is followed by the arrow's own parameter list and `=>`, as in `<F = A << B>(x: F) => x`. That leaves the arrow's list open, so that source is not read as an arrow function either and reports `Expected expression` at its `<`, not the `<<`.

A heritage type and an expression read a `<<` as TypeScript reads the type arguments of an expression (`parseTypeArgumentsInExpression`): where the head of a generic function type follows it, its first `<` opens the list on its own ([ADR 0377](adr/0377-a-left-shift-opens-heritage-and-expression-type-arguments-where-typescript-reads-it-so.md)). That holds for a name in a class's `extends` clause, in its `implements` list, in an interface's `extends` list and in an ambient class's head, and for the type arguments of a call, of `new`, of a tagged template and of a value that no call follows: `id<<T>(x: T) => T>(value)`, `new Box<<T>(x: T) => T>()`, ``tag<<T>(x: T) => T>`text` `` and `const g = id<<T>(x: T) => T>;`. After a heritage type TypeScript takes the list only where a token that can follow type arguments in an expression follows it (`canFollowTypeArgumentsInExpression`): a `,` or a line break can, the body's `{` or an `implements` on the list's line cannot, and there TypeScript reads a shift and refuses the clause. So does GocciaScript, at the `<<`: `class A implements I<<T>(x: T) => T> {}` is `Expected "," or "{" after implemented interface`, `interface J extends I<<T>(x: T) => T> {}` is `Expected "," or "{" after extended interface`, and `class A extends B<<T>(x: T) => T> {}` and `class A extends B<<T>(x: T) => T> implements I {}` are `Expected "{" before class body`. Write `I< <T>(x: T) => T>`, or break the line after the list. Each extension reads such a list where it reads one that starts with `<`: a `.js` file in a heritage type and after `new` only, where `id<<T>(x: T) => T>(value)` stays a shift and a `SyntaxError`, and a `.tsx` file as a `.ts` file does, but that a value's list, which no call follows, stands there only before a token that starts no operand, such as `;` or `||`, as a list opened by `<` does ([Angle Brackets and JSX](#angle-brackets-and-jsx)): before `as`, or before an operand on the next line, the `<<` stays a shift. Before a same-line `{` an expression's list is no list in any extension, as in TypeScript: `id<<T>(x: T) => T> {}` is a `SyntaxError`. A call after `?.` takes no type arguments yet, with or without `<<` ([#3680](https://github.com/frostney/GocciaScript/issues/3680)). The type of an `as` or `satisfies` assertion reads `<<` by [its own rule](#operators-after-as-and-satisfies).

## Function and Constructor Return Types on Arrows

An arrow function's return type can be an unparenthesized function, generic function, or constructor (`new` or `abstract new`) type, or a type predicate (`a is ...`, `asserts a is ...`, `this is ...`, `asserts this is ...`) whose target type is one of those, including nested function return types and function types inside a conditional return type's `extends`, `?`, or `:` clauses. Each `=>` that belongs to one of those types stays inside the return type; the arrow function's own `=>` is the one after the complete return type:

```typescript
const make = (): (x: number) => number => (x) => x * 2;
const generic = (): <T>(x: T) => T => (x) => x;
const ctor = (): abstract new () => object => Object;
const isFn = (a: unknown): a is (x: number) => void => typeof a === "function";
```

A parenthesized group at the start of a type followed by `=>` is read as a function type when its whole token list forms a valid parameter list — including a single name such as `(x)` or a destructuring pattern such as `({ a: number })` or `([number, string])` — so `(): (x) => y`, `(): ({ a: number }) => ...`, and `(): ([number, string]) => ...` with no second `=>` are `SyntaxError`s. A member whose key starts with `[`, a name, and `in` is read as a mapped type rather than a computed property key, so a parenthesized group that holds one (such as `({ [K in string[]]: number })` or `({ [K in Keys]: number })`) stays a parenthesized return type; TypeScript reads such a group as a parameter list when the rest of the key is an expression (for example `({ [a in b]: z }) => number`), and GocciaScript does not. A parenthesized group that is not a valid parameter list — such as `(): ((x: number) => number) => ...`, `(): (number | string) => ...`, or `(): ({ a: number; b: string }) => ...` — stays a parenthesized return type, and the `=>` after it opens the arrow body. Unlike TypeScript, which commits to a function type from the group's first parameter and reports errors on the rest, GocciaScript checks the whole group, so invalid parameter forms that TypeScript rejects — such as `(x, 1)`, `(...this)`, `(readonly this: T)`, `(this?: T)`, and `(this = 1)` — stay parenthesized return types. In a plain type predicate (`a is ...`, `this is ...`), `is` must sit on the same line as its target; a line break before `is` ends the type under `--compat-asi` and is a `SyntaxError` without it as well, matching TypeScript. After `asserts a` or `asserts this`, `is` may start the next line, with `--compat-asi` too.

## Arrow Return Types in Conditionals

Inside a conditional's consequent, `(x) : y => z` reads two ways: an arrow with return type `y`, or the parenthesized expression `(x)`, the conditional's `:`, and an alternate arrow `y => z`. GocciaScript follows TypeScript's rule: there, the return-typed arrow is kept only when the `:` that closes the conditional follows its body. One `:` is needed for each consequent the arrow is nested in. Otherwise the group is a parenthesized expression, so plain JavaScript such as minified `c ? (l) => ({ a: 1 }) : (l) => 2` parses as written.

```typescript
const pick = c ? (x: number): number => x : (y: number) => -y; // return-typed arrow
const make = c ? (l) => ({ a: 1 }) : (l) => 2;                 // `({ a: 1 })` is the body
```

To find where the arrow's body ends, the type syntax in it is read as the parse reads it, so its `,`, `?` and `:` end nothing: a call's, a value's or a `new` expression's type arguments, the type of an `as` or `satisfies` assertion, and a generic arrow's type parameters. `c ? (x): number => f<string, number>(x) : b` and `c ? (x): unknown => x as Map<string, number> : 0` are return-typed arrows, in an arrow function's parameter default too. After an asserted type or a postfix `++` or `--` a `<` stays a comparison there, as before, so `x as any < b, c > (d)` ends at the comma. So in a `case` label, `case c ? (x): T => f<a, b>(x) : stmt` is that arrow, and the `case` lacks its `:`, as in TypeScript and as with one type argument, in `.ts` and `.tsx` files; with `new A<a, b>(x)` in JavaScript files too ([ADR 0351](adr/0351-type-arguments-are-read-wherever-typescript-reads-them.md)).

The body is read to its end whatever it holds: a `/` after an asserted type or a `new` expression's type arguments divides (`c ? (x): number => (x as Array<number> / 2) : b`), in a template's substitution too, a class expression's type parameters, superclass and `implements` list are its head (`c ? (x): unknown => class<A, B> extends Base<A, B> {} : 0`), with a superclass in parentheses read as any expression is (`class<A, B> extends (x as Array<number> / 2) {}`), and a function expression's body may open on the line after its return type. The candidate's return type must be a type, so in `c ? d ? ({ a: 1 }) : async () => x : (q): number => q` the group `({ a: 1 })` is the inner consequent and `async () => x` its alternate, as in TypeScript. Each body is scanned once, however deeply such conditionals nest in each other's consequents, and the parse reads the `<` in it as it does outside a conditional, so a long line of comparisons there costs no more than elsewhere ([ADR 0361](adr/0361-the-arrow-probe-keeps-where-each-body-scan-ends.md)).

The candidate's return type is read on from where an earlier candidate's read ended. After `c ? (a) :` it runs on to the end of the statement, and after `c ? (a) : d < e;` to the end of the block, since a `;` ends nothing inside the `<` it reads as type arguments. So a chain of conditionals with parenthesized consequents, or a file of such comparisons, parses in time proportional to its length. A `/`, a template, or a `>=`, `>>=` or `>>>=` whose `>` closes a `<` the read opened, later in that read, still has every probe read it again, and so do a few other shapes that [ADR 0390](adr/0390-the-arrow-probe-s-read-of-a-return-type-goes-on-where-an-earlier-read-ended.md) lists.

## Operators After `as` and `satisfies`

An assertion has the precedence of the relational operators, as in TypeScript, and the expression goes on after its type with the asserted value as the left operand. So `v as number + 1` is `(v as number) + 1`, and an assertion takes everything that binds tighter on its left: `1 + v as number * 2` is `((1 + v) as number) * 2`. `as` and `satisfies` sit on the line of the value they assert: at the start of a line each is an ordinary name ([Language](language.md#automatic-semicolon-insertion)).

```typescript
const big = count as number >= limit;      // (count as number) >= limit
const next = index as number + 1;          // (index as number) + 1
const half = total as number / 2;          // a division, not a regular expression
const kind = value as Shape | undefined;   // a union type: `|` and `&` continue the type
const pick = value as T extends U ? X : Y; // a conditional type, to its last branch
```

The type ends at the first operator the expression can go on with. `|` and `&` are not among them, since they join types, and neither is a `-` where the type still needs an operand: `v as number | -1` has a negative literal type, while `v as number - 1` subtracts. A `<` or `<<` on the same line after a type name or an import type (`import("m")<T>`) opens type arguments (`items as Array<Item>`, `fns as Array<<T>(x: T) => T>`). After a predefined type such as `number`, a literal or any other closing bracket, and on the line after a type name, it is the operator: `v as number < 5`. The name of a `typeof` query takes its type arguments from a `<` alone, so `v as typeof x << 2` shifts. A `>` past the last open type argument list starts the operator even without a space before it: `v as Array<number>>= 2` is `(v as Array<number>) >= 2`. When nothing closes those type arguments, as in `v as Shape < 5`, the file is rejected: with `"<" in the type of this assertion is never closed`, or inside another bracket with that bracket's own error, such as `Expected ")" after arguments`. Write `(v as Shape) < 5`. After the `extends` of a conditional type, the `?` and `:` belong to that type; without one they are the conditional expression's, so `v as number ? a : b` is `(v as number) ? a : b`.

An `is` after a complete type starts a [match](language.md#pattern-matching-stage-1) of the asserted value, `v as number is 5` is `(v as number) is 5`, which TypeScript's parser refuses. A function type's return type is read as TypeScript reads it wherever the function type stands (`parseTypeOrTypePredicate`), so after its `=>` a name or `this` and an `is` on the same line start a type predicate, as does `asserts`, and the predicate's type belongs to the asserted type. This changes what such a program does: `v as (x: unknown) => unknown is 5` asserts `v` to the type `(x: unknown) => unknown is 5`, whose predicate's target is a parameter named `unknown`, and its value is `v`. Before this reading GocciaScript ended the type at `is` and gave the result of matching `v` against `5`. A match pattern that goes on past a type, such as `v as (x: unknown) => x is 5 and 6`, which matched and gave `false`, is now a `SyntaxError` at the `and`, as TypeScript's parser refuses it too. Parentheses keep the match: `(v as (x: unknown) => unknown) is 5` and `v as ((x: unknown) => unknown) is 5` both match. After a return type that is complete without a name before `is`, such as `typeof x` or `string[]`, the `is` still matches.

A word after a `.`, and the name a `typeof` query reads, is a name whatever it spells. So `v as typeof shapes.keyof - 1` subtracts, `v as ns.extends ? a : b` is a conditional expression, `v as typeof is` asserts to the type of `is` rather than ending the assertion at `is`, and `id as typeof number<string>` passes type arguments to the binding `number`.

An assignment operator ends the type too and assigns to the asserted target, the shift and bitwise ones included: `total as number >>= 1` shifts `total`. TypeScript accepts only the parenthesized form, `(total as number) >>= 1`. Erasure keeps those parentheses, as Node's type stripping does, so `(x as any) = () => {}` and `[(x as any) = () => {}] = []` leave the function unnamed (`x.name` is `""`), while the JavaScript that TypeScript emits drops them and names it `x`.

As in TypeScript, a variable or a property that is the target of a `for...of` or `for...in` loop may carry an assertion without parentheses, which is erased like any other: `for (item as Item of items)` assigns each element to `item`. GocciaScript erases one on a destructuring target the same way, and an `as const` on any target; TypeScript parses both and then reports them. On a loop target the asserted type ends at the loop's `of` or `in` as well, once it is complete: in `for (item as typeof of of items)` the first `of` names the queried value. A `for...in` loop still needs [`--compat-for-in-loop`](language.md#forin-loop).

## Code After a Complete Type

A type is erased, and code that is taken into it is erased with it. So a `(`, a name, a literal (a template literal included) or a keyword that starts a statement is a `SyntaxError` when it follows a complete type, in an annotation, in the type of an `as` or `satisfies` assertion, in a type alias's type parameters, and in `class ... implements` type arguments alike, where erasing it with the type would drop a call or a whole statement:

```typescript
const area = shape as Shape.area();   // SyntaxError: Unexpected "(" after the type "area"
const size = (shape as Shape).area(); // calls area on the asserted value
let total: number (compute());        // SyntaxError: Unexpected "(" after the type "number"
const list = input as string[] count; // SyntaxError: Unexpected "count" after a type
```

In an annotation, an arithmetic, equality, logical or assignment operator after a complete type is a `SyntaxError` as well, at the operator: `+`, `-`, `*`, `/`, `%`, `**`, `==`, `!=`, `===`, `!==`, `<=`, `&&`, `||`, `??`, `^`, `++`, `--`, and `+=` and the other compound assignments except the shifts (`<<=`, `>>=`, `>>>=`). This holds in the annotation of a binding, a parameter, a return type, a class field and `catch`. `>=`, `instanceof`, `?`, `!` and `~` are not in the list.

Inside brackets, and in a declaration that is erased whole ([below](#declarations-erased-whole)), the type grammar refuses the operator instead: `let o: { a: number + 1 }` and `type T = number + 1` are `Unexpected "+" after the type "number"`. In an assertion, the same operator ends the type and the expression goes on ([Operators After `as` and `satisfies`](#operators-after-as-and-satisfies)):

```typescript
let total: number + 2;                // SyntaxError: Unexpected "+" after the type "number"
class Box { size: number / 2 }        // SyntaxError: Unexpected "/" after the type "number"
const next = index as number + 1;     // (index as number) + 1
```

Once a type passes the checks below, it is read whole by the type grammar of TypeScript's parser: in an annotation, in the type of an `as` or `satisfies` assertion and in a `class ... implements` list. The first token that cannot be part of the type is a `SyntaxError` at that token, which the message names, so code inside a type's brackets, an operator between two types and a type that starts with an operator are refused rather than erased ([ADR 0344](adr/0344-a-committed-type-is-read-by-the-type-grammar.md)):

```typescript
let r: Foo + (n = 5);    // SyntaxError: Unexpected "+" after the type "Foo"
let s: Foo<n = 5>;       // SyntaxError: Unexpected "=" after the type "n"
let t: (n = 5);          // SyntaxError: Expected "=>" after a function type's parameters, found ";"
let u: ++ n = 1;         // SyntaxError: "++" is not valid type syntax
const w = v as any ++;   // SyntaxError: Unexpected "++" after the type "any"
```

The grammar also refuses some text that TypeScript's parser reads and its checker then reports, unless a `// @ts-nocheck` or `// @ts-ignore` comment silences it, where the text holds code or is JSDoc syntax: a property's initializer in an object type (`{ a: number = 1 }`), an accessor's body in an object type (`{ get a(): number { return 1 } }`), a decorator on a function type's parameter after the first, the JSDoc types `*`, `?T`, `!T`, `T?` (outside a tuple's optional element), `function(T)` and `Foo.<T>`, and an empty type argument or type parameter list (`Foo<>`), but for an interface's or a type alias's own list, `type T<> = 1`, which its checker reports nowhere either. Like TypeScript, it takes only a type as a tuple element or a type argument, so `[if: T]` and `Array<if>` are refused. It reads a function type in a union or an intersection without parentheses, and a type predicate `x is T` at the top of any annotation, as the parser did before. When the checks below refuse a type at a later token than the grammar would, the error stands at the grammar's token: a class field `x: Foo` with a static block on the next line and no `;` is `Unexpected "static" after the type "Foo"` at `static`.

A type is complete after a name, a literal, `void`, a closing bracket or the `>` of a type argument list. A word spelled like a type operator is a name where TypeScript reads it as one: after a `.` (`Shapes.default`, `typeof ns.keyof`), after `typeof` (`typeof is`), `abstract` unless `new` follows (on the same line or the next) where a whole type starts (or on the same line for an object type's abstract construct signature, never as the operand of another type operator or as a member name), `asserts` unless a name or `this` follows on the same line, `is` unless a predicate target precedes it on the same line (`x is`, `this is`) or after `asserts x` / `asserts this` (same line or next), `in` except in a mapped type's key (`[K in T]`) or as a type parameter modifier on the same line, `const` and `out` except as type parameter modifiers on the same line (`<in T>`, `<out T>`, `<const T>`, `<in out T>`, `<const out T>` in function, arrow, method and asserted types' type parameter lists), and `declare` and `satisfies` wherever they appear in a type. `keyof`, `readonly`, `unique` and `infer` are also names when they stand as a predicate target (directly after `asserts` on the same line, or before `is` on the same line at the start of any return type), and otherwise take the operand after them, on the next line too, as `typeof`, `new` and `import` do.

A `(` anywhere else is type syntax and stays: a function or constructor type's parameters, a parenthesized type, and in an object type the parameters of a call, method or accessor signature (`{ area(): number }`), which come before the member's `:`. After that `:` a member's type is a type like any other: `{ area: number(1) }` is a `SyntaxError`.

Two places inside type syntax hold an expression rather than a type: a computed property key (`{ [Symbol.for("kind")]: string }`, `({ [a < b]: z }) => number`) and a parameter or destructuring default (`(x = a / b) => number`, `([y = a < b]) => number`). Annotations, `as` and `satisfies` assertions, generic parameter lists, `class ... implements` type argument lists, and `interface` and `declare` headers scan those expressions at the token level rather than parsing them into an AST, tracking whether the next token expects an operand so `/` divides after an operand and starts a regular expression literal elsewhere: relational and shift operators (`<`, `>`, `<<`, `>>`, `>>>`, `<<=`, `>>=`) do not count as type brackets, and calls and `new` expressions (multi-argument generic ones included) stay allowed.

Unmatched or unclosed brackets are a `SyntaxError` in validated annotations (`let`/`const`/`var`, parameters, return types, class fields and `catch`), in `as` and `satisfies` assertions, in type parameter and heritage type argument lists of classes, functions, methods and generic arrow functions, in type alias type parameter lists, in `interface` and `declare` headers and their unclosed `{ ... }` bodies, in `class ... implements` clauses, and in `function` declarations skipped under `--warning-unsupported-features`, which are read as `--compat-function` reads them (`function foo(h: [) {}` fails on the unbalanced bracket, and an unclosed body is `Expected "}" after function body`). A `type` alias's type after its `=`, a bodyless `declare` declaration (`declare let`/`const`/`var`/`function`) and an `interface` body or an ambient class's body are read by the type grammar, which refuses a stray closer in them ([Declarations Erased Whole](#declarations-erased-whole)).

A semicolon is also a `SyntaxError` unless the innermost bracket around it is an object type's `{ ... }` (so `{ a: [number; string] }` is refused), in validated annotations, `as` and `satisfies` assertions, generic arrow and type alias type parameter lists, and `class ... implements` type arguments. A function expression's return type in such an expression ends where a complete type does: `void` there is the type, not the operator waiting for an operand, and `keyof`, `unique` and `readonly` wait for theirs unless they follow `typeof`, so in `(x = function (): void {}) => void` and `(x = function (): keyof { k: 1 } {}) => void` the last `{` opens the function's body. Expressions in computed keys and parameter/destructuring defaults, such as `for (;;)` inside a function body, are skipped before that rule runs, and the type grammar steps over them too. It refuses a semicolon in the expression outside a function's or a class's body and outside an object type (in an asserted type, type arguments, or a parameter's or a return type), which would end the statement and erase the next one: `(x = 1; n++) => void` is `Expected "," after a default, found ";"`, `{ [k; n++]: string }` is `Expected "]" after a computed property name, found ";"` and `(x = (1; n++)) => void` is `Unexpected ";" in an expression inside a type`, while `(x = () => { a(); b(); }) => void` is a type.

The expression is erased with the type and never runs, `(x = n++) => void` included; TypeScript's checker reports a default in a function type and a computed key that is not a constant (TS2371, TS1170). Inside validated annotations, `as` and `satisfies` assertions, generic arrow and type alias type parameter lists, and `class ... implements` type arguments, the expression scan also rejects adjacent operands or statement keywords (`[a b]`, `[a if]`, `(x = a b)`), unparenthesized arrows after a binary or unary operator with or without a return type (`a + (x) => x`, `a < (y: number): number => y`, `!(y) => y`), assignments directly after an unparenthesized `as` or `satisfies` type (`a as number /= b`, `a satisfies number = b`), and a top-level `:` outside a conditional or an arrow return type (`[a + 1 : b]`, `[a as number : b]`); other malformed expressions with missing operands (such as `a +`, `* a`, `a + * b` or `() + 1`) or syntax errors nested inside parenthesized, bracketed or braced subexpressions are skipped without error.

Call-site and `new`-site type argument lists (`id<...>(x)`, `new Box<...>()`) use their own reader; of the expressions, it takes the computed key of a destructured parameter, with this scan and the same rule for a semicolon. Index signatures (`[k: string]`), mapped type keys (`[K in T]`), tuples (`[A, B]`), indexed access (`T[K]`), array suffixes (`T[]`), type parameter defaults (`<T = D>`), and type alias `=` remain type syntax, read by the type grammar.

TypeScript rejects the same forms when they are on the line of the type. Where a line break comes first, TypeScript ends the statement at the break. GocciaScript does that with [ASI](#automatic-semicolon-insertion-and-type-syntax); without it the statement has no end, and what follows the type is this `SyntaxError`. So without ASI an overload signature needs its semicolon: `function area(shape: Circle): number` with the next `function area` on the line below is `Unexpected "function" after the type "number"`, and a block on the line after a type, `let a: Foo` and then `{ x++; }`, is `Unexpected "{" after the type "Foo"`. With ASI the block runs. A class field's type takes no `(` on the next line under ASI either: `p: Foo` and then `(n = 5);` would declare a method signature of the same name whose default is erased, so it is `Unexpected "(" after the type "Foo"`, as TypeScript reports it.

An asserted type is held to the checks an annotation's type is: `1 as string number` is a `SyntaxError`, as `let n: string number` is. The members of an object type may be separated by line breaks instead of `;` or `,`, and `get` and `set` accessors are members too.

## Declarations Erased Whole

A type alias, an interface, a `declare` declaration and a type-only import are erased whole, and so are the type parameters of a function, an arrow, a class and a method, and the type arguments of a class's `extends`. Each of them is read by the same type grammar as an annotation, so code inside one or after it on its line is a `SyntaxError` at its first token, not erased with the declaration ([ADR 0356](adr/0356-a-skipped-type-declaration-is-read-by-the-type-grammar.md)):

```typescript
type Size = number count();             // SyntaxError: Unexpected "count" after the type "number"
interface Box { size: number run() }    // SyntaxError: Unexpected "run" after the type "number"
class Pick { first<T = f()>() {} }      // SyntaxError: Unexpected "(" after the type "f"
class List extends Base<f()> {}         // SyntaxError: Unexpected "(" after the type "f"
import type { Shape } from "./shape.js" draw(); // SyntaxError: Expected ";" after import declaration
```

A declaration of this kind ends where TypeScript ends it. Without ASI it needs its `;`, as an annotation does, and the code on the next line is the `SyntaxError` at its first token: `type Size = number` and then `run();` is `Unexpected "run" after the type "number"`. Under ASI it ends at the line break and the next line runs.

A type-only import is read as a value import is, from `import type` on, with its attributes (`with` or, as TypeScript also takes, `assert`). It binds and loads nothing, so `import type "./shape.js"`, which names nothing, is a `SyntaxError`, as in TypeScript. `import type A = require("m")` and `import type A = N.B` are TypeScript's import aliases and are erased the same way. `import type from "./x.js"` and `import type, { y } from "./x.js"` stay value imports of a default binding named `type`.

Nothing in an ambient declaration runs, so it holds only what runs no code, mostly as TypeScript's checker requires; where the two differ, each item says so:

- An initializer of `declare const`, `let` or `var`, or of an ambient class's property, is a string, a template literal with no substitution, a number or a bigint with or without `-`, `true`, `false`, or an enum member (`E.A`, `E["A"]`). Anything else is refused at its first token: `declare const a = f()` is `Unexpected "f" in an ambient initializer`, and `declare const a = x as number` is `Unexpected "x" in an ambient initializer` (TS1254). TypeScript's checker takes such a value only on `declare const` and on a `readonly` property and refuses any initializer elsewhere (TS1039); here it is taken on each, as nothing in it runs.
- An ambient function, method or accessor has no body: `declare function f(): void { run() }` is `An ambient declaration has no body, found "{"` (TS1183). A `{` that starts the line after the signature is its body too, under ASI as well, as in TypeScript; after the signature's `;` it is a block.
- An ambient class's static block is empty, `static {}`: a statement in one is `Unexpected "f" in an ambient class` (TS1036). A decorator in an ambient class, which TypeScript takes, is code that would never run and is refused too: `Unexpected "@" in an ambient class`.
- After a `*`, an ambient class member is a method signature, as TypeScript's parser reads it: `*m(): Iterator<number>` and `*m?(): any` are taken, and `declare class C { *m: number }` is `Expected "(" after a generator method's name, found ":"`.
- A default in the binding pattern of `declare const`, `let` or `var` is a value an initializer may be, `declare const { a = 1 }: T`. TypeScript takes any expression there; `declare const { a = f() }: T` would never call `f` and is `Unexpected "f" in an ambient initializer`.
- An ambient enum member may be named by a string in brackets, `declare enum E { ["x"] = 1 }`, as in TypeScript; any other computed name is `Expected enum member name` (TS1164).
- An ambient enum member's value is a constant: a number, a string, a template whose substitutions are constants, another member, and the unary `+`, `-`, `~` and arithmetic and bitwise operators between them. `declare enum E { A = f() }` is `An ambient enum member's value must be a constant` (TS1066). In an ambient enum that is not `const`, a member with no value may follow one whose value is a string, `declare enum E { A = "x", B }`, as TypeScript takes it.

Two places in a type hold an expression: a computed property name and a parameter's default. In a type alias's type, an interface, a type parameter list and a type argument list they stay expressions, read by the token-level check and erased with the declaration, as in an annotation ([ADR 0344](adr/0344-a-committed-type-is-read-by-the-type-grammar.md)): `interface I { [a < b]: number; m(x = n++): void }` runs nothing, and `interface I { [f() k]: number }` is `Unexpected "k" in expression`. An ambient declaration runs nothing, so there the grammar takes what TypeScript's checker takes, but for one form named below:

- A parameter's default in an ambient function or method, `declare function f(a = 1): void`, is `A parameter of an ambient declaration takes no default` (TS2371).
- A computed property name in an ambient class is a string, a number with or without `-`, a template literal with no substitution, or a name and its members: `[Symbol.iterator]`, `[Keys.first]` (TS1166). A name is any word that is not a reserved word, `[from]` and `[static]` included, as is an initializer's enum, `from.A`. A member named by a string in brackets, `[Keys["first"]]`, which TypeScript's checker refuses (TS1166), is taken as well. `declare class C { [f()]: number }` is `Unexpected "(" in a computed property name`.

A binding name in type syntax is held to the rule a binding outside a type is, as TypeScript's parser holds it: a parameter's name, a tuple element's label, a type parameter's name, an `infer` name, a mapped type's key, a type predicate's target after `asserts` or before `is`, a name in a binding pattern, and the name of an ambient variable. `debugger`, which lexes as a name, names nothing there and is `Unexpected reserved word "debugger"`, and a reserved word written with a Unicode escape is `Keyword must not contain escaped characters`, each at the word, in an annotation and in a declaration erased whole alike; in the type arguments of a call, of `new` or of a value such a name makes the list no list, and the comparison it then is refuses the word with the same message: `let f: (debugger: number) => void`, `type A<\u0062reak> = 1` and `declare const { debugger }: T` are refused ([#3640](https://github.com/frostney/GocciaScript/issues/3640)). The other reserved words lex as tokens of their own, which no binding takes. Four places take a reserved word however it is written, as TypeScript's scanner reads an escaped keyword as the keyword: a tuple element's label is any word that starts a type (`[new: string]`, `[\u0074rue: string]`), a rest element's label after `...` and a mapped type's key after a `+` or `-` are any word at all (`[...debugger: string[]]`, `{ -readonly [\u0062reak in K]: T }`), and a parameter list in parentheses takes `this` (`(\u0074his: Window) => void`), in an annotation and in an expression's type arguments alike (`f<[...debugger: 1[]]>(1)`, `f<{ -readonly [debugger in K]: 1 }>(1)`). `as`, `from`, `let`, `static` and the other words reserved only in context stay names, escaped too. A reserved word names no index signature's parameter and no mapped type's key, so `{ [true: string]: number }`, `{ [new?: string]: number }` and `{ [new in K]: 1 }` are computed names, refused with the message the parser gives for the same computed name in an object literal: `Expected "]" after computed property name` and `Expected expression`. For `function` it is the message the parser gives where it reads function expressions (`--compat-function`), `Expected "(" before function parameters`, and a `super` before `in`, which an object literal reads as an operand, is `'super' keyword unexpected here`. A computed name that starts with a reserved word that starts no expression, `{ [break: string]: T }`, is `Expected expression`, as `{ [break]: 1 }` is.

A namespace's and a module's body inside `declare` is only stepped over.

## Automatic Semicolon Insertion and Type Syntax

Type-level declarations (`type`, `import type`, `declare type`, and `export type` before an alias's name) are erased whole under ASI, even when they span lines: a union `|` or intersection `&` leading the next line, a break right before or right after an alias's `=`, a break after a `>=`, `>>=` or `>>>=` whose `=` is the alias's own (it closes the type parameter list) or a type parameter's default (a `<` of the alias is still open after it), a break before a function type's `=>`, and a conditional type broken around `?` and `:` all stay part of the declaration. A type argument list wrapped across lines is fine too, because its breaks fall after a `<` or `,` or before a `>`. An alias's head is read part by part, as TypeScript reads it, so no line break in it ends the alias: after the name comes its type parameter list where it has one, from a `<` on the name's line or a later one, read as a class's list is to the `>` that closes it, whatever token starts a line inside it, and then the alias's `=`, which may start a line too. The list is held to type syntax, so a slip that leaves it open is reported where the list goes wrong, not taken with the statements after it up to a later `>`: `type T<A` followed by `const limit = 3` and `let big = 5 >= limit` on the next two lines is `Unexpected "const" after the type "A"` at `const`. `type Box<T>` followed by `= T[]` on the next line is one alias, and so are `type Box<T` followed by `= string> = T[]`, `type Box<T = Array<number>` followed by `>= T[]`, and `type Box` followed by `<T> = T[]`, each after `export` or `declare` as well. In a file where JSX is recognized, a `<` that starts the line after the name opens the list too, as it does after the name of an interface or a class (see [Angle Brackets and JSX](#angle-brackets-and-jsx)). An `=` that starts a line after a complete type continues nothing and is a `SyntaxError`. So is a `>=` after a complete type, as in `type T = Array<number>=`, which TypeScript refuses too; one whose `=` starts a type parameter's default, `<T extends Array<number>= number[]>() => T`, is read as a `>` and an `=`.

Under ASI, `type` and `interface` at the start of a statement, and `interface` after `export`, begin a declaration only when the declaration's name is on the keyword's line, as in TypeScript. Before a line break the word is an identifier and its statement ends there: `interface` and then `I = 7` on the next line are two statements, a read of a variable named `interface` and an assignment. In strict code `interface` is a reserved word, so that line is the `SyntaxError` that `interface;` is; in non-strict code, and for `type` in any code, the variable is read, which is a `ReferenceError` when it is not declared. A comment that holds a line break counts as one. `export interface` with its name on the next line is a `SyntaxError`, since an identifier cannot follow `export`. After the name a declaration continues across lines as before: an interface's `extends` clause or its `{` may start on the next line. Without ASI the name may be on a later line, so a variable named `type` alone on its line names an alias with the word that starts the next line: `type` and then `console.log(type);` is `Expected "=" after type alias name` at the `.` after `console`, where the alias's `=` belongs, though TypeScript accepts it. With a `;` after `type` the variable is read.

After `export default`, `interface` begins a declaration wherever its name is, on the keyword's line or a later one, with or without ASI, as in TypeScript: `interface` is a reserved word in a module, so it is never the expression the statement exports. From its name on it is read as after `export interface`, so `export default interface Shape;` is the same `SyntaxError` at the `;`. With no name the line is the `SyntaxError` for the reserved word `interface`, at that word, and the code after it is not erased.

The words after `declare` and `export` follow the same rule. After `declare`, `type`, `interface`, `module` and `namespace` begin a declaration only before its name, and `abstract` only before `class`; after `export`, `type` begins one only before a name, a `{` or a `*`. Under ASI the name, or the `class`, has to be on the keyword's line. Where one of these words does not begin a declaration, `declare` is an identifier with a second word on its line and `export` has nothing to export, so `declare type` and then `T = 7` on the next line under ASI, and `declare interface;`, `declare module;` or `export type;` with or without it, are each a `SyntaxError` and the code after them is not erased. The `{` or the `*` after `export type` need not be on the keyword's line: a type-only export goes on across a line break wherever the value export it looks like does, so `export type` and then `{ A }` or `* from "./shapes.js"` on the next line is one type-only export, as in TypeScript, and so is a list with its `from` clause on the next line. Its import attributes may start on the line after the module path as a value export's may, where TypeScript reads a `with` statement. Without ASI it needs its `;` as a value export does: a statement on the line after `export type { A }` is `Expected ";" after export declaration`. In strict code the error for `declare interface;` names the reserved word, as the one for `interface;` does. `implements`, `package`, `private`, `protected` and `public` get that message too where one follows an expression on its line (`x package;`), and so does `static` written with a Unicode escape; `let`, `yield` and `static` written out are reported there as a missing `;`.

`global` after `declare` on its line begins a declaration and has no name. Its body is the `{ … }` after it, on its line or a later one, with or without ASI. With no body the declaration ends where a statement ends: at a `;`, at the `}` that closes the enclosing block, at the end of the source, or under ASI at a line break, so `declare global` and then `x = 1` on the next line are an empty declaration and an assignment, as in TypeScript. Any other token after `global` is a `SyntaxError` at that token, on its line with or without ASI and on a later line without it, and the code after it is not erased: `declare global x = 1;` is one. TypeScript takes `declare global` for a declaration only before a `{`, `export` or an identifier that is not a keyword, and `as`, `of`, `type` and `let` count as keywords there. Before a `;`, a closing `}`, the end of the source or a next line that starts with anything else, it reads the two words as expressions, where GocciaScript erases them. On the keyword's line TypeScript also reads `declare global = 1;`, `declare global(y)`, `declare global .foo` and `declare global<T> {}` as expressions, with no syntax error, and GocciaScript refuses each at the token after `global`, as it refuses `declare interface;`: the line is then two words that JavaScript does not accept together. TypeScript joins a next line that starts with `(`, `[`, `.`, a template or `=` onto `global`; GocciaScript ends the declaration at the line break under ASI, so `(`, `[` and a template begin a statement of their own and `.` and `=` are a `SyntaxError` at that line, and without ASI each of the five is a `SyntaxError` at that line's first token.

Besides an ordinary identifier, `as`, `from`, `let` and `static` can name a declaration, in each of these positions alike: `type from = string`, `interface as {}`, `export interface from {}` and `declare type let = string` are declarations. Where `type` or `interface` starts a statement, and after `export interface` or `export default interface`, one of these four words is the name only when the declaration goes on after it: with `=` after an alias's name and with `{` or `extends` after an interface's, in each case after the name's type parameters when it has them (`type as<T> = T[]`). Otherwise the line is read as it is without a declaration: `type as string;` asserts the type of a variable named `type`, a `ReferenceError` when there is none, `type as <T>(a: T) => T` asserts a generic function type, and `interface as number;` is the `SyntaxError` that `interface;` is. A declared name is not checked against the words strict code reserves, so `type let = string` is erased in strict code too, where TypeScript reports the name unless the declaration is ambient. `enum` and `class` name none, so `type enum = string` is a `SyntaxError`. Nor do `debugger` and a reserved word written with a Unicode escape, in any of the forms, as after `declare enum`: `interface debugger {}` is `Unexpected reserved word "debugger"` and `type \u0069f = number` is `Keyword must not contain escaped characters`, each at the name, with or without ASI. An escape that spells no reserved word is a name (`interface \u0044 {}`) ([ADR 0298](adr/0298-a-declaration-head-checks-its-name-and-ends-its-type-arguments.md)). Without ASI, these four words name a declaration from a later line only after `declare` or `export`. After a `type` or `interface` that starts a statement each of them begins a statement of its own, so `type` and then `let v = 2` on the next line are a read of `type` and a declaration of `v`.

`enum`, `class` and `function` are reserved words, so each begins a declaration wherever it follows `declare` on its line, and so do `const enum`, `abstract class` and a generator's `function*`. Such a declaration has a name, an identifier or one of the same four words, which may be on the keyword's line or a later one, with or without ASI: `declare enum` and then `Color { Red }` on the next line is one ambient enum, as in TypeScript. Any other token where the name belongs is a `SyntaxError` at that token, worded as a plain `enum`, `class` or `function` declaration without a name is: `Expected enum name`, `Expected class name` and `Expected function name` (a plain `function` declaration says so only with `--compat-function`, and is refused outright without it). So `declare enum;`, `declare function (a: number): void;` and `declare class` before a `{` erase nothing after them. A reserved word is no name, `debugger` and one written with a Unicode escape (`declare enum \u0063lass {}`) included. A class needs its name as an enum and a function do, although TypeScript's parser takes `declare class {}` and reports the missing name only when it checks the program. `implements` before an identifier or a keyword begins the clause of such a class and is no name either (`declare class implements Shape {}`); before anything else it is the name, as in `declare class implements {}`. `declare const;`, `declare let;` and `declare var;`, each ended by its `;`, declare nothing and hide nothing, so they are skipped: TypeScript's parser takes them too, and its checker reports them (TS1123). That holds for those spellings only: a `const`, `let` or `var` followed by a `{` is not checked, and the block is skipped with it. A nameless enum, class or function is refused instead because what follows it may be a block of code that the skip would erase as its body; TypeScript's checker reports `declare class {}` as well (TS1211), and its parser already refuses `declare enum;` and `declare function;`.

After its name an ambient enum, a namespace and a module named by an identifier take their `{ … }` body, and an ambient class takes it after its head: its name, type parameters, an `extends` expression and an `implements` list, which is read as an interface's `extends` list is. The body may start on a later line. Any other token where it belongs is a `SyntaxError` at that token, with or without ASI, so `declare class Shape`, `declare enum Color` or `declare namespace Shapes` before a statement on the next line erases nothing: `Expected "{" before class body`, `Expected "," or "{" after implemented interface`, `Expected "{" after enum name` and `Expected "{" after namespace name` or `module name`, as in TypeScript. Each part of a dotted name after a `.` may be a reserved word (`declare namespace Shapes.default {}`). The first part is a name as an ambient enum's is, so `declare namespace debugger {}` and `declare module \u0063lass {}` are refused at it, and only a module is named by a string: `declare namespace "shapes" {}` is `Expected namespace name` at the string ([ADR 0298](adr/0298-a-declaration-head-checks-its-name-and-ends-its-type-arguments.md)). A module named by a string has its body or ends where a statement ends, as `declare global` does: `declare module "shapes" run();` is `Expected "{" or ";" after module name`. An ambient class's `extends` expression ends where an expression would, so `declare class Shape extends Base.` before a block on the next line is `Expected property name after "."`, as it is for any class. Its type arguments end it unless a call's `(` or a template follows them, as for any class, so `declare class Shape extends Base<T>.Inner {}` is `Expected "{" before class body` at the `.`, and so is an optional call there (`Base<T>?.()`), which TypeScript's parser reads. A `,` after the `extends` expression is refused, as it is for any class, though TypeScript's parser reads it and leaves it to its checker. A declaration inside the body of a `declare namespace` or `declare module` is skipped with that body and not read this way ([ADR 0294](adr/0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md)).

A type query keeps its operand across a line break the same way an operator does, so `let value: typeof` followed by `source` on the next line reads as one annotation. The line-break rule shares the completeness rule of [Code After a Complete Type](#code-after-a-complete-type): a line break ends a type wherever that rule treats the last token as complete, and continues onto the next line before the first token of a type or wherever that rule expects an operand across the break. This applies in annotations, asserted types, skipped type declarations, type positions of skipped `declare let`/`const`/`var`/`function` declarations (rather than their binding names), while a statement skipped with a warning under `--warning-unsupported-features` is read as code that runs is. Outside type positions in the initializer of a skipped `declare` declaration, a line break continues only after an operator expecting an operand, across a member `.`, or (inside an initializer or expression) before `.`, `?.`, `(`, `[`, a template literal, `/`, or a binary, assignment, or conditional operator.

The `.` of a qualified name continues it from either side of a line break, in an annotation, an asserted type and a type declaration alike: `let value: typeof shapes` followed by `.unit = 2` on the next line is one annotation, as in TypeScript. A `.` that leads a line continues a name, a keyword or the `)` of an import type (`import("shapes")`). After any other closing bracket or the `>` of a type argument list, after any other literal type (a string, a number, a bigint or a template literal), and after `true`, `false`, `null`, `void` or `this` standing as a type, it continues nothing and the line is a `SyntaxError`; after `typeof` or another `.` those five words are names, so `typeof this` followed by `.unit` is one type. A `.` that ends a line names the next line's first word, unless that line starts with something other than a word or a second word follows the first on it: after `let value: typeof shapes.`, a line `let unit = 2` is a declaration of its own. TypeScript ends the type there too and reports the missing name; GocciaScript erases the unfinished name without an error. What follows a continued name is checked exactly as it is on one line: in an annotation or an asserted type, a call after it is the `SyntaxError` described in [Code After a Complete Type](#code-after-a-complete-type), and a skipped declaration is not checked, so `type Unit = shapes` followed by `.unit(start())` is erased whole and `start` never runs.

A line break ends a complete type before `extends` too, as TypeScript starts no conditional type after a line break, so under ASI a class member named `extends` on the line after `p: number` is a member of its own. Without ASI such an `extends` in an annotation or an asserted type is a `SyntaxError`, as in TypeScript. A line break ends a complete type before `as`, `in`, `instanceof`, `satisfies` or `is` as well, none of which continues a type in TypeScript on the next line, except `is` after `asserts x`: `x: number` followed by `as() {}` is a field and a method named `as` under ASI, and a `SyntaxError` at `as` without it. An `extends` on the next line still takes the constraint of a type parameter, `type Pick<T` followed by `extends string> = T`, or of an `infer` name. A type that is not complete takes its next line: `let v: <T>` followed by `(x: T) => T`, and `let w: -` followed by `1`. A conditional type left without its `?` or its `:` where an annotation ends (`x: number extends {} }`) is a `SyntaxError`.

A line break ends a complete type before a `(`, so a parenthesized statement on the line after an annotation or an asserted type is a statement of its own: `let count: number` followed by `(() => start())();` declares `count` and calls the function. Without ASI that source is the `SyntaxError` described in [Code After a Complete Type](#code-after-a-complete-type).

A line break ends a complete type before a `[` too, as in TypeScript, which reads `T[]` and `T[K]` only on one line: in a class body `x: string` followed by `[key] = 1` on the next line is two fields. Without ASI, and with it inside an annotation's brackets (`let x: Array<string` followed by `[]>`), the `[` is `Unexpected "[" after the type "string"`.

This only applies when ASI is enabled; see [Language](language.md#automatic-semicolon-insertion) for the opt-in flag and the general rules.

`as` and `satisfies` have a line rule too, with or without ASI: see [Language](language.md#automatic-semicolon-insertion).

Both `!` forms are restricted productions: the `!` must appear on the same line as the binding or field name (definite assignment) or its operand (non-null assertion). A `!` at the start of the next line begins a new expression statement, so ASI code such as `let x` followed by `!fn()` keeps its usual meaning. `!=` and `!==` lex as single tokens and are never assertions. A non-null `!` straight after a postfix `++` or `--` is a `SyntaxError`, as it is in TypeScript (TS1005), since nothing continues an update expression; wrap the update in parentheses: `(n++)! / 2`.

## Class Members

A class member's modifiers are read as TypeScript 5.9.3's parser reads them (`parseModifiers` and `nextTokenCanFollowModifier`). TypeScript's erased modifiers (`public`, `protected`, `private`, `readonly`, `override`, `abstract` and `declare`) and `static` come in any order, followed by at most one of `accessor` and `async`, then `*`, or by `get` or `set`, then the member's name. TypeScript's checker reports an order other than its own (an accessibility modifier, `static`, `override`, `readonly`) and a modifier written twice, but its output is the same for each, so they are taken: `private static readonly x = 1` and `readonly static private x = 1` both define a static `x`. `async`, `accessor`, `*`, `get` and `set` stay next to the name, as in JavaScript: `async static m() {}` is a `SyntaxError`, as TypeScript's output for it is. In a TypeScript file, `static` after `accessor`, on its line or the next, and `get` or `set` after it are a `SyntaxError` too, as TypeScript's checker refuses them (TS1029, TS1275); TypeScript's parser reads them as a modifier and an accessor's keyword, where a JavaScript file reads the word as the field's name.

A word that can be a modifier is the member's own name where what follows can only follow a name: `(`, `<`, `=`, `;`, `:`, `?`, `!` or `}` (`readonly = 1`, `declare() {}`, `static<T>() {}`, `async<T>(x: T) {}`). An optional field or method takes a `?` after its name (`x?: number`, `m?() {}`, and `get?(): number` for a method named `get`); a getter or setter takes none, so `get x?() {}` and `set x?(v) {}` are a `SyntaxError` at the `?`, as in TypeScript and JavaScript. A second `static` is a name too (`public static static = 1`). `async`, `accessor` and TypeScript's modifiers are also the name before a line break, as TypeScript reads them only on the line of what follows: under ASI the member ends there (`public` on its own line is a field named `public`), and without ASI that is a missing `;`. `static`, `get` and `set` reach across a line break, except before a decorator under ASI, which starts the next member: `get` alone on a line before `@dec x = 1` is a field named `get`. A `<` on the line after a member's name continues it as a generic method, with or without ASI. In a TypeScript file a field's type ends at the `}` that closes the class body, as at `;` and `=`; a `}` that closes something in the type belongs to it (`class Point { x: number; y: { z: number } }`). In a JavaScript file, eval code included, a type right before that `}` is a `SyntaxError` (`Unexpected "}" in type syntax`), as test262 requires of a script (`class X { x: 1 }`), so a typed field there ends with its `;`. `static` or a decorator right after a complete type, on its line or, without ASI, on the next, is a `SyntaxError` for the missing `;` before the next member, and so is a `(` or a `<` on the line after a field's type under ASI: `x: number` followed by `<T>(a: T) {}` is no method, as in TypeScript.

A `declare` field (`declare x: number;`, `declare static y?: string`) defines nothing, on an instance or on the class, as TypeScript emits nothing for it; it can narrow an inherited property's type without replacing its value. What TypeScript's output would drop is a `SyntaxError` instead: an initializer (TS1039, and on a `declare readonly` field too, which TypeScript's checker allows a literal one and its output drops), a decorator (TS1206), and a computed name other than a literal, a template with no substitution, a negated literal or a dotted name such as `[Symbol.iterator]`, since the name is never evaluated (TS1166). `declare` on an `accessor` field or a private name is a `SyntaxError`, as in TypeScript's checker (TS1243, TS18019), and so is `declare` on a method or an accessor (TS1031, TS1183), though TypeScript's output keeps the member: the `declare` says it has no run-time presence and its body says it has one. Its name keeps a field's early errors: `declare constructor: Function` is a `SyntaxError`, as `constructor = 1` is.

An index signature in a class body, `[key: string]: number` or `static [key: string]: number`, is erased with the class's types, in every extension, as TypeScript erases it ([#3644](https://github.com/frostney/GocciaScript/issues/3644)): it defines nothing on an instance or on the class, and nothing in it is evaluated. A member is an index signature where TypeScript's parser reads one (`isUnambiguouslyIndexSignature`): after the member's modifiers, a `[` and then a `]`, a `...`, a modifier and a name (`[readonly k: string]`), but not an `async` arrow function (`[async x => x]`, a computed name in JavaScript), or a name with a `:` after it or a `?` and then a `:`, a `,` or the `]`. Any modifier TypeScript's parser reads before a member may come first, `export`, `const`, `in` and `out` among them. As in TypeScript, a second `static` is the member's name, not a modifier, so `static static` then `[k: string]: number` on the next line under ASI is a static field named `static` and then a signature; and a run of more than 15 modifiers, which repeats one (TS1030), starts no signature; its checker refuses all but `static` and `readonly` (TS1071), and its output is the same, so they are taken. The signature's parameters and type are read by the type grammar, so a reserved word names no parameter ([Declarations Erased Whole](#declarations-erased-whole)), and it ends as a field does: at a `;` or a `,`, at the class body's `}` in a TypeScript file, or at a line break under ASI; in a JavaScript file a type right before that `}` is the `SyntaxError` a field's is, so the signature ends with its `;`. A decorator before one is `Decorators are not valid here`, since its code would never run (TS1206). Anything else in brackets at a member's start is a computed name, evaluated once, in order, as before: `[k]: number = 1`, `[a ? b : c]: number`, `[k]() {}` and `[k as string]: T` are members. TypeScript also reads `[a, b]: T` as an index signature with two parameters, which its checker refuses (TS1096); here it is a computed name, and a `SyntaxError`, since a computed name holds no comma expression. `--strict-types` checks nothing for an index signature, so a property it describes is not checked when it is written, and in `goccia:ast` it is no member of the class ([goccia:ast](built-ins-ast.md#the-statement-view)).

A field's definite assignment assertion (`x!: number`) is erased with its type, and the field is defined as without it. The rules are TypeScript's (`checkGrammarProperty`), as for a variable: the `!` is on the name's line, after no `?`, and needs a type (TS1264); a field with it takes no initializer (TS1263) and is not static, abstract or `declare` (TS1255). Each of these is a `SyntaxError`, as for a variable, though TypeScript's output would have the field without the `!`, or no field for an abstract or `declare` one. The same holds for `async` before one of TypeScript's modifiers (TS1029, `async public m() {}`): `async` stays next to the name. The other way round, an abstract field with an initializer keeps it (TS1267), though TypeScript's output drops the field, as an abstract member with a body or an initializer always has here. [ADR 0354](adr/0354-class-member-modifiers-are-read-where-typescripts-parser-reads-them.md) records which checker errors are taken.

## Namespaces

A `namespace` is not a type: TypeScript compiles it to code, and GocciaScript runs that code, with the JIT on and off ([ADR 0305](adr/0305-typescript-namespaces-run-as-tsc-emits-them.md)). The namespace's name binds an object, and its body runs once, as a function called at once with `this` undefined. An exported declaration in the body (`export const`, `export let`, `export function`, `export class`, `export enum`, `export namespace`, a destructuring one too) sets the object's property when it runs; anything else stays local to the body. In the body, and in every function in it, a name the namespace exports reads and writes the property, so a change made through the object is seen inside and the other way round. A name with dots nests one namespace per part.

```typescript
namespace Shapes {
  export let count = 0;
  const unit = 1;                       // local to the body
  export const add = () => { count += unit; return count; };
  export namespace Square {
    export const sides = 4;
  }
}

Shapes.add();                           // 1
Shapes.count = 10;
Shapes.add();                           // 11: the body reads the property
Shapes.Square.sides;                    // 4

namespace Geometry.Units { export const cm = 0.01; }
Geometry.Units.cm;                      // 0.01
```

The name is a lexical binding of the block the namespace is in, as `let`'s is, so it needs no `--compat-var`, and reading it before the declaration is a `ReferenceError`. A second `namespace` of the same name in the same statement list adds to the same object, and so does a namespace after a function or class of its name; every namespace of a name exports what all of them export, so a name exported by one block reads the property in another. A `let`, `const` or `var` of the name, or a class or function after the namespace, is `Identifier 'N' has already been declared`. A namespace cannot add to an enum, nor a later block of a namespace to an enum an earlier block exports, as an enum is frozen when its declaration ends (tsc allows both; [ADR 0305](adr/0305-typescript-namespaces-run-as-tsc-emits-them.md) records it as awaiting the owner's decision): after an enum of its name it is `Namespace 'E' cannot add to the enum of its name: an enum is frozen when its declaration ends`. A namespace that holds only types, interfaces and namespaces of types runs nothing and binds nothing, so it may share any name.

`export namespace N {}` exports the namespace from a module. A namespace may stand in any statement list, including a block or a function body, where TypeScript reports TS1235; as the body of an `if`, an `else` or a loop, a namespace that runs is `Lexical declaration cannot appear in a single-statement context`, as a class there is. What TypeScript refuses in a body is a `SyntaxError` before any code runs: `this`, `arguments`, `new.target` and `return` at the body's level, and an export list, `export default`, a re-export, `export =` or an `import`. Through its bare name in the body, an exported `const` is read-only but in its own declaration's binding: assigning it, even from its declaration's initializer, throws a `TypeError`, where TypeScript reports TS2588 and still writes the property; the property stays writable from outside. An exported `declare let`, `declare const` or `declare var` exports its names with no value. `declare namespace` and `declare module` have no body to run and are erased ([ADR 0294](adr/0294-an-ambient-class-enum-namespace-or-module-is-read-up-to-its-body.md)).

## Not Supported

- Parameter properties in constructors (`constructor(public x: number)`).
- Angle-bracket type assertions (`<string>value`) — use `value as string` instead.
