/*---
description: An interface declaration is read from its name to its body, through its type parameters and its extends list
features: [types-as-comments]
---*/

// An interface is its name, type parameters if it has them, an `extends` list
// if it has one, and its `{ ... }` body. Each test declares one and then runs
// a statement and a block after it: were the body looked for in the wrong
// place, the statement or the block would be skipped with the declaration.
// The forms that are refused, such as `interface Shape` with no body, are in
// scripts/test-cli-parser.ts, since a test file cannot hold one.

interface Base { id: number }
interface Pair<T = unknown, U = unknown> { first: T; second: U }

// Types whose names are reserved words can only be reached through a
// namespace, which exports them under those names.
declare namespace words {
  interface Marked<T = unknown> { marked: true }
  export { Marked as class, Marked as default, Marked as new, Marked as typeof, Marked as in, Marked as debugger };
  export namespace inner {
    interface Deep<T = unknown> { deep: true }
    export { Deep as delete, Deep as void, Deep as null, Deep as this, Deep as extends };
  }
}

// `export` is only valid at module scope, so the exported and the ambient
// forms are declared here rather than inside their tests. Each form counts the
// statements that ran after its declarations.
let afterExported = 0;
let afterAmbient = 0;
let afterExportedAmbient = 0;
let afterAmbientWords = 0;

export interface ExportedShape extends Base { area(): number }
afterExported += 1;

export interface ExportedPair<T> extends Pair<T, { id: string }>, Base
{
  third: T;
}
afterExported += 1;

declare interface AmbientShape extends Base { area(): number }
afterAmbient += 1;

declare interface AmbientPair<T>
  extends Pair<T, Pair<T, Pair<T>>>
{
  third: T;
}
afterAmbient += 1;

export declare interface ExportedAmbientShape<T = {}> extends Base, words.class { area(): T }
afterExportedAmbient += 1;

// In an ambient declaration TypeScript takes `let` and `static` as names, so
// each can be declared and extended.
declare interface let { a: 1 }
declare interface static { b: 2 }
declare interface as { c: 3 }
declare interface from { d: 4 }
declare interface AmbientWords extends let, static, as, from {}
afterAmbientWords += 1;

// An interface in the block of a `declare namespace`, a `declare module` or
// a `declare global` is skipped with that block and not read part by part,
// so one with no body there erases nothing after the block.
let afterAmbientBlocks = 0;
declare namespace unread {
  interface Unfinished extends Base
}
afterAmbientBlocks += 1;
declare module "unread" {
  interface Unfinished
}
afterAmbientBlocks += 1;
declare global {
  interface Unfinished
}
afterAmbientBlocks += 1;

describe("the body of an interface", () => {
  test("follows the name on its line", () => {
    let ran = 0;
    interface Shape { area(): number }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may start on the line after the name", () => {
    let ran = 0;
    interface Shape
    {
      area(): number;
    }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may start after blank lines and comments", () => {
    let ran = 0;
    interface Shape // the body is further down

    /* and
       further */
    {
      area(): number;
    }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("ends at its closing brace, so a statement may follow on its line", () => {
    let ran = 0;
    interface Shape { box: { width: number; label: `{${string}}` }; mark: "}" } ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("is followed by the next declaration without a separator", () => {
    let ran = 0;
    interface Shape extends Base {} interface Circle extends Shape {} interface Dot extends Circle, Shape {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });
});

describe("the type parameters of an interface", () => {
  test("take a constraint, a default, or both", () => {
    let ran = 0;
    interface Constrained<T extends Base> { value: T }
    interface Defaulted<T = Base> { value: T }
    interface Both<T extends Base = Base, U = T> { value: T; other: U }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("take the variance modifiers in and out", () => {
    let ran = 0;
    interface Sink<in T> { take(value: T): void }
    interface Source<out T> { give(): T }
    interface Channel<in out T> { swap(value: T): T }
    interface Mixed<in T, out U, in out V> { run(value: T, state: V): U | V }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold an object type, which is not the body", () => {
    let ran = 0;
    interface Empty<T = {}> {}
    interface Shaped<T extends { id: number } = { id: number }> { value: T }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a function type whose result is an object type", () => {
    let ran = 0;
    interface Factory<T extends (id: number) => { id: number } = (id: number) => { id: number }> { make: T }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a template literal type with a brace in it", () => {
    let ran = 0;
    interface Keyed<T extends `{${string}}` = `{${"}"}}`> { key: T }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may end in a >> or a >>> that closes nested lists", () => {
    let ran = 0;
    interface Two<T extends Pair<Pair<number>>> { value: T }
    interface Three<T = Pair<Pair<Pair<number>>>> { value: T }
    interface NoSpace<T extends Pair<number>>{ value: T }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may start on the line after the name, and the body on the line after them", () => {
    let ran = 0;
    interface Shape
      <T>
    {
      value: T;
    }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });
});

describe("the extends list of an interface", () => {
  test("holds one name or several", () => {
    let ran = 0;
    interface One extends Base { a: 1 }
    interface Several extends Base, One, Pair { b: 2 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("holds qualified names", () => {
    let ran = 0;
    interface Shape extends words.class, words.inner.delete { a: 1 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("holds qualified names whose parts after the first are reserved words", () => {
    let ran = 0;
    interface Shape extends words.class, words.default, words.new, words.typeof, words.in { a: 1 }
    interface Deeper extends words.inner.delete, words.inner.void, words.inner.null, words.inner.this,
      words.inner.extends { b: 2 }
    interface Unkeyed extends words.debugger, words.\u0063lass { c: 3 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("gives a name type arguments", () => {
    let ran = 0;
    interface Shape<T> extends Pair<T>, Base { a: T }
    interface Numbered extends Base, Pair<number, string> { b: 2 }
    interface Qualified extends words.inner.delete<number>, words.class<Pair<number, string>[]> { c: 3 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold an object type in a type argument, which is not the body", () => {
    let ran = 0;
    interface Shape extends Pair<{ id: string }> {}
    interface Nested extends Pair<{ a: { b: { c: 1 } } }, {}> { d: { e: { f: 1 } } }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may end a type argument list in a >>, a >>> or four of them", () => {
    let ran = 0;
    interface Two extends Pair<Pair<number>> {}
    interface Three extends Pair<Pair<Pair<number>>> {}
    interface Four extends Pair<Pair<Pair<Pair<number>>>> {}
    interface NoSpace extends Pair<Pair<number>>{}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a template literal type with a brace in a type argument", () => {
    let ran = 0;
    interface Templated extends Pair<`{${string}}`, `}${"{"}`> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold an empty type argument list, which is not checked (#2828)", () => {
    let ran = 0;
    interface Empty extends Pair<> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a slash in a type argument", () => {
    let ran = 0;
    interface Slashed extends Pair<"a/b", "/"> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold function types in type arguments", () => {
    let ran = 0;
    interface Functions extends Pair<() => void, (id: number) => { id: number }> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a conditional type, whose extends does not start a second list", () => {
    let ran = 0;
    interface Conditional<T> extends Pair<T extends string ? { a: 1 } : { b: 2 }> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold indexed access types and tuple types in type arguments", () => {
    let ran = 0;
    interface Indexed extends Pair<keyof Base, Base["id"]> {}
    interface Tuples extends Pair<[1, 2], readonly string[]> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a constructor type and a type query in type arguments", () => {
    let ran = 0;
    interface Constructed extends Pair<new () => Base, typeof globalThis> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may hold a generic function type as the first type argument of a nested list", () => {
    let ran = 0;
    interface Holder extends Pair<Array<<T>(value: T) => T>> {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may start on the line after the name", () => {
    let ran = 0;
    interface Shape
      extends Base
    {
      a: 1;
    }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may be followed by the body on a later line", () => {
    let ran = 0;
    interface Shape extends Base, Pair<number>


    {
      a: 1;
    }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may have each name, comma and type argument list on a line of its own", () => {
    let ran = 0;
    interface Shape
      <T>
      extends
      Base
      ,
      Pair
      <T>
      ,
      words
      .
      class
    {
      a: T;
    }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("may have a comment between any two of its tokens", () => {
    let ran = 0;
    interface Shape /* a */ extends /* b */ Base /* c */ , /* d */ words /* e */ . /* f */ class /* g */ { a: 1 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });
});

describe("the names in an interface declaration", () => {
  test("an interface may be named by a word that is a keyword only in some places", () => {
    let ran = 0;
    interface type { a: 1 }
    interface of { b: 2 }
    interface async<T> { c: T }
    interface keyof { d: 4 }
    interface readonly { e: 5 }
    interface infer { f: 6 }
    interface declare { g: 7 }
    interface namespace { h: 8 }
    interface global { i: 9 }
    interface abstract { j: 10 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("an interface may extend one named by such a word", () => {
    let ran = 0;
    interface type { a: 1 }
    interface of { b: 2 }
    interface async<T> { c: T }
    interface keyof { d: 4 }
    interface readonly { e: 5 }
    interface infer { f: 6 }
    interface Shape extends type, of, async<3>, keyof, readonly, infer {}
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("an interface named as or from takes type parameters and an extends list", () => {
    let ran = 0;
    interface as<T> extends Base { a: T }
    interface from extends Base, Pair { b: 2 }
    ran += 1;
    { ran += 1; }
    expect(ran).toBe(2);
  });
});

describe("where an interface declaration stands", () => {
  test("in a block", () => {
    let ran = 0;
    {
      interface Shape extends Base { a: 1 }
      ran += 1;
    }
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("in the body of an arrow function", () => {
    const inFunction = (): number => {
      interface Shape<T> extends Pair<T> { a: T }
      return 1;
    };
    expect(inFunction()).toBe(1);
  });

  test("in both branches of an if", () => {
    let ran = 0;
    if (ran === 0) {
      interface Shape extends Base {}
      ran += 1;
    } else {
      interface Shape {}
      ran += 2;
    }
    { ran += 1; }
    expect(ran).toBe(2);
  });

  test("after export at the top level", () => {
    expect(afterExported).toBe(2);
  });

  test("after declare at the top level", () => {
    expect(afterAmbient).toBe(2);
  });

  test("after export declare at the top level", () => {
    expect(afterExportedAmbient).toBe(1);
  });

  test("after declare, named by and extending let, static, as and from", () => {
    expect(afterAmbientWords).toBe(1);
  });

  test("in the block of a declare namespace, a declare module or declare global, skipped with the block", () => {
    expect(afterAmbientBlocks).toBe(3);
  });
});
