/*---
description: Typed arrow functions whose parameter defaults hold further typed arrows, type arguments and return-typed arrows
features: [types-as-comments, arrow-function, default-parameters, destructuring-binding, conditional]
---*/

// At each '(' the parser looks ahead to decide whether it opens an arrow
// function's parameters, and a look-ahead at an inner '(' may step over a
// group an outer one has passed. With annotations, optional markers, type
// arguments and return types around them, every inner group still reads the
// way it does on its own.

describe("typed arrow defaults that hold typed arrows", () => {
  test("an annotated default holds an annotated arrow with a default", () => {
    const f = (a: () => number = (b: number = 2): number => b * 10): number => a();
    expect(f()).toBe(20);
  });

  test("an optional parameter follows a nested annotated arrow default", () => {
    const f = (a: () => number = (b: number = 1) => b, c?: number): number => a() + (c ?? 4);
    expect(f()).toBe(5);
  });

  test("a generic arrow default holds a generic arrow", () => {
    const f = <T>(a: (x: T) => T = <U>(b: U): U => b): ((x: T) => T) => a;
    expect(f<number>()(6)).toBe(6);
  });

  test("a call with type arguments in a default holds an arrow default", () => {
    const id = <T>(x: T): T => x;
    const f = (a: () => number = id<() => number>((b: number = 3) => b)): number => a();
    expect(f()).toBe(3);
  });

  test("an object pattern parameter with a type holds a nested arrow default", () => {
    const f = ({ a = (b: number = 7): number => b }: { a?: () => number } = {}): number => a();
    expect(f()).toBe(7);
  });
});

describe("return-typed arrows nested in conditional branches", () => {
  test("a return-typed arrow consequent holds another in its body", () => {
    const pick = (c: number) =>
      c ? (x: number): number => (c > 1 ? (y: number): number => y : (z: number) => -z)(x) : (w: number) => w;
    expect(pick(2)(4)).toBe(4);
    expect(pick(1)(4)).toBe(-4);
    expect(pick(0)(4)).toBe(4);
  });
});
