/*---
description: A type reads a keyword written with an escape as the keyword, and a word a type reads as a name stays one, in an annotation and in a call's type arguments alike
features: [types-as-comments]
---*/

const f = (v: any): any => v;

describe("words in types, however written", () => {
  test("an escaped word that a type reads as a name", () => {
    // A predefined type before a '.' names a namespace.
    let a: \u0061ny.A = 1;
    let b: keyof \u006eew = 2;
    let c: typeof \u0062reak = 3;
    let d: [\u0061wait] = [4];
    expect([a, b, c, d]).toEqual([1, 2, 3, [4]]);
  });

  test("words that start no type name one where no type must start", () => {
    let a: debugger = 1;
    let b: A extends B ? D : debugger = 2;
    let c: function[] = [3];
    expect([a, b, c]).toEqual([1, 2, [3]]);
  });

  test("a call's type arguments take what the annotation's take", () => {
    expect(f<function>(1)).toBe(1);
    expect(f<string | class>(2)).toBe(2);
    expect(f<typeof \u0062reak>(3)).toBe(3);
    expect(f<asserts A>(4)).toBe(4);
  });

  test("modifiers before a member's key and a type parameter's name", () => {
    let a: { public a: 1; static b(): 2; abstract readonly c: 3 } = { a: 1, b: () => 2, c: 3 };
    let b: <abstract T, in out U>() => 1 = () => 1;
    expect(a.a).toBe(1);
    expect(b()).toBe(1);
    expect(f<{ static a: 1 }>(5)).toBe(5);
    expect(f<<readonly T>() => 1>(6)).toBe(6);
  });

  test("modifiers before a parameter's name, and a member's modifiers read across their words", () => {
    let p: (public a: 1, readonly b: 2) => 3 = () => 3;
    let o: { default abstract class: 1; declare d: 2 } = { class: 1, d: 2 };
    expect(p(1, 2)).toBe(3);
    expect(o.class).toBe(1);
    expect(f<(public a: 1) => 2>(7)).toBe(7);
    expect(f<<const export T>() => 1>(8)).toBe(8);
  });

  test("a computed key that is a word, an escaped is after keyof, and any branch after a bare infer", () => {
    let a: keyof \u0069s.B = 1;
    let b: readonly \u0069s[] = [2];
    type C<U> = U extends infer V ? class : 1;
    expect([a, b]).toEqual([1, [2]]);
    expect(f<{ [\u006eumber]: 1 }>(9)).toBe(9);
    expect(f<U extends infer V ? class : 1>(10)).toBe(10);
  });

  test("a list that holds a word the grammar refuses is a comparison", () => {
    const any = 5;
    expect(f<\u0061ny>(1)).toBe(false);
  });
});
