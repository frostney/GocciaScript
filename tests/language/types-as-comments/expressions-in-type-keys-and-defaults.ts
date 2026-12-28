/*---
description: The expression in a type's computed key or default is read as TypeScript's parser reads it, so every whole expression stays a type, in an annotation, an asserted type, a declaration erased whole and a call's type arguments
features: [types-as-comments]
---*/

const f = (v: any): any => v;
const a: any = { b: "k" };
const b: any = 2;

describe("whole expressions in a type's keys and defaults", () => {
  test("operators, members, calls and literals", () => {
    let v1: { [a.b + "x"]: 1; [a?.b]: 2; [f(a, b)]: 3; [a[b]]: 4; [!a ? b : -b]: 5 } = null as any;
    let v2: (p = a.b ?? [1, , 2], q = { a, b: 1, ...a, [b]: 2 }) => void = () => {};
    let v3: (p = `t${a}u${b}`, q = f`t${a}`, r = a ||= b, s = void b, t = typeof a) => void = () => {};
    expect([v1, typeof v2, typeof v3]).toEqual([null, "function", "function"]);
  });

  test("functions, arrow functions and classes, whose bodies are stepped over", () => {
    let v1: (p = function (x = 1) { return x; }, q = async function* () {}) => void = () => {};
    let v2: (p = (x: number): number => x * 2, q = async (x) => await x, r = async x => x) => void = () => {};
    let v3: { [class extends Object { m() { return 1; } }.name]: 1 } = null as any;
    let v4: (p = class {}, q = class extends {} {}, r = class extends a.b, a {} as any) => void = () => {};
    let v5: (p = { m() {}, get g() { return 1; }, async *n() {} }) => void = () => {};
    expect([typeof v1, typeof v2, v3, typeof v4, typeof v5]).toEqual(["function", "function", null, "function", "function"]);
  });

  test("regular expressions, assertions and private names", () => {
    let v1: (p = /a[/]b/g.test("x"), q = ++ /r/g, r = <any>/r/) => void = () => {};
    let v2: { [a as string]: 1; [b satisfies number]: 2; [a!.b]: 3 } = null as any;
    let v3: { [yield #p]: 1; [#p in a]: 2; [await 1]: 3 } = null as any;
    let v4: (p = new.target, q = import.meta, r = new a.b<string>(1), s = new.#target, t = import.#meta) => void = () => {};
    expect([typeof v1, v2, v3, typeof v4]).toEqual(["function", null, null, "function"]);
  });

  test("a comparison before '>=' and one after '&&' stay comparisons", () => {
    let v1: (p = f(a && a < b, b >= a)) => void = () => {};
    let v2: { [a && a < b >= b]: 1; [f(1 + a < b, b >= a)]: 2 } = null as any;
    expect([typeof v1, v2]).toEqual(["function", null]);
  });

  test("a const assertion, and an arrow function that returns a tuple or an object type in parentheses", () => {
    let v1: { [<const>"a"]: 1; [<const>["a"]]: 2 } = null as any;
    let v2: (p = (): ([a, string[]]) => 1, q = (): ({ a: string[] }) => 1) => void = () => {};
    let v3: { [(): (["s"]) => 1]: 1 } = null as any;
    expect([v1, typeof v2, v3]).toEqual([null, "function", null]);
  });

  test("a list whose '>' touches the '=>' or '=' after it", () => {
    let v1: { [((b): Array<number>=>b)]: 1; [((b): Array<Array<number>>=>b)]: 2 } = null as any;
    let v2: (p = (x: Array<number>=[]) => x, q = (x: Array<Array<number>>=[]) => x) => void = () => {};
    let v3: { [(q: Array<number>=[]) => q]: 1; [function (q: Array<number>=[]) {}]: 2; [{ m(q: Array<number>=[]) {} }]: 3 } = null as any;
    let v4 = null as { [((b): Array<number>=>b)]: 1; [(q: Array<number>=[]) => q]: 2 };
    let v5: (p = { m: (a < b, b >= a) }) => void = () => {};
    expect([v1, typeof v2, v3, v4, typeof v5]).toEqual([null, "function", null, null, "function"]);
    expect(f<{ [((b): Array<number>=>b)]: 1 }>(1)).toBe(1);
  });

  test("a class with type parameters or type arguments before another parameter", () => {
    let v1: (p = class<T> {}, r?: number) => void = () => {};
    let v2: (p = class A<T> extends Array<Array<string>> { x: T }, q = class<T> {}, [r = class<T> {}, s]: any) => void = () => {};
    let v3: { m(p = class extends f(a)<string> {}, r: number): void } = null as any;
    let v4 = null as { [class<T> {}, a]: 1; m({ p = class<T> {}, q }: any, r?: number): void };
    type T1 = (p = class<U> { x: U }, r?: number) => void;
    expect([typeof v1, typeof v2, v3, v4]).toEqual(["function", "function", null, null]);
  });

  test("a '/' after a type argument list or an asserted type divides", () => {
    let v1: { [a<void>/b/g]: 1; [!a<b<string> >/b/g.b]: 2; [a as Array<any>/b/g]: 3 } = null as any;
    let v2: (p = (a<string> / b / g), q = [new a<string[]> / b / f(1)]) => void = () => {};
    expect([v1, typeof v2]).toEqual([null, "function"]);
    expect(f<{ [a<void>/b/g]: 1 }>(1)).toBe(1);
  });

  test("a class that extends a name spelled implements", () => {
    let v1: { [class A extends implements.x {}]: 1; [class extends implements {}]: 2 } = null as any;
    expect(v1).toBeNull();
  });

  test("await is a name where TypeScript's parser reads one", () => {
    let v1: (p = async (x = await {}) => 1) => void = () => {};
    let v2: { [a ? async (a) : t => (await)]: 1 } = null as any;
    expect([typeof v1, v2]).toEqual(["function", null]);
  });

  test("a private name after get and set in an object literal", () => {
    let v1: (p = { get #a() {}, set #a(x) {} }) => void = () => {};
    expect(typeof v1).toBe("function");
  });

  test("a call's type arguments read a computed key as an expression", () => {
    // TypeScript reads each as a call, where two comparisons were read before.
    expect(f<{ [a + b]: 1 }>(1)).toBe(1);
    expect(f<{ [f(a)]: 1; [a.b ? 1 : 2]: 2 }>(2)).toBe(2);
    expect(f<{ [(x) => x]: 1 }>(3)).toBe(3);
    expect(f?.<{ [a + b]: 1 }>(4)).toBe(4);
    const g = f<{ [a + b]: 1 }>;
    expect(g(5)).toBe(5);
  });

  test("a call's type arguments read an index signature where TypeScript's parser reads one", () => {
    expect(f<{ [k: string]: 1 }>(1)).toBe(1);
    expect(f<{ [k: string, l: string]: 1; [a, b]: 2 }>(2)).toBe(2);
    expect(f<{ [readonly a]: 1; readonly [public a: string]: 2 }>(3)).toBe(3);
    expect(f?.<{ [a?: string]: 1; [...a: string[]]: 2; []: 3 }>(4)).toBe(4);
  });

  test("a class with an implements clause, a function as its superclass or a decorator", () => {
    let v1: { [class A implements D {}]: 1; [class extends function () {} {}]: 2; [@a class {}]: 3 } = null as any;
    let v2: (p = class implements D {}, q = class extends Object implements D, E<{ x: 1 }> {}, r?: number) => void = () => {};
    let v4: (p = class extends function () {} implements D<A, B> {}, q?: number) => void = () => {};
    let v3 = null as { [class implements D {}]: 1; [@a.b(1) @a class B extends (class {}) {}]: 2 };
    type T1 = { [class A implements D {}]: 1; m(p = @a class {}, q: any): void };
    interface I1 { [class extends function () {} {}]: 1; m(p = class implements D {}): void }
    expect([v1, typeof v2, v3, typeof v4]).toEqual([null, "function", null, "function"]);
    expect(f<{ [class A implements D {}]: 1 }>(1)).toBe(1);
    expect(f<{ [class extends function () {} {}]: 1; [@a class {}]: 2 }>(2)).toBe(2);
  });

  test("an arrow function's parameter named await, and one that returns a function type", () => {
    let v1: { [await => a]: 1; [a ? (): (x: string) => A<B>=>a : b]: 2 } = null as any;
    let v2: (p = await => a, q = a ? (): (x: string) => A<B>=>a : b) => void = () => {};
    let v3 = null as { [a ? (): (x: string) => A<B>=>a : b]: 1; [await => a]: 2 };
    type T1 = { [await => a]: 1; [a ? (): (x: string) => A<B>=>a : b]: 2 };
    interface I1 { [await => a]: 1; [a ? (): (x: string) => A<B>=>a : b]: 2 }
    expect([v1, typeof v2, v3]).toEqual([null, "function", null]);
    expect(f<{ [a ? (): (x: string) => A<B>=>a : b]: 1 }>(1)).toBe(1);
    expect(f<{ [await => a]: 1 }>(2)).toBe(2);
  });

  test("a type argument list that opens with '<<' or holds a default", () => {
    let v1: { [f<<T>(x: T) => T>(1)]: 1; [f<(p = a) => void>(1)]: 2 } = null as any;
    let v2: (p = f<<T>(x: T) => T, 1>(1), q = f<(p = a) => void>(1)) => void = () => {};
    let v3 = null as { [f<<T>(x: T) => T>(1)]: 1; [f<(p = a) => void>(1)]: 2 };
    interface I1 { [f<<T>(x: T) => T>(1)]: 1; [f<(p = a) => void>(1)]: 2 }
    type T1 = { [f<<T>(x: T) => T>(1)]: 1; [f<(p = a) => void>(1)]: 2 };
    expect([v1, typeof v2, v3]).toEqual([null, "function", null]);
    expect(f<{ [f<<T>(x: T) => T>(1)]: 1 }>(1)).toBe(1);
    expect(f<{ [f<(p = a) => void>(1)]: 1 }>(2)).toBe(2);
  });

  test("two divisions after any type argument list, and one", () => {
    let v1: { [f<b> / b / c]: 1; [a<(x: b) => c>/d/e]: 2; [a<b, 1>/c]: 3 } = null as any;
    let v2: (q = a<(x: b) => void>/b/g, r = a<A<b.c, 1>>/x/g, s = new a<b, c>/x/g, t = a<b, 1> / c, u?: 1) => 1 = () => 1;
    type T1 = (q = a<(x: b) => void>/b/g, r = a<A<b.c, 1>>/x/g) => 1;
    expect([v1, typeof v2]).toEqual([null, "function"]);
    expect(f<{ [f<b> / b / c]: 1 }>(1)).toBe(1);
  });

  test("a division after a list that opens with '<<' and one after the next list, in brackets", () => {
    let v1: { [(a<<T>(x: T) => c> / c<d> / 1)]: 1; [f(a<<T>() => T> / b, c<d> / 1)]: 2 } = null as any;
    type T1 = { [(a<<T>(x: T) => c> / c<d> / 1)]: 1 };
    expect(v1).toBeNull();
    expect(f<{ [(a<<T>() => T> / c<d> / 1)]: 1 }>(1)).toBe(1);
  });

  test("an index signature with modifiers or a typed rest parameter", () => {
    let v1: { [readonly a]: 1; [public a: string]: 2; [...a: string[]]: 3; [a, b: string]: 4 } = null as any;
    let v2 = null as { [readonly a: string]: 1; [a?: string]: 2 };
    expect([v1, v2]).toEqual([null, null]);
  });

  test("shifts in a default stay shifts", () => {
    let v1: { m(p = a << b >> b): 1; [a << b >>> b]: 2 } = null as any;
    let v2: (p = a << (b >>= 1), q: Array<Array<number>>= a) => void = () => {};
    expect([v1, typeof v2]).toEqual([null, "function"]);
  });

  test("a declaration erased whole takes the same expressions", () => {
    type T1 = { [a.b + "x"]: 1; [class extends {} {}.name]: 2 };
    type T2 = (p = async (x) => await x, q = ++ /r/g) => void;
    type T3 = (p: Array<number>=[], q: Array<Array<number>>=[a / b]) => void;
    interface I1 { [((b): Array<number>=>b)]: 1; [(q: Array<number>=[]) => q]: 2; m(p: Array<number>=[]): void }
    expect(true).toBe(true);
  });
});
