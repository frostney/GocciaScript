/*---
description: A class expression's implements list in an arrow function's default keeps its commas, so the arrow's parameters do not end there
features: [types-as-comments]
---*/

interface I<T> {}
interface J<T> {}
class B {}

describe("a class expression's head in an arrow function's default", () => {
  test("an implements list with commas", () => {
    const g = (C = class implements I<number>, J<number> {}) => C;
    const h = (C = class implements I, J<number> {}) => C;
    expect(typeof g()).toBe("function");
    expect(typeof h()).toBe("function");
  });

  test("after extends, with type parameters, and before another parameter", () => {
    const extended = (C = class A extends B implements I<number>, J<number>, I<string> {}) => C;
    const generic = (C = class<T> implements I<T>, J<T> {}) => C;
    const two = (C = class implements I<number>, J<number> {}, D = 1) => [typeof C, D];
    const after = (a = 1, C = class implements I<number>, J<number> {}) => [a, typeof C];
    expect(new (extended())()).toBeInstanceOf(B);
    expect(typeof generic()).toBe("function");
    expect(two()).toEqual(["function", 1]);
    expect(after()).toEqual([1, "function"]);
  });

  test("in a generic, async and nested arrow, and in a pattern's default", () => {
    const generic = <T,>(C = class implements I<T>, J<T> {}) => C;
    const later = async (C = class implements I<number>, J<number> {}) => C;
    const nested = (x = (): any => class implements I<number>, J<number> {}) => x;
    const inObject = ({ C = class implements I<number>, J<number> {} }) => C;
    const inArray = ([C = class implements I<number>, J<number> {}]) => C;
    expect(typeof generic()).toBe("function");
    expect(later()).toBeInstanceOf(Promise);
    expect(typeof nested()()).toBe("function");
    expect(typeof inObject({})).toBe("function");
    expect(typeof inArray([])).toBe("function");
  });

  test("a class body with its own commas, and a default that only names class", () => {
    const withBody = (C = class implements I<number>, J<number> { m(a: number, b = 1) { return a + b; } }) => C;
    const q: any = { class: 2 };
    const named = (o = { class: 1, b: 2 }, c = q.class) => [o.class, c];
    expect(new (withBody())().m(1)).toBe(2);
    expect(named()).toEqual([1, 2]);
  });

  test("a heritage list that opens with <<, and a class in the head", () => {
    const shifted = (D = class implements I<<T>(x: T) => T>, J<number> {}) => D;
    const inner = (D = class extends class {} implements I<number>, J<number> {}, e = 2) => [typeof D, e];
    expect(typeof shifted()).toBe("function");
    expect(inner()).toEqual(["function", 2]);
  });

  test("an object after extends, whose brace opens no class body", () => {
    const holder = (C = class extends { a: class {} }.a implements I<number>, J<number> {}, d = 1) => [typeof C, d];
    const named = (C = class N extends { a: B }["a"] implements I<number>, J<number> {}, d = 2) => [new C() instanceof B, d];
    expect(holder()).toEqual(["function", 1]);
    expect(named()).toEqual([true, 2]);
  });
});
