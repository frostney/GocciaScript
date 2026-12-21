/*---
description: A '<<' beside a type still shifts where no type name stands before it or no generic function type's head follows it; all but the last test already passed before generic function types could be the first type argument, and guard that change
features: [types-as-comments]
---*/

describe("a left shift next to a type", () => {
  test("a shift after a call with type arguments", () => {
    const id = <F,>(f: F): F => f;

    expect(id<number>(1) << 2).toBe(4);
  });

  test("a shift in an annotated parameter's default", () => {
    const f = (a: number = 1 << 2) => a;

    expect(f()).toBe(4);
  });

  test("a shift in an annotated field's initializer", () => {
    class C {
      m: number = 2 << 3;
    }

    expect(new C().m).toBe(16);
  });

  test("a shift in the body of an arrow function with a return type", () => {
    const g = (c: boolean, d: number) => c ? (x: number): number => x << d : null;

    expect(g(true, 1)!(2)).toBe(4);
  });

  test("a shift in a value template literal", () => {
    const shifted = 1 << 2;
    const text = `${shifted << 1}`;

    expect(text).toBe("8");
  });

  test("a shift in a parameter default inside the head of a generic function type", () => {
    let a: Array<<T>(x = 1 << 2) => T> = [];

    expect(a.length).toBe(0);
  });
});
