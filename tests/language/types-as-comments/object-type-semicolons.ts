/*---
description: >
  Object types containing member semicolons remain accepted across type
  assertions, generic arrow type parameters, tuples, class fields, parameter
  and return annotations, and nested generic type arguments.
features: [types-as-comments]
---*/

describe("semicolons inside object types across type syntax positions", () => {
  test("object type with semicolon after satisfies", () => {
    const v = { a: 1 } satisfies { a: number; };
    expect(v.a).toBe(1);
  });

  test("object type with semicolons after as", () => {
    const v = { a: 1 } as { a: number; b?: string; };
    expect(v.a).toBe(1);
  });

  test("object type with semicolon in a generic arrow constraint", () => {
    const f = <T extends { a: number; }>(x: T) => x;
    expect(f({ a: 1 }).a).toBe(1);
  });

  test("object type with semicolons in a generic arrow type parameter default", () => {
    const f = <T = { a: number; b: string; }>(x: T) => x;
    expect(f({ a: 1, b: "x" }).b).toBe("x");
  });

  test("object types with semicolons inside a tuple annotation", () => {
    let v: [{ a: number; }, { b: string; }] = [{ a: 1 }, { b: "x" }];
    expect(v.length).toBe(2);
    expect(v[1].b).toBe("x");
  });

  test("object type with semicolons on a class field", () => {
    class K {
      x: { a: number; b: string; } = { a: 1, b: "x" };
    }
    const instance = new K();
    expect(instance.x.a).toBe(1);
    expect(instance.x.b).toBe("x");
  });

  test("object types with semicolons on parameter and return annotations", () => {
    const f = (x: { a: number; }): { b: number; } => ({ b: x.a });
    expect(f({ a: 2 }).b).toBe(2);
  });

  test("object type with semicolon nested inside generic type arguments", () => {
    let v: Array<{ a: number; }> = [{ a: 1 }];
    expect(v[0].a).toBe(1);
  });
});
