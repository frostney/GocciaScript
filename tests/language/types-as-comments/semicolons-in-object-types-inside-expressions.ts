/*---
description: A ';' ends a member of an object type wherever that type stands in an expression inside a type, such as a parameter's default or a computed key
features: [types-as-comments]
---*/

describe("a ; between an object type's members in an expression inside a type", () => {
  // The types are erased, so each test shows that the code after them runs.
  test("ends a member of a type inside an asserted type", () => {
    let argument: (p: T = x as Map<string, { a: number; b: number }>) => void;
    let element: (p: T = x as [{ a: number; b: number }]) => void;
    let grouped: (p: T = x satisfies ({ a: number; b: number })) => void;
    let joined: (p: T = x as T | { a: number; b: number } & { c: T; }) => void;
    let conditional: (p: T = x as A extends { b: T; c: T } ? { d: T; e: T } : { f: T; g: T }) => void;
    let returned: (p: T = x as (a: T) => [{ a: number; b: number }]) => void;
    let nested: (p: T = (f(x as Map<string, { a: { b: T; c: T }; d: T }>), 1)) => void;
    expect(typeof argument).toBe("undefined");
  });

  test("ends a member of a type argument or a type parameter", () => {
    let key: { [f<[{ a: number; b: number }]>(1)]: string };
    let second: { [f<string, { a: number; b: number }>(1)]: string };
    let constructed: (p: T = new Map<string, Array<{ a: number; b: number }>>()) => void;
    let parameter: (p: T = <U extends { a: T; b: T } = { a: T; b: T }>(u: U) => u) => void;
    let shifted: (p: T = x as Array<<U extends { a: T; b: T }>(u: { a: T; b: U }) => U>) => void;
    let method: (p: T = { m<U extends { a: T; b: T }>(u: U): U { a; b; } }) => void;
    let signature: (p: T = class { [k: string]: { a: T; b: T }; a = 1; }) => void;
    let predicate: (p: T = x as (y: T) => y is { a: T; b: T }) => void;
    expect(typeof key).toBe("undefined");
  });

  test("ends a member of an arrow function's parameter or return type", () => {
    let parameter: (p: T = (y: { a: number; b: number }) => 1) => void;
    let optional: (p: T = (y?: [{ a: number; b: number }], z: { a: T; b: T } = { a: 1, b: 2 }) => 1) => void;
    let returned: (p: T = (y): { a: number; b: number } => y) => void;
    let list: (p: T = (y): Array<{ a: number; b: number }> => y) => void;
    let method: (p: T = { m(y: { a: T; b: T }): [{ a: T; b: T }] { return y; } }) => void;
    let branch: (p: T = c ? (y): { a: number; b: number } => y : d) => void;
    expect(typeof parameter).toBe("undefined");
  });

  test("ends a member beside signs, `in` and defaults that are part of a type", () => {
    let mapped: (p: T = x as { -readonly [K in { a: T; b: T }["a"]]-?: { a: T; b: T }; d: T }) => void;
    let negative: (p: T = x as -1 | { a: -1; b: T } | Shapes.in | { in: T; instanceof(): T; c: T }) => void;
    let variance: (p: T = x as <in out U extends { a: T; b: T } = { a: T; b: T }>(y: U) => { a: T; b: T }) => void;
    let defaults: (p: T = x as (y: T, z: { a: T; b: T }) => [out: { a: T; b: T }]) => void;
    let key: (p: T = x as { [f + g]: { a: T; b: T }; [k: string]: { a: T; b: T } }) => void;
    let following: (p: T = [x as T - 1, x as { a: T; b: T }]) => void;
    expect(typeof mapped).toBe("undefined");
  });

  test("leaves a body its own after type arguments in its head", () => {
    let heritage: (p: T = class extends Box<Map<A, B>> { a = 1; b = 2; }) => void;
    let parameters: (p: T = class C<A extends keyof { a: T; b: T } = B<T>> extends D<A> { a = 1; b = 2; }) => void;
    let grouped: (p: T = class extends (class extends Box<T> { a = 1; b = 2; }) { a = 1; b = 2; }) => void;
    let predicate: (p: T = { m(y): y is { a: T; b: T } { a; b; }, n(): keyof { a: T; b: T } { a; b; } }) => void;
    let returned: (p: T = { m(): Map<A, B> { a; b; } }) => void;
    let branch: (p: T = c ? class extends Box<A> { a = 1; b = 2; } : { m(): Box<A> { a; b; } }) => void;
    let arrow: (p: T = c ? (y): { a: A; b: B } => { a; b; } : d) => void;
    let inner: (p: T = x as (y = class extends Box<A> { a = 1; b = 2; }) => void) => void;
    expect(typeof heritage).toBe("undefined");
  });

  test("ends a member in a type alias, an interface and a declare declaration", () => {
    type Alias = { [f<[{ a: number; b: number }]>(1)]: string };
    interface Members {
      method(p: { [x as [{ a: number; b: number }]]: T }): void;
    }
    expect(6 / 2).toBe(3);
  });

  test("ends a member in a destructured parameter's key among type arguments", () => {
    const f = (y) => y;
    expect(f<({ [k as [{ a: number; b: number }]]: c }: T) => void>(4)).toBe(4);
  });
});
