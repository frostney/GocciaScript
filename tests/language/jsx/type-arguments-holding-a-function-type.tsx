/*---
description: A generic function type in the type arguments of a heritage clause, a call or a tagged template, and in a type after an object literal's `as` or `satisfies`, is a type, not an element
features: [jsx, types-as-comments]
---*/

// prettier-ignore
test("in a class's extends and implements and an interface's extends", () => {
  interface I<T> { t?: T; }
  interface J extends I< <T>(x: T) => T> {}
  class C extends Map<string, <T>(x: T) => T> implements I< <T>(x: T) => T> {}
  const j: J = {};
  expect([new C().size, j.t]).toEqual([0, undefined]);
});

// prettier-ignore
test("in a call's and a tagged template's type arguments", () => {
  const h = (v: unknown) => v;
  const tag = (s: TemplateStringsArray) => s[0];
  expect([h<string, <T>(x: T) => T>(1), tag< <T>(x: T) => T>`x`]).toEqual([1, "x"]);
});

// prettier-ignore
test("after an object literal's as and satisfies", () => {
  const v = { m: 1 } as { m: <T>(t: T) => T };
  const w = { m: 2 } satisfies { m: <T>(t: T) => T } | { m: number };
  expect([v.m, w.m]).toEqual([1, 2]);
});
