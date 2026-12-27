/*---
description: The braces of an object type after a function type's `=>` hold members, so a method signature's type parameter list on the line after its name is read as type parameters, while an arrow function's body after `=>` still holds statements
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown) => tag;

// prettier-ignore
test("an object type after `=>` in every type position", () => {
  type R = () => { m
  <T>(t: T): T };
  type F = (x: () => { m
  <T>(t: T): T }) => void;
  type U = string | (() => { m
  <T>(t: T): T });
  type C<X> = X extends string ? () => { m
  <T>(t: T): T } : never;
  let f: () => { m
  <T>(t: T): T } = () => ({ m: (t) => t });
  const g = (h: () => { m
  <T>(t: T): T }) => h().m(1);
  const a = null as unknown as () => { m
  <T>(t: T): T };
  class K {
    f: () => { m
    <T>(t: T): T } = () => ({ m: (t) => t });
  }
  type G = Array<() => { m
  <T>(t: T): T }>;
  const r: R = f;
  expect([r().m(2), g(f), a, new K().f().m(3)]).toEqual([2, 1, null, 3]);
});

// prettier-ignore
test("an arrow function's body after `=>` holds statements", () => {
  const make = () => {
    if (make) {}
    <b />;
    return <i />;
  };
  expect(make()).toBe("i");
});
