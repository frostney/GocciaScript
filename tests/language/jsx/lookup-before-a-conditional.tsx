/*---
description: A name or a comma inside a type that a member's value holds starts no member, so a `?` after a lookup there is a conditional's and the elements in its branches are elements
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown) => [tag];
const k = "k";
const set: Record<string, number> = { k: 1 };
const a: unknown = new Map();
const f = <T, U>(v: number) => v;

// prettier-ignore
test("after a type on the line after as, in a class field", () => {
  class C {
    x = 1 as
      any ? <b /> : <i />;
  }
  expect(new C().x).toEqual(["b"]);
});

// prettier-ignore
test("after type arguments that hold a comma, in an object literal", () => {
  const o = {
    x: a as Map<string, any> && set[k] ? <b /> : <i />,
    y: f<string, any>(1) && set[k] ? <b /> : <i />,
  };
  expect([o.x, o.y]).toEqual([["b"], ["b"]]);
});
