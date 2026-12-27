/*---
description: A product of a parenthesised operand in a conditional's first branch after an earlier function leaves the conditional's colon to its `?`, in a TypeScript file too
features: [jsx, types-as-comments]
---*/

const createElement = (tag: unknown, props: unknown, ...children: unknown[]) => [tag, ...children];

// prettier-ignore
test("a product of a type assertion before the conditional's colon", () => {
  function g() {}
  const b = 2;
  const y = 3;
  const v = false;
  const r = v ? (b as any) * (y) : (x: any) => <b>{y}</b>;
  expect([(r as (x: unknown) => unknown)(0), g()]).toEqual([["b", 3], undefined]);
});
