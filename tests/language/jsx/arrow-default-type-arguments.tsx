/*---
description: Multi-argument type syntax and typed JSX elements inside arrow function parameter defaults in .tsx
features: [jsx, types-as-comments, arrow-function, default-parameters]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Box = (props) => props;

describe("multi-argument type syntax in arrow parameter defaults in .tsx", () => {
  const a = true;
  const b = 1;
  const c = 4;
  const d = 2;

  test("JSX element with two type arguments inside an arrow parameter default", () => {
    const fn = (el = <Box<string, number> v={1} />) => el;

    expect(fn().tag).toBe(Box);
    expect(fn().props).toEqual({ v: 1 });
  });

  test("generic arrow and comparisons in arrow defaults in .tsx", () => {
    const fn1 = ((q = <T, U>(x: T, y: U) => x) => q)();
    const fn2 = (q = a < b, z = c > d) => [q, z];
    const fn3 = (q = a < b, z = c > (d)) => [q, z];

    expect(fn1(7, 8)).toBe(7);
    expect(fn2()).toEqual([false, true]);
    expect(fn3()).toEqual([false, true]);
  });
});
