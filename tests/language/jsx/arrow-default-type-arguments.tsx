/*---
description: Multi-argument type syntax and typed JSX elements inside arrow function parameter defaults in .tsx
features: [jsx, types-as-comments, arrow-function, default-parameters]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });
const Box = (props) => props;

describe("multi-argument type syntax in arrow parameter defaults in .tsx", () => {
  test("JSX element with two type arguments inside an arrow parameter default", () => {
    const fn = (el = <Box<string, number> v={1} />) => el;

    expect(fn().tag).toBe(Box);
    expect(fn().props).toEqual({ v: 1 });
  });

  test("generic arrow function in an arrow default in .tsx", () => {
    const fn = ((q = <T, U>(x: T, y: U) => x) => q)();

    expect(fn(7, 8)).toBe(7);
  });
});
