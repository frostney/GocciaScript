/*---
description: In .tsx a value's and an optional call's type arguments hold generic function types where the parser reads the list, and elements stay elements elsewhere
features: [jsx]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

const id = (v: any): any => v;
const h: any = id;

describe("type arguments that hold a generic function type in .tsx", () => {
  test("a value's list before a token that starts no operand", () => {
    const g = id<string, <T>(x: T) => T>;
    const inArray = [id<string, <T>(x: T) => T>, 1];
    const either = id<string, <T>(x: T) => T> || 1;
    const nested = id<string, <T>(x: T) => <U>(y: U) => U>;
    const inObject = id<{ a: <T>(x: T) => T }>;
    const head = id<<T>(x: T) => T>;
    expect(g).toBe(id);
    expect(inArray).toEqual([id, 1]);
    expect(either).toBe(id);
    expect(nested).toBe(id);
    expect(inObject).toBe(id);
    expect(head).toBe(id);
  });

  test("an optional call's list", () => {
    expect(h?.<string, <T>(x: T) => T>(1)).toBe(1);
    expect(h?.<<T>(x: T) => T>(2)).toBe(2);
    expect(h?.<string>(3)).toBe(3);
  });

  test("a '<' after a value's '>' keeps the comparison, and its element", () => {
    const a = 1;
    const b = 2;
    const r = [a < b > <div />];
    expect(r).toEqual([false]);
  });
});
