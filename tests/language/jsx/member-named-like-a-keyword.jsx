/*---
description: A member whose name is a keyword stays an operand when a space, a line break or a comment stands before the name
features: [jsx]
---*/

const createElement = (tag, props, ...children) => children.length;
const o = { function: 2, return: 8 };

describe("a member named like a keyword before an element", () => {
  test("a member named function is multiplied", () => {
    expect(o.function * <b>x</b>).toBe(2);
    expect(o. function * <b>x</b>).toBe(2);
    expect(o.
      function * <b>x</b>).toBe(2);
    expect(o./* c */function * <b>x</b>).toBe(2);
  });

  test("a member named return is divided", () => {
    expect(o.return / <b>x</b>).toBe(8);
    expect(o. return / <b>x</b>).toBe(8);
    expect(o.
      return / <b>x</b>).toBe(8);
    expect(o./* c */return / <b>x</b>).toBe(8);
  });

  test("a number's member named return is divided", () => {
    expect(1..return / <b>x</b>).toBeNaN();
  });
});
