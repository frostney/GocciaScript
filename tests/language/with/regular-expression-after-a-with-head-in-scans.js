/*---
description: A scan ahead of the parse reads a regular expression after the ) of a with statement's head
features: [regexp, arrow-function, default-parameters]
---*/

describe("a with statement's head inside an arrow function's parameter default", () => {
  test("a regular expression after the head's )", () => {
    const f = (a = () => {
      var n = 0;
      with ({}) /[}]/.test("}") && n++;
      with ({ a: 1 }) {} /[)]/.test(")") && n++;
      return n;
    }) => a;
    expect(f()()).toBe(2);
  });
});
