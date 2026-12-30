/*---
description: A scan ahead of the parse reads a regular expression after the ) of a for(;;) head, and a division after a variable named of in an async function's head
features: [regexp, arrow-function, default-parameters, async-functions]
---*/

describe("a for(;;) head inside an arrow function's parameter default", () => {
  test("a regular expression after the head's )", () => {
    const f = (a = () => {
      let n = 0;
      for (; false;) {} /[}]/.test("}") && n++;
      for (let i = /[)]/.test(")") ? 1 : 0; i > 0; i--) n++;
      return n;
    }) => a;
    expect(f()()).toBe(2);
  });

  test("a division after a variable named of that the await operator reads", async () => {
    let of = 8;
    const f = (a = async () => {
      let r = 0;
      for (await of / 2; r < 1; r++) {}
      return r;
    }) => a;
    expect(await f()()).toBe(1);
  });
});
