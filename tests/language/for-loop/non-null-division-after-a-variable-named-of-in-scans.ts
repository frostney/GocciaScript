/*---
description: In a scan ahead of the parse, a non-null assertion after a variable named of that the await operator reads in a for(;;) head ends an operand
features: [types-as-comments, arrow-function, default-parameters, async-functions]
---*/

describe("a non-null assertion after a variable named of inside an arrow function's parameter default", () => {
  test("in a for(;;) head's await, in an async function in a default", async () => {
    let of: any = 8;
    const f = (a = async () => {
      let r = 0;
      for (await of! / 2; r < 1; r++) {}
      return r;
    }) => a;
    expect(await f()()).toBe(1);
  });
});
