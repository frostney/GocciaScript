/*---
description: In a scan ahead of the parse, a non-null assertion after await or yield used as a name ends an operand, so a / after it divides
features: [types-as-comments, arrow-function, default-parameters]
---*/

describe("a non-null assertion after await and yield as names inside an arrow function's parameter default", () => {
  test("await as a name in a parameter default", () => {
    let await: any = 8;
    const f = (a = await! / 2) => a;
    expect(f()).toBe(4);
  });

  test("yield as a name in a parameter default", () => {
    let yield: any = 8;
    const f = (a = yield! / 2) => a;
    expect(f()).toBe(4);
  });
});
