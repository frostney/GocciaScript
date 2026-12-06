/*---
description: Division after a non-null assertion and logical not regular expressions in JavaScript look-ahead scans
features: [types-as-comments, arrow-function, default-parameters, regexp]
---*/

describe("division after a non-null assertion in JavaScript scans", () => {
  test("arrow parameter default", () => {
    const o = { n: 8 };
    const f = (a = o.n! / 2, b = 1) => a + b;

    expect(f()).toBe(5);
  });

  test("indexed expression in arrow parameter default", () => {
    const a = [8];
    const f = (x = a[0]! / 2, b = 1) => x + b;

    expect(f()).toBe(5);
  });
});

describe("logical not followed by a regular expression in JavaScript scans (guards)", () => {
  test("after an if head closing parenthesis (guard)", () => {
    const f = (a = () => {
      if (1) !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });

  test("after a block closing brace (guard)", () => {
    const f = (a = () => {
      {} !/[)]/.test(")");
      return 1;
    }) => a();

    expect(f()).toBe(1);
  });

  test("after await in an async arrow body (guard)", async () => {
    const f = (a = async () => {
      return await !/[)]/.test(")");
    }) => a();

    expect(await f()).toBe(false);
  });

  test("after typeof (guard)", () => {
    const f = (a = typeof !/[)]/.test(")")) => a;

    expect(f()).toBe("boolean");
  });
});
