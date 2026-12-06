/*---
description: Division after a non-null assertion and logical not regular expressions in traditional for headers and bodies
features: [compat-traditional-for-loop, types-as-comments, regexp]
---*/

describe("non-null division and logical not in traditional for headers", () => {
  test("division after a non-null assertion in a traditional for initializer", () => {
    const o: { n: number | null } = { n: 8 };
    let i = 0;
    for (i = o.n! / 2; i < 5; i++) {}

    expect(i).toBe(5);
  });

  test("division after a non-null assertion on an identifier named of in a traditional for initializer", () => {
    const of: number | null = 8;
    let i = 0;
    for (i = of! / 2; i < 5; i++) {}

    expect(i).toBe(5);
  });

  test("non-null assertion on a for-of assignment target with a semicolon regular expression iterable", () => {
    let item: unknown;
    for (item! of /;/.source) {}

    expect(item).toBe(";");
  });

  test("logical not before a regular expression at the start of a traditional for initializer (guard)", () => {
    let ran = 0;
    for (!/;/.test(";"); ran < 1; ran++) {}

    expect(ran).toBe(1);
  });

  test("logical not before a regular expression after a traditional for head inside an arrow default (guard)", () => {
    const f = (a = () => {
      let n = 0;
      for (let i = 0; i < 1; i++) !/[)]/.test(")") || n++;
      return n;
    }) => a();

    expect(f()).toBe(1);
  });
});
