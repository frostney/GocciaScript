/*---
description: A postfix update ends at a line break before a "[", a "(" or a template, which then starts the next statement (ES2026 §13.4, §12.10)
features: [update-expressions]
---*/

describe("a postfix update before a line break", () => {
  test("a [ on the next line starts an array literal", () => {
    let x = 0;
    const seen = [];
    x++
    [0].forEach((v) => seen.push(v));

    expect(seen).toEqual([0]);
    expect(x).toBe(1);
  });

  test("a ( on the next line starts a grouped expression", () => {
    let x = 0;
    let y = 5;
    x++
    (y = 6);

    expect(x).toBe(1);
    expect(y).toBe(6);
  });

  test("a template on the next line starts a template literal", () => {
    let x = 0;
    x++
    `t`;

    expect(x).toBe(1);
  });

  test("a line after an arrow function whose body ends in the update does not call it, index it or tag with it", () => {
    let x = 0;
    let called, indexed, tag;
    const seen = [];
    called = () => x++
    (seen.push("group"));
    indexed = () => x--
    ["a"].forEach((v) => seen.push(v));
    tag = () => x++
    `${seen.push("template")}`;

    expect([typeof called, typeof indexed, typeof tag, x]).toEqual(["function", "function", "function", 0]);
    expect(seen).toEqual(["group", "a", "template"]);
  });
});
