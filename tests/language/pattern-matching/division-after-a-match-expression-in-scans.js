/*---
description: The } of a match expression ends an operand in a scan ahead of the parse, so a / after it divides; the } of a clause's object literal does too
features: [pattern-matching, arrow-function, default-parameters]
---*/

describe("a division after a match expression", () => {
  test("in an arrow function's parameter default", () => {
    const f = (g = match (1) { 1: 8; default: 4; } / 2) => g;
    const h = (g = () => { return match ({ k: 6 }) { { k: 6 }: 8 / 2; default: 0; } / 2; }) => g;
    expect(f()).toBe(4);
    expect(h()()).toBe(2);
  });

  test("in a template substitution and a conditional's branch", () => {
    const c = 1;
    const f = (g = `${match (1) { 1: 8; default: 4; } / 2}`) => g;
    const h = (g = c ? match (2) { 1: 8; default: 4; } / 2 : 0) => g;
    expect(f()).toBe("4");
    expect(h()).toBe(2);
  });

  test("after a call and in a method named match (guard)", () => {
    const f = (g = { match(x) { if (1) /[}"]/.test(x); return 7; } }) => g;
    expect(f().match("}")).toBe(7);
  });
});
