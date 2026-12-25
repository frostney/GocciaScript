/*---
description: A regular expression literal reads as one wherever an operand can start, next to tokens the parser asks for by name
features: [regexp, default-parameters, computed-property-names, destructuring]
---*/

describe("a regular expression literal where an operand starts", () => {
  test("at the start of a statement", () => {
    let matched = false;
    /x/.test("x") && (matched = true);
    expect(matched).toBe(true);
  });

  test("as an arrow function's default value", () => {
    const f = (a = /x/g) => a.source;
    expect(f()).toBe("x");
  });

  test("as a method's default value in an object literal", () => {
    const o = { m(a = /y/) { return a.source; } };
    expect(o.m()).toBe("y");
  });

  test("as a destructuring default", () => {
    const { a = /z/ } = {};
    const [b = /w/] = [];
    expect(a.source).toBe("z");
    expect(b.source).toBe("w");
  });

  test("in a computed key of an object literal and a class", () => {
    const o = { [/k/.source]: 1 };
    class C { static [/s/.source] = 2; }
    expect(o.k).toBe(1);
    expect(C.s).toBe(2);
  });

  test("as an object literal's property value", () => {
    const o = { a: /=/, b: / /, c: /\// };
    expect(o.a.source).toBe("=");
    expect(o.b.source).toBe(" ");
    expect(o.c.source).toBe("\\/");
  });

  test("after keywords and punctuators that end no operand", () => {
    const pick = (n) => {
      switch (n) {
        case 1: return /one/.source;
        default: return typeof /two/;
      }
    };
    expect(pick(1)).toBe("one");
    expect(pick(2)).toBe("object");
    expect([/a/, /b/].length).toBe(2);
    expect(`${/t/.source}`).toBe("t");
    expect(!/x/.test("y")).toBe(true);
  });

  test("inside the condition of if and a for-of head", () => {
    let count = 0;
    if (/x/.test("x")) count++;
    for (const r of [/a/, /b/]) if (r.test("ab")) count++;
    expect(count).toBe(3);
  });

  test("next to a division", () => {
    const a = 8, g = 2;
    expect(a / 2 / g).toBe(2);
    expect((a) / 2).toBe(4);
    expect([a][0] / 2).toBe(4);
  });
});
