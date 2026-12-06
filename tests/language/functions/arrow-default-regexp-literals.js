/*---
description: Regular expression literals and division after operators, spread, statement starters, and keyword properties inside arrow parameter defaults
features: [arrow-function, default-parameters, destructuring-binding, template-literals, regexp]
---*/

describe("regular expressions after shift and bitwise compound assignments in arrow defaults", () => {
  test("left shift assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p <<= /[)]/.source.length) => a;
    expect(f()).toBe(72);
    expect(p).toBe(72);
  });

  test("signed right shift assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p >>= /[)]/.source.length) => a;
    expect(f()).toBe(1);
    expect(p).toBe(1);
  });

  test("signed right shift assignment preserves the sign bit", () => {
    let p = -8;
    const f = (a = p >>= /[)]/.source.length) => a;
    expect(f()).toBe(-1);
    expect(p).toBe(-1);
  });

  test("unsigned right shift assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p >>>= /[)]/.source.length) => a;
    expect(f()).toBe(1);
    expect(p).toBe(1);
  });

  test("unsigned right shift assignment zero-fills a negative operand", () => {
    let p = -8;
    const f = (a = p >>>= /[)]/.source.length) => a;
    expect(f()).toBe(536870911);
    expect(p).toBe(536870911);
  });

  test("bitwise AND assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p &= /[)]/.source.length) => a;
    expect(f()).toBe(1);
    expect(p).toBe(1);
  });

  test("bitwise OR assignment followed by a regular expression literal", () => {
    let p = 14;
    const f = (a = p |= /[)]/.source.length) => a;
    expect(f()).toBe(15);
    expect(p).toBe(15);
  });

  test("bitwise XOR assignment followed by a regular expression literal", () => {
    let p = 14;
    const f = (a = p ^= /[)]/.source.length) => a;
    expect(f()).toBe(13);
    expect(p).toBe(13);
  });
});

describe("regular expressions after other assignment operators in arrow defaults (guards)", () => {
  test("plain assignment followed by a regular expression literal", () => {
    let p = 0;
    const f = (a = (p = /[)]/.source.length)) => a;
    expect(f()).toBe(3);
    expect(p).toBe(3);
  });

  test("addition assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p += /[)]/.source.length) => a;
    expect(f()).toBe(12);
    expect(p).toBe(12);
  });

  test("subtraction assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p -= /[)]/.source.length) => a;
    expect(f()).toBe(6);
    expect(p).toBe(6);
  });

  test("multiplication assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p *= /[)]/.source.length) => a;
    expect(f()).toBe(27);
    expect(p).toBe(27);
  });

  test("division assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p /= /[)]/.source.length) => a;
    expect(f()).toBe(3);
    expect(p).toBe(3);
  });

  test("remainder assignment followed by a regular expression literal", () => {
    let p = 10;
    const f = (a = p %= /[)]/.source.length) => a;
    expect(f()).toBe(1);
    expect(p).toBe(1);
  });

  test("exponentiation assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p **= /[)]/.source.length) => a;
    expect(f()).toBe(729);
    expect(p).toBe(729);
  });

  test("nullish coalescing assignment followed by a regular expression literal", () => {
    let p = null;
    const f = (a = p ??= /[)]/.source.length) => a;
    expect(f()).toBe(3);
    expect(p).toBe(3);
  });

  test("logical AND assignment followed by a regular expression literal", () => {
    let p = 9;
    const f = (a = p &&= /[)]/.source.length) => a;
    expect(f()).toBe(3);
    expect(p).toBe(3);
  });

  test("logical OR assignment followed by a regular expression literal", () => {
    let p = 0;
    const f = (a = p ||= /[)]/.source.length) => a;
    expect(f()).toBe(3);
    expect(p).toBe(3);
  });
});

describe("regular expressions after spread and statement starters in arrow defaults", () => {
  test("array spread followed by a regular expression literal", () => {
    const f = (a = [.../[)]/.source]) => a.join("");
    expect(f()).toBe("[)]");
  });

  test("call argument spread followed by a regular expression literal", () => {
    const join = (...parts) => parts.join("");
    const f = (a = join(.../[)]/.source)) => a;
    expect(f()).toBe("[)]");
  });

  test("object spread followed by a regular expression literal", () => {
    const f = (a = { .../[)]/ }) => Object.keys(a).length;
    expect(f()).toBe(0);
  });

  test("return followed by a regular expression literal in a default body", () => {
    const f = (a = () => { return /[)]/; }) => a().source;
    expect(f()).toBe("[)]");
  });

  test("throw followed by a regular expression literal in a default body", () => {
    const f = (a = () => {
      try {
        throw /[)]/;
      } catch (err) {
        return err.source;
      }
    }) => a();
    expect(f()).toBe("[)]");
  });

  test("semicolon followed by a regular expression literal in a default body", () => {
    const f = (a = () => {
      let x = 1;
      /[)]/;
      return x;
    }) => a();
    expect(f()).toBe(1);
  });

  test("switch case followed by a regular expression literal in a default body", () => {
    const f = (a = (x) => {
      switch (x) {
        case /[)]/.source:
          return 1;
        default:
          return 0;
      }
    }) => a("[)]");
    expect(f()).toBe(1);
  });

  test("else followed by a regular expression literal in a default body", () => {
    const f = (a = (flag) => {
      if (flag) return 1;
      else /[)]/;
      return 2;
    }) => a(false);
    expect(f()).toBe(2);
  });

  test("class extends followed by a regular expression literal in a default body", () => {
    const f = (a = () => {
      class Derived extends /}/ {}
      return Derived;
    }) => a;
    expect(() => f()()).toThrow(TypeError);
  });
});

describe("regular expressions inside destructuring and template arrow defaults", () => {
  test("shift assignment before a regular expression in an array destructuring default", () => {
    let p = 9;
    const f = ([a = p <<= /[]]/.source.length]) => a;
    expect(f([])).toBe(72);
    expect(p).toBe(72);
  });

  test("shift assignment before a regular expression in an object destructuring default", () => {
    let p = 9;
    const f = ({ a = p <<= /[}]/.source.length }) => a;
    expect(f({})).toBe(72);
    expect(p).toBe(72);
  });

  test("parenthesized regular expression in an array destructuring default", () => {
    const f = ([a = (/]/).source]) => a;
    expect(f([])).toBe("]");
  });

  test("parenthesized regular expression in an object destructuring default", () => {
    const f = ({ a = (/}/).source }) => a;
    expect(f({})).toBe("}");
  });

  test("shift assignment before a regular expression in a template default", () => {
    let p = 9;
    const f = (a = `${p <<= /}`/.source.length}`) => a;
    expect(f()).toBe("36");
    expect(p).toBe(36);
  });

  test("parenthesized regular expression in a template default", () => {
    const f = (a = `${(/}`/).source}`) => a;
    expect(f()).toBe("}`");
  });

  test("bracketed regular expression in a template default", () => {
    const f = (a = `${[/}`/][0].source}`) => a;
    expect(f()).toBe("}`");
  });

  test("return before a regular expression in a template default", () => {
    const f = (a = `${(() => { return /}`/.source; })()}`) => a;
    expect(f()).toBe("}`");
  });
});

describe("division after keyword property names and operands in arrow defaults", () => {
  test("division after an in property name", () => {
    const o = { in: 10 };
    const f = (a = o.in / 2) => a;
    expect(f()).toBe(5);
  });

  test("division after an optionally chained in property name", () => {
    const o = { in: 10 };
    const f = (a = o?.in / 2) => a;
    expect(f()).toBe(5);
  });

  test("division after a delete property name", () => {
    const o = { delete: 12 };
    const f = (a = o.delete / 3) => a;
    expect(f()).toBe(4);
  });

  test("division after a typeof property name", () => {
    const o = { typeof: 14 };
    const f = (a = o.typeof / 2) => a;
    expect(f()).toBe(7);
  });

  test("division after a void property name", () => {
    const o = { void: 16 };
    const f = (a = o.void / 4) => a;
    expect(f()).toBe(4);
  });

  test("division after a new property name", () => {
    const o = { new: 18 };
    const f = (a = o.new / 3) => a;
    expect(f()).toBe(6);
  });

  test("division after an instanceof property name", () => {
    const o = { instanceof: 20 };
    const f = (a = o.instanceof / 5) => a;
    expect(f()).toBe(4);
  });

  test("division after a return property name (guard)", () => {
    const o = { return: 24 };
    const f = (a = o.return / 6) => a;
    expect(f()).toBe(4);
  });

  test("division after a throw property name (guard)", () => {
    const o = { throw: 25 };
    const f = (a = o.throw / 5) => a;
    expect(f()).toBe(5);
  });

  test("division after a case property name (guard)", () => {
    const o = { case: 27 };
    const f = (a = o.case / 3) => a;
    expect(f()).toBe(9);
  });

  test("division after an else property name (guard)", () => {
    const o = { else: 28 };
    const f = (a = o.else / 4) => a;
    expect(f()).toBe(7);
  });

  test("division after a do property name (guard)", () => {
    const o = { do: 30 };
    const f = (a = o.do / 5) => a;
    expect(f()).toBe(6);
  });

  test("division after an extends property name (guard)", () => {
    const o = { extends: 32 };
    const f = (a = o.extends / 4) => a;
    expect(f()).toBe(8);
  });

  test("division after a break property name (guard)", () => {
    const o = { break: 36 };
    const f = (a = o.break / 6) => a;
    expect(f()).toBe(6);
  });

  test("division after a continue property name (guard)", () => {
    const o = { continue: 40 };
    const f = (a = o.continue / 8) => a;
    expect(f()).toBe(5);
  });

  test("division after an in property name in a destructuring default", () => {
    const o = { in: 10 };
    const f = ([a = o.in / 2]) => a;
    expect(f([])).toBe(5);
  });

  test("division after an in property name in a template default", () => {
    const o = { in: 10 };
    const f = (a = `${o.in / 2}`) => a;
    expect(f()).toBe("5");
  });

  test("shift assignment on a keyword property followed by a regular expression", () => {
    const o = { in: 9 };
    const f = (a = o.in <<= /[)]/.source.length) => a;
    expect(f()).toBe(72);
    expect(o.in).toBe(72);
  });

  test("optional call with a regular expression argument (guard)", () => {
    const fn = (s) => s.length;
    const f = (a = fn?.(/[)]/.source)) => a;
    expect(f()).toBe(3);
  });

  test("optional bracket access with a regular expression key (guard)", () => {
    const bag = { "[)]": 42 };
    const f = (b = bag?.[/[)]/.source]) => b;
    expect(f()).toBe(42);
  });

  test("division after postfix increment (guard)", () => {
    let x = 10;
    const f = (a = x++ / 2) => a;
    expect(f()).toBe(5);
    expect(x).toBe(11);
  });

  test("division after a grouped operand (guard)", () => {
    const f = (b = (12) / 3) => b;
    expect(f()).toBe(4);
  });
});
