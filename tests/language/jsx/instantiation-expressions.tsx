/*---
description: In .tsx a value's type arguments without a call close only before a token that no operand starts with, so every comparison that runs stays one
features: [jsx, types-as-comments]
---*/

const createElement = (tag, props, ...children) => ({ tag, props, children });

describe("a value's type arguments in .tsx", () => {
  const tag = (...v) => "tag" + v.length;
  const a = 1;
  const b = 2;
  const c = 0;

  test("are dropped before a token that cannot start an operand", () => {
    const t = tag<string>;
    const list = [tag<string>];
    const text = `${tag<string>}`.length > 0;

    expect(t).toBe(tag);
    expect(list[0]).toBe(tag);
    expect(text).toBe(true);
    expect(tag<string> || 1).toBe(tag);
    expect(tag<string> ? "yes" : "no").toBe("yes");
    expect(tag<string>?.("x")).toBe("tag1");
  });

  test("keep the comparison before an operand on the next line", () => {
    // prettier-ignore
    const r = a < b >
      c;

    expect(r).toBe(true);
  });

  test("keep the comparison before [ on the next line", () => {
    // prettier-ignore
    const r = a < b >
      [0];

    expect(r).toBe(true);
  });

  test("keep the comparison before a regular expression", () => {
    // prettier-ignore
    const r = a < b > /x/g.lastIndex;

    expect(r).toBe(true);
  });

  test("keep the comparison before a name on the same line", () => {
    const as = 0;
    const satisfies = 0;

    // prettier-ignore
    expect(a < b > as).toBe(true);
    // prettier-ignore
    expect(a < b > satisfies).toBe(true);
  });
});
