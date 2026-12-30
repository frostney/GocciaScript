/*---
description: Type arguments on a value that no call follows (TypeScript's instantiation expression) are erased, and close where TypeScript closes them
features: [types-as-comments]
---*/

describe("type arguments without a call", () => {
  const tag = (value?: unknown) => `tag:${value}`;
  const a = { b: tag };
  const f = (...values: unknown[]) => values.length;
  class Box<T, U = T> {
    label?: T;
    other?: U;

    valueOf(): number {
      return 10;
    }
  }

  test("after a name, the value alone", () => {
    const t = tag<string>;

    expect(t).toBe(tag);
  });

  test("after a member", () => {
    const t = a.b<string>;

    expect(t).toBe(tag);
  });

  test("in parentheses that a call follows", () => {
    const t = (tag<string>)("x");

    expect(t).toBe("tag:x");
  });

  test("in an array, an argument list and a template's substitution", () => {
    const list = [tag<string>];
    const count = f(tag<string>, 1);
    const text = `${tag<string>("y")}|${typeof tag<number>}`;

    expect(list[0]).toBe(tag);
    expect(count).toBe(2);
    expect(text).toBe("tag:y|function");
  });

  test("in parentheses after new and after extends", () => {
    const box = new (Box<string, boolean>)();
    class D extends (Box<string>) {}

    expect(box instanceof Box).toBe(true);
    expect(new D() instanceof Box).toBe(true);
  });

  test("as an arrow function's body", () => {
    const g = () => tag<string>;

    expect(g()).toBe(tag);
  });

  test("before ?. and a call or an index", () => {
    const list = [tag];
    const called = tag<string>?.("x");
    const indexed = list<number>?.[0];

    expect(called).toBe("tag:x");
    expect(indexed).toBe(tag);
  });

  test("before a binary operator", () => {
    expect(tag<string> || 1).toBe(tag);
    expect(tag<string> && 1).toBe(1);
    expect(tag<string> ?? 1).toBe(tag);
    expect(tag<string> instanceof Function).toBe(true);
    expect(tag<string> === tag).toBe(true);
    expect(new Box<number>().valueOf<string> instanceof Function).toBe(true);
  });

  test("before *, and before / on the next line, which apply to the value", () => {
    const ten = new Box<number>();
    // prettier-ignore
    const half = ten.valueOf()<number>
      / 2;

    expect([half, ten.valueOf()<number> * 2]).toEqual([5, 20]);
  });

  test("before as and satisfies", () => {
    const t = tag<string> as unknown;
    const u = tag<string> satisfies unknown;

    expect(t).toBe(tag);
    expect(u).toBe(tag);
  });

  test("before ? and : of a conditional", () => {
    const t = tag<string> ? 1 : 2;
    const u = t === 1 ? tag<number> : tag<string>;

    expect(t).toBe(1);
    expect(u).toBe(tag);
  });

  test("before a line break and [, which indexes the value", () => {
    const list = ["zero"];
    // prettier-ignore
    const first = list<string>
    [0];

    expect(first).toBe("zero");
  });

  test("before an operand on the next line, in an argument list", () => {
    // prettier-ignore
    const count = f(tag<string>
    , 2);

    expect(count).toBe(2);
  });

  test("with lists that hold lists, closed by >>", () => {
    const t = tag<Map<string, Array<number>>>;
    const u = tag<Box<Box<string>>> ? "yes" : "no";

    expect(t).toBe(tag);
    expect(u).toBe("yes");
  });
});

describe("a '<' that stays a comparison", () => {
  const tag = 1;
  const string = 2;

  test("before -, + and an operand on the same line", () => {
    // prettier-ignore
    expect([tag < string > -1, tag < string > +1, 1 < 2 > 3, tag < string > tag]).toEqual([true, false, false, false]);
  });

  test("before a token that starts with >", () => {
    // prettier-ignore
    expect([tag < string >= 1, tag < string >> 1, tag < string >>> 1]).toEqual([true, false, false]);
  });

  test("with an expression between the angles", () => {
    const b = 3;

    // prettier-ignore
    expect(tag < b + 1 > (0)).toBe(true);
  });

  test("before a number that starts with .", () => {
    // prettier-ignore
    expect(tag < string > .5).toBe(true);
  });

  test("before a regular expression on the same line", () => {
    // prettier-ignore
    expect([tag < string > /x/.test("x"), tag < string > /x/g.lastIndex]).toEqual([false, true]);
  });

  test("before [ on the same line", () => {
    // prettier-ignore
    expect([tag < string > [0]]).toEqual([true]);
  });
});
