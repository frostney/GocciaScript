/*---
description: Parentheses around an optional chain keep its reference and end the chain
features: [optional-chaining]
---*/

const receiver = () => ({
  value: 42,
  read() { return this?.value; },
  inner: { value: 7, read() { return this?.value; } },
});
const nothing = null;

describe("delete of a parenthesized optional chain", () => {
  test("deletes the property", () => {
    const o = { a: 1 };
    expect(delete (o?.a)).toBe(true);
    expect("a" in o).toBe(false);
  });

  test("deletes a computed property through two pairs of parentheses", () => {
    const o = { a: 1 };
    expect(delete ((o?.["a"]))).toBe(true);
    expect("a" in o).toBe(false);
  });

  test("deletes the last property of a longer chain", () => {
    const o = { x: { a: 1 } };
    expect(delete (o?.x.a)).toBe(true);
    expect("a" in o.x).toBe(false);
  });

  test("throws for a property that cannot be deleted", () => {
    const o = Object.freeze({ a: 1 });
    expect(() => delete (o?.a)).toThrow(TypeError);
  });

  test("is true when the chain short-circuits", () => {
    expect(delete (nothing?.x.a)).toBe(true);
  });

  test("of a comma expression deletes nothing", () => {
    const o = { a: 1 };
    expect(delete (0, o?.a)).toBe(true);
    expect("a" in o).toBe(true);
  });
});

describe("a call of a parenthesized optional chain", () => {
  test("keeps the this value through several pairs of parentheses", () => {
    const o = receiver();
    expect((((o?.inner.read)))()).toBe(7);
  });

  test("keeps a private method's this value", () => {
    class C {
      #value = 5;
      #read() { return this?.#value; }
      call(o) { return ((o?.#read))(); }
    }
    const c = new C();
    expect(c.call(c)).toBe(5);
  });

  test("evaluates the arguments before it rejects a short-circuited callee", () => {
    let evaluated = 0;
    expect(() => (nothing?.x.read)(evaluated++)).toThrow(TypeError);
    expect(evaluated).toBe(1);
  });

  test("that is optional itself is undefined when the chain short-circuits", () => {
    expect((nothing?.x.read)?.()).toBe(undefined);
  });

  test("does not evaluate a computed key the chain short-circuits past", () => {
    let evaluated = 0;
    expect((nothing?.x[evaluated++])?.()).toBe(undefined);
    expect(evaluated).toBe(0);
  });
});

describe("a parenthesized optional chain inside another chain", () => {
  test("short-circuits only itself in a computed key", () => {
    const o = { a: { undefined: () => 3 } };
    expect((o?.a[(nothing?.x)])?.()).toBe(3);
  });

  test("short-circuits only its callee in a computed key", () => {
    const o = { a: {} };
    expect(() => (o?.a[(nothing?.f)()])?.()).toThrow(TypeError);
  });

  test("as a tag leaves the enclosing chain's short-circuit in place", () => {
    let evaluated = 0;
    const o = receiver();
    expect(nothing?.a[(o?.read)`${evaluated++}`]).toBe(undefined);
    expect(evaluated).toBe(0);
  });

  test("as a tag gets its object as this in a computed key", () => {
    const o = receiver();
    const byAnswer = { 42: "found" };
    expect(byAnswer?.[(o?.read)`text`]).toBe("found");
  });

  test("leaves the enclosing chain's short-circuit in place", () => {
    let evaluated = 0;
    expect((nothing?.a[(nothing?.f)(evaluated++)])?.()).toBe(undefined);
    expect(evaluated).toBe(0);
  });
});

describe("a parenthesized call with an optional chain among its arguments", () => {
  const wrap = (value) => ({ value });

  test("goes on past the parentheses when the argument short-circuits", () => {
    expect((wrap(nothing?.x)).value).toBe(undefined);
  });

  test("goes on past the parentheses when the argument has a value", () => {
    expect((wrap(receiver()?.value)).value).toBe(42);
  });
});

describe("a parenthesized optional chain as a template tag", () => {
  test("gets the chain's object as this", () => {
    const o = receiver();
    expect((o?.read)`text`).toBe(42);
  });

  test("gets the last object of a longer chain as this", () => {
    const o = receiver();
    expect((o?.inner["read"])`text`).toBe(7);
  });

  test("evaluates the substitutions before it rejects a short-circuited tag", () => {
    let evaluated = 0;
    expect(() => (nothing?.x.read)`${evaluated++}`).toThrow(TypeError);
    expect(evaluated).toBe(1);
  });
});
