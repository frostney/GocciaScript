/*---
description: In a JavaScript file an object literal's method takes type parameters as a class's method does, and a comparison beside a method named get, set or async keeps its meaning
features: [types-as-comments, async-await, generators, computed-property-names]
---*/

// Types as comments read type parameters in every extension; a valid
// JavaScript object literal has no '<' after a method's name, so none
// changes meaning.

describe("a generic method in an object literal in a JavaScript file", () => {
  test("plain, async, generator, computed, non-ASCII and escaped names", async () => {
    const k = "c";
    const o = {
      m<T>(x) {
        return x;
      },
      async a<T>(x) {
        return x;
      },
      *g<T>(x) {
        yield x;
      },
      [k]<T>(x) {
        return x + 1;
      },
      größe<T>(x) {
        return x * 2;
      },
      \u0065<T>(x) {
        return x * 3;
      },
      get<T>(x) {
        return x - 1;
      },
    };

    expect(o.m(4)).toBe(4);
    expect(await o.a(5)).toBe(5);
    expect(o.g(6).next().value).toBe(6);
    expect(o.c(1)).toBe(2);
    expect(o.größe(2)).toBe(4);
    expect(o.e(2)).toBe(6);
    expect(o.get(3)).toBe(2);
  });

  test("a comparison in a value beside methods named get, set and async", () => {
    const get = 1, set = 2, async = 3, b = 2;
    const o = { get: get < b, set: set < b, async: async < b, n: [get < b, async > b] };

    expect(o).toEqual({ get: true, set: false, async: false, n: [true, true] });
  });
});
