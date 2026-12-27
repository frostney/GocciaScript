/*---
description: A method in an object literal takes type parameters as a class method does, and they are erased; a getter or setter takes none
features: [types-as-comments, async-await, generators, async-iteration, computed-property-names]
---*/

// TypeScript 5.9.3 reads a method's type parameters in an object literal as
// in a class body (parseMethodDeclaration); the type parameters of a getter
// or setter are its checker's error (TS1094), which stays a SyntaxError here
// (scripts/test-cli-parser.ts).

describe("a generic method in an object literal", () => {
  test("plain, async, generator and async generator methods", async () => {
    const o = {
      m<T>(x: T): T {
        return x;
      },
      async a<T>(x: T): Promise<T> {
        return x;
      },
      *g<T>(x: T): Generator<T> {
        yield x;
      },
      async *ag<T>(x: T): AsyncGenerator<T> {
        yield x;
      },
    };

    expect(o.m(4)).toBe(4);
    expect(await o.a(5)).toBe(5);
    expect(o.g(6).next().value).toBe(6);
    expect((await o.ag(7).next()).value).toBe(7);
  });

  test("constraints, defaults, modifiers and a generic function type", () => {
    const o = {
      pick<const K extends string, V = number>(k: K, v: V): [K, V] {
        return [k, v];
      },
      wrap<in out T, F extends Array<<U>(u: U) => U> = []>(x: T, fs?: F): T {
        return x;
      },
    };

    expect(o.pick("k", 1)).toEqual(["k", 1]);
    expect(o.wrap("w")).toBe("w");
  });

  test("computed, string, number and escaped names", () => {
    const key = "dyn";
    let reads = 0;
    const named = () => {
      reads++;
      return "once";
    };
    const o = {
      [key]<T>(x: T): T {
        return x;
      },
      [named()]<T>(x: T): T {
        return x;
      },
      "quoted name"<T>(x: T): T {
        return x;
      },
      42<T>(x: T): T {
        return x;
      },
      \u006Dx<T>(x: T): T {
        return x;
      },
      größe<T>(x: T): T {
        return x;
      },
    };

    expect(o.dyn(1)).toBe(1);
    expect(o.once(2)).toBe(2);
    expect(reads).toBe(1);
    expect(o["quoted name"](3)).toBe(3);
    expect(o[42](4)).toBe(4);
    expect(o.mx(5)).toBe(5);
    expect(o.größe(6)).toBe(6);
  });

  test("methods named get, set, async, static and await", async () => {
    const o = {
      get<T>(x: T): T {
        return x;
      },
      set<T>(x: T): T {
        return x;
      },
      async<T>(x: T): T {
        return x;
      },
      static<T>(x: T): T {
        return x;
      },
      await<T>(x: T): T {
        return x;
      },
      async get<T>(x: T): Promise<T> {
        return x;
      },
    };

    expect([o.set(2), o.async(3), o.static(4), o.await(5)]).toEqual([2, 3, 4, 5]);
    expect(await o.get(1)).toBe(1);
  });

  test("a type parameter list on the line after the name", () => {
    const o = {
      m
      <T>(x: T): T {
        return x;
      },
    };

    expect(o.m(8)).toBe(8);
  });

  test("the method is a method: it has no prototype and super works", () => {
    const base = {
      hi(): string {
        return "base";
      },
    };
    const o = {
      __proto__: base,
      hi<T>(): string {
        return "o+" + super.hi();
      },
    };

    expect(o.hi()).toBe("o+base");
    expect(Object.prototype.hasOwnProperty.call(o.hi, "prototype")).toBe(false);
  });
});

describe("what looks like a generic method keeps its meaning", () => {
  test("comparisons in property values", () => {
    const b = 1;
    const c = 2;
    const e = 3;
    const f = 0;
    const o = { a: b < c, d: e > (f) };

    expect(o).toEqual({ a: true, d: true });
  });

  test("shorthand with a default in a pattern", () => {
    let a = 0;
    let b = 0;
    ({ a = 1, b = a < 2 ? 3 : 4 } = {});

    expect([a, b]).toEqual([1, 3]);
  });

  test("a getter and a setter named by a word", () => {
    let stored = 0;
    const o = {
      get value(): number {
        return stored;
      },
      set value(v: number) {
        stored = v;
      },
    };
    o.value = 9;

    expect(o.value).toBe(9);
  });
});
