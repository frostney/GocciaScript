/*---
description: A `<` after the `?` that follows a member's name opens the optional method's type parameter list, on the same line and the next, while an element after a conditional's `?` is still an element
features: [jsx, types-as-comments, decorators]
---*/

const createElement = (tag: unknown) => tag;
const k = "kk";

// prettier-ignore
test("an optional method's type parameters in a class, whatever its name, modifiers and decorators", () => {
  class M {
    m?<T>(t: T): T { return t; }
    static s?<T>(t: T): T { return t; }
    async a?<T>(t: T): Promise<T> { return t; }
    "q"?<T>(t: T): T { return t; }
    1?<T>(t: T): T { return t; }
    [k]?<T>(t: T): T { return t; }
    #p?<T>(t: T): T { return t; }
    @((f) => f) d?<T>(t: T): T { return t; }
    n?
    <T>(t: T): T { return t; }
    o(): void {}
    [k + "o"]?<T>(t: T): T { return t; }
    callPrivate<T>(t: T): T { return this.#p(t); }
  }
  const m = new M();
  expect([m.m(1), M.s(2), m.q(3), m[1](4), m[k](5), m.n(6), m.callPrivate(7), m.d(8), m[k + "o"](9)]).toEqual([1, 2, 3, 4, 5, 6, 7, 8, 9]);
});

// prettier-ignore
test("an optional method signature in an interface, an object type and an abstract class", () => {
  interface I {
    m?<T>(t: T): T;
    [Symbol.iterator]?<T>(t: T): T;
    n?
    <T>(t: T): T;
  }
  type L = { m?<T>(t: T): T; <T>(t: T): T; new <T>(t: T): T };
  abstract class A {
    abstract m?<T>(t: T): T;
  }
  class B extends A {}
  const i: I = {};
  const l = null as unknown as L;
  expect([typeof i, l, new B() instanceof A]).toEqual(["object", null, true]);
});

test("an element after a conditional's `?` is still an element", () => {
  const ok = true;
  class C {
    tag = ok ? <b /> : <i />;
    other = ok
      ? <u />
      : <s />;
  }
  const o = { a: ok ? <em /> : null };
  expect([new C().tag, new C().other, o.a]).toEqual(["b", "u", "em"]);
});
