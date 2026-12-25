/*---
description: >
  A decorator is a name, names joined by ".", private names among them, one
  call of that, or an expression in parentheses (tc39/ecma262#2417,
  Decorators). Each of those decorates a class and its elements.
features: [decorators]
---*/

const seen = [];
const d = (value, context) => { seen.push(context.kind); };
const ns = { inner: { d }, default: d, make: (tag) => (value, context) => { seen.push(tag); } };

describe("what a decorator may be", () => {
  test("a name written with an escape", () => {
    seen.length = 0;
    @\u0064 class C {}
    expect(seen).toEqual(["class"]);
  });

  test("a line break after the @ and around the dots", () => {
    seen.length = 0;
    class C {
      @
      d m() {}
      @ns
        .inner
        .d x = 1;
    }
    expect(seen).toEqual(["method", "field"]);
  });

  test("names joined by dots, a keyword among them, and one call", () => {
    seen.length = 0;
    class C {
      @ns.inner.d a() {}
      @ns.default b() {}
      @ns.make("tag") c() {}
      @ns.make(...["spread"]) accessor e = 1;
    }
    expect(seen).toEqual(["method", "method", "tag", "spread"]);
  });

  test("any expression in parentheses", () => {
    seen.length = 0;
    const pick = true;
    @(pick ? d : null) class C {
      @(ns.make("call")) get g() { return 1; }
      @(ns.inner.d) #p = 1;
    }
    expect(seen).toEqual(["call", "field", "class"]);
  });

  test("a private name of the class around it", () => {
    const kinds = [];
    class Outer {
      static #dec = (value, context) => { kinds.push(context.kind); };
      static make() {
        return class {
          @Outer.#dec m() {}
          @Outer.#dec static s = 1;
        };
      }
    }
    Outer.make();
    expect(kinds).toEqual(["method", "field"]);
  });

  test("a computed member name after a decorator", () => {
    const names = [];
    const named = (value, context) => { names.push(context.name); };
    class C {
      @named ["computed"]() {}
      @named
      ["k" + 2] = 2;
      @ns.make("x")
      ["k" + 3] = 3;
    }
    expect(names).toEqual(["computed", "k2"]);
    const c = new C();
    expect(c.k2).toBe(2);
    expect(c.k3).toBe(3);
  });

  test("a class expression, and decorators on a static method and a private method", () => {
    seen.length = 0;
    const K = @d class {
      @d static m() {}
      @ns.inner.d #q() {}
    };
    expect(typeof K).toBe("function");
    expect(seen).toEqual(["method", "method", "class"]);
  });
});
