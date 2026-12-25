/*---
description: Under ASI a class member ends where TypeScript ends it, after a word that could be a modifier and before a decorator or a type parameter list
features: [automatic-semicolon-insertion, types-as-comments, class, decorators, class-fields-public]
---*/

const dec = (value: undefined, context: unknown): void => {};

describe("class member line breaks under ASI", () => {
  test("get alone on a line before a decorated member is a field", () => {
    class C {
      get
      @dec
      x = 1
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["get", "x"]);
    expect(instance.x).toBe(1);
  });

  test("set alone on a line before a decorated member is a field", () => {
    class C {
      set
      @dec
      x = 1
    }
    expect(Object.keys(new C())).toEqual(["set", "x"]);
  });

  test("static get alone on a line before a decorated member is a static field", () => {
    class C {
      static get
      @dec
      x = 1
    }
    expect(Object.keys(C)).toEqual(["get"]);
    expect(Object.keys(new C())).toEqual(["x"]);
  });

  test("get on a line before a name on the next is still a getter", () => {
    class C {
      get
      x() { return 2 }
    }
    expect(new C().x).toBe(2);
  });

  test("a name before a type parameter list on the next line is a generic method", () => {
    class C {
      foo
      <T>(value: T): T { return value }
    }
    expect(new C().foo(3)).toBe(3);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static, get and async before a type parameter list on the next line name a generic method", () => {
    class C {
      static
      <T>(value: T): T { return value }
      get
      <T>(value: T): T { return value }
      async
      <T>(value: T): T { return value }
    }
    const instance = new C();
    expect(instance.static(4)).toBe(4);
    expect(instance.get(5)).toBe(5);
    expect(instance.async(6)).toBe(6);
  });

  test("a TypeScript modifier alone on a line is a field", () => {
    class C {
      public
      x = 1
      readonly
      declare
      y = 2
    }
    expect(Object.keys(new C())).toEqual(["public", "x", "readonly", "declare", "y"]);
  });

  test("declare before a line break is a field, and a declare field ends at a line break", () => {
    class C {
      declare x: number
      declare
      y: string
    }
    expect(Object.keys(new C())).toEqual(["declare", "y"]);
  });

  test("static reaches across a line break to the modifiers after it", () => {
    class C {
      private static
      readonly x = 1
    }
    expect(Object.keys(C)).toEqual(["x"]);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("accessor get, then a generator on the next line", () => {
    class C { accessor get
      *gen() { yield 1; } }
    const c = new C();
    expect(c.get).toBe(undefined);
    expect([...c.gen()]).toEqual([1]);
  });
});
