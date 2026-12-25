/*---
description: Decorator context object has correct properties for each element kind
features: [decorators]
---*/

describe("decorator context properties", () => {
  test("method context has correct properties", () => {
    let ctx;
    const capture = (v, c) => { ctx = c; };

    class C {
      @capture
      foo() {}
    }

    expect(ctx.kind).toBe("method");
    expect(ctx.name).toBe("foo");
    expect(ctx.static).toBe(false);
    expect(ctx.private).toBe(false);
    expect(typeof ctx.addInitializer).toBe("function");
    expect(typeof ctx.metadata).toBe("object");
  });

  test("static method context", () => {
    let ctx;
    const capture = (v, c) => { ctx = c; };

    class C {
      @capture
      static bar() {}
    }

    expect(ctx.kind).toBe("method");
    expect(ctx.name).toBe("bar");
    expect(ctx.static).toBe(true);
    expect(ctx.private).toBe(false);
  });

  test("field context has correct properties", () => {
    let ctx;
    const capture = (v, c) => { ctx = c; };

    class C {
      @capture
      x = 1;
    }

    expect(ctx.kind).toBe("field");
    expect(ctx.name).toBe("x");
    expect(ctx.static).toBe(false);
    expect(ctx.private).toBe(false);
  });

  test("static field context", () => {
    let ctx;
    const capture = (v, c) => { ctx = c; };

    class C {
      @capture
      static y = 2;
    }

    expect(ctx.kind).toBe("field");
    expect(ctx.name).toBe("y");
    expect(ctx.static).toBe(true);
  });

  test("a computed key's context names its property key, a string or a symbol", () => {
    const contexts = [];
    const capture = (v, c) => { contexts.push(c); };
    const tag = Symbol("tag");

    class C {
      @capture [1 + 1] = "field";
      @capture [3]() { return "method"; }
      @capture get [4]() { return "getter"; }
      @capture set [5](v) {}
      @capture accessor [6] = "accessor";
      @capture static [7] = "static";
      @capture [-0] = "zero";
      @capture [-1] = "negative";
      @capture [1.5] = "fraction";
      @capture [2n ** 64n] = "big";
      @capture [tag] = "symbol";
    }

    expect(contexts.map((c) => c.name)).toEqual([
      "2", "3", "4", "5", "6", "7", "0", "-1", "1.5", "18446744073709551616", tag,
    ]);
    const instance = new C();
    expect(contexts[0].access.get(instance)).toBe("field");
    expect(contexts[1].access.get(instance)()).toBe("method");
    expect(contexts[4].access.get(instance)).toBe("accessor");
    expect(contexts[0].access.has(instance)).toBe(true);
  });

  test("class decorator context has correct properties", () => {
    let ctx;
    const capture = (cls, c) => { ctx = c; };

    @capture
    class MyClass {}

    expect(ctx.kind).toBe("class");
    expect(ctx.name).toBe("MyClass");
    expect(typeof ctx.addInitializer).toBe("function");
    expect(typeof ctx.metadata).toBe("object");
  });
});
