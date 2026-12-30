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

  test("the context of a member whose computed key is an integer names it by a string", () => {
    const names = [];
    const record = (v, c) => { names.push(c.name); };

    class C {
      @record [1 + 1] = "field";
      @record [3]() {}
      @record get [4]() { return "getter"; }
      @record set [5](v) {}
      @record accessor [6] = "accessor";
      @record static [7] = "static";
      @record [-1] = "negative";
      @record [2 ** 31 - 1] = "largest int32";
    }

    expect(names).toEqual(["2", "3", "4", "5", "6", "7", "-1", "2147483647"]);
  });

  test("the context of a member with any other computed or literal key names it by its property key", () => {
    const names = [];
    const record = (v, c) => { names.push(c.name); };
    const tag = Symbol("tag");

    class C {
      @record [-0] = "zero";
      @record [1.5] = "fraction";
      @record [2 ** 31] = "past int32";
      @record [2n ** 64n] = "big";
      @record [tag] = "symbol";
      @record 5 = "literal";
      @record 0x10() {}
    }

    expect(names).toEqual(["0", "1.5", "2147483648", "18446744073709551616", tag, "5", "16"]);
  });

  test("access reaches a member whose computed key is an integer", () => {
    const access = {};
    const record = (v, c) => { access[c.kind] = c.access; };

    class C {
      @record [1 + 1] = "field";
      @record [3]() { return "method"; }
      @record accessor [6] = "accessor";
    }

    const instance = new C();
    expect(access.field.has(instance)).toBe(true);
    expect(access.field.get(instance)).toBe("field");
    expect(access.method.get(instance)()).toBe("method");
    expect(access.accessor.get(instance)).toBe("accessor");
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
