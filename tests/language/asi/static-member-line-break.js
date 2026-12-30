/*---
description: Line breaks after static continue the static class member under ASI
features: [automatic-semicolon-insertion, class, class-fields-public, class-fields-private, class-static-block, decorators]
---*/

describe("static class members across a line break under ASI", () => {
  test("static field with initializer", () => {
    class C {
      static
      x = 1
    }
    const instance = new C();
    expect(C.x).toBe(1);
    expect(instance.x).toBeUndefined();
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static field without initializer", () => {
    class C {
      static
      x
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(C, "x")).toBe(true);
    expect(C.x).toBeUndefined();
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static method", () => {
    class C {
      static
      m() {
        return 3;
      }
    }
    const instance = new C();
    expect(C.m()).toBe(3);
    expect(instance.m).toBeUndefined();
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static getter", () => {
    class C {
      static
      get x() {
        return 7;
      }
    }
    const instance = new C();
    expect(C.x).toBe(7);
    expect(instance.x).toBeUndefined();
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static setter", () => {
    let recorded = 0;
    class C {
      static
      set x(value) {
        recorded = value;
      }
    }
    C.x = 11;
    const instance = new C();
    expect(recorded).toBe(11);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static async method", async () => {
    class C {
      static
      async m() {
        return 13;
      }
    }
    const instance = new C();
    expect(await C.m()).toBe(13);
    expect(instance.m).toBeUndefined();
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static async generator method", async () => {
    class C {
      static
      async *g() {
        yield 17;
      }
    }
    const items = [];
    for await (const item of C.g()) {
      items.push(item);
    }
    expect(items).toEqual([17]);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static generator method", () => {
    class C {
      static
      *g() {
        yield 19;
      }
    }
    expect([...C.g()]).toEqual([19]);
    expect(new C().g).toBeUndefined();
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static initialization block", () => {
    let ran = 0;
    class C {
      static
      {
        ran = 23;
      }
    }
    expect(ran).toBe(23);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static computed field", () => {
    const key = "computed";
    class C {
      static
      [key] = 29
    }
    const instance = new C();
    expect(C.computed).toBe(29);
    expect(instance.computed).toBeUndefined();
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static computed method", () => {
    const key = "call";
    class C {
      static
      [key]() {
        return 31;
      }
    }
    expect(C.call()).toBe(31);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static private field", () => {
    class C {
      static
      #x = 37
      static read() {
        return C.#x;
      }
    }
    expect(C.read()).toBe(37);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static private method", () => {
    class C {
      static
      #m() {
        return 41;
      }
      static call() {
        return C.#m();
      }
    }
    expect(C.call()).toBe(41);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static auto-accessor", () => {
    class C {
      static
      accessor x = 43
    }
    const instance = new C();
    expect(C.x).toBe(43);
    C.x = 47;
    expect(C.x).toBe(47);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static followed by multi-line comment line break", () => {
    class C {
      static /*
      */ x = 53
    }
    expect(C.x).toBe(53);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("decorated static field across line breaks", () => {
    const seen = [];
    const dec = (_value, context) => {
      seen.push([context.kind, context.name, context.static]);
    };
    class C {
      @dec
      static
      x = 59
    }
    expect(C.x).toBe(59);
    expect(seen).toEqual([["field", "x", true]]);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static followed by line break then static then line break then field", () => {
    class C {
      static
      static
      x = 61
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(C, "static")).toBe(true);
    expect(C.static).toBeUndefined();
    expect(C.x).toBeUndefined();
    expect(instance.x).toBe(61);
    expect(Object.keys(instance)).toEqual(["x"]);
  });

  test("static followed by line break then static field with initializer", () => {
    class C {
      static
      static = 67
    }
    expect(C.static).toBe(67);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static followed by line break then static method named static", () => {
    class C {
      static
      static() {
        return 71;
      }
    }
    expect(C.static()).toBe(71);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static followed by line break then async with line break keeps async restriction", () => {
    class C {
      static
      async
      m() {
        return 73;
      }
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(C, "async")).toBe(true);
    expect(C.async).toBeUndefined();
    expect(C.m).toBeUndefined();
    expect(instance.m()).toBe(73);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static followed by line break then async with parameter list on next line", () => {
    class C {
      static
      async
      () {
        return 79;
      }
    }
    expect(C.async()).toBe(79);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static followed by line break then accessor with line break keeps accessor restriction", () => {
    class C {
      static
      accessor
      x = 83
    }
    const instance = new C();
    expect(Object.prototype.hasOwnProperty.call(C, "accessor")).toBe(true);
    expect(C.accessor).toBeUndefined();
    expect(instance.x).toBe(83);
    expect(Object.keys(instance)).toEqual(["x"]);
  });
});

describe("class members named static or accessor under ASI", () => {
  test("accessor before static and a field on the next line is an accessor named static", () => {
    class C {
      accessor static
      x = 1
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["x"]);
    expect(Object.getOwnPropertyNames(C.prototype)).toContain("static");
    expect(instance.static).toBeUndefined();
  });

  test("accessor before get and a method on the next line is an accessor named get", () => {
    class C {
      accessor get
      x() { return 2; }
    }
    const instance = new C();
    expect(instance.x()).toBe(2);
    expect(Object.getOwnPropertyNames(C.prototype)).toContain("get");
  });

  test("field named static before closing brace on same line", () => {
    class C { static }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBeUndefined();
  });

  test("field named static before closing brace on next line", () => {
    class C {
      static
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBeUndefined();
  });

  test("field named static with semicolon", () => {
    class C {
      static;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static"]);
    expect(instance.static).toBeUndefined();
  });

  test("field named static with initializer", () => {
    class C {
      static = 89
    }
    const instance = new C();
    expect(instance.static).toBe(89);
    expect(Object.keys(instance)).toEqual(["static"]);
  });

  test("field named static with initializer on next line", () => {
    class C {
      static
      = 97
    }
    const instance = new C();
    expect(instance.static).toBe(97);
    expect(Object.keys(instance)).toEqual(["static"]);
  });

  test("method named static with parameter list on next line", () => {
    class C {
      static
      () {
        return 101;
      }
    }
    const instance = new C();
    expect(instance.static()).toBe(101);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("field named static ended by ASI before decorated member", () => {
    const seen = [];
    const dec = (_value, context) => {
      seen.push([context.kind, context.name, context.static]);
    };
    class C {
      static
      @dec
      x = 103
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["static", "x"]);
    expect(instance.static).toBeUndefined();
    expect(instance.x).toBe(103);
    expect(seen).toEqual([["field", "x", false]]);
  });

  test("unicode-escaped static followed by line break is an instance field", () => {
    class C {
      \u0073tatic
      x = 107
    }
    const instance = new C();
    expect(C.x).toBeUndefined();
    expect(Object.keys(instance)).toEqual(["static", "x"]);
    expect(instance.x).toBe(107);
  });

  test("accessor followed by line break keeps its line-break restriction", () => {
    class C {
      accessor
      x = 109
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor", "x"]);
    expect(instance.accessor).toBeUndefined();
    expect(instance.x).toBe(109);
  });

  test("static accessor followed by line break keeps its line-break restriction", () => {
    class C {
      static accessor
      x = 113
    }
    const instance = new C();
    expect(Object.keys(C)).toEqual(["accessor"]);
    expect(C.accessor).toBeUndefined();
    expect(Object.keys(instance)).toEqual(["x"]);
    expect(instance.x).toBe(113);
  });

  test("method named accessor with parameter list on next line", () => {
    class C {
      accessor
      () {
        return 127;
      }
    }
    const instance = new C();
    expect(instance.accessor()).toBe(127);
    expect(Object.keys(instance)).toEqual([]);
  });
});
