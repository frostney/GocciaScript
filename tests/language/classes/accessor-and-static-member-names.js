/*---
description: Class members named accessor or static before closing braces, and modifier guards
features: [class, class-fields-public, class-static-block, decorators, async-await, generators]
---*/

describe("class members named accessor and modifier guards", () => {
  test("instance field named accessor directly before closing brace", () => {
    class C { accessor }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
    expect(Object.getOwnPropertyNames(C.prototype)).toEqual(["constructor"]);
    expect(Object.keys(C)).toEqual([]);
  });

  test("class expression instance field named accessor directly before closing brace", () => {
    const C = class { accessor };
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
    expect(Object.keys(C)).toEqual([]);
  });

  test("static field named accessor directly before closing brace", () => {
    class C { static accessor }
    const instance = new C();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual(["accessor"]);
    expect(C.accessor).toBeUndefined();
    expect(Object.getOwnPropertyNames(C.prototype)).toEqual(["constructor"]);
  });

  test("class expression static field named accessor directly before closing brace", () => {
    const C = class { static accessor };
    const instance = new C();
    expect(Object.keys(instance)).toEqual([]);
    expect(Object.keys(C)).toEqual(["accessor"]);
    expect(C.accessor).toBeUndefined();
  });

  test("accessor followed by a real member stays an instance auto-accessor", () => {
    class C {
      accessor x = 1;
    }
    const instance = new C();
    const descriptor = Object.getOwnPropertyDescriptor(C.prototype, "x");
    expect(typeof descriptor.get).toBe("function");
    expect(typeof descriptor.set).toBe("function");
    expect(instance.x).toBe(1);
    instance.x = 2;
    expect(instance.x).toBe(2);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static accessor followed by a real member stays a static auto-accessor", () => {
    class C {
      static accessor x = 1;
    }
    const descriptor = Object.getOwnPropertyDescriptor(C, "x");
    expect(typeof descriptor.get).toBe("function");
    expect(typeof descriptor.set).toBe("function");
    expect(C.x).toBe(1);
    C.x = 3;
    expect(C.x).toBe(3);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("accessor before a field named accessor stays an instance auto-accessor", () => {
    class C {
      accessor accessor = 4;
    }
    const instance = new C();
    const descriptor = Object.getOwnPropertyDescriptor(C.prototype, "accessor");
    expect(typeof descriptor.get).toBe("function");
    expect(instance.accessor).toBe(4);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("static accessor before a field named accessor stays a static auto-accessor", () => {
    class C {
      static accessor accessor = 5;
    }
    const descriptor = Object.getOwnPropertyDescriptor(C, "accessor");
    expect(typeof descriptor.get).toBe("function");
    expect(C.accessor).toBe(5);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("instance field named accessor before semicolon", () => {
    class C {
      accessor;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
  });

  test("instance field named accessor with initializer", () => {
    class C {
      accessor = 6;
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBe(6);
  });

  test("instance method named accessor", () => {
    class C {
      accessor() {
        return 7;
      }
    }
    const instance = new C();
    expect(instance.accessor()).toBe(7);
    expect(Object.keys(instance)).toEqual([]);
  });

  test("instance field named accessor followed by line break and closing brace", () => {
    class C {
      accessor
    }
    const instance = new C();
    expect(Object.keys(instance)).toEqual(["accessor"]);
    expect(instance.accessor).toBeUndefined();
  });

  test("static async method stays a static async method", async () => {
    class C {
      static async m() {
        return 8;
      }
    }
    expect(await C.m()).toBe(8);
    expect(Object.keys(new C())).toEqual([]);
  });

  test("static getter stays a static getter", () => {
    class C {
      static get x() {
        return 9;
      }
    }
    const descriptor = Object.getOwnPropertyDescriptor(C, "x");
    expect(typeof descriptor.get).toBe("function");
    expect(C.x).toBe(9);
  });

  test("static generator method stays a static generator", () => {
    class C {
      static *g() {
        yield 10;
      }
    }
    expect(C.g().next().value).toBe(10);
  });

  test("static block stays a static block", () => {
    let ran = 0;
    class C {
      static {
        ran = 11;
      }
    }
    expect(ran).toBe(11);
    expect(Object.keys(new C())).toEqual([]);
  });
});
