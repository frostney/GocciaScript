/*---
description: Class members named accessor before a closing brace, a semicolon, an initializer or a parameter list, and auto-accessors before a field named accessor
features: [class, class-fields-public, decorators]
---*/

describe("class members named accessor", () => {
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
});
