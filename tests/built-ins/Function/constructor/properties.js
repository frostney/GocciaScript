/*---
description: Function constructor - function properties
features: [Function, unsafe-function-constructor]
---*/

describe("Function constructor properties", () => {
  test("length reflects parameter count", () => {
    expect(new Function().length).toBe(0);
    expect(new Function("return 1").length).toBe(0);
    expect(new Function("a", "return a").length).toBe(1);
    expect(new Function("a", "b", "return a + b").length).toBe(2);
  });

  test("name is 'anonymous'", () => {
    const f = new Function("return 1");
    expect(f.name).toBe("anonymous");
  });

  test("instanceof Function", () => {
    const f = new Function("return 1");
    expect(f instanceof Function).toBe(true);
  });

  test("typeof is 'function'", () => {
    const f = new Function("return 1");
    expect(typeof f).toBe("function");
  });

  test("toString preserves dynamic function wrapper shape", () => {
    const f = new Function("a", "b", "return a + b");
    expect(f.toString()).toBe("function anonymous(a,b\n) {\nreturn a + b\n}");
  });

  test("toString preserves line comments in dynamic parameters", () => {
    const f = new Function("value // comment", "return value;");
    expect(f.toString()).toBe("function anonymous(value // comment\n) {\nreturn value;\n}");
  });

  test("prototype is reported present by in and Reflect.has before it is read", () => {
    const f = new Function();
    expect("prototype" in f).toBe(true);
    expect(Reflect.has(f, "prototype")).toBe(true);
    expect("prototype" in Object.create(f)).toBe(true);
    expect(Reflect.has(Object.create(f), "prototype")).toBe(true);
    expect(Object.hasOwn(f, "prototype")).toBe(true);

    expect(typeof f.prototype).toBe("object");
    expect("prototype" in f).toBe(true);
    expect(Reflect.has(f, "prototype")).toBe(true);
  });

  test("prototype stays before properties added prior to first use", () => {
    const f1 = new Function();
    f1.foo = 1;
    expect(Object.getOwnPropertyNames(f1)).toEqual(["length", "name", "prototype", "foo"]);

    const f2 = new Function();
    f2.foo = 1;
    expect(Reflect.ownKeys(f2)).toEqual(["length", "name", "prototype", "foo"]);

    const f3 = new Function();
    f3.foo = 1;
    expect(Object.keys(Object.getOwnPropertyDescriptors(f3))).toEqual(["length", "name", "prototype", "foo"]);

    const f4 = new Function();
    f4.foo = 1;
    f4.prototype = { custom: 1 };
    expect(Reflect.ownKeys(f4)).toEqual(["length", "name", "prototype", "foo"]);

    const f5 = new Function();
    delete f5.length;
    Object.defineProperty(f5, "length", { value: 0, configurable: true });
    expect(Reflect.ownKeys(f5)).toEqual(["name", "prototype", "length"]);
  });
});
