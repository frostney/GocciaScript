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

  test("lists prototype before a property added before its first use", () => {
    const f = new Function();
    f.foo = 1;
    expect(Reflect.ownKeys(f)).toEqual(["length", "name", "prototype", "foo"]);
  });
});
