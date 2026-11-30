/*---
description: A failed property write in strict code names the step that refused it
features: [strict-mode, Object.preventExtensions, Object.freeze, Proxy]
---*/

const messageOf = (fn) => {
  try {
    fn();
  } catch (e) {
    expect(e instanceof TypeError).toBe(true);
    return e.message;
  }
  throw new Error("expected a TypeError");
};

describe("failed property write messages", () => {
  test("adding a property to a non-extensible object", () => {
    const o = Object.preventExtensions({ a: 1 });
    expect(messageOf(() => { o.b = 2; })).toBe("Cannot add property b, object is not extensible");
    expect(messageOf(() => { o["c"] = 2; })).toBe("Cannot add property c, object is not extensible");
    expect("b" in o).toBe(false);
  });

  test("adding a property to a sealed or frozen object", () => {
    expect(messageOf(() => { Object.seal({}).x = 1; })).toBe("Cannot add property x, object is not extensible");
    expect(messageOf(() => { Object.freeze({}).x = 1; })).toBe("Cannot add property x, object is not extensible");
    expect(messageOf(() => { Object.freeze([])[0] = 1; })).toBe("Cannot add property 0, object is not extensible");
  });

  test("writing a read-only own data property", () => {
    const o = Object.freeze({ a: 1 });
    expect(messageOf(() => { o.a = 2; })).toBe("Cannot assign to read only property 'a' of object");
    const d = Object.defineProperty({}, "k", { value: 1 });
    expect(messageOf(() => { d.k = 2; })).toBe("Cannot assign to read only property 'k' of object");
    expect(messageOf(() => { Object.freeze([1])[0] = 2; })).toBe("Cannot assign to read only property '0' of object");
  });

  test("writing a read-only data property the object inherits", () => {
    const base = Object.freeze({ a: 1 });
    const o = Object.create(base);
    expect(messageOf(() => { o.a = 2; })).toBe("Cannot assign to read only property 'a' of object");
  });

  test("an inherited read-only property wins over a non-extensible receiver", () => {
    const o = Object.preventExtensions(Object.create(Object.freeze({ a: 1 })));
    expect(messageOf(() => { o.a = 2; })).toBe("Cannot assign to read only property 'a' of object");
  });

  test("writing an own accessor without a setter", () => {
    const o = { get x() { return 1; } };
    expect(messageOf(() => { o.x = 2; })).toBe("Cannot set property x of [object Object] which has only a getter");
  });

  test("writing an inherited accessor without a setter", () => {
    const o = Object.create({ get x() { return 1; } });
    expect(messageOf(() => { o.x = 2; })).toBe("Cannot set property x of [object Object] which has only a getter");
  });

  test("a getter-only accessor wins over a non-extensible receiver", () => {
    const o = Object.preventExtensions(Object.create({ get x() { return 1; } }));
    expect(messageOf(() => { o.x = 2; })).toBe("Cannot set property x of [object Object] which has only a getter");
  });

  test("a class instance writing a getter-only accessor", () => {
    class C { get v() { return 1; } }
    expect(messageOf(() => { new C().v = 2; })).toBe("Cannot set property v of [object Object] which has only a getter");
  });

  test("a proxy whose set trap returns false", () => {
    const p = new Proxy({}, { set() { return false; } });
    expect(messageOf(() => { p.x = 1; })).toBe("'set' on proxy: trap returned falsish for property 'x'");
    const child = Object.create(p);
    expect(messageOf(() => { child.y = 1; })).toBe("'set' on proxy: trap returned falsish for property 'y'");
  });

  test("a string object's characters keep the read-only text", () => {
    expect(messageOf(() => { Object("abc")[0] = "x"; })).toBe("Cannot assign to read only property '0' of object");
    expect(messageOf(() => { Object("abc").length = 1; })).toBe("Cannot assign to read only property 'length' of object");
  });

  test("a successful write throws nothing", () => {
    const o = { a: 1 };
    o.a = 2;
    o.b = 3;
    expect(o.a).toBe(2);
    expect(o.b).toBe(3);
  });
});
