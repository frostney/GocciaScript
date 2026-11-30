/*---
description: A failed property write in strict code names the step that refused it
features: [strict-mode, Object.preventExtensions, Object.freeze, Proxy, Goccia.gc]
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
    expect(messageOf(() => { o.b = 2; })).toBe("Cannot add property 'b', object is not extensible");
    expect(messageOf(() => { o["c"] = 2; })).toBe("Cannot add property 'c', object is not extensible");
    expect("b" in o).toBe(false);
  });

  test("adding a property to a sealed or frozen object", () => {
    expect(messageOf(() => { Object.seal({}).x = 1; })).toBe("Cannot add property 'x', object is not extensible");
    expect(messageOf(() => { Object.freeze({}).x = 1; })).toBe("Cannot add property 'x', object is not extensible");
    expect(messageOf(() => { Object.freeze([])[0] = 1; })).toBe("Cannot add property '0', object is not extensible");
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
    expect(messageOf(() => { o.x = 2; })).toBe("Cannot set property x of #<Object> which has only a getter");
  });

  test("writing an inherited accessor without a setter", () => {
    const o = Object.create({ get x() { return 1; } });
    expect(messageOf(() => { o.x = 2; })).toBe("Cannot set property x of #<Object> which has only a getter");
  });

  test("a getter-only accessor wins over a non-extensible receiver", () => {
    const o = Object.preventExtensions(Object.create({ get x() { return 1; } }));
    expect(messageOf(() => { o.x = 2; })).toBe("Cannot set property x of #<Object> which has only a getter");
  });

  test("a class instance writing a getter-only accessor", () => {
    class C { get v() { return 1; } }
    expect(messageOf(() => { new C().v = 2; })).toBe("Cannot set property v of #<C> which has only a getter");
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

  test("a writable inherited property on a non-extensible receiver is not what refused the write", () => {
    const o = Object.preventExtensions(Object.create({ a: 1 }));
    expect(messageOf(() => { o.a = 2; })).toBe("Cannot add property 'a', object is not extensible");
  });

  test("a prototype's element does not refuse a write to a non-extensible receiver", () => {
    const o = Object.preventExtensions(Object.create([1]));
    expect(messageOf(() => { o[0] = 2; })).toBe("Cannot add property '0', object is not extensible");
  });

  test("a typed array on the chain answers only its numeric keys", () => {
    const o = Object.preventExtensions(Object.create(new Uint8Array(1)));
    expect(messageOf(() => { o.foo = 1; })).toBe("Cannot add property 'foo', object is not extensible");
  });

  test("ordinary keys of a non-extensible typed array and a non-extensible String object", () => {
    expect(messageOf(() => { Object.preventExtensions(new Uint8Array(1)).foo = 1; })).toBe(
      "Cannot add property 'foo', object is not extensible"
    );
    expect(messageOf(() => { Object.preventExtensions(new String("a")).foo = 1; })).toBe(
      "Cannot add property 'foo', object is not extensible"
    );
  });

  test("a getter-only property on a typed array", () => {
    const t = Object.defineProperty(new Uint8Array(1), "g", { get() { return 1; } });
    expect(messageOf(() => { t.g = 1; })).toBe("Cannot set property g of #<Uint8Array> which has only a getter");
  });

  test("a frozen array's length and an index past a read-only length", () => {
    expect(messageOf(() => { Object.freeze([1, 2]).length = 0; })).toBe(
      "Cannot assign to read only property 'length' of object"
    );
    const a = [1];
    Object.defineProperty(a, "length", { writable: false });
    expect(messageOf(() => { a[5] = 1; })).toBe("Cannot assign to read only property 'length' of object");
  });

  test("a proxy without a trap reports the target's reason", () => {
    expect(messageOf(() => { new Proxy(Object.freeze({ a: 1 }), {}).a = 2; })).toBe(
      "Cannot assign to read only property 'a' of object"
    );
    expect(messageOf(() => { new Proxy(Object.preventExtensions({}), {}).b = 2; })).toBe(
      "Cannot add property 'b', object is not extensible"
    );
    expect(messageOf(() => { new Proxy({ get g() { return 1; } }, {}).g = 2; })).toBe(
      "Cannot set property g of #<Object> which has only a getter"
    );
    expect(messageOf(() => { Object.setPrototypeOf(new Proxy(Object.preventExtensions({}), {}), {}); })).toBe(
      "#<Object> is not extensible"
    );
    const a = {};
    const b = Object.create(a);
    expect(messageOf(() => { Object.setPrototypeOf(new Proxy(a, {}), b); })).toBe("Cyclic __proto__ value");
  });

  test("a trap that collects garbage before it refuses the write", () => {
    const p = new Proxy({}, {
      set() {
        Array.from({ length: 20000 }, (_, i) => ({ i }));
        Goccia.gc();
        Goccia.gc();
        return false;
      },
      setPrototypeOf() {
        Goccia.gc();
        Goccia.gc();
        return false;
      },
    });
    expect(messageOf(() => { p.x = 1; })).toBe("'set' on proxy: trap returned falsish for property 'x'");
    expect(messageOf(() => { Object.setPrototypeOf(p, {}); })).toBe("'setPrototypeOf' on proxy: trap returned falsish");
  });

  test("a valueOf that collects garbage and freezes the array before the length write fails", () => {
    const a = [1, 2, 3];
    const len = { valueOf() { Goccia.gc(); Goccia.gc(); Object.freeze(a); return 1; } };
    expect(messageOf(() => { a.length = len; })).toBe("Cannot assign to read only property 'length' of object");
  });

  test("a failure inside a trap does not leak its reason into the outer failure", () => {
    const frozen = Object.freeze({ k: 1 });
    const p = new Proxy({}, {
      set() {
        try { frozen.k = 2; } catch (e) {}
        return false;
      },
    });
    expect(messageOf(() => { p.x = 1; })).toBe("'set' on proxy: trap returned falsish for property 'x'");
  });

  test("the constructor names the object in a getter-only message", () => {
    class Point { get x() { return 1; } }
    class Sub extends Point {}
    expect(messageOf(() => { new Sub().x = 1; })).toBe("Cannot set property x of #<Sub> which has only a getter");
    const arr = Object.defineProperty([], "g", { get() { return 1; } });
    expect(messageOf(() => { arr.g = 1; })).toBe("Cannot set property g of #<Array> which has only a getter");
  });

  test("a length shrink stopped by a non-configurable element", () => {
    const a = [1, 2, 3];
    Object.defineProperty(a, 1, { value: 2, configurable: false });
    expect(messageOf(() => { a.length = 0; })).toBe("Cannot delete property '1' of [object Array]");
  });

  test("an index past a read-only length through a proxy without a trap", () => {
    const a = [1];
    Object.defineProperty(a, "length", { writable: false });
    expect(messageOf(() => { new Proxy(a, {})[5] = 1; })).toBe("Cannot assign to read only property 'length' of object");
  });

  test("a receiver proxy's defineProperty trap refuses the write", () => {
    const p = new Proxy({}, { defineProperty() { return false; } });
    expect(messageOf(() => { p.y = 1; })).toBe("'defineProperty' on proxy: trap returned falsish for property 'y'");
  });

  test("a failed write caught inside a defineProperty trap does not leak into the outer failure", () => {
    const ro = [];
    Object.defineProperty(ro, "length", { writable: false });
    const p = new Proxy({}, {
      defineProperty() {
        try { ro[5] = 1; } catch (e) {}
        return false;
      },
    });
    expect(messageOf(() => { p.x = 1; })).toBe("'defineProperty' on proxy: trap returned falsish for property 'x'");
    const q = new Proxy({}, {
      getOwnPropertyDescriptor() {
        try { Object.freeze({ k: 1 }).k = 2; } catch (e) {}
        return { value: 1, writable: false, configurable: true };
      },
    });
    expect(messageOf(() => { q.z = 1; })).toBe("Cannot assign to read only property 'z' of object");
  });

  test("a write through super", () => {
    const frozenReceiver = Object.preventExtensions({});
    class Base { }
    class Derived extends Base {
      write() { super.x = 1; }
    }
    expect(messageOf(() => { Derived.prototype.write.call(frozenReceiver); })).toBe(
      "Cannot add property 'x', object is not extensible"
    );
    class G { get g() { return 1; } }
    class D2 extends G {
      write() { super.g = 1; }
    }
    expect(messageOf(() => { new D2().write(); })).toBe("Cannot set property g of #<D2> which has only a getter");
    const ro = Object.freeze({ r: 1 });
    class D3 extends Base {
      write() { super.r = 2; }
    }
    expect(messageOf(() => { D3.prototype.write.call(ro); })).toBe(
      "Cannot assign to read only property 'r' of object through super"
    );
  });

  test("a length write whose valueOf fails a proxy define and freezes the array", () => {
    let arr;
    class A extends Array {
      f(v) { arr = this; super.length = v; }
    }
    const value = {
      valueOf() {
        Reflect.defineProperty(new Proxy({}, { defineProperty: () => false }), "q", { value: 1 });
        Object.freeze(arr);
        return 0;
      },
    };
    expect(messageOf(() => { new A(1, 2).f(value); })).toBe(
      "Cannot assign to read only property 'length' of object through super"
    );
  });

  test("a write to a property of a primitive", () => {
    Object.defineProperty(String.prototype, "getterOnly", { get() { return 1; }, configurable: true });
    try {
      expect(messageOf(() => { "abc".getterOnly = 1; })).toBe("Cannot set property getterOnly of #<String> which has only a getter");
    } finally {
      delete String.prototype.getterOnly;
    }
    expect(messageOf(() => { "abc".plain = 1; })).toBe("Cannot set property on non-object");
  });
});
