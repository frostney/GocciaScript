/*---
description: Reflect.set
features: [Reflect]
---*/

describe("Reflect.set", () => {
  test("sets a property and returns true", () => {
    const obj = {};
    const result = Reflect.set(obj, "x", 42);
    expect(result).toBe(true);
    expect(obj.x).toBe(42);
  });

  test("updates an existing property", () => {
    const obj = { x: 1 };
    Reflect.set(obj, "x", 99);
    expect(obj.x).toBe(99);
  });

  test("works with named properties on arrays", () => {
    const arr = [1, 2, 3];
    Reflect.set(arr, "custom", "value");
    expect(arr.custom).toBe("value");
  });

  test("works with symbol keys", () => {
    const sym = Symbol("key");
    const obj = {};
    Reflect.set(obj, sym, "symbol-value");
    expect(obj[sym]).toBe("symbol-value");
  });

  test("throws TypeError if target is not an object", () => {
    expect(() => Reflect.set(42, "x", 1)).toThrow(TypeError);
    expect(() => Reflect.set("str", "x", 1)).toThrow(TypeError);
    expect(() => Reflect.set(null, "x", 1)).toThrow(TypeError);
  });

  test("coerces missing property key and value instead of enforcing arity", () => {
    const obj = {};
    expect(Reflect.set(obj)).toBe(true);
    expect(Object.prototype.hasOwnProperty.call(obj, "undefined")).toBe(true);
    expect(obj.undefined).toBeUndefined();
  });

  test("still validates target before coercing missing property key", () => {
    expect(() => Reflect.set()).toThrow(TypeError);
  });

  test("receiver is passed as this to setter", () => {
    let setterThis = null;
    const target = {};
    Object.defineProperty(target, "value", {
      set(v) { setterThis = this; },
      configurable: true,
    });
    const receiver = { id: "receiver-obj" };
    Reflect.set(target, "value", 42, receiver);
    expect(setterThis).toBe(receiver);
  });

  test("setter receives value with correct receiver this", () => {
    let captured = {};
    const target = {};
    Object.defineProperty(target, "x", {
      set(v) {
        captured.thisId = this.id;
        captured.value = v;
      },
      configurable: true,
    });
    const receiver = { id: "recv" };
    Reflect.set(target, "x", 99, receiver);
    expect(captured.thisId).toBe("recv");
    expect(captured.value).toBe(99);
  });

  test("data property write lands on receiver, not target", () => {
    const target = { x: 1 };
    const receiver = {};
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(true);
    // Value should be written to receiver, not target
    expect(receiver.x).toBe(42);
    // Target should be unchanged
    expect(target.x).toBe(1);
  });

  test("inherited setter invoked with receiver as this", () => {
    let setterThis = null;
    const proto = {};
    Object.defineProperty(proto, "prop", {
      set(v) { setterThis = this; },
      configurable: true,
    });
    const target = Object.create(proto);
    const receiver = { id: "the-receiver" };
    Reflect.set(target, "prop", "val", receiver);
    expect(setterThis).toBe(receiver);
  });

  test("returns false for non-writable data property", () => {
    const target = {};
    Object.defineProperty(target, "x", {
      value: 10,
      writable: false,
      configurable: true,
    });
    const result = Reflect.set(target, "x", 99);
    expect(result).toBe(false);
  });

  test("returns false when receiver has accessor for data property key", () => {
    const target = { x: 1 };
    const receiver = {};
    Object.defineProperty(receiver, "x", {
      get() { return 0; },
      configurable: true,
    });
    // Target has data property, but receiver has an accessor for same key
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(false);
  });

  test("returns false when receiver has non-writable own property", () => {
    const target = { x: 1 };
    const receiver = {};
    Object.defineProperty(receiver, "x", {
      value: 0,
      writable: false,
      configurable: true,
    });
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(false);
  });

  test("creates new property on receiver when absent", () => {
    const proto = { x: 10 };
    const target = Object.create(proto);
    const receiver = {};
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(true);
    expect(receiver.x).toBe(42);
    // Proto should be unchanged
    expect(proto.x).toBe(10);
  });

  test("receiver defaults to target when omitted", () => {
    const obj = {};
    Reflect.set(obj, "x", 42);
    expect(obj.x).toBe(42);
  });

  test("receiver with symbol-keyed setter", () => {
    let setterThis = null;
    const sym = Symbol("val");
    const target = {};
    Object.defineProperty(target, sym, {
      set(v) { setterThis = this; },
      configurable: true,
    });
    const receiver = { tag: "sym-receiver" };
    Reflect.set(target, sym, 99, receiver);
    expect(setterThis).toBe(receiver);
  });

  test("returns false for non-extensible receiver when creating property", () => {
    const target = {};
    const receiver = {};
    Object.preventExtensions(receiver);
    const result = Reflect.set(target, "newProp", 42, receiver);
    expect(result).toBe(false);
  });

  test("proxy receiver: defineProperty trap invoked when creating property", () => {
    const target = { x: 1 };
    const log = [];
    const receiver = new Proxy({}, {
      defineProperty(t, key, desc) {
        log.push({ key, value: desc.value });
        return Reflect.defineProperty(t, key, desc);
      },
    });
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(true);
    expect(log.length).toBe(1);
    expect(log[0].key).toBe("x");
    expect(log[0].value).toBe(42);
  });

  test("proxy receiver: defineProperty trap invoked when updating existing property", () => {
    const target = { x: 1 };
    const log = [];
    const inner = { x: 10 };
    const receiver = new Proxy(inner, {
      defineProperty(t, key, desc) {
        log.push({ key, value: desc.value });
        return Reflect.defineProperty(t, key, desc);
      },
    });
    const result = Reflect.set(target, "x", 99, receiver);
    expect(result).toBe(true);
    expect(log.length).toBe(1);
    expect(log[0].key).toBe("x");
    expect(log[0].value).toBe(99);
  });

  test("proxy receiver: returns false when defineProperty trap returns false", () => {
    const target = { x: 1 };
    const receiver = new Proxy({}, {
      defineProperty() { return false; },
    });
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(false);
  });

  test("proxy receiver: symbol key routes through defineProperty trap", () => {
    const sym = Symbol("s");
    const target = {};
    target[sym] = 1;
    const log = [];
    const receiver = new Proxy({}, {
      defineProperty(t, key, desc) {
        log.push({ key, value: desc.value });
        return Reflect.defineProperty(t, key, desc);
      },
    });
    const result = Reflect.set(target, sym, 42, receiver);
    expect(result).toBe(true);
    expect(log.length).toBe(1);
    expect(log[0].value).toBe(42);
  });

  test("proxy receiver: symbol key returns false when defineProperty trap returns false", () => {
    const sym = Symbol("s");
    const target = {};
    target[sym] = 1;
    const receiver = new Proxy({}, {
      defineProperty() { return false; },
    });
    const result = Reflect.set(target, sym, 42, receiver);
    expect(result).toBe(false);
  });

  test("returns false (not throw) when receiver defineProperty fails on non-configurable", () => {
    const target = { x: 1 };
    const receiver = {};
    Object.defineProperty(receiver, "x", {
      value: 0,
      writable: true,
      configurable: false,
    });
    // Target has writable data, receiver has non-configurable writable data —
    // OrdinaryDefineOwnProperty succeeds for a value-only update.
    const result = Reflect.set(target, "x", 42, receiver);
    expect(result).toBe(true);
    expect(receiver.x).toBe(42);
  });

  const makeLengthPair = (first, second) => {
    let calls = 0;
    return {
      get calls() {
        return calls;
      },
      valueOf() {
        return calls++ === 0 ? first : second;
      },
    };
  };

  test("sets array length when valueOf returns 1.5 then 1", () => {
    const arr = [1, 2, 3];
    const value = makeLengthPair(1.5, 1);
    expect(Reflect.set(arr, "length", value)).toBe(true);
    expect(arr.length).toBe(1);
    expect(value.calls).toBe(2);
  });

  test("sets array length when valueOf returns 2**32 + 1 then 1", () => {
    const arr = [1, 2, 3];
    const value = makeLengthPair(2 ** 32 + 1, 1);
    expect(Reflect.set(arr, "length", value)).toBe(true);
    expect(arr.length).toBe(1);
    expect(value.calls).toBe(2);
  });

  test("sets array length when valueOf returns 2**32 then 0", () => {
    const arr = [1, 2];
    const value = makeLengthPair(2 ** 32, 0);
    expect(Reflect.set(arr, "length", value)).toBe(true);
    expect(arr.length).toBe(0);
    expect(value.calls).toBe(2);
  });

  test("sets array length when valueOf returns -1 then 2**32 - 1", () => {
    const arr = [];
    const value = makeLengthPair(-1, 2 ** 32 - 1);
    expect(Reflect.set(arr, "length", value)).toBe(true);
    expect(arr.length).toBe(2 ** 32 - 1);
    expect(value.calls).toBe(2);
  });

  test("sets array length when valueOf returns NaN then 0", () => {
    const arr = [1, 2];
    const value = makeLengthPair(NaN, 0);
    expect(Reflect.set(arr, "length", value)).toBe(true);
    expect(arr.length).toBe(0);
    expect(value.calls).toBe(2);
  });

  test("sets array length when valueOf returns Infinity then 0", () => {
    const arr = [1, 2];
    const value = makeLengthPair(Infinity, 0);
    expect(Reflect.set(arr, "length", value)).toBe(true);
    expect(arr.length).toBe(0);
    expect(value.calls).toBe(2);
  });

  test("sets length on another Array receiver when valueOf returns 1.5 then 1", () => {
    const target = [1, 2];
    const receiver = [1, 2, 3];
    const value = makeLengthPair(1.5, 1);
    expect(Reflect.set(target, "length", value, receiver)).toBe(true);
    expect(target.length).toBe(2);
    expect(receiver.length).toBe(1);
    expect(value.calls).toBe(2);
  });

  test("stores value without conversion when receiver is a plain object", () => {
    const target = [1, 2];
    const receiver = {};
    const value = makeLengthPair(1, 2);
    expect(Reflect.set(target, "length", value, receiver)).toBe(true);
    expect(receiver.length).toBe(value);
    expect(value.calls).toBe(0);
  });

  test("throws RangeError on array length when valueOf returns 1 then 2", () => {
    const arr = [1, 2, 3];
    const value = makeLengthPair(1, 2);
    expect(() => Reflect.set(arr, "length", value)).toThrow(RangeError);
    expect(value.calls).toBe(2);
    expect(arr.length).toBe(3);
  });

  test("throws RangeError on array length for -1", () => {
    const arr = [1, 2];
    expect(() => Reflect.set(arr, "length", -1)).toThrow(RangeError);
    expect(arr.length).toBe(2);
  });

  test("throws RangeError on array length when valueOf returns -1 then 0", () => {
    const arr = [1, 2];
    const value = makeLengthPair(-1, 0);
    expect(() => Reflect.set(arr, "length", value)).toThrow(RangeError);
    expect(value.calls).toBe(2);
    expect(arr.length).toBe(2);
  });

  test("returns false for read-only array length without calling valueOf", () => {
    const arr = [1, 2];
    Object.defineProperty(arr, "length", { writable: false });
    const value = makeLengthPair(1, 2);
    expect(Reflect.set(arr, "length", value)).toBe(false);
    expect(value.calls).toBe(0);
    expect(arr.length).toBe(2);
  });
});

describe("Reflect.set up a long prototype chain", () => {
  const gcStress = typeof Goccia !== "undefined" && Goccia.build.gcStress;
  const chainOn = (base, depth) => {
    let object = base;
    for (const _ of Array.from({ length: depth })) object = Object.create(object);
    return object;
  };

  // Each way a set reaches the walk; it returns the object the property was set on.
  const routes = [
    ["Reflect.set", (object) => {
      expect(Reflect.set(object, "x", 1)).toBe(true);
      return object;
    }],
    ["a super assignment", (object) => {
      const holder = { __proto__: object, m() { super.x = 1; } };
      holder.m();
      return holder;
    }],
    ["an assignment through a Proxy without a set trap", (object) => { new Proxy(object, {}).x = 1; return object; }],
    ["an assignment to an object that inherits from such a Proxy", (object) => {
      const child = Object.create(new Proxy(object, {}));
      child.x = 1;
      return child;
    }],
  ];

  test.each(routes)("%s defines the property on the receiver of a 2,000-long chain", (_, set) => {
    const receiver = set(chainOn({}, gcStress ? 500 : 2000));
    expect(Object.getOwnPropertyDescriptor(receiver, "x")).toEqual({
      value: 1, writable: true, enumerable: true, configurable: true,
    });
  });

  // 600,000 objects take more memory than a 32-bit process has to spare, and too long under GC stress.
  const is64Bit = typeof Goccia !== "undefined" &&
    ["x86_64", "aarch64", "powerpc64"].includes(Goccia.build.arch);
  test.runIf(is64Bit && !gcStress).each(routes)("%s walks a 600,000-long chain", (_, set) => {
    expect(Object.hasOwn(set(chainOn({}, 600000)), "x")).toBe(true);
  });

  test("an inherited setter gets the receiver and the value", () => {
    const calls = [];
    const leaf = chainOn({ set x(value) { calls.push([this, value]); } }, 50);
    const receiver = {};
    expect(Reflect.set(leaf, "x", 99, receiver)).toBe(true);
    expect(calls.length).toBe(1);
    expect(calls[0][0]).toBe(receiver);
    expect(calls[0][1]).toBe(99);
  });

  test("an inherited setter gets a primitive receiver", () => {
    const seen = [];
    const leaf = chainOn({ set x(value) { seen.push(this); } }, 20);
    expect(Reflect.set(leaf, "x", 1, 42)).toBe(true);
    expect(seen).toEqual([42]);
  });

  test("an inherited read-only property refuses the set", () => {
    const leaf = chainOn(Object.freeze({ x: 10 }), 50);
    expect(Reflect.set(leaf, "x", 20)).toBe(false);
    expect(Object.hasOwn(leaf, "x")).toBe(false);
  });

  test("an inherited read-only index of a plain object refuses the set", () => {
    const leaf = chainOn(Object.freeze({ 0: 10 }), 20);
    expect(Reflect.set(leaf, "0", 20)).toBe(false);
    expect(Object.hasOwn(leaf, "0")).toBe(false);
  });

  test("an inherited getter without a setter refuses the set", () => {
    const leaf = chainOn({ get x() { return 7; } }, 50);
    expect(Reflect.set(leaf, "x", 20)).toBe(false);
    expect(Object.hasOwn(leaf, "x")).toBe(false);
  });

  test.each([42, null, undefined])("a missing property is not set on the receiver %s", (receiver) => {
    expect(Reflect.set(chainOn({}, 20), "x", 1, receiver)).toBe(false);
  });

  test("an accessor of the receiver's own refuses the set", () => {
    const receiver = { get x() { return 1; }, set x(value) {} };
    expect(Reflect.set(chainOn({}, 20), "x", 2, receiver)).toBe(false);
  });

  test("a valid index of an inherited typed array is defined on the receiver", () => {
    const typed = new Int32Array([10, 20]);
    const leaf = chainOn(typed, 20);
    expect(Reflect.set(leaf, "0", 77)).toBe(true);
    expect(Object.hasOwn(leaf, "0")).toBe(true);
    expect(typed[0]).toBe(10);
  });

  test.each(["5", "-0", "1.5", "-1", "NaN"])("the invalid index %s of an inherited typed array sets nothing", (key) => {
    const leaf = chainOn(new Int32Array([10, 20]), 20);
    expect(Reflect.set(leaf, key, 88)).toBe(true);
    expect(Object.hasOwn(leaf, key)).toBe(false);
  });

  test("an inherited typed array that is the receiver stores the element", () => {
    const typed = new Int32Array([10, 20]);
    expect(Reflect.set(chainOn(typed, 10), "1", 55, typed)).toBe(true);
    expect(typed[1]).toBe(55);
  });

  test.each(["0", "length"])("the property %s of an inherited String object refuses the set", (key) => {
    const leaf = chainOn(new String("ab"), 20);
    expect(Reflect.set(leaf, key, 9)).toBe(false);
    expect(Object.hasOwn(leaf, key)).toBe(false);
  });

  test("the length of an inherited array is defined on the receiver", () => {
    const array = [1, 2];
    const leaf = chainOn(array, 20);
    expect(Reflect.set(leaf, "length", 99)).toBe(true);
    expect(Object.hasOwn(leaf, "length")).toBe(true);
    expect(array.length).toBe(2);
  });

  test("the length of an inherited frozen array refuses the set", () => {
    const leaf = chainOn(Object.freeze([1, 2]), 20);
    expect(Reflect.set(leaf, "length", 0)).toBe(false);
  });

  test.each(["valid", "missing"])("an inherited module namespace refuses a set of %s", async (key) => {
    const leaf = chainOn(await import("goccia:semver"), 20);
    expect(Reflect.set(leaf, key, 1)).toBe(false);
    expect(Object.hasOwn(leaf, key)).toBe(false);
  });

  test("the value and the receiver survive collections in the traps on the way", () => {
    const churn = () => Array.from({ length: 10 }, (_, i) => ({ a: i * 1.5, b: [i], c: `k${i}` })).length;
    const inherited = new Proxy({}, {
      set(target, key, value, receiver) { churn(); return Reflect.set(target, key, value, receiver); },
    });
    const target = {};
    const receiver = new Proxy(target, {
      getOwnPropertyDescriptor(object, key) { churn(); return Reflect.getOwnPropertyDescriptor(object, key); },
      defineProperty(object, key, descriptor) { churn(); return Reflect.defineProperty(object, key, descriptor); },
    });
    const value = { nested: [1, 2, 3] };
    expect(Reflect.set(chainOn(inherited, 30), "data", value, receiver)).toBe(true);
    expect(target.data).toBe(value);
    expect(value).toEqual({ nested: [1, 2, 3] });
  });
});
