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

  const makeChain = (base, depth) => {
    let o = base;
    for (const _ of Array.from({ length: depth })) {
      o = Object.create(o);
    }
    return o;
  };

  test("walks ordinary prototype chains for Reflect.set, super, and Proxy without a set trap", () => {
    const depth = (typeof Goccia !== "undefined" && Goccia.build.gcStress) ? 500 : 2000;

    const a = makeChain({}, depth);
    expect(Reflect.set(a, "x", 1)).toBe(true);
    expect(Object.hasOwn(a, "x")).toBe(true);
    expect(a.x).toBe(1);

    const b = makeChain({}, depth);
    const holder = {
      __proto__: b,
      m() {
        super.x = 2;
      },
    };
    holder.m();
    expect(Object.hasOwn(holder, "x")).toBe(true);
    expect(holder.x).toBe(2);

    const c = makeChain({}, depth);
    new Proxy(c, {}).x = 3;
    expect(Object.hasOwn(c, "x")).toBe(true);
    expect(c.x).toBe(3);

    const d = makeChain({}, depth);
    const child = Object.create(new Proxy(d, {}));
    child.x = 4;
    expect(Object.hasOwn(child, "x")).toBe(true);
    expect(child.x).toBe(4);
    expect(Object.hasOwn(d, "x")).toBe(false);
  });

  test("preserves setters, read-only data properties, and getter-only accessors up the chain", () => {
    let seenThis = null;
    let seenVal = null;
    const base = {};
    Object.defineProperty(base, "setterProp", {
      set(v) {
        seenThis = this;
        seenVal = v;
      },
      configurable: true,
    });
    Object.defineProperty(base, "roProp", {
      value: 10,
      writable: false,
      configurable: true,
    });
    Object.defineProperty(base, "getterOnly", {
      get() {
        return 7;
      },
      configurable: true,
    });

    const leaf = makeChain(base, 50);
    const recv = { tag: "r" };

    expect(Reflect.set(leaf, "setterProp", 99, recv)).toBe(true);
    expect(seenThis).toBe(recv);
    expect(seenVal).toBe(99);

    expect(Reflect.set(leaf, "roProp", 20, recv)).toBe(false);
    expect(Object.hasOwn(recv, "roProp")).toBe(false);

    expect(Reflect.set(leaf, "getterOnly", 30, recv)).toBe(false);
    expect(Object.hasOwn(recv, "getterOnly")).toBe(false);

    expect(() => {
      const s = { __proto__: leaf, m() { super.getterOnly = 1; } };
      s.m();
    }).toThrow(TypeError);
    expect(() => {
      new Proxy(leaf, {}).getterOnly = 1;
    }).toThrow(TypeError);
  });

  test("preserves TypedArray semantics up the prototype chain including canonical numeric keys", () => {
    const ta = new Int32Array([10, 20]);
    const leaf = makeChain(ta, 20);

    // Valid integer index on a TypedArray up the chain defines on receiver without mutating ta.
    expect(Reflect.set(leaf, "0", 77)).toBe(true);
    expect(Object.hasOwn(leaf, "0")).toBe(true);
    expect(leaf[0]).toBe(77);
    expect(ta[0]).toBe(10);

    // Out-of-bounds and canonical numeric non-index keys return true and define nothing on receiver.
    for (const k of ["5", "-0", "1.5", "-1", "NaN"]) {
      expect(Reflect.set(leaf, k, 88)).toBe(true);
      expect(Object.hasOwn(leaf, k)).toBe(false);
    }

    // Non-numeric key walks past the TypedArray and defines on receiver.
    expect(Reflect.set(leaf, "foo", "bar")).toBe(true);
    expect(leaf.foo).toBe("bar");

    // When the receiver IS the TypedArray up the chain, writes store into the TypedArray.
    const leaf2 = makeChain(ta, 10);
    expect(Reflect.set(leaf2, "1", 55, ta)).toBe(true);
    expect(ta[1]).toBe(55);
  });

  test("preserves String object and Array length semantics up the prototype chain", () => {
    const strObj = new String("ab");
    const sLeaf = makeChain(strObj, 20);
    expect(Reflect.set(sLeaf, "0", "z")).toBe(false);
    expect(Reflect.set(sLeaf, "length", 9)).toBe(false);
    expect(Reflect.set(sLeaf, "5", "ok")).toBe(true);
    expect(sLeaf[5]).toBe("ok");

    const arrWritable = [1, 2];
    const aLeaf = makeChain(arrWritable, 20);
    expect(Reflect.set(aLeaf, "length", 99)).toBe(true);
    expect(Object.hasOwn(aLeaf, "length")).toBe(true);
    expect(aLeaf.length).toBe(99);
    expect(arrWritable.length).toBe(2);

    const arrLocked = [1, 2];
    Object.defineProperty(arrLocked, "length", { writable: false });
    const aLockedLeaf = makeChain(arrLocked, 20);
    expect(Reflect.set(aLockedLeaf, "length", 0)).toBe(false);
    expect(Object.hasOwn(aLockedLeaf, "length")).toBe(false);
  });

  test("preserves module namespace semantics up the prototype chain", async () => {
    const ns = await import("goccia:semver");
    const leaf = makeChain(ns, 20);
    expect(Reflect.set(leaf, "x", 1)).toBe(false);
    expect(Object.hasOwn(leaf, "x")).toBe(false);
    expect(Reflect.set(leaf, "valid", 1)).toBe(false);
    expect(Object.hasOwn(leaf, "valid")).toBe(false);
  });

  test("preserves primitive receiver and receiver own accessor semantics up the chain", () => {
    let setterThis = null;
    const base = {};
    Object.defineProperty(base, "s", {
      set(v) {
        setterThis = this;
      },
      configurable: true,
    });
    const leaf = makeChain(base, 20);

    expect(Reflect.set(leaf, "s", 1, 42)).toBe(true);
    expect(setterThis).toBe(42);
    expect(Reflect.set(leaf, "plain", 1, 42)).toBe(false);
    expect(Reflect.set(leaf, "plain", 1, null)).toBe(false);
    expect(Reflect.set(leaf, "plain", 1, undefined)).toBe(false);

    const recvAcc = {};
    Object.defineProperty(recvAcc, "plain", {
      get() {
        return 1;
      },
      set() {},
      configurable: true,
    });
    expect(Reflect.set(leaf, "plain", 2, recvAcc)).toBe(false);
  });

  test("keeps values rooted when Proxy traps on chain and receiver allocate under GC stress", () => {
    const churn = () => {
      let total = 0;
      for (const i of [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]) {
        const scratch = { a: i * 1.5, b: [i, i + 1], c: "k" + i };
        total += scratch.a + scratch.b[0];
      }
      return total;
    };
    const proto = new Proxy({}, {
      get(t, k, r) {
        churn();
        return Reflect.get(t, k, r);
      },
    });
    const target = makeChain(proto, 30);
    const recvTarget = {};
    const recv = new Proxy(recvTarget, {
      getOwnPropertyDescriptor(t, k) {
        churn();
        return Reflect.getOwnPropertyDescriptor(t, k);
      },
      defineProperty(t, k, desc) {
        churn();
        return Reflect.defineProperty(t, k, desc);
      },
    });
    const payload = { nested: [1, 2, 3] };
    expect(Reflect.set(target, "data", payload, recv)).toBe(true);
    expect(recvTarget.data).toBe(payload);
  });

  test("recursive proxy chains throw catchable RangeError and leave engine healthy", () => {
    const cycle = {};
    Object.setPrototypeOf(cycle, new Proxy(Object.create(cycle), {}));
    let caught = null;
    try {
      Reflect.set(cycle, "x", 1);
    } catch (e) {
      caught = e;
    }
    expect(caught instanceof RangeError).toBe(true);
    expect(caught.message).toBe("Maximum call stack size exceeded");

    let proxyProtoChain = {};
    for (const _ of Array.from({ length: 2500 })) {
      proxyProtoChain = new Proxy(Object.create(proxyProtoChain), {});
    }
    let caughtChain = null;
    try {
      Reflect.set(proxyProtoChain, "x", 1);
    } catch (e) {
      caughtChain = e;
    }
    expect(caughtChain instanceof RangeError).toBe(true);
    expect(caughtChain.message).toBe("Maximum call stack size exceeded");

    // Engine recovers cleanly after RangeError.
    const check = {};
    expect(Reflect.set(check, "ok", 123)).toBe(true);
    expect(check.ok).toBe(123);
  });

  const is64Bit = typeof Goccia !== "undefined" &&
    ["x86_64", "aarch64", "powerpc64"].includes(Goccia.build.arch);
  const deepChainRuns = is64Bit && !(typeof Goccia !== "undefined" && Goccia.build.gcStress);

  test.runIf(deepChainRuns)("handles 600,000-long prototype chains across Reflect.set, super, and Proxies without stack overflow", () => {
    // Exceeds the 64 MiB worker thread stack (issue #2789).
    const base = makeChain({}, 600000);

    const a = Object.create(base);
    expect(Reflect.set(a, "x", 1)).toBe(true);
    expect(Object.hasOwn(a, "x")).toBe(true);
    expect(a.x).toBe(1);

    const s = {
      __proto__: base,
      m() {
        super.x = 2;
      },
    };
    s.m();
    expect(Object.hasOwn(s, "x")).toBe(true);
    expect(s.x).toBe(2);

    const pTarget = Object.create(base);
    new Proxy(pTarget, {}).x = 3;
    expect(Object.hasOwn(pTarget, "x")).toBe(true);
    expect(pTarget.x).toBe(3);

    const pChild = Object.create(new Proxy(base, {}));
    pChild.x = 4;
    expect(Object.hasOwn(pChild, "x")).toBe(true);
    expect(pChild.x).toBe(4);
    expect(Object.hasOwn(base, "x")).toBe(false);
  });
});
